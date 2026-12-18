(*
 * Copyright (C) 2023 Thomas Leonard
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

(* This module provides (optional) sandboxing, allowing operations to be restricted to a subtree.

   On FreeBSD we use O_RESOLVE_BENEATH and let the OS handle everything for us.
   On other systems we resolve one path component at a time. *)

open Eio.Std

module Fd = Eio_unix.Fd

(* When renaming, we get a plain [Eio.Fs.dir]. We need extra access to check
   that the new location is within its sandbox. *)
type (_, _, _) Eio.Resource.pi += Posix_dir : ('t, 't -> Low_level.dir_fd, [> `Posix_dir]) Eio.Resource.pi

let as_posix_dir (Eio.Resource.T (t, ops)) =
  match Eio.Resource.get_opt ops Posix_dir with
  | None -> None
  | Some fn -> Some (fn t)

module Fifo_reader = struct
  include Flow.File

  let single_read t buf =
    Low_level.await_readable "single_read" t;
    Flow.File.single_read t buf

  let pread t ~file_offset bufs =
    Low_level.await_readable "pread" t;
    Flow.File.pread t ~file_offset bufs
end

(* After opening a FIFO with no writers, it is not readable according to select,
   but [read] returns end-of-file rather than EAGAIN!
   Therefore, use a slightly slower implementation that always checks readability first.
   See https://github.com/ocaml-multicore/eio/issues/856 *)
let fifo_reader =
  let handler = Eio_unix.Pi.file_handler (module Fifo_reader) in
  fun fd -> (Eio.Resource.T (fd, handler) :> Eio.File.ro_ty Eio.Resource.t)

module rec Dir : sig
  include Eio.Fs.Pi.DIR

  val v : label:string -> path:string -> Low_level.dir_fd -> t

  val fd : t -> Low_level.dir_fd
end = struct
  type t = {
    fd : Low_level.dir_fd;
    dir_path : string;
    label : string;
  }

  let fd t = t.fd

  let v ~label ~path:dir_path fd =
    (* Avoid having "" and "." meaning the same thing, so there are fewer cases to test *)
    let dir_path = if dir_path = "." then "" else dir_path in
    { fd; dir_path; label }

  let open_in t ~sw ~follow path =
    let flags = Low_level.Open_flags.rdonly in
    let flags = if follow then flags else Low_level.Open_flags.(flags + nofollow) in
    let fd = Err.run (Low_level.openat ~mode:0 ~sw t.fd path) flags in
    let info = Fd.use_exn "fstat" fd Unix.fstat in
    if info.st_kind = S_FIFO then fifo_reader fd
    else (Flow.of_fd fd :> Eio.File.ro_ty Eio.Resource.t)

  let open_out t ~sw ~follow ~append ~create path =
    let mode, flags =
      match create with
      | `Never            -> 0,    Low_level.Open_flags.empty
      | `If_missing  perm -> perm, Low_level.Open_flags.creat
      | `Or_truncate perm -> perm, Low_level.Open_flags.(creat + trunc)
      | `Exclusive   perm -> perm, Low_level.Open_flags.(creat + excl)
    in
    let flags = if append then Low_level.Open_flags.(flags + append) else flags in
    let flags = if follow then flags else Low_level.Open_flags.(flags + nofollow) in
    let flags = Low_level.Open_flags.(flags + rdwr) in
    match Low_level.openat ~sw ~mode t.fd path flags with
    | fd -> (Flow.of_fd fd :> Eio.File.rw_ty r)
    | exception Unix.Unix_error (code, name, arg) ->
      raise (Err.v code name arg)

  let mkdir t ~perm path =
    Err.run (Low_level.mkdir ~mode:perm t.fd) path

  let unlink t path =
    Err.run (Low_level.unlink ~dir:false t.fd) path

  let rmdir t path =
    Err.run (Low_level.unlink ~dir:true t.fd) path

  let stat t ~follow path =
    let buf = Low_level.create_stat () in
    Err.run (Low_level.fstatat ~buf ~follow t.fd) path;
    Flow.eio_of_stat buf

  let read_dir t path =
    Err.run (Low_level.readdir t.fd) path
    |> Array.to_list

  let with_dir_entries t path fn =
    Low_level.with_dir_entries t.fd path fn

  let read_link t path =
    Err.run (Low_level.read_link t.fd) path

  let rename t old_path new_dir new_path =
    match as_posix_dir new_dir with
    | None -> invalid_arg "Target is not an eio_posix directory!"
    | Some new_dir -> Err.run (Low_level.rename t.fd old_path new_dir) new_path

  let symlink ~link_to t path =
    Err.run (Low_level.symlink ~link_to t.fd) path

  let chmod t ~follow ~perm path =
    Err.run (Low_level.chmod ~follow ~mode:perm t.fd) path

  let chown ~follow ?uid ?gid t path =
    Err.run (Low_level.chown ~follow ?uid ?gid t.fd) path

  let sync_dir t =
    Err.run @@ fun path ->
    Switch.run @@ fun sw ->
    Low_level.openat ~sw t.fd path Low_level.Open_flags.(rdonly + directory) ~mode:0
    |> Low_level.fsync

  let open_subtree t ~sw path =
    let flags = Low_level.Open_flags.(rdonly + directory +? path) in
    let fd = Err.run (Low_level.openat ~sw ~mode:0 t.fd path) flags in
    let label = Filename.basename path in
    let full_path = if Filename.is_relative path then Filename.concat t.dir_path path else path in
    let d = v ~label ~path:full_path (Fd fd) in
    Eio.Resource.T (d, Handler.v)

  let pp f t = Fmt.string f (String.escaped t.label)

  let native_internal t path =
    if Filename.is_relative path then (
      let p = Filename.concat t.dir_path path in
      if p = "" then "."
      else if p = "." then p
      else if Filename.is_implicit p then "./" ^ p
      else p
    ) else path

  let native t path =
    Some (native_internal t path)

  include Eio_utils.Posix_path
end
and Handler : sig
  val v : (Dir.t, [`Dir | `Close]) Eio.Resource.handler
end = struct
  let v = Eio.Resource.handler [
      H (Eio.Fs.Pi.Dir, (module Dir));
      H (Eio_unix.Private.Mknod, (fun t ~kind ~perm -> Err.run (Low_level.mknod kind ~perm (Dir.fd t))));
      H (Posix_dir, Dir.fd);
    ]
end

let dir ~label ~path fd = Eio.Resource.T (Dir.v ~label ~path fd, Handler.v)

let fs = Eio.Path.of_dir (dir ~label:"fs" ~path:"." Fs)
let cwd = Eio.Path.of_dir (dir ~label:"cwd" ~path:"." Cwd)
