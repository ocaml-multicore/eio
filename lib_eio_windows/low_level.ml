open Eio.Std

(* There are some things that should be improved here:

   - Blocking FDs (e.g. stdout) wait for the FD to become ready and then do a blocking operation.
     This might not succeed, and will block the whole domain in that case.
     Ideally, all blocking operations should happen in a sys-thread instead.

   - Various other operations, such as listing a directory, should also be done in a sys-thread
     to avoid high latencies in the main domain. *)

type ty = Read | Write

let in_worker_thread = Eio_unix.run_in_systhread

module Fd = Eio_unix.Fd

let await_readable fd =
  Fd.use_exn "await_readable" fd @@ fun fd ->
  Sched.enter @@ fun t k ->
  Sched.await_readable t k fd

let await_writable fd =
  Fd.use_exn "await_writable" fd @@ fun fd ->
  Sched.enter @@ fun t k ->
  Sched.await_writable t k fd

let rec do_nonblocking ty fn fd =
  Fiber.yield ();
  try fn fd with
  | Unix.Unix_error (EINTR, _, _) -> 
    do_nonblocking ty fn fd    (* Just in case *)
  | Unix.Unix_error((EAGAIN | EWOULDBLOCK), _, _) ->
    Sched.enter (fun t k ->
        match ty with
        | Read -> Sched.await_readable t k fd
        | Write -> Sched.await_writable t k fd
      );
    do_nonblocking ty fn fd

let read fd buf start len =
  await_readable fd;
  Fd.use_exn "read" fd @@ fun fd ->
  do_nonblocking Read (fun fd -> Unix.read fd buf start len) fd

let read_cstruct fd (buf:Cstruct.t) =
  await_readable fd;
  Fd.use_exn "read_cstruct" fd @@ fun fd ->
  do_nonblocking Read (fun fd -> Unix.read_bigarray fd buf.buffer buf.off buf.len) fd

let write fd buf start len =
  await_writable fd;
  Fd.use_exn "write" fd @@ fun fd ->
  do_nonblocking Write (fun fd -> Unix.write fd buf start len) fd

let write_cstruct fd (buf:Cstruct.t) =
  await_writable fd;
  Fd.use_exn "write_cstruct" fd @@ fun fd ->
  do_nonblocking Write (fun fd -> Unix.write_bigarray fd buf.buffer buf.off buf.len) fd

let sleep_until time =
  Sched.enter @@ fun t k ->
  Sched.await_timeout t k time

let socket ~sw socket_domain socket_type protocol =
  Switch.check sw;
  let sock_unix = Unix.socket ~cloexec:true socket_domain socket_type protocol in
  match Unix.set_nonblock sock_unix with
  | () -> Fd.of_unix ~sw ~blocking:false ~close_unix:true sock_unix
  | exception ex -> Unix.close sock_unix; raise ex

let connect fd addr =
  try
    Fd.use_exn "connect" fd (fun fd -> Unix.connect fd addr)
  with
  | Unix.Unix_error ((EINTR | EAGAIN | EWOULDBLOCK | EINPROGRESS), _, _) ->
    await_writable fd;
    match Fd.use_exn "connect" fd Unix.getsockopt_error with
    | None -> ()
    | Some code -> raise (Err.v code "connect-in-progress" "")

let accept ~sw sock =
  Fd.use_exn "accept" sock @@ fun sock ->
  let client, addr =
    do_nonblocking Read (fun fd -> Switch.check sw; Unix.accept ~cloexec:true fd) sock
  in
  Unix.set_nonblock client;
  Fd.of_unix ~sw ~blocking:false ~close_unix:true client, addr

let shutdown sock cmd =
  Fd.use_exn "shutdown" sock (fun fd -> Unix.shutdown fd cmd)

let send_msg fd ?dst buf =
  Fd.use_exn "send_msg" fd @@ fun fd ->
  do_nonblocking Write (fun fd ->
      match dst with
      | Some dst -> Unix.sendto fd buf 0 (Bytes.length buf) [] dst
      | None -> Unix.send fd buf 0 (Bytes.length buf) []
    ) fd

let recv_msg fd buf =
  Fd.use_exn "recv_msg" fd @@ fun fd ->
  let rec receive () =
    try do_nonblocking Read (fun fd -> Unix.recvfrom fd buf 0 (Bytes.length buf) []) fd with
    | Unix.Unix_error ((ECONNRESET | ENETRESET), _, _) as ex ->
      (* An unconnected UDP socket can report an ICMP error for an earlier send. *)
      match Unix.getpeername fd with
      | _ -> raise ex
      | exception Unix.Unix_error (ENOTCONN, _, _) -> receive ()
  in
  receive ()

external eio_getrandom : Cstruct.buffer -> int -> int -> int = "caml_eio_windows_getrandom"

let getrandom { Cstruct.buffer; off; len } =
  let rec loop n =
    if n = len then
      ()
    else
      loop (n + eio_getrandom buffer (off + n) (len - n))
  in
  in_worker_thread @@ fun () ->
  loop 0

external eio_reparse_point : Unix.file_descr -> (string * bool * int) option = "caml_eio_windows_reparse_point"

let reparse_target_raw fd =
  Option.map (fun (target, relative, _) ->
      if relative then Eio_utils.Nt_path.Relative target else Absolute target
    ) (eio_reparse_point fd)

let reparse_target fd = Fd.use_exn "read_link" fd reparse_target_raw

let fstat fd =
  Fd.use_exn "fstat" fd @@ fun fd ->
  let st = Unix.LargeFile.fstat fd in
  match eio_reparse_point fd with
  | Some (_, _, size) -> { st with st_kind = S_LNK; st_size = Int64.of_int size }
  | None -> st

let lstat path =
  in_worker_thread @@ fun () ->
  Unix.LargeFile.lstat path

external full_path : string -> string = "caml_eio_windows_full_path"

let realpath path =
  in_worker_thread @@ fun () ->
  Unix.realpath path

external eio_realpath_fd : Unix.file_descr -> string = "caml_eio_windows_realpath_fd"

let realpath_fd fd =
  Fd.use_exn "realpath" fd @@ fun fd ->
  in_worker_thread (fun () -> eio_realpath_fd fd)

external eio_readdir_batch : Unix.file_descr -> bool -> string list = "caml_eio_windows_readdir_batch"

let readdir_fd fd =
  Fd.use_exn "readdir" fd @@ fun fd ->
  in_worker_thread @@ fun () ->
  let rec loop restart acc =
    match eio_readdir_batch fd restart with
    | [] -> Array.of_list (List.filter (fun name -> name <> "." && name <> "..") acc)
    | names -> loop false (List.rev_append names acc)
  in
  loop true []

let read_entries h =
  let rec aux acc =
    match Unix.readdir h with
    | "." | ".." -> aux acc
    | leaf -> aux (leaf :: acc)
    | exception End_of_file -> Array.of_list acc
  in
  aux []

let readdir path =
  in_worker_thread @@ fun () ->
  let h = Unix.opendir path in
  match read_entries h with
  | r -> Unix.closedir h; r
  | exception ex ->
    let bt = Printexc.get_raw_backtrace () in
    Unix.closedir h; Printexc.raise_with_backtrace ex bt

let chown ?dirfd ~follow:_ ?(uid=(-1L)) ?(gid=(-1L)) path =
  in_worker_thread @@ fun () ->
  match dirfd with
  | None -> failwith "Chown is unsupported on Windows"
  | Some dirfd -> Eio_unix.Private.chown ~flags:0 ~uid ~gid dirfd path

external eio_readv : Unix.file_descr -> Cstruct.t array -> int = "caml_eio_windows_readv"

let readv fd bufs =
  Fd.use_exn "readv" fd @@ fun fd ->
  do_nonblocking Read (fun fd -> eio_readv fd bufs) fd

let writev fd bufs =
  let rec loop buf = if Cstruct.length buf > 0 then begin
    let n = write_cstruct fd buf in
    loop @@ Cstruct.shift buf n
  end in
  List.iter loop bufs

let unsupported_positioned_io op ~file_offset:_ fd _bufs =
  Fd.use_exn op fd @@ fun _ ->
  raise (Unix.Unix_error (EOPNOTSUPP, op, ""))

let preadv = unsupported_positioned_io "preadv"
let pwritev = unsupported_positioned_io "pwritev"

module Flags = struct
  module Open = struct
    type t = int
    let generic_read = Config.generic_read
    let generic_write = Config.generic_write
    let rdonly = generic_read
    let wronly = generic_write
    let rdwr = rdonly lor wronly
    let synchronise = Config.synchronize
    let append = Config.file_append_data

    let empty = 0
    let ( + ) = ( lor )
  end

  module Disposition = struct
    type t = int
    let supersede = Config.file_supersede
    let create = Config.file_create
    let open_ = Config.file_open
    let open_if = Config.file_open_if
    let overwrite = Config.file_overwrite
    let overwrite_if = Config.file_overwrite_if
  end

  module Create = struct
    type t = int
    let empty = 0
    let directory = Config.file_directory_file
    let non_directory = Config.file_non_directory_file
    let no_intermediate_buffering = Config.file_no_intermediate_buffering
    let write_through = Config.file_write_through
    let sequential_only = Config.file_sequential_only
    let ( + ) = ( lor )
  end
end

let nt_path dirfd path =
  match dirfd with
  | Some _ -> path
  | None ->
    let module P = Eio_utils.Nt_path in
    let path =
      if P.classify path = `Verbatim then path
      else full_path (if path = "" then "." else path)
    in
    P.to_nt ~cwd:"" path

type follow = Follow | Nofollow | Open_link

external openat_raw :
  Unix.file_descr option -> beneath:bool -> open_link:bool -> string ->
  Flags.Open.t -> Flags.Disposition.t -> Flags.Create.t -> Unix.file_descr
  = "caml_eio_windows_openat_bytes" "caml_eio_windows_openat"

let eio_openat dirfd ~beneath ~follow path flags dis create =
  let flags = Flags.Open.(flags + synchronise) in
  (* FILE_CREATE must test the leaf itself, even if it is a dangling link. *)
  let open_link = follow = Open_link || dis = Flags.Disposition.create in
  openat_raw dirfd ~beneath ~open_link path flags dis create

let open_on_worker ~sw dirfd path fn =
  Fd.use_exn_opt "openat" dirfd @@ fun dirfd ->
  Switch.check sw;
  (* Capture cwd before yielding and keep borrowed handles live until completion. *)
  let path = nt_path dirfd path in
  in_worker_thread ~label:"openat" (fun () -> fn dirfd path)
  |> Fd.of_unix ~sw ~blocking:true ~close_unix:true

(* Closing a temporary lookup handle must not discard a newly opened file. *)
let with_lookup_fd fd fn =
  let finally () = try Unix.close fd with Unix.Unix_error _ -> () in
  Fun.protect ~finally (fun () -> fn fd)

let openat ?dirfd ?(beneath=false) ?(follow=Follow) ~sw path flags dis create =
  open_on_worker ~sw dirfd path @@ fun dirfd path ->
  let split = if follow = Nofollow && not beneath then Eio_utils.Nt_path.split path else None in
  match split with
  | Some (parent, leaf) ->
    (* Refuse a leaf link before any side effect, including truncation. *)
    let parent = eio_openat dirfd ~beneath:false ~follow:Follow parent
        Flags.Open.synchronise Flags.Disposition.open_ Flags.Create.directory in
    with_lookup_fd parent @@ fun parent ->
    eio_openat (Some parent) ~beneath:true ~follow leaf flags dis create
  | None -> eio_openat dirfd ~beneath ~follow path flags dis create

let max_follows = 40  (* As Linux *)

let resolve ~root ~follow path flags disp create root_fd =
  let module Nt_path = Eio_utils.Nt_path in
  let open_at = eio_openat (Some root_fd) ~beneath:true in
  let root_path = lazy (eio_realpath_fd root_fd) in
  let link_target path =
    let fd = open_at ~follow:Open_link path Flags.Open.synchronise Flags.Disposition.open_ Flags.Create.empty in
    with_lookup_fd fd reparse_target_raw
  in
  (* Walk up to the first prefix that opens without traversing a link. *)
  let find_link path =
    let rec go p rest =
      match link_target p with
      | Some target -> Some (p, target, rest)
      | None -> None
      | exception Unix.Unix_error _ -> up p rest
    and up p rest =
      match Nt_path.split p with
      | Some (parent, leaf) -> go parent (if rest = "" then leaf else Nt_path.join leaf rest)
      | None -> None
    in
    if follow = Open_link then up path "" else go path ""
  in
  let rec go follows path =
    match open_at ~follow path flags disp create with
    | fd -> fd
    | exception (Unix.Unix_error _ as ex) ->
      (* A file/directory mismatch can mask ELOOP at the leaf. *)
      match find_link path with
      | Some (link, _, _) when link = path && disp = Flags.Disposition.create ->
        raise (Unix.Unix_error (EEXIST, "openat", path))
      | Some (link, _, _) when link = path && follow = Nofollow ->
        raise (Unix.Unix_error (ELOOP, "openat", path))
      | Some (link, target, rest) when follows > 0 ->
        let target = Err.check_link ~root link (
            Nt_path.resolve_link ~root:(Lazy.force root_path) ~parent:(Nt_path.dirname link) target
          ) in
        go (follows - 1) (if rest = "" then target else Nt_path.join target rest)
      | _ -> raise ex
  in
  go max_follows path

let open_beneath ?dirfd ~root ~sw ~follow path flags disp create =
  let path = Err.check_relative ~root path in
  let resolve = resolve ~root ~follow path flags disp create in
  open_on_worker ~sw dirfd root @@ fun dirfd root ->
  match dirfd with
  | Some fd -> resolve fd
  | None ->
    let fd = eio_openat None ~beneath:true ~follow:Follow root
        Flags.Open.generic_read Flags.Disposition.open_ Flags.Create.directory in
    with_lookup_fd fd resolve

let read_link ?dirfd path =
  Switch.run @@ fun sw ->
  let fd = openat ?dirfd ~follow:Open_link ~sw path Flags.Open.synchronise Flags.Disposition.open_ Flags.Create.empty in
  match reparse_target fd with
  | Some (Eio_utils.Nt_path.Relative target) -> target
  | Some (Eio_utils.Nt_path.Absolute target) -> Eio_utils.Nt_path.to_win32 target
  | None -> raise (Unix.Unix_error (EINVAL, "readlink", path))

let mkdir ?dirfd ?(follow=Follow) ~mode:_ path =
  Switch.run @@ fun sw ->
  let _ : Fd.t = openat ?dirfd ~follow ~sw path Flags.Open.(generic_write + synchronise) Flags.Disposition.(create) Flags.Create.(directory) in
  ()

external eio_unlinkat : Unix.file_descr option -> string -> bool -> unit = "caml_eio_windows_unlinkat"

let unlink ?dirfd ~dir path =
  Fd.use_exn_opt "unlink" dirfd @@ fun dirfd ->
  let path = nt_path dirfd path in
  in_worker_thread ~label:"unlink" @@ fun () ->
  eio_unlinkat dirfd path dir

external eio_renameat : Unix.file_descr option -> string -> Unix.file_descr option -> string -> unit = "caml_eio_windows_renameat"

let rename ?old_dir old_path ?new_dir new_path =
  Fd.use_exn_opt "rename-old" old_dir @@ fun old_dir ->
  Fd.use_exn_opt "rename-new" new_dir @@ fun new_dir ->
  let old_path = nt_path old_dir old_path and new_path = nt_path new_dir new_path in
  in_worker_thread ~label:"rename" @@ fun () ->
  eio_renameat old_dir old_path new_dir new_path


external eio_symlinkat : Unix.file_descr -> string -> bool -> (string * string * bool) -> unit = "caml_eio_windows_symlinkat"
let symlink_target link_to =
  let module P = Eio_utils.Nt_path in
  let link_to = if P.classify link_to = `Drive_relative then full_path link_to else link_to in
  P.link_target ~cwd:(Sys.getcwd ()) link_to

let symlink_raw ~to_dir ~target new_dir new_path =
  let module P = Eio_utils.Nt_path in
  let target, relative = match target with P.Relative p -> p, true | P.Absolute p -> p, false in
  match new_dir with
  | None -> in_worker_thread ~label:"symlink" (fun () -> Unix.symlink ~to_dir (P.to_win32 target) new_path)
  | Some dir ->
    let data = target, P.to_win32 target, relative in
    Fd.use_exn "symlink" dir @@ fun dir ->
    in_worker_thread ~label:"symlink" (fun () -> eio_symlinkat dir new_path to_dir data)

let symlink ?(to_dir=false) ~link_to new_dir new_path =
  symlink_raw ~to_dir ~target:(symlink_target link_to) new_dir new_path

let chmod ~mode new_dir new_path =
  Fd.use_exn_opt "chmod" new_dir @@ fun new_dir ->
  match new_dir with
  | Some _ -> raise (Unix.Unix_error (Unix.EOPNOTSUPP, "chmod", new_path))
  | None ->
    in_worker_thread ~label:"chmod" @@ fun () ->
    Unix.chmod new_path mode

let lseek fd off cmd =
  Fd.use_exn "lseek" fd @@ fun fd ->
  let cmd =
    match cmd with
    | `Set -> Unix.SEEK_SET
    | `Cur -> Unix.SEEK_CUR
    | `End -> Unix.SEEK_END
  in
  Unix.LargeFile.lseek fd (Optint.Int63.to_int64 off) cmd
  |> Optint.Int63.of_int64

let fsync fd =
  Eio_unix.run_in_systhread @@ fun () ->
  Fd.use_exn "fsync" fd Unix.fsync

let ftruncate fd len =
  Eio_unix.run_in_systhread @@ fun () ->
  Fd.use_exn "ftruncate" fd @@ fun fd ->
  Unix.LargeFile.ftruncate fd (Optint.Int63.to_int64 len)

let pipe ~sw =
  let unix_r, unix_w = Unix.pipe ~cloexec:true () in
  let r = Fd.of_unix ~sw ~blocking:false ~close_unix:true unix_r in
  let w = Fd.of_unix ~sw ~blocking:false ~close_unix:true unix_w in
  Unix.set_nonblock unix_r;
  Unix.set_nonblock unix_w;
  r, w
