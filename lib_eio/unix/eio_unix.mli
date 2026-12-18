(** Extension of {!Eio} for integration with OCaml's [Unix] module.

    Note that OCaml's [Unix] module is not safe, and therefore care must be taken when using these functions.
    For example, it is possible to leak file descriptors this way, or to use them after they've been closed,
    allowing one module to corrupt a file belonging to an unrelated module. *)

open Eio.Std

type Eio.Exn.Backend.t += Unix_error of Unix.error * string * string
(** Wrapper for embedding {!Unix.Unix_error} errors. *)

(** Wrap Unix errors as {!Eio.Io} ones.

    @since 1.4 *)
module Err : sig
  val v : Unix.error -> string -> string -> exn
  (** [v e fn arg] returns an {!Eio.Io} error corresponding to a [Unix.Unix_error (e, fn, arg)] exception.

      Example:
      {[
        try
          Unix.rmdir "/tmp/foo"
        with Unix.Unix_error (e, fn, arg) ->
          raise (Eio_unix.Err.v e fn arg)
      ]} *)
end

module Fd = Fd
(** A safe wrapper for {!Unix.file_descr}. *)

module Dev = Dev
(** Unix device numbers. *)

(** Eio resources backed by an OS file descriptor. *)
module Resource : sig
  type 'a t = ([> `Unix_fd] as 'a) Eio.Resource.t
  (** Resources that have FDs are tagged with [`Unix_fd]. *)

  type ('t, _, _) Eio.Resource.pi += T : ('t, 't -> Fd.t, [> `Unix_fd]) Eio.Resource.pi

  val fd : _ t -> Fd.t
  (** [fd t] returns the FD being wrapped by a resource. *)

  val fd_opt : _ Eio.Resource.t -> Fd.t option
  (** [fd_opt t] returns the FD being wrapped by a generic resource, if any.

      This just probes [t] using {!extension-T}. *)
end

module Net = Net
(** Extended network API with support for file descriptors. *)

module File = File
(** Extended file API with support for file descriptors.

    @since 1.6 *)

type source_ty = [`Unix_fd | Eio.Resource.close_ty | Eio.Flow.source_ty]
type sink_ty   = [`Unix_fd | Eio.Resource.close_ty | Eio.Flow.sink_ty]
type 'a source = ([> source_ty] as 'a) r
type 'a sink = ([> sink_ty] as 'a) r

type node_kind = [
  | `Fifo                           (** FIFO (named pipe). *)
  | `Socket                         (** Unix-domain socket. *)
  | `Regular_file                   (** Regular file. *)
  | `Character_special of Dev.t     (** Character device with the given device number. *)
  | `Block_device of Dev.t          (** Block device with the given device number. *)
]
(** The kind of filesystem node to create with {!mknod}. *)

val mknod : kind:node_kind -> perm:Eio.File.Unix_perm.t -> _ Eio.Path.t -> unit
(** [mknod ~kind ~perm path] creates a new node at [path], subject to the
    process umask. It fails if the name already exists.

    Only [`Fifo] is portable across Unix systems. Device nodes usually
    require privileges. Providers without this operation, including Windows,
    raise [Eio.Io] with {!Eio.Exn.Not_available}. *)

val await_readable : Unix.file_descr -> unit
(** [await_readable fd] blocks until [fd] is readable (or has an error). *)

val await_writable : Unix.file_descr -> unit
(** [await_writable fd] blocks until [fd] is writable (or has an error). *)

val sleep : float -> unit
(** [sleep d] sleeps for [d] seconds, allowing other fibers to run.
    This is can be useful for debugging (e.g. to introduce delays to trigger a race condition)
    without having to plumb {!Eio.Stdenv.mono_clock} through your code.
    It can also be used in programs that don't care about tracking determinism. *)

val run_in_systhread : ?label:string -> (unit -> 'a) -> 'a
(** [run_in_systhread fn] runs the function [fn] using a pool of system threads ({! Thread.t}).

    This pool creates a new system thread if all threads are busy, it does not wait.
    [run_in_systhread] allows blocking calls to be made non-blocking.

    @param label The operation name to use in trace output. *)

val pipe : Switch.t -> [< source_ty] r * [< sink_ty] r
(** [pipe sw] returns a connected pair of flows [src] and [sink]. Data written to [sink]
    can be read from [src].
    Note that, like all FDs created by Eio, they are both marked as close-on-exec by default. *)

val set_signal : Sys.signal -> Sys.signal_behavior -> unit
(** Like {!Sys.set_signal} but avoids a bug in OCaml's version that can prevent signals from being handled.

    Specifically, it also notifies {!Private.Signal_fd} when a signal arrives,
    which backends should monitor.

    See {{:https://github.com/ocaml/ocaml/issues/13189}} for details.

    @since 1.7 *)

module System_info = System_info

module Process = Process
(** Spawning child processes with extra control. *)

module Pty = Pty
(** Creating and controlling pseudoterminals. *)

module Cap = Cap
(** Capsicum security. *)

(** The set of resources provided to a process on a Unix-compatible system. *)
module Stdenv : sig
  type base = <
    stdin  : source_ty r;
    stdout : sink_ty r;
    stderr : sink_ty r;
    net : [`Unix | `Generic] Eio.Net.ty r;
    domain_mgr : Eio.Domain_manager.ty r;
    process_mgr : Process.mgr_ty r;
    clock : float Eio.Time.clock_ty r;
    mono_clock : Eio.Time.Mono.ty r;
    fs : Eio.Fs.dir_ty Eio.Path.t;
    cwd : Eio.Fs.dir_ty Eio.Path.t;
    secure_random : Eio.Flow.source_ty r;
    debug : Eio.Debug.t;
    backend_id : string;
  >
  (** The common set of features provided by all traditional operating systems (BSDs, Linux, Mac, Windows).

      You can use the functions in {!Eio.Stdenv} to access these fields if you prefer. *)

  val override :
    ?stdin:source_ty r ->
    ?stdout:sink_ty r ->
    ?stderr:sink_ty r ->
    ?net:[ `Generic | `Unix ] Eio.Net.ty r ->
    ?domain_mgr:Eio.Domain_manager.ty r ->
    ?process_mgr:Process.mgr_ty r ->
    ?clock:float Eio.Time.clock_ty r ->
    ?mono_clock:Eio.Time.Mono.ty r ->
    ?fs:Eio.Fs.dir_ty Eio.Path.t ->
    ?cwd:Eio.Fs.dir_ty Eio.Path.t ->
    ?secure_random:Eio.Flow.source_ty r ->
    ?debug:Eio.Debug.t ->
    ?backend_id:string ->
    <base; ..> ->
    base
  (** [override env] allows you to replace parts of [env] with new resources.
      
      By default it will select the resource from [env].

      @since 1.4 *)
end

module Backend_config = Backend_config

(** API for Eio backends only. *)
module Private : sig
  type _ Effect.t +=
    | Await_readable : Unix.file_descr -> unit Effect.t      (** See {!await_readable} *)
    | Await_writable : Unix.file_descr -> unit Effect.t      (** See {!await_writable} *)
    | Get_monotonic_clock : Eio.Time.Mono.ty r Effect.t
    | Pipe : Eio.Switch.t -> (source_ty r * sink_ty r) Effect.t    (** See {!pipe} *)
    | Import_file : Fd.t -> File.rw_ty r Effect.t            (** See {!File.import_rw} *)

  module Rcfd = Rcfd

  (** @canonical Eio_unix.Private.Fork_action *)
  module Fork_action = Fork_action

  module Thread_pool = Thread_pool

  val read_link : Fd.t option -> string -> string
  val read_link_unix : Unix.file_descr option -> string -> string
  val chmod : Fd.t -> string -> flags:int -> mode:int -> unit
  val chmod_unix : Unix.file_descr -> string -> flags:int -> mode:int -> unit
  val chown : flags:int -> uid:int64 -> gid:int64 -> Fd.t -> string -> unit
  val chown_unix : flags:int -> uid:int64 -> gid:int64 -> Unix.file_descr -> string -> unit

  val rdev_of_int64 : kind:Eio.File.Stat.kind -> int64 -> Dev.t option
  (** [rdev_of_int64 ~kind x] is [Some x] if [kind] is a device, or [None] otherwise. *)

  type (_, _, _) Eio.Resource.pi +=
    | Mknod : ('t, 't -> kind:node_kind -> perm:int -> string -> unit, [> `Dir]) Eio.Resource.pi

  val mknod : Unix.file_descr -> string -> kind:node_kind -> perm:int -> unit

  val getaddrinfo : service:string -> string -> Eio.Net.Sockaddr.t list
  val stream_local_addr : Fd.t -> Eio.Net.Sockaddr.stream option
  val datagram_local_addr : Fd.t -> Eio.Net.Sockaddr.datagram option
  val stream_peer_addr : Fd.t -> Eio.Net.Sockaddr.stream option
  val datagram_peer_addr : Fd.t -> Eio.Net.Sockaddr.datagram option

  val setsockopt : Fd.t -> 'a Eio.Net.Sockopt.t -> 'a -> unit
  val getsockopt : Fd.t -> 'a Eio.Net.Sockopt.t -> 'a

  module Signal_fd : sig
    type t = private Unix.file_descr

    val get_singleton : unit -> t
    (** [get_singleton ()] returns a file descriptor that becomes readable when a signal is received
        (for a [Signal_handle] handler installed by {!Eio_unix.set_signal}).

        Backends should monitor this FD so that they wake up and take the runtime lock when it is
        readable. This enables the signal to be processed promptly.

        The FD is created lazily the first time the function is called and never closed. *)

    val ack : t -> unit
    (** [ack t] reads one or more pending events from the FD.
        Call this when [t] becomes readable. *)
  end
end

module Pi = Pi
