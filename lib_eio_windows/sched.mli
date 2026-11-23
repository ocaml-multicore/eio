(** Each Windows event loop runs fibers, timers and a completion port on one domain. *)

type extra_effects = {
  mono_clock : Eio.Time.Mono.ty Eio.Std.r;
  setup : 'a. 'a Effect.t -> (unit -> 'a) option;
}
(** Backend setup operations run in the requesting fiber and may suspend. *)

val run : extra_effects:extra_effects -> ('a -> 'b) -> 'a -> 'b
(** [run ~extra_effects f x] runs [f x] as the root fiber of a new scheduler. *)

val sleep_until : Mtime.t -> unit
(** Suspend until the given monotonic time. Cancellation removes the timer. *)
