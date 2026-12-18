(** Unix device numbers.

    The encoding of major and minor numbers in {!Eio.File.Dev.t} is
    platform-specific. On Windows these operations raise [Unix.Unix_error]
    with [EOPNOTSUPP]. *)

type t = Eio.File.Dev.t

val make : major:int -> minor:int -> t
(** [make ~major ~minor] combines the two numbers (see [makedev(3)]).

    Raises [Invalid_argument] if either number is negative or out of range
    on this platform. *)

val major : t -> int
(** [major t] is the major number of [t]. *)

val minor : t -> int
(** [minor t] is the minor number of [t]. *)

val pp : t Fmt.t
(** [pp] formats a device number as [major:minor]. *)
