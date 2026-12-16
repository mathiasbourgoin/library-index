(** Minimal POSIX durable-state primitives. *)

exception Published_but_not_durable of exn

type error =
  | Unsafe_path of string
  | Io_error of exn
  | Published_uncertain of exn
  | Contended
  | Authority_mismatch
  | Released_authority

type 'a read_result = Missing | Readable of 'a | Corrupt of string | Read_error of error
type root
type target
type authority

val root : string -> (root, error) result
(** Establish a trusted, existing, non-symlink directory root. *)

val target : root -> string -> (target, error) result
(** Resolve a relative target below [root]. Empty, absolute, dot, dot-dot and symlinked
    components are rejected. The parent must already exist. *)

val acquire : target -> (authority, error) result
(** Acquire a non-reentrant kernel advisory lock for the target. *)

val release : authority -> unit
val read : authority -> target -> string read_result

val read_decoded :
  authority -> target -> (string -> ('a, string) result) -> 'a read_result

val atomic_write : ?perm:int -> string -> string -> unit
(** Unprotected atomic replacement for compatibility and non-lifecycle callers. *)

val protected_write : ?perm:int -> authority -> target -> string -> (unit, error) result
(** [Published_uncertain e] means rename published the new bytes but directory durability
    was not attested. *)

module For_testing : sig
  type operations = {
    write_all : Unix.file_descr -> string -> unit;
    fsync_file : Unix.file_descr -> unit;
    rename : string -> string -> unit;
    fsync_directory : string -> unit;
  }

  val atomic_write_with : operations -> ?perm:int -> string -> string -> unit

  val protected_write_with :
    operations -> authority -> target -> string -> (unit, error) result

  val write_all : Unix.file_descr -> string -> unit
  val fsync_directory : string -> unit
end
