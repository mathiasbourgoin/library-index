(** Crash-safe file replacement shared by the exports ({!Export}), the rendered pages
    ({!Render}) and [sources.toml] edits ({!Config_edit}). *)

val atomic_write : ?perm:int -> string -> string -> unit
(** [atomic_write ?perm path contents] writes [contents] to a temporary file beside
    [path], flushes it to disk ([fsync]), renames it over [path], then flushes the parent
    directory. A successful return therefore means that both the new contents and the
    directory entry are durable: a reader sees the old file or the new one, never a
    partial one. Each invocation exclusively creates a distinct temporary file, with mode
    [0o666] (masked by the umask), or [0o600] then set to [perm] before its file sync when
    [perm] is given (its contents are never readable more widely than [perm] allows).

    On failure the temporary file is removed when it still exists and the exception
    ([Sys_error] or [Unix.Unix_error]) is re-raised. A failure before the rename leaves
    [path] untouched. An error after a successful rename may occur after the new value was
    published; in particular, failure to sync the parent directory means its survival
    across power loss is not attested. [path] itself is replaced: callers resolve symlinks
    first. *)

exception Published_but_not_durable of exn
(** Raised only when the replacement was published by a successful rename but a later
    operation, currently the parent-directory sync, failed. The wrapped exception is the
    original I/O error. Other failures mean the replacement was not published. *)

module For_testing : sig
  type operations = {
    write_all : Unix.file_descr -> string -> unit;
    fsync_file : Unix.file_descr -> unit;
    rename : string -> string -> unit;
    fsync_directory : string -> unit;
  }

  val atomic_write_with : operations -> ?perm:int -> string -> string -> unit
  val write_all : Unix.file_descr -> string -> unit
  val fsync_directory : string -> unit
end
