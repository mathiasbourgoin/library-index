include Durable_fs
(* Compatibility façade. The implementation is owned by the minimal
   [durable_fs] package. *)
(*
let write_all fd s =
  let b = Bytes.unsafe_of_string s in
  let rec go off =
    if off < Bytes.length b then
      match Unix.write fd b off (Bytes.length b - off) with
      | 0 -> raise (Sys_error "atomic write made no progress")
      | written -> go (off + written)
  in
  go 0

let fsync_directory path =
  let fd = Unix.openfile path [ O_RDONLY; O_CLOEXEC ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> Unix.fsync fd)

type operations = {
  write_all : Unix.file_descr -> string -> unit;
  fsync_file : Unix.file_descr -> unit;
  rename : string -> string -> unit;
  fsync_directory : string -> unit;
}

let default_operations =
  { write_all; fsync_file = Unix.fsync; rename = Unix.rename; fsync_directory }

exception Published_but_not_durable of exn

let temporary_sequence = Atomic.make 0

let open_temporary ~dir ~base ~mode =
  let rec attempt () =
    let sequence = Atomic.fetch_and_add temporary_sequence 1 in
    let path =
      Filename.concat dir (Printf.sprintf ".%s.tmp.%d.%d" base (Unix.getpid ()) sequence)
    in
    match Unix.openfile path [ O_WRONLY; O_CREAT; O_EXCL; O_CLOEXEC ] mode with
    | fd -> (path, fd)
    | exception Unix.Unix_error (EEXIST, _, _) -> attempt ()
  in
  attempt ()

let atomic_write_with operations ?perm path contents =
  let dir = Filename.dirname path in
  let tmp = ref None in
  let published = ref false in
  match
    let mode = match perm with Some _ -> 0o600 | None -> 0o666 in
    let tmp_path, fd = open_temporary ~dir ~base:(Filename.basename path) ~mode in
    tmp := Some tmp_path;
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        operations.write_all fd contents;
        Option.iter (Unix.fchmod fd) perm;
        operations.fsync_file fd);
    operations.rename tmp_path path;
    tmp := None;
    published := true;
    operations.fsync_directory dir
  with
  | () -> ()
  | exception e ->
      Option.iter (fun tmp -> try Sys.remove tmp with Sys_error _ -> ()) !tmp;
      if !published then raise (Published_but_not_durable e) else raise e

let atomic_write ?perm path contents =
  atomic_write_with default_operations ?perm path contents

module For_testing = struct
  type nonrec operations = operations = {
    write_all : Unix.file_descr -> string -> unit;
    fsync_file : Unix.file_descr -> unit;
    rename : string -> string -> unit;
    fsync_directory : string -> unit;
  }

  let atomic_write_with = atomic_write_with
  let write_all = write_all
  let fsync_directory = fsync_directory
end
*)
