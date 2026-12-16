exception Published_but_not_durable of exn

type error =
  | Unsafe_path of string
  | Io_error of exn
  | Published_uncertain of exn
  | Contended
  | Authority_mismatch
  | Released_authority

type 'a read_result = Missing | Readable of 'a | Corrupt of string | Read_error of error
type root = { path : string }
type target = { path : string; lock_path : string }
type authority = { target_path : string; fd : Unix.file_descr; mutable released : bool }

let held_lock = Mutex.create ()
let held_targets : (string, unit) Hashtbl.t = Hashtbl.create 17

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
      Option.iter (fun p -> try Sys.remove p with Sys_error _ -> ()) !tmp;
      if !published then raise (Published_but_not_durable e) else raise e

let classify f = try Ok (f ()) with e -> Error (Io_error e)

let root path =
  classify (fun () ->
      let st = Unix.lstat path in
      if st.st_kind <> S_DIR then raise (Invalid_argument "safe root is not a directory");
      { path = Unix.realpath path })
  |> function
  | Error e -> Error e
  | Ok r -> Ok r

let unsafe why = Error (Unsafe_path why)

let target (root : root) relative =
  if relative = "" || not (Filename.is_relative relative) then
    unsafe "target must be relative"
  else
    let parts = String.split_on_char '/' relative in
    if List.exists (fun p -> p = "" || p = "." || p = "..") parts then
      unsafe "unsafe path component"
    else
      let rec validate dir = function
        | [] -> assert false
        | [ base ] -> (
            let path = Filename.concat dir base in
            match Unix.lstat path with
            | st when st.st_kind = S_LNK -> unsafe "symlink target"
            | st when st.st_kind <> S_REG -> unsafe "target is not a regular file"
            | _ -> Ok { path; lock_path = path ^ ".lock" }
            | exception Unix.Unix_error (ENOENT, _, _) ->
                Ok { path; lock_path = path ^ ".lock" }
            | exception e -> Error (Io_error e))
        | part :: rest -> (
            let next = Filename.concat dir part in
            match Unix.lstat next with
            | st when st.st_kind = S_DIR -> validate next rest
            | st when st.st_kind = S_LNK -> unsafe "symlink component"
            | _ -> unsafe "non-directory component"
            | exception Unix.Unix_error (ENOENT, _, _) ->
                Error (Io_error (Unix.Unix_error (ENOENT, "lstat", next)))
            | exception e -> Error (Io_error e))
      in
      validate root.path parts

let acquire target =
  Mutex.lock held_lock;
  let already_held = Hashtbl.mem held_targets target.path in
  if not already_held then Hashtbl.add held_targets target.path ();
  Mutex.unlock held_lock;
  if already_held then Error Contended
  else
    try
      let before =
        match Unix.lstat target.lock_path with
        | st when st.st_kind = S_REG -> Some st
        | st when st.st_kind = S_LNK -> raise (Invalid_argument "lock path is a symlink")
        | _ -> raise (Invalid_argument "lock path is not a regular file")
        | exception Unix.Unix_error (ENOENT, _, _) -> None
      in
      let fd = Unix.openfile target.lock_path [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
      let opened = Unix.fstat fd in
      let named = Unix.lstat target.lock_path in
      if
        named.st_kind <> S_REG || opened.st_dev <> named.st_dev
        || opened.st_ino <> named.st_ino
        ||
        match before with
        | None -> false
        | Some st -> st.st_dev <> opened.st_dev || st.st_ino <> opened.st_ino
      then (
        Unix.close fd;
        raise (Invalid_argument "lock path identity changed"));
      match Unix.lockf fd F_TLOCK 0 with
      | () -> Ok { target_path = target.path; fd; released = false }
      | exception Unix.Unix_error ((EACCES | EAGAIN), _, _) ->
          Unix.close fd;
          Mutex.lock held_lock;
          Hashtbl.remove held_targets target.path;
          Mutex.unlock held_lock;
          Error Contended
      | exception e ->
          Unix.close fd;
          Mutex.lock held_lock;
          Hashtbl.remove held_targets target.path;
          Mutex.unlock held_lock;
          Error (Io_error e)
    with e ->
      Mutex.lock held_lock;
      Hashtbl.remove held_targets target.path;
      Mutex.unlock held_lock;
      Error (Io_error e)

let release authority =
  if not authority.released then (
    authority.released <- true;
    (try Unix.lockf authority.fd F_ULOCK 0 with _ -> ());
    Unix.close authority.fd;
    Mutex.lock held_lock;
    Hashtbl.remove held_targets authority.target_path;
    Mutex.unlock held_lock)

let check authority target =
  if authority.released then Error Released_authority
  else if authority.target_path <> target.path then Error Authority_mismatch
  else Ok ()

let read authority target =
  match check authority target with
  | Error e -> Read_error e
  | Ok () -> (
      try Readable (In_channel.with_open_bin target.path In_channel.input_all) with
      | Sys_error _ as e -> (
          match Unix.lstat target.path with
          | exception Unix.Unix_error (ENOENT, _, _) -> (
              match Unix.lstat (Filename.dirname target.path) with
              | st when st.st_kind = S_DIR -> Missing
              | _ -> Read_error (Io_error e)
              | exception parent_error -> Read_error (Io_error parent_error))
          | _ -> Read_error (Io_error e))
      | Unix.Unix_error (ENOENT, _, _) -> Missing
      | e -> Read_error (Io_error e))

let read_decoded authority target decode =
  match read authority target with
  | Readable bytes -> (
      match decode bytes with
      | Ok x -> Readable x
      | Error why -> Corrupt why
      | exception e -> Corrupt (Printexc.to_string e))
  | Missing -> Missing
  | Corrupt _ -> assert false
  | Read_error e -> Read_error e

let atomic_write ?perm path contents =
  atomic_write_with default_operations ?perm path contents

let protected_write_with operations ?perm authority target contents =
  match check authority target with
  | Error e -> Error e
  | Ok () -> (
      try
        atomic_write_with operations ?perm target.path contents;
        Ok ()
      with
      | Published_but_not_durable e -> Error (Published_uncertain e)
      | e -> Error (Io_error e))

let protected_write ?perm authority target contents =
  protected_write_with default_operations ?perm authority target contents

module For_testing = struct
  type nonrec operations = operations = {
    write_all : Unix.file_descr -> string -> unit;
    fsync_file : Unix.file_descr -> unit;
    rename : string -> string -> unit;
    fsync_directory : string -> unit;
  }

  let atomic_write_with = atomic_write_with

  let protected_write_with operations authority target contents =
    protected_write_with operations authority target contents

  let write_all = write_all
  let fsync_directory = fsync_directory
end
