open Durable_fs

let with_temp_dir f =
  let path = Filename.temp_file "durable-fs-" "" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  Fun.protect
    ~finally:(fun () ->
      Sys.readdir path
      |> Array.iter (fun n -> try Sys.remove (Filename.concat path n) with _ -> ());
      Unix.rmdir path)
    (fun () -> f path)

let get = function Ok x -> x | Error _ -> Alcotest.fail "unexpected error"

let child_mode () =
  match Sys.getenv_opt "DURABLE_FS_LOCK_CHILD" with
  | None -> false
  | Some dir -> (
      let r = get (root dir) in
      let t = get (target r "state") in
      match acquire t with Error Contended -> exit 0 | _ -> exit 1)

let typed_read () =
  with_temp_dir @@ fun dir ->
  let r = get (root dir) in
  let t = get (target r "state") in
  let a = get (acquire t) in
  Alcotest.(check bool) "missing" true (read a t = Missing);
  Alcotest.(check bool) "write" true (Result.is_ok (protected_write a t "bad"));
  (match read_decoded a t (fun _ -> Error "bad record") with
  | Corrupt "bad record" -> ()
  | _ -> Alcotest.fail "expected corruption");
  (match read_decoded a t (fun _ -> failwith "decoder crash") with
  | Corrupt _ -> ()
  | _ -> Alcotest.fail "decoder exception was not corruption");
  release a;
  match read a t with
  | Read_error Released_authority -> ()
  | _ -> Alcotest.fail "released authority accepted"

let paths () =
  with_temp_dir @@ fun dir ->
  let r = get (root dir) in
  Alcotest.(check bool) "escape" true (Result.is_error (target r "../state"));
  Unix.symlink "/tmp" (Filename.concat dir "link");
  Alcotest.(check bool) "symlink" true (Result.is_error (target r "link/state"));
  Alcotest.(check bool)
    "missing parent is not Missing" true
    (Result.is_error (target r "absent/state"))

let authority () =
  with_temp_dir @@ fun dir ->
  let r = get (root dir) in
  let t1 = get (target r "one") and t2 = get (target r "two") in
  let a = get (acquire t1) in
  let independent = get (acquire t2) in
  release independent;
  (match protected_write a t2 "x" with
  | Error Authority_mismatch -> ()
  | _ -> Alcotest.fail "mismatch accepted");
  release a

let lock_symlink () =
  with_temp_dir @@ fun dir ->
  let r = get (root dir) in
  let t = get (target r "state") in
  Unix.symlink "/tmp/durable-fs-attacker-lock" (Filename.concat dir "state.lock");
  Alcotest.(check bool) "lock symlink rejected" true (Result.is_error (acquire t))

let atomic_boundary () =
  with_temp_dir @@ fun dir ->
  let r = get (root dir) in
  let t = get (target r "state") in
  let a = get (acquire t) in
  let base =
    For_testing.
      {
        write_all;
        fsync_file = Unix.fsync;
        rename = Unix.rename;
        fsync_directory = (fun _ -> raise (Failure "directory sync"));
      }
  in
  (match For_testing.protected_write_with base a t "new" with
  | Error (Published_uncertain _) -> ()
  | _ -> Alcotest.fail "post-rename uncertainty was not preserved");
  release a

let process_lock () =
  with_temp_dir @@ fun dir ->
  let r = get (root dir) in
  let t = get (target r "state") in
  let a = get (acquire t) in
  Alcotest.(check bool) "same-process non-reentrant" true (acquire t = Error Contended);
  match Unix.fork () with
  | 0 ->
      Unix.putenv "DURABLE_FS_LOCK_CHILD" dir;
      Unix.execv Sys.executable_name [| Sys.executable_name |]
  | pid ->
      let _, status = Unix.waitpid [] pid in
      release a;
      Alcotest.(check bool) "child contended" true (status = Unix.WEXITED 0);
      let b = get (acquire t) in
      release b

let () =
  if child_mode () then exit 0;
  Alcotest.run "durable-fs"
    [
      ( "typed-read-and-paths",
        [
          Alcotest.test_case "typed read" `Quick typed_read;
          Alcotest.test_case "paths" `Quick paths;
        ] );
      ( "process-lock",
        [
          Alcotest.test_case "authority" `Quick authority;
          Alcotest.test_case "lock symlink" `Quick lock_symlink;
          Alcotest.test_case "subprocess" `Quick process_lock;
        ] );
      ( "atomic-write",
        [ Alcotest.test_case "protected publication boundary" `Quick atomic_boundary ] );
    ]
