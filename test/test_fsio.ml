open Library_index

let with_temp_dir f =
  let path = Filename.temp_file "library-index-fsio-" "" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  Fun.protect
    ~finally:(fun () ->
      Sys.readdir path |> Array.iter (fun name -> Sys.remove (Filename.concat path name));
      Unix.rmdir path)
    (fun () -> f path)

let read path = In_channel.with_open_bin path In_channel.input_all

let ops events ?fail_at () =
  let event name =
    events := name :: !events;
    if fail_at = Some name then raise (Failure name)
  in
  Fsio.For_testing.
    {
      write_all =
        (fun fd text ->
          event "write";
          write_all fd text);
      fsync_file =
        (fun fd ->
          event "fsync-file";
          Unix.fsync fd);
      rename =
        (fun src dst ->
          event "rename";
          Unix.rename src dst);
      fsync_directory =
        (fun path ->
          event "fsync-directory";
          fsync_directory path);
    }

let order () =
  with_temp_dir @@ fun dir ->
  let target = Filename.concat dir "state" in
  let events = ref [] in
  Fsio.For_testing.atomic_write_with (ops events ()) target "new";
  Alcotest.(check (list string))
    "durability order"
    [ "write"; "fsync-file"; "rename"; "fsync-directory" ]
    (List.rev !events);
  Alcotest.(check string) "published" "new" (read target)

let failure_before_rename () =
  with_temp_dir @@ fun dir ->
  let target = Filename.concat dir "state" in
  Out_channel.with_open_bin target (fun oc -> output_string oc "old");
  let events = ref [] in
  Alcotest.check_raises "file sync failure" (Failure "fsync-file") (fun () ->
      Fsio.For_testing.atomic_write_with
        (ops events ~fail_at:"fsync-file" ())
        target "new");
  Alcotest.(check string) "old target retained" "old" (read target);
  Alcotest.(check int) "temporary removed" 1 (Array.length (Sys.readdir dir))

let rename_failure () =
  with_temp_dir @@ fun dir ->
  let target = Filename.concat dir "state" in
  Out_channel.with_open_bin target (fun oc -> output_string oc "old");
  let events = ref [] in
  Alcotest.check_raises "rename failure" (Failure "rename") (fun () ->
      Fsio.For_testing.atomic_write_with (ops events ~fail_at:"rename" ()) target "new");
  Alcotest.(check string) "old target retained" "old" (read target);
  Alcotest.(check int) "temporary removed" 1 (Array.length (Sys.readdir dir))

let failure_after_rename () =
  with_temp_dir @@ fun dir ->
  let target = Filename.concat dir "state" in
  Out_channel.with_open_bin target (fun oc -> output_string oc "old");
  let events = ref [] in
  Alcotest.check_raises "directory sync failure"
    (Fsio.Published_but_not_durable (Failure "fsync-directory")) (fun () ->
      Fsio.For_testing.atomic_write_with
        (ops events ~fail_at:"fsync-directory" ())
        target "new");
  Alcotest.(check string) "new target already published" "new" (read target);
  Alcotest.(check int) "no temporary remains" 1 (Array.length (Sys.readdir dir))

let distinct_temporaries () =
  with_temp_dir @@ fun dir ->
  let target = Filename.concat dir "state" in
  let sources = ref [] in
  let operations =
    let base = ops (ref []) () in
    Fsio.For_testing.
      {
        base with
        rename =
          (fun src dst ->
            sources := src :: !sources;
            Unix.rename src dst);
      }
  in
  Fsio.For_testing.atomic_write_with operations target "one";
  Fsio.For_testing.atomic_write_with operations target "two";
  match !sources with
  | [ second; first ] -> Alcotest.(check bool) "distinct" true (first <> second)
  | _ -> Alcotest.fail "expected exactly two temporary paths"

let permissions_synced_before_rename () =
  with_temp_dir @@ fun dir ->
  let target = Filename.concat dir "state" in
  let mode_at_fsync = ref None in
  let operations =
    let base = ops (ref []) () in
    Fsio.For_testing.
      {
        base with
        fsync_file =
          (fun fd ->
            mode_at_fsync := Some ((Unix.fstat fd).st_perm land 0o777);
            Unix.fsync fd);
      }
  in
  Fsio.For_testing.atomic_write_with operations ~perm:0o640 target "new";
  Alcotest.(check (option int)) "mode before fsync" (Some 0o640) !mode_at_fsync;
  Alcotest.(check int) "published mode" 0o640 ((Unix.stat target).st_perm land 0o777)

let () =
  Alcotest.run "fsio"
    [
      ( "atomic-write",
        [
          Alcotest.test_case "durability order" `Quick order;
          Alcotest.test_case "failure before rename" `Quick failure_before_rename;
          Alcotest.test_case "rename failure" `Quick rename_failure;
          Alcotest.test_case "failure after rename" `Quick failure_after_rename;
          Alcotest.test_case "distinct temporary files" `Quick distinct_temporaries;
          Alcotest.test_case "permissions synced" `Quick permissions_synced_before_rename;
        ] );
    ]
