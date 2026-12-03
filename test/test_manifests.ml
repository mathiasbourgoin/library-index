(* Skipping unchanged manifests (spec li-store-packages US-4): the [manifests] table keeps
   one JSON summary per manifest and the forge blob id it was read at; a manifest whose
   blob id did not change is not fetched again. *)

open Library_index
open Test_support.Support
module F = Test_support.Doc_fixture
module Fake_forge = Test_support.Fake_forge

let strs = Alcotest.(list string)

let repo_id (ctx : Ctx.t) key =
  Option.get
    (Option.join
       (Db.query_one ctx.db "SELECT id FROM repos WHERE key = ?"
          [ Db.text key ]
          (fun r -> Db.to_int_opt r.(0))))

let rows ctx key = Doc_store.manifests ctx.Ctx.db ~repo_id:(repo_id ctx key)

let row ctx key path =
  List.find_opt (fun (m : Doc_store.manifest_row) -> m.path = path) (rows ctx key)

let with_cap n f =
  Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" (string_of_int n);
  Fun.protect ~finally:(fun () -> Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" "") f

let calls_to forge path =
  List.length (List.filter (fun a -> Fake_forge.key_of a = path) (Fake_forge.calls forge))

let new_push (ctx : Ctx.t) key pushed =
  Db.run ctx.db "UPDATE repos SET pushed_at = ? WHERE key = ?"
    [ Db.text pushed; Db.text key ]

let pkg name = Printf.sprintf {|{"name":"%s","main":"i.js"}|} name

(* A remote repository: a root README and [n] sub-packages (package.json under pkI/), each
   with its own README. The tree blob id of a path is ["b" ^ path] unless [blobs] says. *)
type remote = {
  ctx : Ctx.t;
  key : string;
  fn : string;
  forge : Fake_forge.t;
  paths : string list;
}

let remote ?(n = 3) ?(texts = []) name =
  let ctx = empty_ctx () in
  let fn = "example-user/" ^ name in
  let key = F.insert_repo ctx ~owner:"example-user" name in
  let forge = Fake_forge.create () in
  let pkgs = List.init n (fun i -> Printf.sprintf "pk%d/package.json" i) in
  let readmes = List.init n (fun i -> Printf.sprintf "pk%d/README.md" i) in
  let paths = ("README.md" :: pkgs) @ readmes in
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree (List.map (fun p -> (p, "b" ^ p)) paths));
  Fake_forge.ok forge (F.file_path fn "README.md") "# Root\n\nroot text\n";
  List.iteri
    (fun i p ->
      Fake_forge.ok forge (F.file_path fn p)
        (Printf.sprintf "# Pk%d\n\npackage %d text\n" i i))
    readmes;
  List.iteri
    (fun i p ->
      let text =
        match List.assoc_opt p texts with
        | Some t -> t
        | None -> pkg (Printf.sprintf "pk%d" i)
      in
      Fake_forge.ok forge (F.file_path fn p) text)
    pkgs;
  { ctx; key; fn; forge; paths }

let set_tree r ?(blobs = []) () =
  Fake_forge.json r.forge (F.tree_path r.fn)
    (F.gh_tree
       (List.map
          (fun p ->
            (p, match List.assoc_opt p blobs with Some b -> b | None -> "b" ^ p))
          r.paths))

let ingest r = F.ingest r.ctx (Fake_forge.env r.forge)

(* ------------------------------------------------------------ cases *)

let unchanged_tree_reads_nothing () =
  let r = remote "quiet" in
  let s = ingest r in
  Alcotest.check strs "first run clean" [] s.gaps;
  Alcotest.(check int) "3 manifests read" 3 (F.file_calls_matching r.forge "package.json");
  let docs = F.docs r.ctx r.key and stored = rows r.ctx r.key in
  Alcotest.(check int) "3 rows" 3 (List.length stored);
  List.iter
    (fun (m : Doc_store.manifest_row) ->
      Alcotest.(check (option string)) (m.path ^ " blob") (Some ("b" ^ m.path)) m.blob_sha)
    stored;
  (* A new push, same tree: due again, nothing changed. *)
  new_push r.ctx r.key "2026-10-02T00:00:00Z";
  Fake_forge.reset_log r.forge;
  let s = ingest r in
  Alcotest.check strs "second run clean" [] s.gaps;
  Alcotest.(check int) "api repository processed" 1 s.api;
  Alcotest.(check (list string))
    "only the tree was called"
    [ F.tree_path r.fn ]
    (List.map Fake_forge.key_of (Fake_forge.calls r.forge));
  Alcotest.(check bool) "documents identical" true (docs = F.docs r.ctx r.key);
  Alcotest.(check bool) "rows identical" true (stored = rows r.ctx r.key)

let one_changed_blob () =
  let r = remote "moving" in
  ignore (ingest r);
  let before = Option.get (row r.ctx r.key "pk1/package.json") in
  new_push r.ctx r.key "2026-10-02T00:00:00Z";
  set_tree r ~blobs:[ ("pk1/package.json", "bnew") ] ();
  Fake_forge.ok r.forge (F.file_path r.fn "pk1/package.json") (pkg "renamed");
  Fake_forge.reset_log r.forge;
  ignore (ingest r);
  Alcotest.(check int)
    "exactly one manifest fetched" 1
    (F.file_calls_matching r.forge "package.json");
  Alcotest.(check int)
    "it is pk1" 1
    (calls_to r.forge (F.file_path r.fn "pk1/package.json"));
  let after = Option.get (row r.ctx r.key "pk1/package.json") in
  Alcotest.(check (option string)) "blob updated" (Some "bnew") after.blob_sha;
  Alcotest.(check bool) "summary updated" true (after.summary <> before.summary);
  Alcotest.(check bool)
    "new name in the summary" true
    (Re.execp (Re.compile (Re.str "renamed")) after.summary);
  Alcotest.(check (option string))
    "pk0 row untouched" (Some "bpk0/package.json")
    (Option.bind (row r.ctx r.key "pk0/package.json") (fun m -> m.blob_sha))

let local_always_reads () =
  let ctx = empty_ctx () in
  let dir = temp_dir () in
  F.git_checkout dir
    [
      ("README.md", "# Root\n\nr\n");
      ("web/package.json", pkg "web-one");
      ("web/README.md", "# Web\n\nw\n");
    ];
  let key = F.insert_repo ctx ~host:"local" ~owner:"" ~local_dir:dir "checkout" in
  let env = F.mixed_env (Fake_forge.create ()) in
  ignore (F.ingest ctx env);
  let first = Option.get (row ctx key "web/package.json") in
  Alcotest.(check (option string)) "no blob id" None first.blob_sha;
  Alcotest.(check bool)
    "first name" true
    (Re.execp (Re.compile (Re.str "web-one")) first.summary);
  (* The manifest changes on disk: a second refresh reads it again. *)
  F.write_file (Filename.concat dir "web/package.json") (pkg "web-two");
  F.git_add dir;
  ignore (F.ingest ctx env);
  let second = Option.get (row ctx key "web/package.json") in
  Alcotest.(check (option string)) "still no blob id" None second.blob_sha;
  Alcotest.(check bool)
    "read again: new name" true
    (Re.execp (Re.compile (Re.str "web-two")) second.summary)

(* Locally too, a manifest that exists but cannot be read keeps its row (and no row is
   deleted); a manifest that is gone loses it. *)
let local_failure_keeps_row () =
  let ctx = empty_ctx () in
  let dir = temp_dir () in
  F.git_checkout dir
    [
      ("README.md", "# Root\n\nr\n");
      ("a/package.json", pkg "alpha");
      ("b/package.json", pkg "beta");
    ];
  let key = F.insert_repo ctx ~host:"local" ~owner:"" ~local_dir:dir "checkout" in
  let env = F.mixed_env (Fake_forge.create ()) in
  ignore (F.ingest ctx env);
  let a = Option.get (row ctx key "a/package.json") in
  Alcotest.(check int) "two rows" 2 (List.length (rows ctx key));
  Unix.chmod (Filename.concat dir "a/package.json") 0o000;
  Fun.protect
    ~finally:(fun () -> Unix.chmod (Filename.concat dir "a/package.json") 0o644)
    (fun () ->
      (* An unreadable file (skipped when the test runs as root, which reads anything). *)
      if Unix.geteuid () <> 0 then (
        Sys.remove (Filename.concat dir "b/package.json");
        F.git_add dir;
        ignore (F.ingest ctx env);
        Alcotest.(check bool)
          "unreadable manifest keeps its row" true
          (row ctx key "a/package.json" = Some a);
        Alcotest.(check bool)
          "no deletion in a run with a read failure" true
          (row ctx key "b/package.json" <> None)));
  (* Readable again, and b gone: b's row goes, a's is refreshed. *)
  ignore (F.ingest ctx env);
  Alcotest.(check bool)
    "gone manifest: row deleted" true
    (row ctx key "b/package.json" = None);
  Alcotest.(check bool) "a still there" true (row ctx key "a/package.json" <> None)

let unparseable_error_summary () =
  let r = remote ~n:2 ~texts:[ ("pk1/package.json", "{{ not json") ] "broken" in
  let s = ingest r in
  Alcotest.check strs "no gap" [] s.gaps;
  let m = Option.get (row r.ctx r.key "pk1/package.json") in
  let kind =
    match Jsonx.parse m.summary with
    | Some j -> (Jsonx.int_opt "v" j, Jsonx.str "error" j)
    | None -> (None, None)
  in
  Alcotest.(check (pair (option int) (option string)))
    "error summary" (Some 1, Some "syntax") kind;
  new_push r.ctx r.key "2026-10-02T00:00:00Z";
  Fake_forge.reset_log r.forge;
  ignore (ingest r);
  Alcotest.(check int)
    "skipped while the blob id is unchanged" 0
    (F.file_calls_matching r.forge "package.json");
  Alcotest.(check bool) "row kept" true (row r.ctx r.key "pk1/package.json" <> None)

let failure_keeps_not_found_deletes () =
  let r = remote ~n:2 "flaky" in
  ignore (ingest r);
  let a = Option.get (row r.ctx r.key "pk0/package.json") in
  (* Both manifests changed; pk0 fails (not a not-found), pk1 is not found. *)
  new_push r.ctx r.key "2026-10-02T00:00:00Z";
  set_tree r ~blobs:[ ("pk0/package.json", "b2a"); ("pk1/package.json", "b2b") ] ();
  Fake_forge.fail r.forge (F.file_path r.fn "pk0/package.json") `Network;
  Fake_forge.fail r.forge (F.file_path r.fn "pk1/package.json") `Not_found;
  let s = ingest r in
  Alcotest.(check int) "one gap" 1 (List.length s.gaps);
  Alcotest.(check bool)
    "no row deleted when a read failed" true
    (row r.ctx r.key "pk0/package.json" = Some a
    && row r.ctx r.key "pk1/package.json" <> None);
  (* Next run: pk0 reads again, pk1 is still not found: its row goes. *)
  Fake_forge.ok r.forge (F.file_path r.fn "pk0/package.json") (pkg "again");
  let s = ingest r in
  Alcotest.check strs "clean" [] s.gaps;
  Alcotest.(check (option string))
    "pk0 updated" (Some "b2a")
    (Option.bind (row r.ctx r.key "pk0/package.json") (fun m -> m.blob_sha));
  Alcotest.(check bool) "pk1 row deleted" true (row r.ctx r.key "pk1/package.json" = None)

let counts_toward_cap () =
  let run () =
    let r = remote ~n:5 "capped" in
    let s = with_cap 3 (fun () -> ingest r) in
    (r, s)
  in
  let r, s = run () in
  let note = r.key ^ ": 2 manifests not read (cap 3)" in
  Alcotest.check strs "note" [ note ] s.notes;
  Alcotest.(check int) "3 rows" 3 (List.length (rows r.ctx r.key));
  let docs = F.docs r.ctx r.key in
  new_push r.ctx r.key "2026-10-02T00:00:00Z";
  Fake_forge.reset_log r.forge;
  let s2 = with_cap 3 (fun () -> ingest r) in
  Alcotest.(check int)
    "no manifest fetched" 0
    (F.file_calls_matching r.forge "package.json");
  Alcotest.check strs "same note: reused rows count as reads" [ note ] s2.notes;
  Alcotest.(check int) "still 3 rows" 3 (List.length (rows r.ctx r.key));
  Alcotest.(check bool) "documents as a fresh run" true (docs = F.docs r.ctx r.key);
  (* A fresh run on a clean database gives the same documents. *)
  let r', _ = run () in
  Alcotest.(check bool)
    "identical to a fresh read" true
    (List.map (fun (p, k, _) -> (p, k)) docs
    = List.map (fun (p, k, _) -> (p, k)) (F.docs r'.ctx r'.key))

let summary_version_and_no_text () =
  let marker = "UNIQUE-LICENSE-MARKER-4821" in
  let r =
    remote ~n:2
      ~texts:
        [
          ( "pk0/package.json",
            Printf.sprintf {|{"name":"pk0","main":"i.js","license":"%s"}|} marker );
        ]
      "versions"
  in
  ignore (ingest r);
  let m = Option.get (row r.ctx r.key "pk0/package.json") in
  Alcotest.(check bool)
    "no manifest text in the summary" false
    (Re.execp (Re.compile (Re.str marker)) m.summary);
  (* A stored summary of another version is read as absent: the manifest is fetched. *)
  Db.run r.ctx.db
    "UPDATE manifests SET summary = '{\"v\":2,\"packages\":[],\"targets\":[]}' WHERE \
     path = 'pk0/package.json'"
    [];
  new_push r.ctx r.key "2026-10-02T00:00:00Z";
  Fake_forge.reset_log r.forge;
  ignore (ingest r);
  Alcotest.(check int)
    "only the stale-version manifest fetched" 1
    (F.file_calls_matching r.forge "package.json");
  Alcotest.(check int)
    "it is pk0" 1
    (calls_to r.forge (F.file_path r.fn "pk0/package.json"));
  let m' = Option.get (row r.ctx r.key "pk0/package.json") in
  Alcotest.(check bool) "rewritten at version 1" true (m'.summary = m.summary)

let () =
  run "manifests"
    [
      ( "skip: unchanged tree reads nothing",
        [ Alcotest.test_case "case" `Quick unchanged_tree_reads_nothing ] );
      ("skip: one changed blob", [ Alcotest.test_case "case" `Quick one_changed_blob ]);
      ("skip: local always reads", [ Alcotest.test_case "case" `Quick local_always_reads ]);
      ( "skip: local failure keeps the row",
        [ Alcotest.test_case "case" `Quick local_failure_keeps_row ] );
      ( "skip: unparseable error summary",
        [ Alcotest.test_case "case" `Quick unparseable_error_summary ] );
      ( "skip: failure keeps, not found deletes",
        [ Alcotest.test_case "case" `Quick failure_keeps_not_found_deletes ] );
      ("skip: counts toward cap", [ Alcotest.test_case "case" `Quick counts_toward_cap ]);
      ( "skip: summary version and no text",
        [ Alcotest.test_case "case" `Quick summary_version_and_no_text ] );
    ]
