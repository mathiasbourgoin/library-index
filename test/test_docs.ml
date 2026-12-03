(* Documents store (S12, spec US-9, FR-080..FR-085): chunking, local markdown ingestion
   (CHECK-21), the .mli fallback (CHECK-22), tier/campaign gating and incremental
   re-reads (CHECK-23), and API-sourced documents through the fake forge (CHECK-26). *)

open Library_index
open Test_support.Support
module Fake_forge = Test_support.Fake_forge
module F = Test_support.Doc_fixture

let titles l = List.map (fun (c : Chunk.t) -> c.title) l
let contains s sub = Re.execp (Re.compile (Re.str sub)) s
let strs = Alcotest.(list string)

(* ------------------------------------------------------------ pure chunking *)

let markdown_chunks () =
  let md =
    "[![ci](badge)](link)\n\n\
     # Demo\n\n\
     Intro text.\n\n\
     ## Installing\n\n\
     Run it.\n\n\
     ```sh\n\
     # not a heading\n\
     ## nor this\n\
     ```\n\n\
     ### From source\n\n\
     Clone it.\n\n\
     #### Deep heading\n\n\
     still in from source\n\n\
     ## Usage ##\n"
  in
  let cs = Chunk.markdown ~default_title:"T" md in
  Alcotest.check strs "heading paths (fences ignored, h4 kept in body, empty dropped)"
    [ "T"; "Demo"; "Demo > Installing"; "Demo > Installing > From source" ]
    (titles cs);
  let installing = List.nth cs 2 in
  Alcotest.(check bool)
    "fence kept in its section" true
    (contains installing.text "# not a heading");
  Alcotest.(check bool)
    "h4 inside h3" true
    (contains (List.nth cs 3).text "#### Deep heading");
  Alcotest.(check (option string)) "first h1" (Some "Demo") (Chunk.markdown_title md);
  let para c = String.make 900 c in
  let long = String.concat "\n\n" [ para 'a'; para 'b'; para 'c' ] in
  let parts = Chunk.split_long ~title:"X" long in
  Alcotest.check strs "paragraph packing" [ "X"; "X (2)" ] (titles parts);
  let huge =
    Chunk.split_long ~title:"H" (String.concat "" (List.init 1500 (fun _ -> "é.")))
  in
  Alcotest.check strs "hard split" [ "H"; "H (2)" ] (titles huge);
  List.iter
    (fun (c : Chunk.t) ->
      Alcotest.(check bool) "≤ 2000 code points" true (Utf8.length c.text <= 2000);
      Alcotest.(check bool) "valid UTF-8" true (String.is_valid_utf_8 c.text))
    (parts @ huge);
  Alcotest.check strs "blank → nothing" [] (titles (Chunk.plain ~title:"P" " \n "))

let mli_chunks () =
  let cs = Chunk.mli ~module_name:"Itf" F.itf_mli in
  Alcotest.check strs "one chunk per top-level item"
    [
      "Itf (module)";
      "val parse_file";
      "type t";
      "module Sub";
      "exception Bad";
      "external fast";
      "val ( >>= )";
      "type box";
    ]
    (titles cs);
  let text t = (List.find (fun (c : Chunk.t) -> c.title = t) cs).text in
  Alcotest.(check bool)
    "doc before" true
    (contains (text "val parse_file") "Parse an ITF");
  Alcotest.(check bool) "doc after" true (contains (text "type t") "A parsed trace.");
  Alcotest.(check bool)
    "doc after (exception)" true
    (contains (text "exception Bad") "Raised on bad input.");
  Alcotest.(check bool)
    "nested item stays in its module" true
    (contains (text "module Sub") "val inner");
  Alcotest.(check bool) "module doc" true (contains (text "Itf (module)") "Apalache");
  Alcotest.(check bool) "and continues the item" true (contains (text "type box") "other");
  Alcotest.(check bool)
    "doc not duplicated" false
    (contains (text "type t") "Parse an ITF")

let selection () =
  let sel l =
    List.map (fun (p, k) -> (p, Doc_select.kind_name k)) (Doc_select.select l)
  in
  let pair = Alcotest.(list (pair string string)) in
  Alcotest.check pair "README, docs/**, other root md; exclusions"
    [
      ("README.md", "readme");
      ("docs/guide.md", "doc");
      ("docs/sub/deep.md", "doc");
      ("AGENTS.md", "doc");
    ]
    (sel
       [
         "README.md";
         "readme.org";
         "docs/guide.md";
         "docs/sub/deep.md";
         "CHANGELOG.md";
         "license.md";
         "CONTRIBUTING.md";
         "Code_Of_Conduct.md";
         "AGENTS.md";
         "src/a.mli";
         "docs/img.png";
         "../x.md";
         "/abs.md";
       ]);
  Alcotest.check pair "interface fallback when no markdown beyond README"
    [
      ("README.md", "readme");
      ("crates/y/src/lib.rs", "api");
      ("index.d.ts", "api");
      ("lib/x.ml", "api");
      ("pkg/mod.pyi", "api");
      ("src/a.mli", "api");
      ("src/lib.rs", "api");
    ]
    (sel
       [
         "README.md";
         "dune-project";
         "package.json";
         "Cargo.toml";
         "pyproject.toml";
         "src/a.mli";
         "test/t.mli";
         "_build/default/src/a.mli";
         "vendor/v.mli";
         "examples/e.mli";
         "tests/x.mli";
         "_opam/lib/o.mli";
         "index.d.ts";
         "pkg/mod.pyi";
         "src/lib.rs";
         "lib/x.ml";
         "crates/y/src/lib.rs";
       ]);
  Alcotest.check pair "no detected language: README only (FR-120)"
    [ ("README.md", "readme") ]
    (sel [ "README.md"; "main.cbl"; "copy.cpy"; "notes.txt" ]);
  let many = List.init 250 (fun i -> Printf.sprintf "docs/%03d.md" i) in
  Alcotest.(check int)
    "at most 200 files" 200
    (List.length (Doc_select.select ("README.md" :: many)))

(* ------------------------------------------------------------ CHECK-21 *)

let markdown_ingest () =
  let ctx = empty_ctx () in
  let dev = temp_dir () in
  let dir = Filename.concat dev "demo" in
  F.git_checkout dir
    [
      ("README.md", "# Demo\n\nA demo library for tests.\n");
      ("docs/guide.md", F.guide_md);
      ("CHANGELOG.md", "## 1.0\n\nInstalling notes.\n");
      ("LICENSE.md", "MIT, installing allowed\n");
      ("src/demo.mli", "val run : unit -> unit\n");
    ];
  let outside = Filename.concat dev "outside.md" in
  F.write_file outside "## Outside\n\nprivate text outside the checkout\n";
  Unix.symlink outside (Filename.concat dir "docs/link.md");
  F.git_add dir;
  let key = F.insert_repo ctx ~owner:"example-user" ~local_dir:dir "demo" in
  let s = F.ingest ctx (F.mixed_env (Fake_forge.create ())) in
  Alcotest.(check (list string)) "no gap" [] s.gaps;
  Alcotest.(check int) "read locally" 1 s.local;
  Alcotest.(check (list (triple string string string)))
    "selected documents (symlink never followed, exclusions, no .mli fallback)"
    [ ("README.md", "readme", "local"); ("docs/guide.md", "doc", "local") ]
    (F.docs ctx key);
  Alcotest.check strs "heading chunks" [ "Installing"; "Usage" ]
    (F.chunk_titles ctx key "docs/guide.md");
  F.docs_integrity ctx;
  let q args = ok_or_fail (Ops.query_docs ctx (`Assoc args)) in
  let r = q [ ("libraryId", `String key); ("query", `String "installing") ] in
  let top = match member "excerpts" r with `List (e :: _) -> e | _ -> `Null in
  Alcotest.(check string) "top title" "Installing" (to_str (member "title" top));
  Alcotest.(check string) "top path" "docs/guide.md" (to_str (member "path" top));
  Alcotest.(check string) "top kind" "doc" (to_str (member "kind" top));
  Alcotest.(check string) "top source" "local" (to_str (member "source" top));
  Alcotest.(check string)
    "excerpt uri" "libindex://doc/github/example-user/demo/docs%2Fguide.md"
    (to_str (member "uri" top));
  Alcotest.(check string) "library id" key (to_str (member "id" (member "library" r)));
  let r' =
    q [ ("libraryId", `String "/example-user/demo"); ("query", `String "installing") ]
  in
  Alcotest.(check bool)
    "/owner/name accepted" true
    (member "excerpts" r' = member "excerpts" r);
  let other =
    q [ ("libraryId", `String key); ("query", `String "configuration record") ]
  in
  Alcotest.(check string)
    "only that library, ranked" "Usage"
    (to_str
       (member "title"
          (match member "excerpts" other with `List (e :: _) -> e | _ -> `Null)));
  (match
     Ops.query_docs ctx (`Assoc [ ("libraryId", `String "nope"); ("query", `String "x") ])
   with
  | Error e ->
      Alcotest.(check bool)
        "unknown id names resolve-library-id" true
        (contains e "resolve-library-id")
  | Ok _ -> Alcotest.fail "unknown id accepted");
  (* FR-088: curated rules come first. *)
  ignore
    (ok_or_fail
       (Ops.annotate ctx
          (`Assoc
             [
               ("repo", `String key);
               ("fields", `Assoc [ ("rules", `String "Use Demo.run only.") ]);
             ])));
  let r = q [ ("libraryId", `String key); ("query", `String "installing") ] in
  (match r with
  | `Assoc ((k1, _) :: (k2, v) :: _) ->
      Alcotest.(check (pair string string))
        "rules right after library" ("library", "rules") (k1, k2);
      Alcotest.(check string) "rules text" "Use Demo.run only." (to_str v)
  | _ -> Alcotest.fail "unexpected shape");
  Alcotest.(check bool)
    "rules exported" true
    (contains
       (read_file (Filename.concat ctx.export_dir "curated.json"))
       "Use Demo.run only.");
  (* End to end: `refresh --repo` (same Ops path as the MCP tool) ingests the documents
     of a Tier-1 row, then query-docs finds them. *)
  let dir2 = Filename.concat dev "demo2" in
  F.git_checkout dir2 [ ("README.md", "# Demo2\n\nx\n"); ("docs/guide.md", F.guide_md) ];
  let key2 = F.insert_repo ctx ~owner:"example-user" ~tier:"2" ~local_dir:dir2 "demo2" in
  let forge = Fake_forge.create () in
  Fake_forge.json forge "repos/example-user/demo2"
    (Fake_forge.gh_repo "example-user/demo2");
  let o =
    ok_or_fail
      (Ops.refresh ctx (F.mixed_env forge) ~allow_full:false
         (`Assoc [ ("repo", `String key2) ]))
  in
  Alcotest.(check bool) "refresh complete" true o.complete;
  Alcotest.(check int)
    "owner row became tier 1, 2 documents written" 2
    (match member "written" (member "docs" o.json) with `Int n -> n | _ -> -1);
  let r = q [ ("libraryId", `String key2); ("query", `String "installing") ] in
  Alcotest.(check string)
    "query-docs after refresh" "Installing"
    (to_str
       (member "title"
          (match member "excerpts" r with `List (e :: _) -> e | _ -> `Null)))

(* ------------------------------------------------------------ CHECK-22 *)

let mli_fallback () =
  let ctx = empty_ctx () in
  let dev = temp_dir () in
  let lib = Filename.concat dev "itf" in
  F.git_checkout lib
    [
      ("README.md", "# Itf\n\nTrace replay.\n");
      ("src/itf.mli", F.itf_mli);
      ("test/helpers.mli", "val helper : int\n");
      ("vendor/dep/dep.mli", "val dep : int\n");
      ("src/impl.ml", "let x = 1\n");
    ];
  let key = F.insert_repo ctx ~owner:"example-user" ~local_dir:lib "quint-bridge" in
  let documented = Filename.concat dev "documented" in
  F.git_checkout documented
    [
      ("README.md", "# D\n\nx\n");
      ("docs/a.md", "## A\n\ntext\n");
      ("src/b.mli", "val b : int\n");
    ];
  let key2 = F.insert_repo ctx ~owner:"example-user" ~local_dir:documented "documented" in
  let s = F.ingest ctx (F.mixed_env (Fake_forge.create ())) in
  Alcotest.(check (list string)) "no gap" [] s.gaps;
  Alcotest.(check (list (triple string string string)))
    "README + .mli fallback (+ .ml without .mli), test/ and vendor/ excluded"
    [
      ("README.md", "readme", "local");
      ("src/impl.ml", "api", "local");
      ("src/itf.mli", "api", "local");
    ]
    (F.docs ctx key);
  Alcotest.check strs "one chunk per item, titled kind qualified_path (FR-120)"
    [
      "module Itf";
      "val Itf.parse_file";
      "type Itf.t";
      "module Itf.Sub";
      "exception Itf.Bad";
      "external Itf.fast";
      "val Itf.( >>= )";
      "type Itf.box";
    ]
    (F.chunk_titles ctx key "src/itf.mli");
  Alcotest.(check bool)
    "doc comment carried" true
    (contains
       (F.chunk_text ctx key "src/itf.mli" "val Itf.parse_file")
       "Parse an ITF trace file");
  Alcotest.(check (list (triple string string string)))
    "no fallback when markdown docs exist"
    [ ("README.md", "readme", "local"); ("docs/a.md", "doc", "local") ]
    (F.docs ctx key2);
  let r =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc
            [
              ("libraryId", `String key);
              ("query", `String "parse trace file");
              ("kind", `String "api");
            ]))
  in
  let top = match member "excerpts" r with `List (e :: _) -> e | _ -> `Null in
  Alcotest.(check string)
    "item found by its doc" "val Itf.parse_file"
    (to_str (member "title" top))

(* ------------------------------------------------------------ CHECK-23 *)

(* The generated package fiches (.library-index/packages/...) are counted by the
   li-store-packages tests; these older ones count the files of the repository. *)
let doc_count (ctx : Ctx.t) key = List.length (F.docs_without_fiches ctx key)

let chunk_ids (ctx : Ctx.t) key =
  Db.query ctx.db
    {|SELECT c.id FROM doc_chunks c JOIN documents d ON d.id = c.doc_id
JOIN repos r ON r.id = d.repo_id WHERE r.key = ? ORDER BY c.id|}
    [ Db.text key ]
    (fun r -> Option.value (Db.to_int_opt r.(0)) ~default:0)

let gating () =
  let ctx = empty_ctx () in
  let dev = temp_dir () in
  let mk name =
    let d = Filename.concat dev name in
    F.git_checkout d
      [ ("README.md", "# " ^ name ^ "\n\nhello\n"); ("docs/x.md", "## X\n\nx\n") ];
    d
  in
  let t1 = F.insert_repo ctx ~owner:"example-user" ~local_dir:(mk "one") "one" in
  let t2 = F.insert_repo ctx ~owner:"someorg" ~tier:"2" ~local_dir:(mk "two") "two" in
  let camp =
    F.insert_repo ctx ~owner:"acme-campaigns" ~campaign:true ~local_dir:(mk "camp") "camp"
  in
  let env = F.mixed_env (Fake_forge.create ()) in
  let s = F.ingest ctx env in
  Alcotest.(check int) "only the Tier-1 non-campaign row is eligible" 1 s.repos;
  Alcotest.(check int) "tier 1 → documents" 2 (doc_count ctx t1);
  Alcotest.(check int) "tier 2 → none" 0 (doc_count ctx t2);
  Alcotest.(check int) "campaign → none" 0 (doc_count ctx camp);
  (* Incremental: unchanged content is not re-chunked. *)
  let ids = chunk_ids ctx t1 in
  let s = F.ingest ctx env in
  Alcotest.(check (pair int int))
    "second run: 0 written, 2 unchanged" (0, 2) (s.written, s.unchanged);
  Alcotest.(check (list int)) "chunks untouched" ids (chunk_ids ctx t1);
  F.write_file (Filename.concat dev "one/docs/x.md") "## X\n\nchanged\n";
  let s = F.ingest ctx env in
  Alcotest.(check (pair int int)) "changed file re-chunked" (1, 1) (s.written, s.unchanged);
  (* A row that becomes a campaign row, or leaves tier 1, loses its documents (EC-15). *)
  Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text t1 ];
  let s = F.ingest ctx env in
  Alcotest.(check int) "campaign purge" 0 (doc_count ctx t1);
  Alcotest.(check int) "purge counted" 2 s.removed;
  Db.run ctx.db "UPDATE repos SET campaign = 0, tier = '1' WHERE key = ?" [ Db.text t2 ];
  ignore (F.ingest ctx env);
  Alcotest.(check int) "promoted to tier 1 → ingested" 2 (doc_count ctx t2);
  Db.run ctx.db "UPDATE repos SET tier = '2' WHERE key = ?" [ Db.text t2 ];
  ignore (F.ingest ctx env);
  Alcotest.(check int) "demoted → purged" 0 (doc_count ctx t2);
  (* EC-15 through the refresh write path itself. *)
  Db.run ctx.db "UPDATE repos SET campaign = 0 WHERE key = ?" [ Db.text t1 ];
  ignore (F.ingest ctx env);
  Alcotest.(check int) "restored" 2 (doc_count ctx t1);
  ignore (Doc_store.purge_key ctx.db t1);
  Alcotest.(check int) "purge_key" 0 (doc_count ctx t1);
  F.docs_integrity ctx

(* ------------------------------------------------------------ CHECK-26 *)

let api_docs () =
  let ctx = empty_ctx () in
  let fn = "example-user/remote" in
  let key = F.insert_repo ctx ~owner:"example-user" "remote" in
  let forge = Fake_forge.create () in
  let entries =
    [
      ("README.md", "r1"); ("docs/a.md", "a1"); ("LICENSE.md", "l1"); ("src/x.mli", "x1");
    ]
  in
  Fake_forge.json forge (F.tree_path fn) (F.gh_tree entries);
  Fake_forge.ok forge (F.file_path fn "README.md") "# Remote\n\nFrom the API.\n";
  let big = String.concat "" (List.init 30_000 (fun _ -> "## Big\n\nsome text ")) in
  Fake_forge.ok forge (F.file_path fn "docs/a.md") big;
  Fake_forge.ok forge (F.file_path fn "src/x.mli") "(** The x. *)\nval x : int\n";
  let env = Fake_forge.env forge in
  let s = F.ingest ctx env in
  Alcotest.(check (list string)) "no gap" [] s.gaps;
  (* S13: the interface file is scanned for API items although the documents are
     markdown (no api document). *)
  Alcotest.(check int) "scanned API file" 1 s.scanned;
  Alcotest.(check (list (triple string string string)))
    "API documents (LICENSE excluded, no fallback)"
    [ ("README.md", "readme", "api"); ("docs/a.md", "doc", "api") ]
    (F.docs ctx key);
  List.iter Fake_forge.assert_get (Fake_forge.calls forge);
  Alcotest.(check bool)
    "raw media type" true
    (List.exists
       (fun a -> Array.mem "Accept: application/vnd.github.raw+json" a)
       (Fake_forge.calls forge));
  let stored =
    Option.join
      (Db.query_one ctx.db
         "SELECT length(d.text) FROM documents d JOIN repos r ON r.id = d.repo_id WHERE \
          r.key = ? AND d.path = 'docs/a.md'"
         [ Db.text key ]
         (fun r -> Db.to_int_opt r.(0)))
  in
  Alcotest.(check bool)
    "256 KiB cap" true
    (match stored with Some n -> n <= Doc_store.file_cap | None -> false);
  let marked =
    Db.query_one ctx.db "SELECT docs_pushed_at FROM repos WHERE key = ?"
      [ Db.text key ]
      (fun r -> Db.to_string_opt r.(0))
  in
  Alcotest.(check (option (option string)))
    "docs_pushed_at stamped" (Some (Some "2026-10-01T00:00:00Z")) marked;
  (* Not due: same pushed_at → no tree call. *)
  Fake_forge.reset_log forge;
  let s = F.ingest ctx env in
  Alcotest.(check int) "not due" 1 s.not_due;
  Alcotest.(check bool) "no tree call" false (Fake_forge.called forge (F.tree_path fn));
  (* New push: tree again, unchanged blobs not refetched. *)
  Db.run ctx.db "UPDATE repos SET pushed_at = '2026-10-02T00:00:00Z' WHERE key = ?"
    [ Db.text key ];
  Fake_forge.reset_log forge;
  ignore (F.ingest ctx env);
  Alcotest.(check bool) "tree listed" true (Fake_forge.called forge (F.tree_path fn));
  Alcotest.(check int) "unchanged blobs not fetched" 0 (F.file_calls forge);
  (* --full refetches. *)
  Fake_forge.reset_log forge;
  ignore (F.ingest ~full:true ctx env);
  Alcotest.(check int)
    "full refetches (2 documents, 1 scanned file)" 3 (F.file_calls forge);
  (* A failed fetch keeps the previous document, records a gap, does not stamp. *)
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree [ ("README.md", "r2"); ("docs/a.md", "a1") ]);
  Fake_forge.fail forge (F.file_path fn "README.md") `Network;
  Db.run ctx.db "UPDATE repos SET pushed_at = '2026-10-03T00:00:00Z' WHERE key = ?"
    [ Db.text key ];
  let s = F.ingest ctx env in
  Alcotest.(check (list string))
    "classified gap"
    [ key ^ ": docs docs-file failed (network); previous documents kept" ]
    s.gaps;
  Alcotest.(check int) "previous README kept" 2 (doc_count ctx key);
  let marked =
    Db.query_one ctx.db "SELECT docs_pushed_at FROM repos WHERE key = ?"
      [ Db.text key ]
      (fun r -> Db.to_string_opt r.(0))
  in
  Alcotest.(check (option (option string)))
    "not stamped" (Some (Some "2026-10-02T00:00:00Z")) marked;
  (* Fetch cap: 100 docs → 60 fetched this run, the rest on the next one. *)
  let ctx = empty_ctx () in
  let fn = "example-user/many" in
  let key = F.insert_repo ctx ~owner:"example-user" "many" in
  let forge = Fake_forge.create () in
  let names = List.init 100 (fun i -> Printf.sprintf "docs/%03d.md" i) in
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree (List.map (fun p -> (p, "b" ^ p)) names));
  List.iter
    (fun p -> Fake_forge.ok forge (F.file_path fn p) ("## " ^ p ^ "\n\ntext\n"))
    names;
  let env = Fake_forge.env forge in
  ignore (F.ingest ctx env);
  Alcotest.(check int) "60 file fetches" 60 (F.file_calls forge);
  Alcotest.(check int) "60 stored" 60 (doc_count ctx key);
  Fake_forge.reset_log forge;
  ignore (F.ingest ctx env);
  Alcotest.(check int) "remaining 40 next run" 40 (F.file_calls forge);
  Alcotest.(check int) "100 stored" 100 (doc_count ctx key);
  (* GitLab: paginated tree, files API with an encoded path and ref. *)
  let ctx = empty_ctx () in
  let key = F.insert_repo ctx ~host:"gitlab" ~gl_id:42 ~owner:"acme" "glib" in
  let forge = Fake_forge.create () in
  Fake_forge.ok forge F.gl_first_page
    ("HTTP/2.0 200 OK\n\
      Link: \
      <https://gitlab.com/api/v4/projects/42/repository/tree?id=42&page=1&page_token=T1&pagination=keyset&per_page=100&recursive=true>; \
      rel=\"next\"\n\n" ^ {|[{"path":"README.md","type":"blob","id":"r"}]|});
  Fake_forge.ok forge
    (F.gl_first_page ^ "&page_token=T1")
    ("HTTP/2.0 200 OK\n\n" ^ {|[{"path":"docs/guide.md","type":"blob","id":"g"}]|});
  Fake_forge.ok forge "projects/42/repository/files/README%2Emd/raw?ref=main"
    "# G\n\nhi\n";
  Fake_forge.ok forge "projects/42/repository/files/docs%2Fguide%2Emd/raw?ref=main"
    F.guide_md;
  ignore (F.ingest ctx (Fake_forge.env forge));
  List.iter Fake_forge.assert_get (Fake_forge.calls forge);
  Alcotest.(check (list (triple string string string)))
    "GitLab documents"
    [ ("README.md", "readme", "api"); ("docs/guide.md", "doc", "api") ]
    (F.docs ctx key);
  F.docs_integrity ctx

(* ------------------------------------------------------------ manifests (US-2) *)

let manifests_paths_tiers =
  [
    "dune-project";
    "a.opam";
    "b/x.opam";
    "c/d/y.opam";
    "dune";
    "src/dune";
    "src/deep/dune";
    "lib/a/dune";
    "lib/b/dune";
    "bin/dune";
    "z/dune";
    "m/n/o/dune";
    "p/q/dune";
    "r/dune";
    "README.md";
  ]

let manifests_tier_order () =
  Alcotest.(check bool)
    "registry smoke" true
    (Ocaml_manifest.is_manifest "x/dune-project");
  let plan = Doc_fetch.manifest_plan ~max_manifests:8 manifests_paths_tiers in
  Alcotest.check strs "dune-project first, then dune by (depth, path); no opam"
    [
      "dune-project";
      "dune";
      "bin/dune";
      "r/dune";
      "src/dune";
      "z/dune";
      "lib/a/dune";
      "lib/b/dune";
    ]
    plan.reads;
  Alcotest.(check int) "unread" 6 plan.unread;
  Alcotest.(check (option string))
    "note" (Some "k: 6 manifests not read (cap 8)")
    (Doc_fetch.manifest_note ~key:"k" ~max_manifests:8 plan);
  let plan = Doc_fetch.manifest_plan ~max_manifests:100 manifests_paths_tiers in
  Alcotest.check strs "all tiers, opam last"
    [
      "dune-project";
      "dune";
      "bin/dune";
      "r/dune";
      "src/dune";
      "z/dune";
      "lib/a/dune";
      "lib/b/dune";
      "p/q/dune";
      "src/deep/dune";
      "m/n/o/dune";
      "a.opam";
      "b/x.opam";
      "c/d/y.opam";
    ]
    plan.reads;
  Alcotest.(check (option string))
    "cap above the candidates: no note" None
    (Doc_fetch.manifest_note ~key:"k" ~max_manifests:100 plan);
  let plan =
    Doc_fetch.manifest_plan ~max_manifests:100
      [
        "dune-project";
        "web/package.json";
        "Cargo.toml";
        "go.mod";
        "py/pyproject.toml";
        "x.opam";
        "dune";
      ]
  in
  Alcotest.check strs "tier 3 after dune, by (depth, path)"
    [
      "dune-project";
      "dune";
      "Cargo.toml";
      "go.mod";
      "py/pyproject.toml";
      "web/package.json";
      "x.opam";
    ]
    plan.reads

let manifests_dune_only_under_project () =
  let plan =
    Doc_fetch.manifest_plan ~max_manifests:100
      [
        "app/dune-project";
        "app/dune";
        "app/lib/dune";
        "app/test/dune";
        "app/examples/dune";
        "other/dune";
        "dune";
        "tools/gen/dune";
        "app/lib/a.opam";
      ]
  in
  Alcotest.check strs "only under a directory holding a dune-project, not test/examples"
    [ "app/dune-project"; "app/dune"; "app/lib/dune"; "app/lib/a.opam" ]
    plan.reads;
  (* A dune-project that is not read (cap) still qualifies its dune files. *)
  let plan =
    Doc_fetch.manifest_plan ~max_manifests:1 [ "app/dune-project"; "app/dune" ]
  in
  Alcotest.(check int) "1 candidate unread" 1 plan.unread

let manifests_max_argument_and_env () =
  let r ?explicit env = Doc_fetch.resolve_max_manifests ?explicit ~env () in
  Alcotest.(check int) "abc" 600 (r (Some "abc"));
  Alcotest.(check int) "0" 600 (r (Some "0"));
  Alcotest.(check int) "100001" 600 (r (Some "100001"));
  Alcotest.(check int) "padded 5" 5 (r (Some " 5 "));
  Alcotest.(check int) "100000" 100000 (r (Some "100000"));
  Alcotest.(check int) "unset" 600 (r None);
  Alcotest.(check int) "argument wins" 7 (r ~explicit:7 (Some "5"));
  Alcotest.(check int) "explicit 0 falls back" 600 (r ~explicit:0 (Some "5"));
  Alcotest.(check int) "explicit negative falls back" 600 (r ~explicit:(-3) None);
  Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" "abc";
  Alcotest.(check int) "environment read" 600 (Doc_fetch.max_manifests ());
  Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" " 5 ";
  Alcotest.(check int) "environment read, valid" 5 (Doc_fetch.max_manifests ());
  Alcotest.(check int) "explicit wins over env" 9 (Doc_fetch.max_manifests ~explicit:9 ());
  Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" ""

(* ------------------------------------------------------------ selection (US-1, US-4) *)

let parsed files =
  List.filter_map
    (fun (path, text) -> Result.to_option (Ocaml_manifest.parse ~path text))
    files

let sel ?(files = []) paths = Doc_select.select ~parsed:(parsed files) paths
let shown l = List.map (fun (p, k) -> p ^ ":" ^ Doc_select.kind_name k) l
let pub_lib name = Printf.sprintf "(library (name %s) (public_name %s))" name name
let internal_lib name = Printf.sprintf "(library (name %s))" name

(* The real path list of the octarizer repository (only manifests, READMEs and root
   documents), with the dune files that matter copied from it. *)
let octarizer_paths =
  [
    "AGENTS.md";
    "bin/dune";
    "bounty_authoring.opam";
    "bounty_dedup_pure.opam";
    "bounty_effects.opam";
    "bounty_findex.opam";
    "bounty_finding_store.opam";
    "bounty_gitlab.opam";
    "bounty_git.opam";
    "bounty_json.opam";
    "bounty_linear.opam";
    "bounty_notarisation.opam";
    "bounty_notify.opam";
    "bounty_octarizer_findex.opam";
    "bounty_octarizer.opam";
    "bounty_trackers.opam";
    "checks/dune";
    "deps/opam-overlay/README.md";
    "docs/architecture.html";
    "docs/neighbourhood.svg";
    "docs/runbook.md";
    "docs/run-flow.svg";
    "docs/serve.py";
    "dune-project";
    "findex/bin/dune";
    "findex/cli/dune";
    "findex/jsoo/dune";
    "findex/jsoo/README.md";
    "findex/jsoo/ref/dune";
    "findex/README.md";
    "findex/test/dune";
    "findex/test/golden/README.md";
    "formal/README.md";
    "formal/validate/dune";
    "lib/dune";
    "libs/authoring/dune";
    "libs/authoring/README.md";
    "libs/authoring/test/dune";
    "libs/dedup_pure/dune";
    "libs/effects/dune";
    "libs/effects/README.md";
    "libs/effects/test/dune";
    "libs/findex/core/dune";
    "libs/findex/dune";
    "libs/findex/README.md";
    "libs/findex/test/dune";
    "libs/findex/test/incremental/dune";
    "libs/finding_store/dune";
    "libs/finding_store/README.md";
    "libs/finding_store/test/dune";
    "libs/finding_store/test/from_octarizer/dune";
    "libs/git/dune";
    "libs/gitlab/dune";
    "libs/gitlab/README.md";
    "libs/gitlab/test/dune";
    "libs/git/README.md";
    "libs/git/test/dune";
    "libs/json/dune";
    "libs/json/test/dune";
    "libs/linear/dune";
    "libs/linear/README.md";
    "libs/linear/test/dune";
    "libs/notarisation/dune";
    "libs/notarisation/README.md";
    "libs/notarisation/test/dune";
    "libs/notarisation/test/from_octarizer/dune";
    "libs/notarisation/test/from_octarizer/fixtures/contract_storage/README";
    "libs/notify/dune";
    "libs/notify/README.md";
    "libs/notify/test/dune";
    "libs/trackers/dune";
    "libs/trackers/README.md";
    "libs/trackers/test/dune";
    "README.md";
    "test/dune";
    "test/json_dispatch/dune";
    "test/json_edges/dune";
    "test/json_findex/dune";
    "test/json_state/dune";
    "test/json_traces/dune";
  ]

let octarizer_files =
  [
    ( "dune-project",
      "(lang dune 3.13)\n\
       (name bounty_octarizer)\n\
       (package (name bounty_octarizer))\n\
       (package (name bounty_octarizer_findex) (allow_empty))\n" );
    ("libs/git/dune", pub_lib "bounty_git");
    ("libs/effects/dune", pub_lib "bounty_effects");
    ("libs/json/dune", pub_lib "bounty_json");
    ( "libs/dedup_pure/dune",
      "(library (name octarizer_dedup_pure) (public_name bounty_dedup_pure))" );
    ("libs/authoring/dune", pub_lib "bounty_authoring");
    ("libs/finding_store/dune", pub_lib "bounty_finding_store");
    ("libs/gitlab/dune", pub_lib "bounty_gitlab");
    ("libs/linear/dune", pub_lib "bounty_linear");
    ("libs/notarisation/dune", pub_lib "bounty_notarisation");
    ("libs/notify/dune", pub_lib "bounty_notify");
    ("libs/trackers/dune", pub_lib "bounty_trackers");
    ("libs/findex/dune", pub_lib "bounty_findex");
    ( "libs/findex/core/dune",
      "(library (name bounty_findex_core) (public_name bounty_findex.core))" );
    ("lib/dune", "(library (name octarizer) (public_name bounty_octarizer))");
    ( "findex/bin/dune",
      "(executable (name main) (public_name octarizer-findex) (package \
       bounty_octarizer_findex))" );
    ("findex/cli/dune", "(library (name bounty_findex_cli) (optional))");
    ( "findex/jsoo/dune",
      "(executable (name findex_js) (modes js) (enabled_if (= %{profile} jsoo)))" );
    ( "bin/dune",
      "(library (name octarizer_app))\n\
       (executable (name main) (public_name octarizer) (package bounty_octarizer))" );
  ]

let octarizer_expected =
  [
    "README.md:readme";
    "AGENTS.md:doc";
    "docs/runbook.md:doc";
    "findex/README.md:readme";
    "libs/authoring/README.md:readme";
    "libs/effects/README.md:readme";
    "libs/finding_store/README.md:readme";
    "libs/findex/README.md:readme";
    "libs/git/README.md:readme";
    "libs/gitlab/README.md:readme";
    "libs/linear/README.md:readme";
    "libs/notarisation/README.md:readme";
    "libs/notify/README.md:readme";
    "libs/trackers/README.md:readme";
  ]

let selection_octarizer () =
  let got = shown (sel ~files:octarizer_files octarizer_paths) in
  Alcotest.check strs "package READMEs after the root documents"
    (List.sort compare octarizer_expected)
    (List.sort compare got);
  Alcotest.(check string) "root README first" "README.md:readme" (List.hd got);
  List.iter
    (fun p ->
      Alcotest.(check bool)
        (p ^ " not retained") false
        (List.exists (fun g -> String.starts_with ~prefix:(p ^ ":") g) got))
    [
      "findex/jsoo/README.md";
      "deps/opam-overlay/README.md";
      "formal/README.md";
      "findex/test/golden/README.md";
      "libs/notarisation/test/from_octarizer/fixtures/contract_storage/README";
    ];
  Alcotest.(check bool)
    "libs/git/README.md is a Readme" true
    (List.mem
       ("libs/git/README.md", Doc_select.Readme)
       (sel ~files:octarizer_files octarizer_paths))

let selection_executable () =
  let files =
    [
      ("findex/bin/dune", "(executable (name m) (public_name tool) (package p))");
      ("findex/jsoo/dune", "(executable (name j))");
    ]
  in
  let paths =
    [
      "README.md";
      "findex/bin/dune";
      "findex/README.md";
      "findex/jsoo/README.md";
      "findex/jsoo/dune";
    ]
  in
  Alcotest.check strs "executable README kept, non-ancestor dir excluded"
    [ "README.md:readme"; "findex/README.md:readme" ]
    (shown (sel ~files paths));
  (* EC-16: a public library in findex/jsoo makes its README a package document. *)
  let files =
    ("findex/jsoo/dune", pub_lib "jsoo") :: List.remove_assoc "findex/jsoo/dune" files
  in
  Alcotest.(check bool)
    "public library in findex/jsoo" true
    (List.mem "findex/jsoo/README.md:readme" (shown (sel ~files paths)))

let selection_nearest_readme () =
  let files = [ ("libs/foo/src/dune", pub_lib "foo") ] in
  Alcotest.check strs "nearest README walking up; root never a package document"
    [ "README.md:readme"; "libs/foo/README.md:readme" ]
    (shown (sel ~files [ "README.md"; "libs/foo/src/dune"; "libs/foo/README.md" ]));
  Alcotest.check strs "no README below the root: only the root one" [ "README.md:readme" ]
    (shown (sel ~files [ "README.md"; "libs/foo/src/dune" ]));
  (* C-1: the first directory up with a README wins, even another package's. *)
  let files = [ ("a/b/c/dune", pub_lib "c") ] in
  Alcotest.check strs "another package's README" [ "a/README.md:readme" ]
    (shown (sel ~files [ "a/README.md"; "a/b/c/dune" ]))

let selection_package_docs () =
  let files = [ ("libs/foo/dune", pub_lib "foo"); ("libs/bar/dune", pub_lib "bar") ] in
  let paths =
    [
      "libs/foo/dune";
      "libs/foo/README.md";
      "libs/foo/docs/guide.md";
      "libs/foo/docs/sub/deep.md";
      "libs/foo/docs/img.png";
      "libs/bar/dune";
      "libs/bar/docs/orphan.md";
    ]
  in
  Alcotest.check strs "one level only; a README-less package has no docs"
    [ "libs/foo/README.md:readme"; "libs/foo/docs/guide.md:doc" ]
    (shown (sel ~files ("libs/foo/README.md" :: paths)))

let selection_internal () =
  let files = [ ("libs/internal/dune", internal_lib "internal") ] in
  Alcotest.check strs "internal-only target: no README" [ "README.md:readme" ]
    (shown (sel ~files [ "README.md"; "libs/internal/dune"; "libs/internal/README.md" ]))

let selection_specs_formal () =
  let files =
    [
      ("specs/x/dune", pub_lib "x");
      ("formal/y/dune", pub_lib "y");
      ("libs/z/dune", pub_lib "z");
      ("libs/z/specs/dune", pub_lib "zs");
    ]
  in
  let paths =
    [
      "README.md";
      "specs/x/dune";
      "specs/x/README.md";
      "specs/x/docs/a.md";
      "formal/y/dune";
      "formal/y/README.md";
      "libs/z/dune";
      "libs/z/README.md";
      "libs/z/specs/dune";
      "libs/z/specs/README.md";
      "docs/guide.md";
    ]
  in
  Alcotest.check strs "specs and formal segments excluded, root docs/ unchanged"
    [ "README.md:readme"; "docs/guide.md:doc"; "libs/z/README.md:readme" ]
    (shown (sel ~files paths))

let selection_anchors () =
  let web = ("web/package.json", {|{"name":"webapp","main":"index.js"}|}) in
  let opam = ("opam/pkg.opam", "opam-version: \"2.0\"\nsynopsis: \"x\"\n") in
  let paths =
    [
      "README.md"; "web/package.json"; "web/README.md"; "opam/pkg.opam"; "opam/README.md";
    ]
  in
  Alcotest.check strs "package.json anchors; *.opam does not"
    [ "README.md:readme"; "web/README.md:readme" ]
    (shown (sel ~files:[ web; opam ] paths));
  Alcotest.check strs "root package" [ "README.md:readme" ]
    (shown
       (sel
          ~files:[ ("package.json", {|{"name":"rootpkg","main":"i.js"}|}) ]
          [ "README.md"; "package.json" ]));
  Alcotest.check strs "root dune target" [ "README.md:readme" ]
    (shown (sel ~files:[ ("dune", pub_lib "r") ] [ "README.md"; "dune" ]))

let selection_dedup_rank () =
  let files =
    [ ("libs/foo/dune", pub_lib "foo"); ("libs/foo/sub/dune", pub_lib "sub") ]
  in
  let paths =
    [
      "libs/foo/dune";
      "libs/foo/sub/dune";
      "libs/foo/readme.md";
      "libs/foo/README.rst";
      "libs/foo/README.md";
      "libs/foo/README.md";
      "libs/foo/docs/a.md";
    ]
  in
  let got = shown (sel ~files paths) in
  Alcotest.(check int) "each path once" 2 (List.length got);
  Alcotest.(check bool)
    "best-ranked name (readme.md and README.md tie, then by path)" true
    (List.mem "libs/foo/README.md:readme" got && List.mem "libs/foo/docs/a.md:doc" got);
  let files = [ ("a/dune", pub_lib "a") ] in
  Alcotest.check strs "mixed-case name" [ "a/ReadMe.MD:readme" ]
    (shown (sel ~files [ "a/dune"; "a/ReadMe.MD" ]));
  Alcotest.check strs "extension-less README outside the root" [ "a/README:readme" ]
    (shown (sel ~files [ "a/dune"; "a/README" ]));
  Alcotest.(check bool)
    "extension-less is Markdown" true
    (Doc_select.format "a/README" = Doc_select.Markdown);
  (* The same path as a root document and as a package README: kept once. *)
  Alcotest.check strs "root docs/ and package README overlap" [ "docs/foo/README.md:doc" ]
    (shown
       (sel
          ~files:[ ("docs/foo/dune", pub_lib "f") ]
          [ "docs/foo/dune"; "docs/foo/README.md" ]))

let selection_merge_order () =
  let files =
    [
      ("dune-project", "(lang dune 3.13)\n(package (name a))\n(package (name b))\n");
      ("a/dune", "(library (name a) (public_name a))");
      ("b/dune", "(library (name b) (package b))");
      ("c/dune", "(library (name c))");
      ("a/a.opam", "opam-version: \"2.0\"\n");
    ]
  in
  let paths =
    List.map fst files @ [ "README.md"; "a/README.md"; "b/README.md"; "c/README.md" ]
  in
  let expected = [ "README.md:readme"; "a/README.md:readme"; "b/README.md:readme" ] in
  Alcotest.check strs "each target keeps its own dir; internal targets do not anchor"
    expected
    (shown (sel ~files paths));
  Alcotest.check strs "read order does not change the anchors" expected
    (shown (Doc_select.select ~parsed:(List.rev (parsed files)) paths))

let selection_unchanged () =
  let paths =
    [
      "README.md";
      "docs/a.md";
      "CHANGELOG.md";
      "NOTES.md";
      "src/x.ml";
      "libs/foo/README.md";
    ]
  in
  Alcotest.check strs "no non-root manifest, no anchor: as before"
    (shown (Doc_select.select paths))
    (shown (sel paths));
  Alcotest.check strs "values"
    [ "README.md:readme"; "docs/a.md:doc"; "NOTES.md:doc" ]
    (shown (sel paths))

let selection_api_fallback () =
  let files = [ ("libs/foo/dune", pub_lib "foo") ] in
  let paths =
    [
      "README.md";
      "src/x.mli";
      "libs/foo/dune";
      "libs/foo/README.md";
      "libs/foo/docs/g.md";
    ]
  in
  Alcotest.check strs "fallback kept, package documents added"
    [
      "README.md:readme";
      "libs/foo/README.md:readme";
      "libs/foo/docs/g.md:doc";
      "src/x.mli:api";
    ]
    (shown (Doc_select.select ~language:"OCaml" ~parsed:(parsed files) paths))

let selection_api_fallback_cap () =
  let mlis = List.init 250 (fun i -> Printf.sprintf "src/m%03d.mli" i) in
  let files = [ ("libs/a/dune", pub_lib "a"); ("libs/b/dune", pub_lib "b") ] in
  let paths =
    ("README.md" :: mlis)
    @ [ "libs/a/dune"; "libs/a/README.md"; "libs/b/dune"; "libs/b/README.md" ]
  in
  let got = Doc_select.select ~language:"OCaml" ~parsed:(parsed files) paths in
  Alcotest.(check int) "200" 200 (List.length got);
  Alcotest.check strs "package READMEs kept before the API files"
    [
      "README.md:readme";
      "libs/a/README.md:readme";
      "libs/b/README.md:readme";
      "src/m000.mli:api";
    ]
    (List.filteri (fun i _ -> i < 4) (shown got))

let selection_cap_order () =
  let root_docs n = List.init n (fun i -> Printf.sprintf "N%03d.md" i) in
  let files = [ ("libs/foo/dune", pub_lib "foo") ] in
  let paths =
    ("README.md" :: root_docs 250) @ [ "libs/foo/dune"; "libs/foo/README.md" ]
  in
  let got = sel ~files paths in
  Alcotest.(check int) "at most 200" 200 (List.length got);
  Alcotest.(check string) "root README first" "README.md" (fst (List.hd got));
  Alcotest.(check bool)
    "package README cut off by the cap, root documents first" false
    (List.mem_assoc "libs/foo/README.md" got);
  let paths =
    ("README.md" :: root_docs 196)
    @ [
        "libs/foo/dune";
        "libs/foo/README.md";
        "libs/foo/docs/a.md";
        "libs/foo/docs/b.md";
        "libs/foo/docs/c.md";
      ]
  in
  let got = sel ~files paths in
  Alcotest.(check int) "200" 200 (List.length got);
  Alcotest.check strs "tail: package README then its docs, in order"
    [ "libs/foo/README.md"; "libs/foo/docs/a.md"; "libs/foo/docs/b.md" ]
    (List.filteri (fun i _ -> i >= 197) (List.map fst got))

(* ------------------------------------------------------------ manifests through refresh *)

let with_cap n f =
  Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" (string_of_int n);
  Fun.protect ~finally:(fun () -> Unix.putenv "LIBRARY_INDEX_MAX_MANIFESTS" "") f

let calls_to forge path =
  List.length (List.filter (fun a -> Fake_forge.key_of a = path) (Fake_forge.calls forge))

let docs_pushed ctx key =
  Option.join
    (Db.query_one ctx.Ctx.db "SELECT docs_pushed_at FROM repos WHERE key = ?"
       [ Db.text key ]
       (fun r -> Db.to_string_opt r.(0)))

let manifests_remote_outside_budget () =
  let ctx = empty_ctx () in
  let fn = "example-user/mono" in
  let key = F.insert_repo ctx ~owner:"example-user" "mono" in
  let forge = Fake_forge.create () in
  let docs = List.init 100 (fun i -> Printf.sprintf "docs/%03d.md" i) in
  let pkgs = List.init 10 (fun i -> Printf.sprintf "pk%d/package.json" i) in
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree (List.map (fun p -> (p, "b" ^ p)) (docs @ pkgs)));
  List.iter
    (fun p -> Fake_forge.ok forge (F.file_path fn p) ("## " ^ p ^ "\n\ntext\n"))
    docs;
  List.iteri
    (fun i p ->
      Fake_forge.ok forge (F.file_path fn p)
        (Printf.sprintf {|{"name":"pk%d","main":"i.js"}|} i))
    pkgs;
  let env = Fake_forge.env forge in
  ignore (F.ingest ctx env);
  Alcotest.(check int)
    "60 document fetches" 60
    (F.file_calls_matching forge "/contents/docs/");
  List.iter
    (fun p ->
      Alcotest.(check int) (p ^ " read once") 1 (calls_to forge (F.file_path fn p)))
    pkgs;
  Alcotest.(check int) "60 documents stored" 60 (doc_count ctx key);
  (* A complete run (everything fetched) is not due again: no tree, no manifest call. *)
  let ctx = empty_ctx () in
  let fn = "example-user/small" in
  let _key = F.insert_repo ctx ~owner:"example-user" "small" in
  let forge = Fake_forge.create () in
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree (List.map (fun p -> (p, "b" ^ p)) ("README.md" :: pkgs)));
  Fake_forge.ok forge (F.file_path fn "README.md") "# R\n\nr\n";
  List.iter
    (fun p -> Fake_forge.ok forge (F.file_path fn p) {|{"name":"x","main":"i.js"}|})
    pkgs;
  let env = Fake_forge.env forge in
  ignore (F.ingest ctx env);
  Alcotest.(check int) "10 manifest calls" 10 (F.file_calls_matching forge "package.json");
  Fake_forge.reset_log forge;
  let s = F.ingest ctx env in
  Alcotest.(check int) "not due" 1 s.not_due;
  Alcotest.(check int) "no call at all" 0 (List.length (Fake_forge.calls forge))

let manifests_cap_complete () =
  let ctx = empty_ctx () in
  let fn = "example-user/capped" in
  let key = F.insert_repo ctx ~owner:"example-user" "capped" in
  let forge = Fake_forge.create () in
  let pkgs = List.init 5 (fun i -> Printf.sprintf "pk%d/package.json" i) in
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree
       (List.map (fun p -> (p, "b" ^ p)) (("README.md" :: pkgs) @ [ "pk0/README.md" ])));
  Fake_forge.ok forge (F.file_path fn "README.md") "# Root\n\nr\n";
  Fake_forge.ok forge (F.file_path fn "pk0/README.md") "# Pk0\n\np\n";
  List.iteri
    (fun i p ->
      Fake_forge.ok forge (F.file_path fn p)
        (Printf.sprintf {|{"name":"pk%d","main":"i.js"}|} i))
    pkgs;
  let s = with_cap 3 (fun () -> F.ingest ctx (Fake_forge.env forge)) in
  Alcotest.check strs "no gap" [] s.gaps;
  Alcotest.check strs "note" [ key ^ ": 2 manifests not read (cap 3)" ] s.notes;
  Alcotest.(check int) "3 manifest reads" 3 (F.file_calls_matching forge "package.json");
  Alcotest.(check (option string))
    "timestamped: complete run" (Some "2026-10-01T00:00:00Z") (docs_pushed ctx key);
  Alcotest.(check bool)
    "notes in the summary JSON" true
    (match Doc_refresh.summary_json s with
    | `Assoc l ->
        List.assoc_opt "notes" l
        = Some (`List [ `String (key ^ ": 2 manifests not read (cap 3)") ])
    | _ -> false);
  Alcotest.(check (list (triple string string string)))
    "package README retained"
    [ ("README.md", "readme", "api"); ("pk0/README.md", "readme", "api") ]
    (F.docs_without_fiches ctx key)

let manifests_parity () =
  let files =
    [
      ("README.md", "# Root\n\nr\n");
      ("libs/foo/dune", "(library (name foo) (public_name foo))");
      ("libs/foo/README.md", "# Foo\n\nfoo\n");
      ("libs/foo/docs/guide.md", "## Guide\n\ng\n");
      ("libs/foo/docs/sub/deep.md", "## Deep\n\nd\n");
      ("dune-project", "(lang dune 3.13)\n(package (name foo))\n");
      ("web/package.json", {|{"name":"webapp","main":"i.js"}|});
      ("web/README.md", "# Web\n\nw\n");
      ("py3/pyvenv.cfg", "home = /usr\n");
      ("py3/README.md", "# Venv\n\nv\n");
      ("third_party/lib/dune", "(library (name tp) (public_name tp))");
      ("third_party/lib/README.md", "# TP\n\nt\n");
      ("specs/x/dune", "(library (name sx) (public_name sx))");
      ("specs/x/README.md", "# Spec\n\ns\n");
    ]
  in
  let run_local () =
    let ctx = empty_ctx () in
    let dir = temp_dir () in
    F.git_checkout dir files;
    let key = F.insert_repo ctx ~host:"local" ~owner:"" ~local_dir:dir "parity" in
    let s = with_cap 3 (fun () -> F.ingest ctx (F.mixed_env (Fake_forge.create ()))) in
    (s, F.docs ctx key, key)
  in
  let run_remote () =
    let ctx = empty_ctx () in
    let fn = "example-user/parity" in
    let key = F.insert_repo ctx ~owner:"example-user" "parity" in
    let forge = Fake_forge.create () in
    Fake_forge.json forge (F.tree_path fn)
      (F.gh_tree (List.map (fun (p, _) -> (p, "b" ^ p)) files));
    List.iter (fun (p, t) -> Fake_forge.ok forge (F.file_path fn p) t) files;
    let s = with_cap 3 (fun () -> F.ingest ctx (Fake_forge.env forge)) in
    (s, F.docs ctx key, key)
  in
  let sl, dl, kl = run_local () and sr, dr, kr = run_remote () in
  let strip key n =
    String.sub n (String.length key) (String.length n - String.length key)
  in
  Alcotest.check strs "same note"
    (List.map (strip kl) sl.notes)
    (List.map (strip kr) sr.notes);
  Alcotest.(check bool) "a note was produced" true (sl.notes <> []);
  Alcotest.(check (list (pair string string)))
    "same documents"
    (List.map (fun (p, k, _) -> (p, k)) dl)
    (List.map (fun (p, k, _) -> (p, k)) dr);
  let paths = List.map (fun (p, _, _) -> p) dl in
  Alcotest.(check bool) "package README" true (List.mem "libs/foo/README.md" paths);
  Alcotest.(check bool) "package doc" true (List.mem "libs/foo/docs/guide.md" paths);
  Alcotest.(check bool) "no deep doc" false (List.mem "libs/foo/docs/sub/deep.md" paths);
  Alcotest.(check bool) "no venv README" false (List.mem "py3/README.md" paths);
  Alcotest.(check bool)
    "no third_party README" false
    (List.mem "third_party/lib/README.md" paths);
  Alcotest.(check bool) "no specs README" false (List.mem "specs/x/README.md" paths)

let manifests_not_found_and_parse_errors () =
  let ctx = empty_ctx () in
  let fn = "example-user/flaky" in
  let key = F.insert_repo ctx ~owner:"example-user" "flaky" in
  let forge = Fake_forge.create () in
  let pkgs = [ "a/package.json"; "b/package.json"; "c/package.json"; "d/package.json" ] in
  Fake_forge.json forge (F.tree_path fn)
    (F.gh_tree (List.map (fun p -> (p, "b" ^ p)) ("README.md" :: pkgs)));
  Fake_forge.ok forge (F.file_path fn "README.md") "# R\n\nr\n";
  Fake_forge.ok forge (F.file_path fn "a/package.json") {|{"name":"a","main":"i.js"}|};
  Fake_forge.ok forge (F.file_path fn "b/package.json") "{{ not json";
  (* c/package.json is not found (the fake forge answers Not_found). *)
  Fake_forge.ok forge (F.file_path fn "d/package.json") {|{"name":"d","main":"i.js"}|};
  let s = with_cap 3 (fun () -> F.ingest ctx (Fake_forge.env forge)) in
  Alcotest.check strs "no gap" [] s.gaps;
  Alcotest.check strs "a read that finds nothing counts toward the cap"
    [ key ^ ": 1 manifests not read (cap 3)" ]
    s.notes;
  Alcotest.(check int) "d never read" 0 (calls_to forge (F.file_path fn "d/package.json"));
  Alcotest.(check (option string))
    "complete" (Some "2026-10-01T00:00:00Z") (docs_pushed ctx key)

let refresh_manifest_failure () =
  let ctx = empty_ctx () in
  let fn = "example-user/broken" in
  let key = F.insert_repo ctx ~owner:"example-user" "broken" in
  let forge = Fake_forge.create () in
  (* The manifest changes blob id between the pushes: an unchanged one is not fetched
     again (store: skip unchanged manifests) and could not fail. *)
  let tree ?(suffix = "") extra =
    F.gh_tree
      (List.map
         (fun p -> (p, "b" ^ p ^ if p = "web/package.json" then suffix else ""))
         ([ "README.md"; "web/package.json" ] @ extra))
  in
  Fake_forge.json forge (F.tree_path fn) (tree [ "web/README.md" ]);
  Fake_forge.ok forge (F.file_path fn "README.md") "# R\n\nr\n";
  Fake_forge.ok forge (F.file_path fn "web/README.md") "# Web\n\nw\n";
  Fake_forge.ok forge (F.file_path fn "web/package.json") {|{"name":"web","main":"i.js"}|};
  let s = F.ingest ctx (Fake_forge.env forge) in
  Alcotest.check strs "first run clean" [] s.gaps;
  Alcotest.(check int) "two documents" 2 (doc_count ctx key);
  (* New push: the tree no longer lists web/README.md and the manifest read fails. *)
  Fake_forge.json forge (F.tree_path fn) (tree ~suffix:"-2" []);
  Fake_forge.fail forge (F.file_path fn "web/package.json") `Network;
  Db.run ctx.db "UPDATE repos SET pushed_at = '2026-10-02T00:00:00Z' WHERE key = ?"
    [ Db.text key ];
  let s = F.ingest ctx (Fake_forge.env forge) in
  Alcotest.check strs "existing gap text"
    [ key ^ ": docs docs-file failed (network); previous documents kept" ]
    s.gaps;
  Alcotest.(check int) "no document removed in that run" 2 (doc_count ctx key);
  Alcotest.(check (option string))
    "not stamped (complete=false)" (Some "2026-10-01T00:00:00Z") (docs_pushed ctx key);
  (* Retried next run: the manifest answers again, the stale document goes. *)
  Fake_forge.ok forge (F.file_path fn "web/package.json") {|{"name":"web","main":"i.js"}|};
  let s = F.ingest ctx (Fake_forge.env forge) in
  Alcotest.check strs "retried, clean" [] s.gaps;
  Alcotest.(check int)
    "web/README.md removed once the manifests are read" 1 (doc_count ctx key)

let () =
  run "docs"
    [
      ( "chunking",
        [
          Alcotest.test_case "markdown" `Quick markdown_chunks;
          Alcotest.test_case "mli" `Quick mli_chunks;
          Alcotest.test_case "selection" `Quick selection;
        ] );
      ("markdown-ingest", [ Alcotest.test_case "AC-21" `Quick markdown_ingest ]);
      ("mli-fallback", [ Alcotest.test_case "AC-22" `Quick mli_fallback ]);
      ("gating", [ Alcotest.test_case "AC-23" `Quick gating ]);
      ("api-docs", [ Alcotest.test_case "AC-26" `Quick api_docs ]);
      ( "selection: package READMEs on octarizer fixture",
        [ Alcotest.test_case "case" `Quick selection_octarizer ] );
      ( "selection: public executable README, non-ancestor dir excluded",
        [ Alcotest.test_case "case" `Quick selection_executable ] );
      ( "selection: nearest README walking up, never root",
        [ Alcotest.test_case "case" `Quick selection_nearest_readme ] );
      ( "selection: package docs one level only",
        [ Alcotest.test_case "case" `Quick selection_package_docs ] );
      ( "selection: internal-only target has no README",
        [ Alcotest.test_case "case" `Quick selection_internal ] );
      ( "selection: specs and formal segments excluded",
        [ Alcotest.test_case "case" `Quick selection_specs_formal ] );
      ( "selection: anchors from package.json, not opam, not root",
        [ Alcotest.test_case "case" `Quick selection_anchors ] );
      ( "selection: dedup, README ranking, case, extension-less",
        [ Alcotest.test_case "case" `Quick selection_dedup_rank ] );
      ( "selection: merge in read order keeps target dirs",
        [ Alcotest.test_case "case" `Quick selection_merge_order ] );
      ( "selection: repository without sub-packages unchanged",
        [ Alcotest.test_case "case" `Quick selection_unchanged ] );
      ( "selection: Api fallback kept with package README",
        [ Alcotest.test_case "case" `Quick selection_api_fallback ] );
      ( "selection: Api fallback files come after package documents under the cap",
        [ Alcotest.test_case "case" `Quick selection_api_fallback_cap ] );
      ( "selection: 200 cap and ordering",
        [ Alcotest.test_case "case" `Quick selection_cap_order ] );
      ( "manifests: tier order and cap note",
        [ Alcotest.test_case "tiers" `Quick manifests_tier_order ] );
      ( "manifests: dune only under dune-project",
        [ Alcotest.test_case "dune" `Quick manifests_dune_only_under_project ] );
      ( "manifests: max_manifests argument and env parsing",
        [ Alcotest.test_case "max" `Quick manifests_max_argument_and_env ] );
      ( "manifests: remote reads outside max_api_fetches, only when due",
        [ Alcotest.test_case "case" `Quick manifests_remote_outside_budget ] );
      ( "manifests: cap hit is a complete run",
        [ Alcotest.test_case "case" `Quick manifests_cap_complete ] );
      ( "manifests: local and remote parity",
        [ Alcotest.test_case "case" `Quick manifests_parity ] );
      ( "manifests: not found and parse errors counted, ignored",
        [ Alcotest.test_case "case" `Quick manifests_not_found_and_parse_errors ] );
      ( "refresh: manifest read failure gives gap and no deletion",
        [ Alcotest.test_case "case" `Quick refresh_manifest_failure ] );
    ]
