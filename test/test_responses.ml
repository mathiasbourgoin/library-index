(* The [package] object in search, query-docs and get, its schemas and the ranking
   multipliers (spec li-store-packages US-3). *)

open Library_index
open Test_support.Support
module P = Test_support.Package_fixture
module F = Test_support.Doc_fixture

let strs = Alcotest.(list string)

let hit_of sc key =
  match member "hits" sc with
  | `List l -> List.find_opt (fun h -> to_str (member "key" h) = key) l
  | _ -> None

let excerpts d = match member "excerpts" d with `List l -> l | _ -> []

let excerpt_at d path =
  List.find_opt (fun e -> to_str (member "path" e) = path) (excerpts d)

let documents g = match member "documents" g with `List l -> l | _ -> []

let document_at g path =
  List.find_opt (fun e -> to_str (member "path" e) = path) (documents g)

let has_key k j = match j with `Assoc l -> List.mem_assoc k l | _ -> false

let git_package =
  `Assoc
    [
      ("name", `String "bounty_git");
      ("dir", `String "libs/git");
      ("ecosystem", `String "ocaml");
      ("synopsis", `String "Git helpers for the octarizer");
    ]

let octarizer () =
  let ctx, key, _ =
    P.ctx_with_local ~what:"The octarizer: bounties, git history and findings" ()
  in
  ignore (P.refresh ctx);
  (ctx, key)

let search_excerpt () =
  let ctx, key = octarizer () in
  let sc = ok_or_fail (Ops.search ctx (`Assoc [ ("query", `String "git") ])) in
  let h = Option.get (hit_of sc key) in
  let e = member "excerpt" h in
  Alcotest.(check string)
    "package README excerpt" "libs/git/README.md"
    (to_str (member "path" e));
  Alcotest.(check string)
    "package object"
    (Yojson.Safe.to_string git_package)
    (Yojson.Safe.to_string (member "package" e));
  List.iter
    (fun k -> Alcotest.(check bool) ("previous field " ^ k) true (has_key k e))
    [ "title"; "path"; "kind"; "snippet"; "uri" ];
  Alcotest.(check string) "kind unchanged" "readme" (to_str (member "kind" e));
  (* A root document carries no package key at all (absent, not null). *)
  let sc = ok_or_fail (Ops.search ctx (`Assoc [ ("query", `String "history") ])) in
  let e = member "excerpt" (Option.get (hit_of sc key)) in
  Alcotest.(check string) "root README" "README.md" (to_str (member "path" e));
  Alcotest.(check bool) "no package key" false (has_key "package" e)

let query_docs_and_get () =
  let ctx, key = octarizer () in
  let d =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc [ ("libraryId", `String key); ("query", `String "gitwork") ]))
  in
  let readme = Option.get (excerpt_at d "libs/git/README.md") in
  Alcotest.(check string)
    "excerpt of a package document"
    (Yojson.Safe.to_string git_package)
    (Yojson.Safe.to_string (member "package" readme));
  Alcotest.(check bool)
    "package doc has one too" true
    (match excerpt_at d "libs/git/docs/usage.md" with
    | Some e -> has_key "package" e
    | None -> false);
  List.iter
    (fun e ->
      Alcotest.(check bool)
        (to_str (member "path" e) ^ " has a package")
        true (has_key "package" e))
    (excerpts d);
  let d =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc [ ("libraryId", `String key); ("query", `String "history") ]))
  in
  let root = Option.get (excerpt_at d "README.md") in
  Alcotest.(check bool) "root README: no package" false (has_key "package" root);
  (* The brief detail carries it as well. *)
  let d =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc
            [
              ("libraryId", `String key);
              ("query", `String "gitwork");
              ("detail", `String "brief");
            ]))
  in
  Alcotest.(check bool)
    "brief excerpt carries the package" true
    (List.for_all (has_key "package") (excerpts d) && excerpts d <> []);
  (* get *)
  let g = ok_or_fail (Repo_view.get ctx key) in
  let pkg path =
    match document_at g path with
    | Some e -> member "package" e
    | None -> Alcotest.failf "document %s missing from get" path
  in
  Alcotest.(check string)
    "package README"
    (Yojson.Safe.to_string git_package)
    (Yojson.Safe.to_string (pkg "libs/git/README.md"));
  Alcotest.(check bool)
    "package docs carry it" true
    (pkg "libs/git/docs/usage.md" <> `Null);
  Alcotest.(check bool)
    "fiches carry it" true
    (pkg ".library-index/packages/ocaml/bounty_git.md" <> `Null);
  Alcotest.(check bool)
    "root README: no key" false
    (has_key "package" (Option.get (document_at g "README.md")))

let schemas_optional_property () =
  let ctx, key = octarizer () in
  let valid name schema json =
    match Mcp_kit.Schema.validate schema json with
    | Ok () -> ()
    | Error e ->
        Alcotest.failf "%s: %s" name (Mcp_kit.Schema.validation_errors_to_string e)
  in
  let search q = ok_or_fail (Ops.search ctx (`Assoc [ ("query", `String q) ])) in
  valid "search with package" Mcp_schemas.search_out (search "git");
  valid "search without package" Mcp_schemas.search_out (search "history");
  let docs q =
    ok_or_fail
      (Ops.query_docs ctx (`Assoc [ ("libraryId", `String key); ("query", `String q) ]))
  in
  valid "query-docs with package" Mcp_schemas.query_docs_out (docs "gitwork");
  valid "query-docs without package" Mcp_schemas.query_docs_out (docs "history");
  (* get: documents with and without package in one answer. *)
  valid "get" Mcp_schemas.get_out (ok_or_fail (Repo_view.get ctx key));
  (* The property is declared: a malformed object is rejected. *)
  let bad =
    match search "git" with
    | `Assoc l ->
        let hits =
          match List.assoc "hits" l with
          | `List hs ->
              `List
                (List.map
                   (fun h ->
                     match h with
                     | `Assoc hl ->
                         `Assoc
                           (List.map
                              (fun (k, v) ->
                                if k = "excerpt" then
                                  ( k,
                                    match v with
                                    | `Assoc el ->
                                        `Assoc
                                          (List.map
                                             (fun (ek, ev) ->
                                               if ek = "package" then
                                                 (ek, `Assoc [ ("name", `Int 1) ])
                                               else (ek, ev))
                                             el)
                                    | v -> v )
                                else (k, v))
                              hl)
                     | h -> h)
                   hs)
          | h -> h
        in
        `Assoc (List.map (fun (k, v) -> if k = "hits" then (k, hits) else (k, v)) l)
    | j -> j
  in
  Alcotest.(check bool)
    "a malformed package object is invalid" true
    (Result.is_error (Mcp_kit.Schema.validate Mcp_schemas.search_out bad))

(* ------------------------------------------------------------ seeded documents *)

(* A repository with hand-written documents: [(path, kind, package, text)] and [packages]
   rows. *)
let seed ?(packages = []) docs =
  let ctx = empty_ctx () in
  let key = F.insert_repo ctx ~owner:"acme" "lib" in
  let repo_id = P.repo_id ctx key in
  List.iter
    (fun (path, kind, package, text) ->
      ignore
        (Doc_store.write ctx.db ?package ~repo_id ~now:"2026-12-01T00:00:00Z"
           { path; kind; source = Doc_store.Local; text; blob_sha = None }))
    docs;
  Doc_store.replace_packages ctx.db ~repo_id packages;
  (ctx, key, repo_id)

let pkg ecosystem name dir : Doc_select.package =
  { ecosystem; name; dir; synopsis = Some (name ^ " synopsis") }

let two_ecosystems () =
  let ctx, key, _ =
    seed
      ~packages:[ pkg "rust" "dup" "r"; pkg "go" "dup" "g"; pkg "python" "dup" "p" ]
      [ ("r/README.md", Doc_select.Readme, Some "dup", "# Dup\n\nneedle\n") ]
  in
  let d =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc [ ("libraryId", `String key); ("query", `String "needle") ]))
  in
  let p = member "package" (List.hd (excerpts d)) in
  Alcotest.(check string) "smallest ecosystem" "go" (to_str (member "ecosystem" p));
  Alcotest.(check string) "its directory" "g" (to_str (member "dir" p))

let same_text = "# Same\n\nthe needle appears here\n"

let package_boost_and_fiche_penalty () =
  let fiche = ".library-index/packages/ocaml/alpha.md" in
  let ctx, key, repo_id =
    seed
      ~packages:[ pkg "ocaml" "alpha" "libs/git" ]
      [
        ("README.md", Doc_select.Readme, None, same_text);
        ("libs/git/README.md", Doc_select.Readme, Some "alpha", same_text);
        (fiche, Doc_select.Doc, Some "alpha", same_text);
      ]
  in
  let d =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc [ ("libraryId", `String key); ("query", `String "needle") ]))
  in
  Alcotest.check strs "package README first, root README, fiche last"
    [ "libs/git/README.md"; "README.md"; fiche ]
    (List.map (fun e -> to_str (member "path" e)) (excerpts d));
  let score path =
    match member "score" (Option.get (excerpt_at d path)) with `Float f -> f | _ -> nan
  in
  let near a b = Float.abs (a -. b) < 1e-9 in
  Alcotest.(check bool)
    "x1.10" true
    (near (score "libs/git/README.md") (1.10 *. score "README.md"));
  Alcotest.(check bool) "x0.90" true (near (score fiche) (0.90 *. score "README.md"));
  (* best_excerpt: the package README, not the root README nor the fiche. *)
  let best =
    Docs_query.best_excerpt ctx.db ~repo_id
      ~repo_uri:(fun _ -> None)
      ~fts:"needle" ~kind:None
  in
  Alcotest.(check string)
    "best excerpt" "libs/git/README.md"
    (to_str (member "path" (Option.get best)));
  (* A fiche never displaces the root README as the excerpt. *)
  let ctx, _, repo_id =
    seed
      ~packages:[ pkg "ocaml" "alpha" "libs/git" ]
      [
        ("README.md", Doc_select.Readme, None, same_text);
        (fiche, Doc_select.Doc, Some "alpha", same_text);
      ]
  in
  let best =
    Docs_query.best_excerpt ctx.db ~repo_id
      ~repo_uri:(fun _ -> None)
      ~fts:"needle" ~kind:None
  in
  Alcotest.(check string)
    "fiche loses to the root README" "README.md"
    (to_str (member "path" (Option.get best)))

let deterministic_order () =
  let docs =
    [
      ("libs/b/README.md", Doc_select.Readme, Some "beta", same_text);
      ("libs/a/README.md", Doc_select.Readme, Some "alpha", same_text);
      ("libs/a/docs/g.md", Doc_select.Doc, Some "alpha", same_text);
    ]
  in
  let order docs =
    let ctx, key, _ =
      seed ~packages:[ pkg "ocaml" "alpha" "libs/a"; pkg "ocaml" "beta" "libs/b" ] docs
    in
    let d =
      ok_or_fail
        (Ops.query_docs ctx
           (`Assoc [ ("libraryId", `String key); ("query", `String "needle") ]))
    in
    List.map (fun e -> to_str (member "path" e)) (excerpts d)
  in
  let expected = [ "libs/a/docs/g.md"; "libs/a/README.md"; "libs/b/README.md" ] in
  Alcotest.check strs "equal adjusted scores: kind, then path" expected (order docs);
  Alcotest.check strs "whatever the insertion order" expected (order (List.rev docs))

(* A package name that redaction alters is altered the same way in documents.package and
   in packages.name; two names that redact alike do not break the transaction. *)
let redacted_names_join () =
  let token n = "ghp" ^ "_" ^ String.make 36 n in
  let n1 = "tool-" ^ token '1' and n2 = "tool-" ^ token '2' in
  let ctx, key, repo_id =
    seed
      ~packages:[ pkg "ocaml" n1 "a"; pkg "ocaml" n2 "b" ]
      [ ("a/README.md", Doc_select.Readme, Some n1, "# A\n\nneedle\n") ]
  in
  Alcotest.(check int)
    "one row: the second redacts alike and is ignored" 1
    (P.count ctx "SELECT count(*) FROM packages WHERE repo_id = ?" [ Db.int repo_id ]);
  let d =
    ok_or_fail
      (Ops.query_docs ctx
         (`Assoc [ ("libraryId", `String key); ("query", `String "needle") ]))
  in
  let e = List.hd (excerpts d) in
  Alcotest.(check bool) "the package object is still served" true (has_key "package" e);
  Alcotest.(check bool)
    "name redacted" false
    (Re.execp (Re.compile (Re.str (token '1'))) (Yojson.Safe.to_string e));
  (* Re-applying the attribution changes nothing and does not raise. *)
  Doc_store.apply_packages ctx.db ~repo_id [ ("a/README.md", n1) ];
  Alcotest.(check bool)
    "still joined" true
    (has_key "package"
       (List.hd
          (excerpts
             (ok_or_fail
                (Ops.query_docs ctx
                   (`Assoc [ ("libraryId", `String key); ("query", `String "needle") ]))))))

(* find-capability applies the fiche penalty as well. *)
let capability_fiche_penalty () =
  let fiche = ".library-index/packages/ocaml/alpha.md" in
  let ctx, _, _ =
    seed
      ~packages:[ pkg "ocaml" "alpha" "libs/a" ]
      [
        ("docs/guide.md", Doc_select.Doc, None, same_text);
        (fiche, Doc_select.Doc, Some "alpha", same_text);
      ]
  in
  let r = ok_or_fail (Ops.find_capability ctx (`Assoc [ ("query", `String "needle") ])) in
  let uris = Yojson.Safe.to_string r in
  let pos sub =
    Option.map
      (fun g -> fst (Re.Group.offset g 0))
      (Re.exec_opt (Re.compile (Re.str sub)) uris)
  in
  Alcotest.(check bool)
    "real document before the fiche" true
    (match (pos "docs/guide.md", pos "alpha.md") with
    | Some a, Some b -> a < b
    | _ -> false)

let () =
  run "responses"
    [
      ("package: search excerpt", [ Alcotest.test_case "case" `Quick search_excerpt ]);
      ( "package: query-docs and get",
        [ Alcotest.test_case "case" `Quick query_docs_and_get ] );
      ( "package: schemas optional property",
        [ Alcotest.test_case "case" `Quick schemas_optional_property ] );
      ( "package: redacted name still joins",
        [ Alcotest.test_case "case" `Quick redacted_names_join ] );
      ( "ranking: find-capability fiche penalty",
        [ Alcotest.test_case "case" `Quick capability_fiche_penalty ] );
      ("package: two ecosystems", [ Alcotest.test_case "case" `Quick two_ecosystems ]);
      ( "ranking: package boost and fiche penalty",
        [ Alcotest.test_case "case" `Quick package_boost_and_fiche_penalty ] );
      ( "ranking: deterministic order",
        [ Alcotest.test_case "case" `Quick deterministic_order ] );
    ]
