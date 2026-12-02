(* AM-17: the stored campaign flag (review round 1, HIGH lib/sources.ml:326).

   A row is campaign when its owner, or a remote of one of its local checkouts, is a
   campaign owner. Groups:
   - predicate: key_owner / campaign_flag / row_is_campaign.
   - refresh: a local checkout whose campaign remote the API cannot read becomes a
     campaign [local:] row: its on-disk README is never read, no synopsis, withheld
     description; a GitHub row whose checkout also has a campaign remote is flagged too.
   - import-raw: the cache predates the flag; it is derived from [local] remotes.
   - render: flagged rows stay out of sections 1-2 and the unreachable-remote gap line
     never names them; README text never reaches either view.
   Temp dirs and a fake forge only. *)

open Library_index
open Test_support.Support
module Fake_forge = Test_support.Fake_forge

let contains s sub = Re.execp (Re.compile (Re.str sub)) s
let sentinel = "ZQX-CAMPAIGN-SENTINEL-41b7"

let col (ctx : Ctx.t) key c =
  Option.join
    (Db.query_one ctx.db
       (Printf.sprintf "SELECT %s FROM repos WHERE key = ?" c)
       [ Db.text key ]
       (fun r -> Db.to_string_opt r.(0)))

let predicate () =
  Alcotest.(check (option string))
    "key owner" (Some "acme-campaigns")
    (Campaign.key_owner "gitlab:acme-campaigns/x");
  Alcotest.(check (option string))
    "subgroup owner" (Some "acme/private")
    (Campaign.key_owner "gitlab:acme/private/bounty");
  Alcotest.(check (option string)) "no owner" None (Campaign.key_owner "local:x");
  (* No checkout is indexed and no row has local paths: the decision runs no command. *)
  let decide row =
    Campaign.decide ~id ~call:(fun _ -> assert false) ~local:Local_keys.empty row
  in
  let flag owner remote_keys =
    decide
      (`Assoc
         [
           ("owner", `String owner);
           ("checkout_remote_keys", `List (List.map (fun k -> `String k) remote_keys));
         ])
  in
  Alcotest.(check bool) "owner" true (flag "acme-campaigns/sub" []);
  Alcotest.(check bool) "remote" true (flag "(local)" [ "gitlab:acme-campaigns/x" ]);
  Alcotest.(check bool)
    "private remote" true
    (flag "example-user" [ "github:a/b"; "gitlab:acme/private/c" ]);
  Alcotest.(check bool)
    "audit-house remote" true
    (flag "(local)" [ "github:audit-house/2026-x" ]);
  Alcotest.(check bool) "plain" false (flag "(local)" [ "github:example-user/a" ]);
  Alcotest.(check bool)
    "row flag" true
    (decide (`Assoc [ ("owner", `String "(local)"); ("campaign", `Bool true) ]));
  Alcotest.(check bool)
    "row owner" true
    (decide (`Assoc [ ("owner", `String "audit-house") ]))

(* A dev root with two checkouts: [secret] (origin on an unreadable campaign remote,
   README on disk with the sentinel) and [pub] (a public GitHub repo whose checkout also
   carries a campaign remote). *)
let dev_root forge =
  let root = temp_dir () in
  let mk name remotes =
    let d = Filename.concat root name in
    Unix.mkdir d 0o755;
    Unix.mkdir (Filename.concat d ".git") 0o755;
    Out_channel.with_open_bin (Filename.concat d "README.md") (fun oc ->
        output_string oc
          ("# " ^ name ^ "\n\nThis checkout carries " ^ sentinel
         ^ " exploit notes for the target protocol.\n"));
    let answer argv out = Fake_forge.ok forge (Fake_forge.key_of (argv d)) out in
    answer Commands.git_remotes remotes;
    answer Commands.git_last_commit "2026-10-01T00:00:00Z";
    answer (Commands.git_count_mine ~author:"example") "4";
    answer Commands.git_count "4";
    d
  in
  ignore (mk "secret" "origin\tgit@gitlab.com:acme-campaigns/secret.git (fetch)\n");
  ignore
    (mk "pub"
       "origin\tgit@github.com:example-user/pub.git (fetch)\n\
        audit\tgit@gitlab.com:acme/private/pub.git (fetch)\n");
  root

let refresh () =
  let ctx = empty_ctx () in
  let forge = Fake_forge.quiet () in
  Fake_forge.json forge Fake_forge.gh_user_listing
    (`List [ Fake_forge.gh_repo ~description:"Public repo" "example-user/pub" ]);
  Fake_forge.ok forge "repos/example-user/pub/readme"
    ("# pub\n\nREADME of pub served by the API, " ^ sentinel ^ " inside.\n");
  (* The campaign remote is unreadable: projects/... answers 404 (the default). *)
  let root = dev_root forge in
  let env = Fake_forge.env forge in
  let s = ok_or_fail (Refresh.run ctx env ~dev_root:(Some root) ~full:false) in
  Alcotest.(check int) "listed: pub + local:secret" 2 s.listed;
  let k = "local:secret" in
  Alcotest.(check (option string)) "local row flagged" (Some "1") (col ctx k "campaign");
  Alcotest.(check (option string)) "README not read" None (col ctx k "readme");
  Alcotest.(check (option string)) "no synopsis" None (col ctx k "synopsis");
  Alcotest.(check (option string))
    "description withheld" (Some Classify.withheld_description) (col ctx k "description");
  let p = "github:example-user/pub" in
  Alcotest.(check (option string))
    "checkout remote flags" (Some "1") (col ctx p "campaign");
  Alcotest.(check (option string)) "no README stored" None (col ctx p "readme");
  Alcotest.(check bool)
    "no README call for a flagged row" false
    (Fake_forge.called forge "repos/example-user/pub/readme");
  let get = Yojson.Safe.to_string (ok_or_fail (Repo_view.get ctx k)) in
  Alcotest.(check bool) "get carries no sentinel" false (contains get sentinel);
  Alcotest.(check bool) "get shows the flag" true (contains get {|"campaign":true|});
  (* refresh --repo on the stored row keeps the flag and still reads nothing. *)
  let r = ok_or_fail (Repo_refresh.refresh_one ctx env ~full:true k) in
  Alcotest.(check bool)
    "single refresh report" false
    (contains (Yojson.Safe.to_string r.json) sentinel);
  Alcotest.(check (option string)) "still no README" None (col ctx k "readme");
  ctx

(* A stored README is purged once a later ingest flags the row (EC-15). *)
let purge () =
  let ctx = empty_ctx () in
  let row campaign =
    `Assoc
      [
        ("key", `String "local:x");
        ("host", `String "local");
        ("owner", `String "(local)");
        ("name", `String "x");
        ("full_name", `String "x");
        ("description", `String "d");
        ("synopsis", `String "s");
        ("campaign", `Bool campaign);
      ]
  in
  let upsert r =
    ok_or_fail (Db.with_txn ctx.db (fun () -> Import_raw.upsert_fetched ~id ctx.db r))
  in
  ignore (upsert (row false));
  Db.run ctx.db "UPDATE repos SET readme = 'R', readme_sha256 = 'h' WHERE key = 'local:x'"
    [];
  ignore (upsert (row false));
  Alcotest.(check (option string))
    "kept when not campaign" (Some "R") (col ctx "local:x" "readme");
  ignore (upsert (row true));
  Alcotest.(check (option string)) "README purged" None (col ctx "local:x" "readme");
  Alcotest.(check (option string)) "sha purged" None (col ctx "local:x" "readme_sha256");
  Alcotest.(check (option string)) "synopsis purged" None (col ctx "local:x" "synopsis")

let import_raw () =
  let ctx = empty_ctx () in
  let raw =
    `Assoc
      [
        ( "repos",
          `Assoc
            [
              ( "local:camp",
                `Assoc
                  [
                    ("key", `String "local:camp");
                    ("host", `String "local");
                    ("owner", `String "(local)");
                    ("name", `String "camp");
                    ("full_name", `String "camp");
                    ("description", `String "");
                    ("synopsis", `String ("synopsis with " ^ sentinel));
                    ("local_paths", `List [ `String "/d/camp" ]);
                  ] );
            ] );
        ( "local",
          `List
            [
              `Assoc
                [
                  ("path", `String "/d/camp");
                  ("remote_key", `String "gitlab:acme-campaigns/camp");
                  ("all_remote_keys", `List [ `String "gitlab:acme-campaigns/camp" ]);
                ];
            ] );
        ("gaps", `List []);
      ]
  in
  ignore (ok_or_fail (Import_raw.import ~id ctx.db raw));
  Alcotest.(check (option string))
    "flag from local remotes" (Some "1")
    (col ctx "local:camp" "campaign");
  Alcotest.(check (option string))
    "synopsis withheld" None
    (col ctx "local:camp" "synopsis");
  Alcotest.(check (option string))
    "description withheld" (Some Classify.withheld_description)
    (col ctx "local:camp" "description")

let render () =
  let ctx = refresh () in
  let notes = temp_dir () in
  let out = Filename.concat (temp_dir ()) "INDEX.md" in
  let o =
    ok_or_fail (render ctx ~out ~notes_dir:notes ~now:parity_now ~home:"/nonexistent")
  in
  let md = read_file out in
  let html = read_file (Option.get o.notes_html) in
  List.iter
    (fun (name, text) ->
      Alcotest.(check bool) (name ^ ": no sentinel") false (contains text sentinel))
    [ ("INDEX.md", md); ("notes", html) ];
  let data =
    Render_data.load ctx.db
      ~settings:(render_settings ctx ~out:"INDEX.md" ~notes_dir:None ~home:"")
      ~now:parity_now
  in
  let unreachable = List.filter (fun g -> contains g "could not read") data.gaps in
  Alcotest.(check int) "unreachable line" 1 (List.length unreachable);
  Alcotest.(check bool)
    "campaign row not named in gaps" false
    (contains (List.hd unreachable) "secret");
  Alcotest.(check bool)
    "masked name" true
    (contains (List.hd unreachable) "a campaign repository");
  Alcotest.(check bool)
    "no section-1/2 row for the flagged repos" false
    (contains md "| [secret](file://" || contains md "| [example-user/pub](");
  Alcotest.(check bool) "named in the workspaces line" true (contains md "secret")

(* ------------------------------------------------------------ packages (li-store-packages) *)

module P = Test_support.Package_fixture

let package_rows (ctx : Ctx.t) key =
  let n table =
    P.count ctx
      (Printf.sprintf "SELECT count(*) FROM %s WHERE repo_id = ?" table)
      [ Db.int (P.repo_id ctx key) ]
  in
  (n "documents", n "packages", n "manifests")

let turning_campaign_purges () =
  let ctx, key, _ = P.ctx_with_local () in
  ignore (P.refresh ctx);
  let docs, packages, manifests = package_rows ctx key in
  Alcotest.(check bool) "documents stored" true (docs > 0);
  Alcotest.(check bool) "packages stored" true (packages > 0);
  Alcotest.(check bool) "manifests stored" true (manifests > 0);
  Alcotest.(check bool) "a fiche among them" true (P.fiche_paths ctx key <> []);
  (* The row turns campaign: the next refresh purges everything derived from it. *)
  Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text key ];
  ignore (P.refresh ctx);
  Alcotest.(check (triple int int int))
    "documents, fiches, packages and manifests purged" (0, 0, 0) (package_rows ctx key)

let repo_delete_cascades () =
  let ctx, key, _ = P.ctx_with_local () in
  ignore (P.refresh ctx);
  let id = P.repo_id ctx key in
  let left table =
    P.count ctx
      (Printf.sprintf "SELECT count(*) FROM %s WHERE repo_id = ?" table)
      [ Db.int id ]
  in
  Alcotest.(check bool) "packages before" true (left "packages" > 0);
  Alcotest.(check bool) "manifests before" true (left "manifests" > 0);
  Db.run ctx.db "DELETE FROM repos WHERE key = ?" [ Db.text key ];
  Alcotest.(check int) "packages cascade" 0 (left "packages");
  Alcotest.(check int) "manifests cascade" 0 (left "manifests");
  Alcotest.(check int) "documents cascade" 0 (left "documents")

(* A repository whose package documents are stored, then flagged campaign without any
   purge: the stored fiche, README and package rows must never be served. *)
let hidden_files =
  [
    P.dune_project;
    ("README.md", "# Secret\n\nsecretword in the root readme\n");
    ("libs/hidden/dune", P.pub_lib "hidden_pkg");
    ("libs/hidden/README.md", "# Hidden\n\nhiddenword in a package readme\n");
  ]

let hidden_markers = [ "hidden_pkg"; "libs/hidden"; "\"package\"" ]

let stale_campaign () =
  let ctx, key, _ =
    P.ctx_with_local ~name:"secret-repo" ~files:hidden_files ~what:"secretrepo tooling" ()
  in
  ignore (P.refresh ctx);
  Alcotest.(check bool)
    "stored before the flag" true
    (List.mem ".library-index/packages/ocaml/hidden_pkg.md" (P.doc_paths ctx key));
  Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text key ];
  (ctx, key)

let no_marker what text =
  List.iter
    (fun m -> Alcotest.(check bool) (what ^ ": no " ^ m) false (contains text m))
    hidden_markers

(* The answer as text, without the echo of the query (which may name the marker). *)
let text_of = function
  | Ok (`Assoc l) -> Yojson.Safe.to_string (`Assoc (List.remove_assoc "query" l))
  | Ok j -> Yojson.Safe.to_string j
  | Error e -> e

let no_leak_in_search_query_docs_get () =
  let ctx, key = stale_campaign () in
  List.iter
    (fun q ->
      no_marker ("search " ^ q)
        (text_of (Ops.search ctx (`Assoc [ ("query", `String q) ]))))
    [ "hiddenword"; "secretword"; "secretrepo"; "hidden" ];
  List.iter
    (fun detail ->
      no_marker "query-docs"
        (text_of
           (Ops.query_docs ctx
              (`Assoc
                 [
                   ("libraryId", `String key);
                   ("query", `String "hiddenword");
                   ("detail", `String detail);
                 ]))))
    [ "brief"; "standard"; "full" ];
  match Repo_view.get ctx key with
  | Ok g ->
      (* The documents of the entry (the aliases column is cleared by the campaign write
         path, tested below). *)
      no_marker "get documents" (Yojson.Safe.to_string (member "documents" g));
      Alcotest.(check string)
        "get lists no document" "[]"
        (Yojson.Safe.to_string (member "documents" g))
  | Error _ -> ()

let sub_package_alias_not_resolvable () =
  let ctx, key, _ =
    P.ctx_with_local ~name:"secret-repo" ~files:hidden_files ~what:"secretrepo tooling" ()
  in
  ignore (P.refresh ctx);
  let candidates () =
    match
      Ops.resolve_library_id ctx
        (`Assoc [ ("libraryName", `String "hidden_pkg"); ("query", `String "hidden_pkg") ])
    with
    | Ok j -> ( match member "candidates" j with `List l -> l | _ -> [])
    | Error _ -> []
  in
  let surfaced () =
    match Ops.search ctx (`Assoc [ ("query", `String "hidden_pkg") ]) with
    | Ok sc -> contains (Yojson.Safe.to_string (member "hits" sc)) key
    | Error _ -> false
  in
  Alcotest.(check int) "before: the sub-package resolves" 1 (List.length (candidates ()));
  Alcotest.(check bool) "before: search finds it" true (surfaced ());
  (* The repository turns campaign through the one write path. *)
  ok_or_fail (Campaign.mark_atomic ctx.db id key);
  Alcotest.(check int) "resolve-library-id: no candidate" 0 (List.length (candidates ()));
  Alcotest.(check bool) "search does not surface it" false (surfaced ());
  Alcotest.(check (option string)) "aliases cleared" None (col ctx key "aliases")

(* ------------------------------------------------------------ aliases, defense in depth *)

let refreshed_hidden () =
  let ctx, key, dir =
    P.ctx_with_local ~name:"secret-repo" ~files:hidden_files ~what:"secretrepo tooling" ()
  in
  ignore (P.refresh ctx);
  (ctx, key, dir)

let finds_hidden (ctx : Ctx.t) key =
  let candidates =
    match
      Ops.resolve_library_id ctx
        (`Assoc [ ("libraryName", `String "hidden_pkg"); ("query", `String "hidden_pkg") ])
    with
    | Ok j -> ( match member "candidates" j with `List l -> l | _ -> [])
    | Error _ -> []
  in
  let searched =
    match Ops.search ctx (`Assoc [ ("query", `String "hidden_pkg") ]) with
    | Ok sc -> contains (Yojson.Safe.to_string (member "hits" sc)) key
    | Error _ -> false
  in
  (candidates <> [], searched)

let import_raw_campaign_clears_aliases () =
  let ctx, key, _ = refreshed_hidden () in
  Alcotest.(check (pair bool bool)) "before" (true, true) (finds_hidden ctx key);
  let row =
    `Assoc
      [
        ("key", `String key);
        ("host", `String "local");
        ("owner", `String "");
        ("name", `String "secret-repo");
        ("full_name", `String "secret-repo");
        ("description", `String "d");
        ("synopsis", `String "s");
        ("campaign", `Bool true);
      ]
  in
  ignore
    (ok_or_fail (Db.with_txn ctx.db (fun () -> Import_raw.upsert_fetched ~id ctx.db row)));
  Alcotest.(check (option string)) "aliases cleared" None (col ctx key "aliases");
  Alcotest.(check (pair bool bool))
    "after import-raw" (false, false) (finds_hidden ctx key)

(* A mark from another process between the fetch and the write: the write sees the row
   ineligible inside its transaction and stores nothing. *)
let write_after_concurrent_mark () =
  let ctx, key, _ = P.ctx_with_local ~name:"secret-repo" ~files:hidden_files () in
  let fake = Fake_forge.runner (Fake_forge.create ()) in
  let env =
    {
      (Fake_forge.env (Fake_forge.create ())) with
      run =
        (fun ?env ~timeout argv ->
          if Array.length argv > 0 && argv.(0) = "git" then (
            let r = Proc.run ?env ~timeout argv in
            if List.mem "ls-files" (Array.to_list argv) then
              Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text key ];
            r)
          else fake ?env ~timeout argv);
    }
  in
  ignore (Test_support.Doc_fixture.ingest ctx env);
  Alcotest.(check (option string)) "no aliases written" None (col ctx key "aliases");
  Alcotest.(check (triple int int int)) "nothing written" (0, 0, 0) (package_rows ctx key)

(* Stale confidential row (flag set, aliases still there): every read ignores them. *)
let read_side_ignores_confidential_aliases () =
  let ctx, key, _ = refreshed_hidden () in
  Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text key ];
  Alcotest.(check bool) "aliases still stored" true (col ctx key "aliases" <> None);
  Alcotest.(check (pair bool bool))
    "resolve-library-id and search ignore them" (false, false) (finds_hidden ctx key);
  let groups = Yojson.Safe.to_string (Copies_view.copies ctx "hidden_pkg") in
  Alcotest.(check bool) "copies seeds ignore them" false (contains groups key);
  (* A non-confidential row keeps resolving by alias. *)
  Db.run ctx.db "UPDATE repos SET campaign = 0 WHERE key = ?" [ Db.text key ];
  Alcotest.(check (pair bool bool)) "eligible again" (true, true) (finds_hidden ctx key)

let get_hides_confidential_aliases () =
  let ctx, key, _ = refreshed_hidden () in
  let aliases () =
    Yojson.Safe.to_string (member "aliases" (ok_or_fail (Repo_view.get ctx key)))
  in
  Alcotest.(check bool) "exposed while eligible" true (contains (aliases ()) "hidden_pkg");
  Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text key ];
  Alcotest.(check bool) "aliases still stored" true (col ctx key "aliases" <> None);
  Alcotest.(check bool)
    "not exposed once campaign" false
    (contains (Yojson.Safe.to_string (ok_or_fail (Repo_view.get ctx key))) "hidden_pkg")

let campaign_row_has_no_count () =
  let ctx, key, _ = refreshed_hidden () in
  let id = P.repo_id ctx key in
  Alcotest.(check bool)
    "counted while eligible" true
    (Hashtbl.mem (Docs_query.counts ctx.db) id);
  Db.run ctx.db "UPDATE repos SET campaign = 1 WHERE key = ?" [ Db.text key ];
  Alcotest.(check bool)
    "no count once campaign" false
    (Hashtbl.mem (Docs_query.counts ctx.db) id)

let () =
  run "campaign"
    [
      ("predicate", [ Alcotest.test_case "campaign flag predicate" `Quick predicate ]);
      ( "refresh",
        [
          Alcotest.test_case "unreadable campaign remote" `Quick (fun () ->
              ignore (refresh ()));
        ] );
      ("purge", [ Alcotest.test_case "EC-15 purge on the flag" `Quick purge ]);
      ("import-raw", [ Alcotest.test_case "flag from the cache" `Quick import_raw ]);
      ("render", [ Alcotest.test_case "views and gaps" `Quick render ]);
      ( "packages: turning campaign purges",
        [ Alcotest.test_case "case" `Quick turning_campaign_purges ] );
      ( "packages: repo delete cascades",
        [ Alcotest.test_case "case" `Quick repo_delete_cascades ] );
      ( "packages: no leak in search query-docs get",
        [ Alcotest.test_case "case" `Quick no_leak_in_search_query_docs_get ] );
      ( "aliases: get hides them on a confidential row",
        [ Alcotest.test_case "case" `Quick get_hides_confidential_aliases ] );
      ( "counts: campaign row reports no count",
        [ Alcotest.test_case "case" `Quick campaign_row_has_no_count ] );
      ( "aliases: import-raw campaign clears them",
        [ Alcotest.test_case "case" `Quick import_raw_campaign_clears_aliases ] );
      ( "aliases: write after a concurrent mark",
        [ Alcotest.test_case "case" `Quick write_after_concurrent_mark ] );
      ( "aliases: read side ignores confidential rows",
        [ Alcotest.test_case "case" `Quick read_side_ignores_confidential_aliases ] );
      ( "packages: sub-package alias not resolvable",
        [ Alcotest.test_case "case" `Quick sub_package_alias_not_resolvable ] );
    ]
