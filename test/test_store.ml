(* Resolver (CHECK-7, C-14) and the injected-clock status function (C-12). *)

open Library_index
open Test_support.Support

let resolved ctx ident =
  Result.map (fun (r : Resolve.t) -> r.key) (Resolve.resolve ctx.Ctx.db ident)

let contains s sub = Re.execp (Re.compile (Re.str sub)) s

let resolve () =
  let ctx = fresh_ctx () in
  let check_ok ident expected =
    Alcotest.(check (result string string)) ident (Ok expected) (resolved ctx ident)
  in
  check_ok "github:example-org/acme-mcp" "github:example-org/acme-mcp";
  check_ok "GitHub:Example-Org/Acme-MCP" "github:example-org/acme-mcp";
  check_ok "example-org/acme-mcp" "github:example-org/acme-mcp";
  check_ok "acme/acme-mcp" "gitlab:acme/acme-mcp";
  check_ok "sample-lib" "local:sample-lib";
  check_ok "  sample-lib  " "local:sample-lib";
  check_ok "proof-checker" "whitehat:shared-tools (shared)/proof-checker/";
  (match resolved ctx "acme-mcp" with
  | Ok k -> Alcotest.failf "bare ambiguous name resolved to %s" k
  | Error e ->
      Alcotest.(check bool)
        "lists github key" true
        (contains e "github:example-org/acme-mcp");
      Alcotest.(check bool) "lists gitlab key" true (contains e "gitlab:acme/acme-mcp"));
  (match resolved ctx "no-such-repo" with
  | Ok _ -> Alcotest.fail "unknown resolved"
  | Error e -> Alcotest.(check string) "unknown" "unknown repo 'no-such-repo'" e);
  Alcotest.(check bool) "empty rejected" true (Result.is_error (resolved ctx "   "));
  (* get goes through the same resolver, with the same messages. *)
  match Ops.get ctx (`Assoc [ ("repo", `String "acme-mcp") ]) with
  | Ok _ -> Alcotest.fail "get resolved an ambiguous name"
  | Error e ->
      Alcotest.(check bool)
        "get lists candidates" true
        (contains e "gitlab:acme/acme-mcp")

let at s = Option.get (Status.parse_time s)
let now = at "2026-10-03T12:00:00Z"

let days_ago n =
  Ptime.to_rfc3339 (Option.get (Ptime.sub_span now (Ptime.Span.of_int_s (n * 86400))))

let st ?(archived = false) ?override ?last_commit ?pushed_at () =
  Status.effective ~now ~override ~archived ~last_commit ~pushed_at

let status () =
  let check label expected got = Alcotest.(check string) label expected got in
  check "90 days active" "active" (st ~pushed_at:(days_ago 90) ());
  check "91 days dormant" "dormant" (st ~pushed_at:(days_ago 91) ());
  check "730 days dormant" "dormant" (st ~pushed_at:(days_ago 730) ());
  check "731 days stale" "stale" (st ~pushed_at:(days_ago 731) ());
  check "last_commit preferred" "active"
    (st ~last_commit:(days_ago 1) ~pushed_at:(days_ago 900) ());
  check "empty last_commit falls back" "stale"
    (st ~last_commit:"" ~pushed_at:(days_ago 900) ());
  check "archived wins" "archived" (st ~archived:true ~pushed_at:(days_ago 1) ());
  check "override wins" "active" (st ~archived:true ~override:"active" ());
  check "no date unknown" "unknown" (st ());
  check "unparseable unknown" "unknown" (st ~pushed_at:"yesterday" ());
  check "offset + fraction" "active" (st ~last_commit:"2026-09-30T23:30:00.123+02:00" ());
  check "date only" "dormant" (st ~last_commit:"2026-06-27" ());
  Alcotest.(check int)
    "floor of partial days" 0
    (Status.age_days ~now (at "2026-10-03T00:00:01Z"));
  Alcotest.(check int)
    "future is negative" (-1)
    (Status.age_days ~now (at "2026-10-04T00:00:00Z"))

(* ------------------------------------------------------------ packages (li-store-packages) *)

let package_of db ~repo_id path =
  Option.join
    (Db.query_one db "SELECT package FROM documents WHERE repo_id = ? AND path = ?"
       [ Db.int repo_id; Db.text path ]
       (fun r -> Db.to_string_opt r.(0)))

let package_set_in_all_write_branches () =
  let ctx = empty_ctx () in
  let key = Test_support.Doc_fixture.insert_repo ctx ~owner:"acme" "lib" in
  let repo_id =
    Option.get
      (Option.join
         (Db.query_one ctx.db "SELECT id FROM repos WHERE key = ?"
            [ Db.text key ]
            (fun r -> Db.to_int_opt r.(0))))
  in
  let doc text : Doc_store.doc =
    {
      path = "libs/git/README.md";
      kind = Doc_select.Readme;
      source = Doc_store.Local;
      text;
      blob_sha = None;
    }
  in
  let write ?package text =
    Doc_store.write ctx.db ?package ~repo_id ~now:"2026-12-01T00:00:00Z" (doc text)
  in
  let show = Alcotest.(option string) in
  (* New. *)
  Alcotest.(check bool)
    "new" true
    (write ~package:"alpha" "# Git\n\ntext\n" = Doc_store.New);
  Alcotest.check show "package on a new row" (Some "alpha")
    (package_of ctx.db ~repo_id "libs/git/README.md");
  (* Unchanged text, attribution changes. *)
  Alcotest.(check bool)
    "unchanged" true
    (write ~package:"beta" "# Git\n\ntext\n" = Doc_store.Unchanged);
  Alcotest.check show "package updated on the unchanged branch" (Some "beta")
    (package_of ctx.db ~repo_id "libs/git/README.md");
  (* Unchanged text, attribution removed. *)
  Alcotest.(check bool)
    "unchanged again" true
    (write "# Git\n\ntext\n" = Doc_store.Unchanged);
  Alcotest.check show "package removed on the unchanged branch" None
    (package_of ctx.db ~repo_id "libs/git/README.md");
  (* Changed text. *)
  Alcotest.(check bool)
    "changed" true
    (write ~package:"gamma" "# Git\n\nother\n" = Doc_store.Changed);
  Alcotest.check show "package on a changed row" (Some "gamma")
    (package_of ctx.db ~repo_id "libs/git/README.md");
  Alcotest.(check bool)
    "changed to none" true
    (write "# Git\n\nthird\n" = Doc_store.Changed);
  Alcotest.check show "package cleared on a changed row" None
    (package_of ctx.db ~repo_id "libs/git/README.md")

module P = Test_support.Package_fixture
module F = Test_support.Doc_fixture

let strs = Alcotest.(list string)
let contains_sub s sub = Re.execp (Re.compile (Re.str sub)) s

let octarizer_rows_and_fiche () =
  let ctx, key, _ = P.ctx_with_local () in
  let s = P.refresh ctx in
  Alcotest.check strs "clean" [] s.gaps;
  Alcotest.check strs "packages rows"
    [
      "ocaml bounty_findex libs/findex -";
      "ocaml bounty_git libs/git Git helpers for the octarizer";
      "ocaml bounty_octarizer lib The octarizer";
      "ocaml bounty_octarizer_findex findex Findex for the octarizer";
    ]
    (List.map
       (fun (e, n, d, syn) ->
         Printf.sprintf "%s %s %s %s" e n (Option.value d ~default:"-")
           (Option.value syn ~default:"-"))
       (P.packages ctx key));
  Alcotest.(check bool)
    "no row for the opam-only package" false
    (List.exists (fun (_, n, _, _) -> n = "lonely") (P.packages ctx key));
  Alcotest.(check (option string))
    "package README attributed" (Some "bounty_git")
    (P.doc_package ctx key "libs/git/README.md");
  Alcotest.(check (option string))
    "package doc attributed" (Some "bounty_git")
    (P.doc_package ctx key "libs/git/docs/usage.md");
  Alcotest.(check (option string))
    "the other README keeps its own package" (Some "bounty_octarizer_findex")
    (P.doc_package ctx key "findex/README.md");
  Alcotest.(check (option string))
    "root README has none" None
    (P.doc_package ctx key "README.md");
  let fiche = ".library-index/packages/ocaml/bounty_git.md" in
  Alcotest.(check bool) "fiche document" true (List.mem fiche (P.doc_paths ctx key));
  Alcotest.(check (option string))
    "fiche attributed" (Some "bounty_git") (P.doc_package ctx key fiche);
  Alcotest.check strs "one fiche per package, none for lonely"
    [
      ".library-index/packages/ocaml/bounty_findex.md";
      ".library-index/packages/ocaml/bounty_git.md";
      ".library-index/packages/ocaml/bounty_octarizer.md";
      ".library-index/packages/ocaml/bounty_octarizer_findex.md";
    ]
    (P.fiche_paths ctx key);
  Alcotest.(check bool)
    "fiche is a doc of source local" true
    (List.mem (fiche, "doc", "local") (F.docs ctx key))

let smallest_name_wins () =
  let files =
    [
      ("libs/a/zeta/dune", P.pub_lib "zeta");
      ("libs/a/alpha/dune", P.pub_lib "alpha");
      ("libs/a/README.md", "# A\n");
    ]
  in
  let paths = "README.md" :: List.map fst files in
  let plan = Doc_select.plan ~parsed:(P.parsed files) paths in
  Alcotest.(check (option string))
    "README reached by zeta and alpha" (Some "alpha")
    (List.assoc_opt "libs/a/README.md" plan.attribution);
  (* The same through the store. *)
  let ctx, key, _ =
    P.ctx_with_local ~name:"smallest"
      ~files:(("README.md", "# R\n") :: P.dune_project :: files)
      ()
  in
  ignore (P.refresh ctx);
  Alcotest.(check (option string))
    "stored package" (Some "alpha")
    (P.doc_package ctx key "libs/a/README.md")

let fiche_content_and_unchanged () =
  let ctx, key, _ = P.ctx_with_local () in
  ignore (P.refresh ctx);
  let fiche = ".library-index/packages/ocaml/bounty_octarizer_findex.md" in
  let text = Option.get (P.doc_text ctx key fiche) in
  List.iter
    (fun needle ->
      Alcotest.(check bool) ("fiche mentions " ^ needle) true (contains_sub text needle))
    [
      "bounty_octarizer_findex";
      "Ecosystem: ocaml";
      "Directory: findex";
      "Synopsis: Findex for the octarizer";
      "Executables";
      "octarizer-findex (findex/bin)";
      "Libraries";
      "Documents";
      "findex/README.md";
    ];
  let git =
    Option.get (P.doc_text ctx key ".library-index/packages/ocaml/bounty_git.md")
  in
  Alcotest.(check bool) "libraries listed" true (contains_sub git "bounty_git (libs/git)");
  Alcotest.(check bool)
    "documents listed" true
    (contains_sub git "libs/git/README.md" && contains_sub git "libs/git/docs/usage.md");
  Alcotest.(check bool) "no dependencies" false (contains_sub git "zzdepfoo");
  Alcotest.(check bool) "no timestamp" false (contains_sub git "2026");
  (* A second run changes nothing. *)
  let s = P.refresh ctx in
  Alcotest.(check int) "nothing written" 0 s.written;
  Alcotest.(check bool) "all unchanged" true (s.unchanged > 0)

let fiche_redaction_and_cap () =
  let token = Test_support.Fake_forge.fake_token () in
  (* 150 directories of 100 public libraries of one package: a fiche far over 256 KiB, one
     library named after a token. *)
  let stanza d i =
    Printf.sprintf "(library (name l%03d_%03d) (public_name big.l%03d_%03d))\n" d i d i
  in
  let files =
    ("README.md", "# Big\n\nbig\n")
    :: P.dune_project
    :: ( "libs/token/dune",
         Printf.sprintf "(library (name tok) (public_name big.%s))" token )
    :: List.init 150 (fun d ->
        ( Printf.sprintf "libs/d%03d/dune" d,
          String.concat "" (List.init 100 (fun i -> stanza d i)) ))
  in
  let ctx, key, _ = P.ctx_with_local ~name:"big" ~files () in
  ignore (P.refresh ctx);
  let fiche = ".library-index/packages/ocaml/big.md" in
  let text = Option.get (P.doc_text ctx key fiche) in
  Alcotest.(check bool) "capped at 256 KiB" true (String.length text <= Doc_store.file_cap);
  Alcotest.(check bool) "cut marker" true (contains_sub text "[document cut at 256 KiB");
  Alcotest.(check bool) "no token stored" false (contains_sub text token);
  (* The token itself, on a small fiche. *)
  let small =
    Doc_select.plan
      ~parsed:
        (P.parsed
           [ ("t/dune", Printf.sprintf "(library (name tok) (public_name pk.%s))" token) ])
      [ "t/dune" ]
  in
  let _, raw = List.hd small.fiches in
  Alcotest.(check bool) "the raw fiche carries the token" true (contains_sub raw token);
  Alcotest.(check bool)
    "prepare redacts it" false
    (contains_sub (Doc_store.prepare raw) token)

let max_files_order () =
  let root_docs = List.init 190 (fun i -> Printf.sprintf "docs/d%03d.md" i) in
  let pkgs = List.init 5 (fun i -> Printf.sprintf "libs/p%d" i) in
  let files =
    List.map (fun d -> (d ^ "/dune", P.pub_lib (Filename.basename d))) pkgs
    @ List.map (fun d -> (d ^ "/README.md", "# P\n")) pkgs
    @ List.map (fun d -> (d ^ "/docs/a.md", "## A\n")) pkgs
  in
  let paths = ("README.md" :: root_docs) @ List.map fst files in
  let plan = Doc_select.plan ~parsed:(P.parsed files) paths in
  let names = List.map fst plan.files in
  Alcotest.(check int) "200 files" 200 (List.length names);
  Alcotest.(check string) "root README first" "README.md" (List.hd names);
  Alcotest.(check string) "root docs next" "docs/d000.md" (List.nth names 1);
  let tail = List.filteri (fun i _ -> i >= 191) names in
  Alcotest.check strs "package READMEs, then fiches; package docs cut"
    (List.map (fun d -> d ^ "/README.md") pkgs
    @ List.map
        (fun i -> Printf.sprintf ".library-index/packages/ocaml/p%d.md" i)
        [ 0; 1; 2; 3 ])
    tail;
  Alcotest.(check int) "packages complete" 5 (List.length plan.packages);
  Alcotest.(check int) "only retained fiches have a text" 4 (List.length plan.fiches);
  (* The rows are written whatever the truncation. *)
  let all_files =
    ("README.md", "# R\n") :: P.dune_project
    :: List.map (fun p -> (p, "## D\n")) root_docs
    @ files
  in
  let ctx, key, _ = P.ctx_with_local ~name:"capped" ~files:all_files () in
  ignore (P.refresh ctx);
  Alcotest.(check int) "5 packages rows" 5 (List.length (P.packages ctx key));
  Alcotest.(check int) "4 fiches stored" 4 (List.length (P.fiche_paths ctx key))

let fiche_path_sanitizing () =
  let package_json name dir =
    (dir ^ "/package.json", Printf.sprintf {|{"name":"%s","main":"i.js"}|} name)
  in
  let files =
    [ package_json "a b/c" "x"; package_json "a_b/c" "y"; package_json "a b_c" "z" ]
  in
  let paths =
    ".library-index/x.md" :: ".library-index/packages/js/a_b_c.md" :: List.map fst files
  in
  let plan = Doc_select.plan ~parsed:(P.parsed files) paths in
  let names = List.map fst plan.files in
  Alcotest.(check bool)
    "tracked .library-index files never selected" false
    (List.mem ".library-index/x.md" names);
  Alcotest.check strs "a b/c becomes a_b_c.md, collisions numbered"
    [
      ".library-index/packages/js/a_b_c.md";
      ".library-index/packages/js/a_b_c_2.md";
      ".library-index/packages/js/a_b_c_3.md";
    ]
    (List.sort compare names);
  Alcotest.check strs "the original name stays in the packages"
    [ "a b/c"; "a b_c"; "a_b/c" ]
    (List.sort compare (List.map (fun (p : Doc_select.package) -> p.name) plan.packages))

let removed_package_cleanup () =
  let ctx, key, dir = P.ctx_with_local () in
  ignore (P.refresh ctx);
  Alcotest.(check bool)
    "bounty_git before" true
    (List.exists (fun (_, n, _, _) -> n = "bounty_git") (P.packages ctx key));
  (* The package disappears from the manifests. *)
  Sys.remove (Filename.concat dir "libs/git/dune");
  F.git_add dir;
  ignore (P.refresh ctx);
  Alcotest.(check bool)
    "row gone" false
    (List.exists (fun (_, n, _, _) -> n = "bounty_git") (P.packages ctx key));
  Alcotest.(check bool)
    "fiche gone" false
    (List.mem ".library-index/packages/ocaml/bounty_git.md" (P.doc_paths ctx key));
  Alcotest.(check bool)
    "its README is no longer a package document" false
    (List.mem "libs/git/README.md" (P.doc_paths ctx key));
  Alcotest.(check bool)
    "the other packages stay" true
    (List.mem "findex/README.md" (P.doc_paths ctx key))

let repository_without_sub_packages () =
  let files =
    [ ("README.md", "# Plain\n\nplain\n"); ("docs/guide.md", "## Guide\n\ng\n") ]
  in
  let ctx, key, _ = P.ctx_with_local ~name:"plain" ~files () in
  ignore (P.refresh ctx);
  Alcotest.(check (list (pair string string)))
    "documents as before"
    [ ("README.md", "readme"); ("docs/guide.md", "doc") ]
    (List.map (fun (p, k, _) -> (p, k)) (F.docs ctx key));
  Alcotest.(check int) "no packages row" 0 (List.length (P.packages ctx key));
  Alcotest.(check int)
    "no package attribution" 0
    (P.count ctx "SELECT count(*) FROM documents WHERE package IS NOT NULL" [])

let () =
  run "store"
    [
      ( "resolve",
        [ Alcotest.test_case "key, owner/name, bare name, ambiguity" `Quick resolve ] );
      ("status", [ Alcotest.test_case "injected clock thresholds" `Quick status ]);
      ( "packages: package set in all write branches",
        [ Alcotest.test_case "write" `Quick package_set_in_all_write_branches ] );
      ( "packages: octarizer rows and fiche",
        [ Alcotest.test_case "case" `Quick octarizer_rows_and_fiche ] );
      ( "packages: smallest name wins",
        [ Alcotest.test_case "case" `Quick smallest_name_wins ] );
      ( "packages: fiche content and unchanged",
        [ Alcotest.test_case "case" `Quick fiche_content_and_unchanged ] );
      ( "packages: fiche redaction and cap",
        [ Alcotest.test_case "case" `Quick fiche_redaction_and_cap ] );
      ("packages: max_files order", [ Alcotest.test_case "case" `Quick max_files_order ]);
      ( "packages: fiche path sanitizing",
        [ Alcotest.test_case "case" `Quick fiche_path_sanitizing ] );
      ( "packages: removed package cleanup",
        [ Alcotest.test_case "case" `Quick removed_package_cleanup ] );
      ( "packages: repository without sub-packages unchanged",
        [ Alcotest.test_case "case" `Quick repository_without_sub_packages ] );
    ]
