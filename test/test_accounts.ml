(* Forge accounts (spec: forge accounts): an optional GitHub login on [[source]] and
   [[repo]] entries (and a per-forge default) makes library-index read those repositories
   as that account. The token comes from `gh auth token --user <login>` at run time, is
   cached per run and reaches only the environment of the one gh call that needs it.
   - config: parsing, validation (login syntax, GitHub only), the guard's names.
   - identity: precedence repo > source (file order) > default > none.
   - proc: the real runner's [?env] reaches the child only.
   - refresh: tokens per call (listing, detail, registered repo, documents), cached once,
     never in any stored file or result; no account = today's calls, environment untouched;
     a missing token is a clear gap and never falls back to another account.
   - register: the optional account argument, validated, stored as a login, used by the
     probe and the fetch. Every name and token is fictional. *)

open Library_index
open Test_support.Support
module F = Test_support.Doc_fixture
module Fake_forge = Test_support.Fake_forge

let contains s sub = Re.execp (Re.compile (Re.str sub)) s

(* Token-shaped strings assembled at run time, so no literal token sits in the source. *)
let token tag = "gh" ^ "o_" ^ tag ^ String.make 40 'x'
let parse toml = ok_or_fail (Config.of_string toml)

let parse_error label toml expected =
  match Config.of_string toml with
  | Ok _ -> Alcotest.failf "%s: accepted" label
  | Error e -> Alcotest.(check bool) (label ^ ": " ^ e) true (contains e expected)

(* ------------------------------------------------------------ config *)

let config_parse () =
  let c =
    parse
      {|[accounts]
github = "dflt-acct"

[[source]]
kind = "github-org"
name = "acme-private"
account = "work-acct"

[[repo]]
target = "https://github.com/solo-dev/tool"
account = "other-acct"
|}
  in
  Alcotest.(check (option string)) "default" (Some "dflt-acct") c.accounts.github;
  Alcotest.(check (option string)) "source" (Some "work-acct") (List.hd c.sources).account;
  Alcotest.(check (option string)) "repo" (Some "other-acct") (List.hd c.repos).account;
  let c0 = parse "[[source]]\nkind = \"github-org\"\nname = \"x\"\n" in
  Alcotest.(check (option string)) "optional" None (List.hd c0.sources).account;
  Alcotest.(check (option string)) "no default" None c0.accounts.github;
  List.iter
    (fun bad ->
      parse_error ("login " ^ bad)
        (Printf.sprintf "[[source]]\nkind = \"github-org\"\nname = \"x\"\naccount = %S\n"
           bad)
        "invalid account login")
    [ "-flag"; "a b"; ""; "x/y"; String.make 40 'a'; "a;b" ];
  parse_error "gitlab source"
    "[[source]]\nkind = \"gitlab-group\"\nname = \"g\"\naccount = \"a\"\n"
    "GitHub sources only";
  parse_error "local-root"
    "[[source]]\nkind = \"local-root\"\nname = \"/tmp/x\"\naccount = \"a\"\n"
    "GitHub sources only";
  parse_error "gitlab repo"
    "[[repo]]\ntarget = \"https://gitlab.com/g/p\"\naccount = \"a\"\n"
    "GitHub repositories only";
  parse_error "local repo" "[[repo]]\ntarget = \"/tmp/checkout\"\naccount = \"a\"\n"
    "GitHub repositories only";
  parse_error "local target even with a github key"
    "[[repo]]\ntarget = \"/tmp/checkout\"\nkey = \"github:o/r\"\naccount = \"a\"\n"
    "GitHub repositories only";
  parse_error "github target, gitlab key"
    "[[repo]]\n\
     target = \"https://github.com/o/r\"\n\
     key = \"gitlab:o/r\"\n\
     account = \"a\"\n"
    "GitHub repositories only";
  parse_error "accounts table key" "[accounts]\ngitlab = \"a\"\n" "unknown key 'gitlab'";
  parse_error "accounts type" "[accounts]\ngithub = 3\n" "expected a string";
  (* The logins join the guard's names: they must not appear in published files. *)
  let names = Config.names c in
  List.iter
    (fun n -> Alcotest.(check bool) ("names has " ^ n) true (List.mem n names))
    [ "dflt-acct"; "work-acct"; "other-acct" ]

(* ------------------------------------------------------------ identity *)

let row ?(host = "github") ?(sources = []) key owner =
  `Assoc
    [
      ("key", `String key);
      ("host", `String host);
      ("owner", `String owner);
      ("sources", `List (List.map (fun s -> `String s) sources));
    ]

let precedence () =
  let c =
    parse
      {|[[source]]
kind = "github-org"
name = "Acme-Private"
account = "org-acct"

[[source]]
kind = "github-collab"
name = "buddy"
account = "collab-acct"

[[source]]
kind = "github-affiliation"
account = "aff-acct"

[[source]]
kind = "github-user"
name = "me"

[[source]]
kind = "gitlab-group"
name = "grp"

[[repo]]
target = "https://github.com/acme-private/special"
account = "repo-acct"
|}
  in
  let id = Identity.of_config c in
  let acct r = Identity.account_for_row id r in
  let o = Alcotest.(option string) in
  Alcotest.check o "repo entry wins over its source" (Some "repo-acct")
    (acct
       (row ~sources:[ "gh-org:Acme-Private" ] "github:acme-private/special"
          "acme-private"));
  Alcotest.check o "source label" (Some "org-acct")
    (acct
       (row ~sources:[ "gh-org:Acme-Private" ] "github:acme-private/lib" "acme-private"));
  Alcotest.check o "collab label by owner" (Some "collab-acct")
    (acct (row ~sources:[ "gh-collab" ] "github:buddy/x" "buddy"));
  Alcotest.check o "collab of another owner" None
    (acct (row ~sources:[ "gh-collab" ] "github:stranger/x" "stranger"));
  Alcotest.check o "source file order decides between two sources" (Some "org-acct")
    (acct
       (row
          ~sources:[ "gh-affiliation"; "gh-org:Acme-Private" ]
          "github:acme-private/lib" "acme-private"));
  Alcotest.check o "source without account: none" None
    (acct (row ~sources:[ "gh-user" ] "github:me/x" "me"));
  Alcotest.check o "no source at all: none" None (acct (row "github:x/y" "x"));
  Alcotest.check o "gitlab row never" None
    (acct (row ~host:"gitlab" ~sources:[ "gl-group:grp" ] "gitlab:grp/p" "grp"));
  Alcotest.check o "local row never" None (acct (row ~host:"local" "local:d" "(local)"));
  Alcotest.check o "listing account of a label" (Some "org-acct")
    (Identity.account_of_label id "gh-org:acme-private");
  Alcotest.check o "key: registration" (Some "repo-acct")
    (Identity.account_for_key id "github:Acme-Private/Special");
  (* The default fills in only where nothing binds an account. *)
  let id = Identity.of_config { c with accounts = { github = Some "dflt-acct" } } in
  let acct r = Identity.account_for_row id r in
  Alcotest.check o "default for an unbound source" (Some "dflt-acct")
    (acct (row ~sources:[ "gh-user" ] "github:me/x" "me"));
  Alcotest.check o "default for an unlisted row" (Some "dflt-acct")
    (acct (row "github:x/y" "x"));
  Alcotest.check o "source beats the default" (Some "org-acct")
    (acct
       (row ~sources:[ "gh-org:acme-private" ] "github:acme-private/lib" "acme-private"));
  Alcotest.check o "default never on gitlab" None
    (acct (row ~host:"gitlab" "gitlab:g/p" "g"));
  Alcotest.check o "default for a key" (Some "dflt-acct")
    (Identity.account_for_key id "github:x/y");
  Alcotest.check o "no key account on gitlab" None
    (Identity.account_for_key id "gitlab:g/p")

(* ------------------------------------------------------------ proc *)

let proc_env () =
  let out ?env argv =
    match Proc.run ?env ~timeout:5. argv with
    | Ok s -> String.trim s
    | Error f -> Alcotest.failf "failed: %s" (Proc.describe f)
  in
  let sh = [| "sh"; "-c"; "printf %s \"$LI_TEST_VAR\"" |] in
  Alcotest.(check string) "unset by default" "" (out sh);
  Alcotest.(check string)
    "override reaches the child" "v1"
    (out ~env:[ ("LI_TEST_VAR", "v1") ] sh);
  Alcotest.(check string) "and only that child" "" (out sh);
  Unix.putenv "LI_TEST_VAR" "ambient";
  Alcotest.(check string) "no override: inherited unchanged" "ambient" (out sh);
  Alcotest.(check string) "override replaces" "v2" (out ~env:[ ("LI_TEST_VAR", "v2") ] sh);
  let probe = [| "sh"; "-c"; "printf %s \"${LI_TEST_VAR-unset}\"" |] in
  Alcotest.(check string)
    "empty value removes the variable" "unset"
    (out ~env:[ ("LI_TEST_VAR", "") ] probe);
  Alcotest.(check bool)
    "enterprise tokens are neutralised too" true
    (List.for_all
       (fun v -> List.mem_assoc v Account.token_env)
       [ "GH_TOKEN"; "GITHUB_TOKEN"; "GH_ENTERPRISE_TOKEN"; "GITHUB_ENTERPRISE_TOKEN" ]);
  Alcotest.(check string)
    "anonymous description" "no token for the configured account"
    (Proc.describe_anon (`No_token "zed"));
  Alcotest.(check string)
    "describe" "no token for account zed"
    (Proc.describe (`No_token "zed"));
  Alcotest.(check bool)
    "login syntax" true
    (Account.valid "a" && Account.valid "A-b_1"
    && (not (Account.valid ""))
    && (not (Account.valid "-a"))
    && not (Account.valid "a b"))

(* ------------------------------------------------------------ helpers *)

let ctx_with toml =
  let base = empty_ctx () in
  let config = parse toml in
  { base with config; identity = Identity.of_config config }

let write_config (ctx : Ctx.t) toml =
  let oc = open_out_bin (Filename.concat ctx.data_dir Config.file_name) in
  output_string oc toml;
  close_out oc

(* Every file of the data directory (database, WAL, exports, sources.toml). *)
let leaks (ctx : Ctx.t) needles =
  let dirs = List.sort_uniq compare [ ctx.data_dir; ctx.export_dir ] in
  List.concat_map
    (fun d ->
      Array.to_list (Sys.readdir d)
      |> List.filter_map (fun f ->
          let p = Filename.concat d f in
          if Sys.is_directory p then None
          else
            let s = read_file p in
            if List.exists (contains s) needles then Some p else None))
    dirs

let api_calls forge =
  List.filter
    (fun (a, _) -> match Array.to_list a with "gh" :: "auth" :: _ -> false | _ -> true)
    (Fake_forge.calls_with_env forge)
  |> List.filter (fun ((a : string array), _) -> a.(0) = "gh")

let auth_calls forge =
  List.filter
    (fun (a : string array) -> Array.length a > 2 && a.(0) = "gh" && a.(1) = "auth")
    (Fake_forge.calls forge)

let tok env = List.assoc_opt "GH_TOKEN" env

let private_forge ~w ~o =
  let forge = Fake_forge.create () in
  Fake_forge.account forge "work-acct" w;
  Fake_forge.account forge "other-acct" o;
  let org = "acme-private" and solo = "solo-dev/tool" in
  Fake_forge.json forge ("orgs/" ^ org) (`Assoc [ ("login", `String org) ]);
  Fake_forge.json forge
    ("orgs/" ^ org ^ "/repos?type=all&per_page=100")
    (`List [ Fake_forge.gh_repo (org ^ "/lib") ]);
  Fake_forge.json forge ("repos/" ^ solo) (Fake_forge.gh_repo solo);
  Fake_forge.json forge ("repos/" ^ org ^ "/lib") (Fake_forge.gh_repo (org ^ "/lib"));
  Fake_forge.ok forge ("repos/" ^ org ^ "/lib/readme") "# lib\n\nA private library.\n";
  Fake_forge.ok forge ("repos/" ^ solo ^ "/readme") "# tool\n\nAnother one.\n";
  (* Private: only the right account sees them. *)
  Fake_forge.gate forge ("orgs/" ^ org) w;
  Fake_forge.gate forge ("orgs/" ^ org ^ "/repos?type=all&per_page=100") w;
  Fake_forge.gate forge ("repos/" ^ org ^ "/lib") w;
  Fake_forge.gate forge ("repos/" ^ org ^ "/lib/readme") w;
  Fake_forge.gate forge ("repos/" ^ solo) o;
  Fake_forge.gate forge ("repos/" ^ solo ^ "/readme") o;
  forge

(* A registered repository's stub row, as registration leaves it before any fetch. *)
let stub (ctx : Ctx.t) full_name =
  let owner, name =
    match String.split_on_char '/' full_name with [ o; n ] -> (o, n) | _ -> ("", "")
  in
  Db.run ctx.db
    "INSERT INTO repos(key, host, owner, name, full_name, url, created_by_registration) \
     VALUES (?, 'github', ?, ?, ?, ?, 1)"
    [
      Db.text ("github:" ^ full_name);
      Db.text owner;
      Db.text name;
      Db.text full_name;
      Db.text ("https://github.com/" ^ full_name);
    ]

let two_accounts_toml =
  {|[[source]]
kind = "github-org"
name = "acme-private"
account = "work-acct"

[[repo]]
target = "https://github.com/solo-dev/tool"
key = "github:solo-dev/tool"
account = "other-acct"
|}

(* ------------------------------------------------------------ refresh *)

let refresh_tokens () =
  let w = token "W" and o = token "O" in
  let ctx = ctx_with two_accounts_toml in
  stub ctx "solo-dev/tool";
  let forge = private_forge ~w ~o in
  let env = { (Fake_forge.env forge) with workers = 4 } in
  let s =
    ok_or_fail (Refresh.run ctx env ~dev_root:(Some Fake_forge.no_dev_root) ~full:false)
  in
  let calls = api_calls forge in
  Alcotest.(check bool) "forge was called" true (List.length calls >= 4);
  (* Every call was bound to one of the two accounts: none ran as the ambient one. *)
  List.iter
    (fun ((a : string array), env) ->
      Alcotest.(check bool)
        ("bound: " ^ Fake_forge.key_of a)
        true
        (tok env = Some w || tok env = Some o))
    calls;
  let for_prefix p =
    List.filter_map
      (fun ((a : string array), env) ->
        if String.starts_with ~prefix:p (Fake_forge.key_of a) then Some (tok env)
        else None)
      calls
  in
  List.iter
    (fun p ->
      let l = for_prefix p in
      Alcotest.(check bool) (p ^ ": called") true (l <> []);
      Alcotest.(check bool)
        (p ^ ": source account") true
        (List.for_all (( = ) (Some w)) l))
    [ "orgs/acme-private"; "repos/acme-private/lib" ];
  let l = for_prefix "repos/solo-dev/tool" in
  Alcotest.(check bool) "registered repo called" true (l <> []);
  Alcotest.(check bool) "repo account" true (List.for_all (( = ) (Some o)) l);
  (* The tokens were fetched once each for the whole run, whatever the call count. *)
  let auth = List.map (fun a -> a.(4)) (auth_calls forge) |> List.sort compare in
  Alcotest.(check (list string))
    "one token fetch per account" [ "other-acct"; "work-acct" ] auth;
  List.iter
    (fun (a, env) ->
      if Array.length a > 2 && a.(1) = "auth" then
        Alcotest.(check bool)
          "ambient token blanked for the token command" true
          (List.assoc_opt "GH_TOKEN" env = Some ""))
    (Fake_forge.calls_with_env forge);
  Alcotest.(check bool) "complete" true s.complete;
  (* The listed repository was indexed, with its README. *)
  Alcotest.(check bool)
    "private repo indexed" true
    (Db.query_one ctx.db "SELECT 1 FROM repos WHERE key = 'github:acme-private/lib'" []
       (fun _ -> ())
    <> None);
  (* No token anywhere: results, gaps, the database, the data directory. *)
  let shown =
    Yojson.Safe.to_string (Refresh.summary_json s)
    ^ String.concat "\n" s.gaps
    ^ String.concat "\n" (Refresh.summary_lines s)
  in
  Alcotest.(check bool)
    "no token in the summary" false
    (contains shown w || contains shown o);
  Alcotest.(check (list string)) "no token on disk" [] (leaks ctx [ w; o ])

let refresh_one_account () =
  let w = token "W" and o = token "O" in
  let ctx = ctx_with two_accounts_toml in
  stub ctx "solo-dev/tool";
  let forge = private_forge ~w ~o in
  let env = Fake_forge.env forge in
  ignore
    (ok_or_fail (Refresh.run ctx env ~dev_root:(Some Fake_forge.no_dev_root) ~full:false));
  Fake_forge.reset_log forge;
  let r =
    ok_or_fail (Repo_refresh.refresh_one ctx env ~full:true "github:solo-dev/tool")
  in
  Alcotest.(check bool) "refresh --repo complete" true r.complete;
  let calls = api_calls forge in
  Alcotest.(check bool) "called" true (calls <> []);
  Alcotest.(check bool)
    "all as the repo's account" true
    (List.for_all (fun (_, env) -> tok env = Some o) calls);
  Fake_forge.reset_log forge;
  let r =
    ok_or_fail (Repo_refresh.refresh_one ctx env ~full:true "github:acme-private/lib")
  in
  Alcotest.(check bool)
    ("source-listed repo complete: " ^ String.concat "; " r.gaps)
    true r.complete;
  Alcotest.(check bool)
    "all as the source's account" true
    (List.for_all (fun (_, env) -> tok env = Some w) (api_calls forge));
  Alcotest.(check string)
    "report has no token" ""
    (if contains (Yojson.Safe.to_string r.json) w then "leak" else "")

let no_account_unchanged () =
  (* The synthetic configuration binds no account: today's behaviour exactly. *)
  let ctx = empty_ctx () in
  let forge = Fake_forge.quiet () in
  ignore
    (ok_or_fail
       (Refresh.run ctx (Fake_forge.env forge) ~dev_root:(Some Fake_forge.no_dev_root)
          ~full:false));
  let calls = Fake_forge.calls_with_env forge in
  Alcotest.(check bool) "calls made" true (calls <> []);
  Alcotest.(check bool)
    "no environment override anywhere" true
    (List.for_all (fun (_, env) -> env = []) calls);
  Alcotest.(check int) "no token command" 0 (List.length (auth_calls forge))

let default_account () =
  let d = token "D" in
  let ctx =
    ctx_with
      "[accounts]\n\
       github = \"dflt-acct\"\n\n\
       [[repo]]\n\
       target = \"https://github.com/solo-dev/tool\"\n\
       key = \"github:solo-dev/tool\"\n"
  in
  stub ctx "solo-dev/tool";
  let forge = Fake_forge.create () in
  Fake_forge.account forge "dflt-acct" d;
  Fake_forge.json forge "repos/solo-dev/tool" (Fake_forge.gh_repo "solo-dev/tool");
  Fake_forge.gate forge "repos/solo-dev/tool" d;
  ignore
    (ok_or_fail
       (Refresh.run ctx (Fake_forge.env forge) ~dev_root:(Some Fake_forge.no_dev_root)
          ~full:false));
  let l = Fake_forge.tokens_for forge "repos/solo-dev/tool" in
  Alcotest.(check bool) "called" true (l <> []);
  Alcotest.(check bool) "as the default account" true (List.for_all (( = ) (Some d)) l)

let missing_token () =
  let o = token "O" in
  let ctx = ctx_with two_accounts_toml in
  stub ctx "solo-dev/tool";
  (* work-acct has no token (not logged in); other-acct has one. *)
  let forge = private_forge ~w:(token "W") ~o in
  Hashtbl.remove forge.logins "work-acct";
  let s =
    ok_or_fail
      (Refresh.run ctx (Fake_forge.env forge) ~dev_root:(Some Fake_forge.no_dev_root)
         ~full:false)
  in
  Alcotest.(check bool) "run is partial" false s.complete;
  Alcotest.(check bool)
    "clear gap" true
    (List.exists (fun g -> contains g "no token for account work-acct") s.failures);
  (* Nothing for the source ran: no fallback to the other account, nor to the ambient
     one. *)
  List.iter
    (fun ((a : string array), env) ->
      let k = Fake_forge.key_of a in
      if
        String.starts_with ~prefix:"orgs/acme-private" k
        || String.starts_with ~prefix:"repos/acme-private" k
      then Alcotest.failf "ran %s as %s" k (Option.value (tok env) ~default:"ambient"))
    (api_calls forge);
  Alcotest.(check bool)
    "other account still served" true
    (List.exists
       (fun ((a : string array), env) ->
         Fake_forge.key_of a = "repos/solo-dev/tool" && tok env = Some o)
       (api_calls forge));
  Alcotest.(check int)
    "failed token fetched once" 1
    (List.length (List.filter (fun a -> a.(4) = "work-acct") (auth_calls forge)));
  Alcotest.(check (list string)) "no token on disk" [] (leaks ctx [ o ])

(* ------------------------------------------------------------ register *)

let widget_forge ~d ~p =
  let forge = Fake_forge.create () in
  Fake_forge.account forge "dflt-acct" d;
  Fake_forge.account forge "pico-acct" p;
  let fn = "outside-dev/widget-lib" in
  Fake_forge.json forge ("repos/" ^ fn) (Fake_forge.gh_repo fn);
  Fake_forge.ok forge ("repos/" ^ fn ^ "/readme") "# widget-lib\n\nWidgets.\n";
  Fake_forge.json forge (F.tree_path fn) (F.gh_tree [ ("README.md", "r1") ]);
  Fake_forge.ok forge (F.file_path fn "README.md") "# widget-lib\n\nWidgets.\n";
  (forge, fn)

let register_account () =
  let d = token "D" and p = token "P" in
  let ctx = empty_ctx () in
  write_config ctx "[accounts]\ngithub = \"dflt-acct\"\n";
  let forge, fn = widget_forge ~d ~p in
  let env = F.mixed_env forge in
  let text () = read_file (Filename.concat ctx.data_dir Config.file_name) in
  let before = text () in
  let reg args = Ops.register_repo ctx env (`Assoc args) in
  (* Validated as a login, before anything is written; GitHub only. *)
  List.iter
    (fun bad ->
      match
        reg [ ("target", `String ("https://github.com/" ^ fn)); ("account", `String bad) ]
      with
      | Error e ->
          Alcotest.(check bool) ("refused " ^ bad) true (contains e "account");
          Alcotest.(check bool) "value not echoed" false (bad <> "" && contains e bad)
      | Ok _ -> Alcotest.failf "accepted %s" bad)
    [ "-x"; "a b"; p; "" ];
  (match
     reg
       [ ("target", `String "https://gitlab.com/g/p"); ("account", `String "pico-acct") ]
   with
  | Error e -> Alcotest.(check bool) "gitlab refused" true (contains e "GitHub")
  | Ok _ -> Alcotest.fail "account on a GitLab repository accepted");
  Alcotest.(check string) "nothing written by a refusal" before (text ());
  Alcotest.(check int) "no forge call by a refusal" 0 (List.length (api_calls forge));
  let o =
    match
      reg
        [
          ("target", `String ("https://github.com/" ^ fn));
          ("account", `String "pico-acct");
        ]
    with
    | Ok o -> o
    | Error e -> Alcotest.failf "register: %s" e
  in
  Alcotest.(check bool) "complete" true o.complete;
  Alcotest.(check bool) "login stored" true (contains (text ()) "account = \"pico-acct\"");
  let calls = api_calls forge in
  Alcotest.(check bool) "probe and fetch made" true (List.length calls >= 3);
  Alcotest.(check bool)
    "every call as the given account, never the default" true
    (List.for_all (fun (_, env) -> tok env = Some p) calls);
  let shown = Yojson.Safe.to_string o.json ^ String.concat "\n" o.gaps in
  Alcotest.(check bool)
    "no token in the result" false
    (contains shown p || contains shown d);
  Alcotest.(check (list string)) "no token on disk" [] (leaks ctx [ p; d ]);
  (* An update that leaves the account out keeps it; a refresh as that account. *)
  Fake_forge.reset_log forge;
  let o2 =
    ok_or_fail
      (reg [ ("target", `String ("https://github.com/" ^ fn)); ("notes", `String "n") ])
  in
  Alcotest.(check bool) "update complete" true o2.complete;
  Alcotest.(check int)
    "still one entry" 1
    (List.length (Re.all (Re.compile (Re.str "[[repo]]")) (text ())));
  Alcotest.(check bool) "account kept" true (contains (text ()) "account = \"pico-acct\"");
  Alcotest.(check bool)
    "still as that account" true
    (api_calls forge <> []
    && List.for_all (fun (_, env) -> tok env = Some p) (api_calls forge));
  (* list-sources shows the login, nothing else. *)
  let ls = ok_or_fail (Ops.list_sources ctx (`Assoc [])) in
  Alcotest.(check bool)
    "list-sources shows the login" true
    (contains (Yojson.Safe.to_string ls) "pico-acct")

let register_without_account () =
  let d = token "D" and p = token "P" in
  let ctx = empty_ctx () in
  write_config ctx "[accounts]\ngithub = \"dflt-acct\"\n";
  let forge, fn = widget_forge ~d ~p in
  let env = F.mixed_env forge in
  ignore
    (ok_or_fail
       (Ops.register_repo ctx env
          (`Assoc [ ("target", `String ("https://github.com/" ^ fn)) ])));
  let calls = api_calls forge in
  Alcotest.(check bool) "calls made" true (calls <> []);
  Alcotest.(check bool)
    "the default account, probe included" true
    (List.for_all (fun (_, env) -> tok env = Some d) calls);
  Alcotest.(check bool)
    "no account written for a default" false
    (contains
       (read_file (Filename.concat ctx.data_dir Config.file_name))
       "account = \"pico");
  (* Without any account configured: the ambient account, environment untouched. *)
  let ctx = empty_ctx () in
  let forge, fn = widget_forge ~d ~p in
  ignore
    (ok_or_fail
       (Ops.register_repo ctx (F.mixed_env forge)
          (`Assoc [ ("target", `String ("https://github.com/" ^ fn)) ])));
  Alcotest.(check bool)
    "ambient" true
    (List.for_all (fun (_, env) -> env = []) (Fake_forge.calls_with_env forge))

let register_source_account () =
  let w = token "W" in
  let ctx = empty_ctx () in
  write_config ctx "";
  let forge = private_forge ~w ~o:(token "O") in
  let env = F.mixed_env forge in
  (match
     Ops.register_source ctx env
       (`Assoc
          [
            ("kind", `String "gitlab-group");
            ("name", `String "g");
            ("account", `String "work-acct");
          ])
   with
  | Error e -> Alcotest.(check bool) "gitlab source refused" true (contains e "GitHub")
  | Ok _ -> Alcotest.fail "account on a GitLab source accepted");
  (match
     Ops.register_source ctx env
       (`Assoc
          [
            ("kind", `String "github-org");
            ("name", `String "acme-private");
            ("account", `String "-bad");
          ])
   with
  | Error e -> Alcotest.(check bool) "bad login refused" true (contains e "account")
  | Ok _ -> Alcotest.fail "bad login accepted");
  Alcotest.(check int) "refusals ran nothing" 0 (List.length (api_calls forge));
  let o =
    ok_or_fail
      (Ops.register_source ctx env
         (`Assoc
            [
              ("kind", `String "github-org");
              ("name", `String "acme-private");
              ("account", `String "work-acct");
            ]))
  in
  Alcotest.(check bool) "complete" true o.complete;
  let text = read_file (Filename.concat ctx.data_dir Config.file_name) in
  Alcotest.(check bool) "login stored" true (contains text "account = \"work-acct\"");
  let calls = api_calls forge in
  Alcotest.(check bool) "listing and fetch ran" true (List.length calls >= 3);
  Alcotest.(check bool)
    "all as the source's account" true
    (List.for_all (fun (_, env) -> tok env = Some w) calls);
  Alcotest.(check bool)
    "no token in the result" false
    (contains (Yojson.Safe.to_string o.json) w);
  Alcotest.(check (list string)) "no token on disk" [] (leaks ctx [ w ])

(* ------------------------------------------------------------ local checkouts *)

let local_docs_toml extra =
  extra
  ^ {|
[[repo]]
target = "https://github.com/solo-dev/tool"
key = "github:solo-dev/tool"
|}

(* A bound repository with a real local checkout reads its documents from it, with its git
   calls untouched: no environment override, no gap. *)
let local_checkout () =
  let run label toml =
    let ctx = ctx_with toml in
    stub ctx "solo-dev/tool";
    let dir = Filename.concat (temp_dir ()) "tool" in
    F.git_checkout dir [ ("README.md", "# tool\n\nLocal copy of the tool.\n") ];
    Db.run ctx.db
      "UPDATE repos SET registered = 1, local_paths = ? WHERE key = \
       'github:solo-dev/tool'"
      [ Db.text (Yojson.Safe.to_string (`List [ `String dir ])) ];
    let forge = Fake_forge.create () in
    Fake_forge.account forge "work-acct" (token "W");
    Fake_forge.account forge "dflt-acct" (token "D");
    Fake_forge.account forge "other-acct" (token "O");
    Fake_forge.json forge "repos/solo-dev/tool" (Fake_forge.gh_repo "solo-dev/tool");
    let env = F.mixed_env forge in
    let r =
      ok_or_fail (Repo_refresh.refresh_one ctx env ~full:true "github:solo-dev/tool")
    in
    Alcotest.(check (list string)) (label ^ ": no gap") [] r.gaps;
    (* The refresh above rewrote the row from the forge; point it at the checkout again
       (a full refresh does so from the local-root scan) and ingest as it does. *)
    Db.run ctx.db
      "UPDATE repos SET registered = 1, local_paths = ? WHERE key = \
       'github:solo-dev/tool'"
      [ Db.text (Yojson.Safe.to_string (`List [ `String dir ])) ];
    let call = Repo_refresh.call env (Repo_refresh.limiter ()) in
    let docs =
      Doc_refresh.run ctx.db ~id:ctx.identity ~call ~now:(ctx.now ()) ~full:true
        ~workers:2 ~file_workers:2 ()
    in
    Alcotest.(check (list (triple string string string)))
      (label ^ ": documents read from the checkout")
      [ ("README.md", "readme", "local") ]
      (F.docs ctx "github:solo-dev/tool");
    Alcotest.(check int) (label ^ ": local") 1 docs.local;
    Alcotest.(check (list string)) (label ^ ": no docs gap") [] docs.gaps;
    (* Only gh commands carry an account. *)
    List.iter
      (fun ((a : string array), e) ->
        if a.(0) <> "gh" && e <> [] then
          Alcotest.failf "%s: %s ran with an environment override" label a.(0))
      (Fake_forge.calls_with_env forge)
  in
  run "repo account" (local_docs_toml "" |> fun t -> t ^ "account = \"other-acct\"\n");
  run "default" ("[accounts]\ngithub = \"dflt-acct\"\n" ^ local_docs_toml "");
  run "source label"
    ("[[source]]\nkind = \"github-user\"\nname = \"solo-dev\"\naccount = \"work-acct\"\n"
   ^ local_docs_toml "");
  (* A local-checkout target cannot take an account: register the URL instead. *)
  let ctx = empty_ctx () in
  write_config ctx "";
  let dir = Filename.concat (temp_dir ()) "tool" in
  F.git_checkout dir [ ("README.md", "# tool\n") ];
  ignore
    (Sys.command
       (Printf.sprintf "git -C %s remote add origin https://github.com/solo-dev/tool.git"
          (Filename.quote dir)));
  let forge = Fake_forge.create () in
  Fake_forge.json forge "repos/solo-dev/tool" (Fake_forge.gh_repo "solo-dev/tool");
  match
    Ops.register_repo ctx (F.mixed_env forge)
      (`Assoc [ ("target", `String dir); ("account", `String "work-acct") ])
  with
  | Error e -> Alcotest.(check bool) "checkout + account refused" true (contains e "URL")
  | Ok _ -> Alcotest.fail "an account on a checkout target was accepted"

(* A campaign repository's gap never carries the login. *)
let campaign_gap () =
  let ctx =
    ctx_with
      {|[[repo]]
target = "https://github.com/solo-dev/tool"
key = "github:solo-dev/tool"
campaign = true
account = "ghost-acct"
|}
  in
  stub ctx "solo-dev/tool";
  let forge = Fake_forge.create () in
  let s =
    ok_or_fail
      (Refresh.run ctx (Fake_forge.env forge) ~dev_root:(Some Fake_forge.no_dev_root)
         ~full:false)
  in
  let shown = String.concat "\n" s.gaps in
  Alcotest.(check bool)
    "gap present, generic" true
    (contains shown "a campaign repository"
    && contains shown "no token for the configured account");
  Alcotest.(check bool) "login absent from the gaps" false (contains shown "ghost-acct");
  Alcotest.(check (list string))
    "login absent from every stored file" []
    (List.filter
       (fun p -> not (Filename.check_suffix p Config.file_name))
       (leaks ctx [ "ghost-acct" ]));
  (* No account anywhere: no lookup of any kind (nothing to bind). *)
  Alcotest.(check bool) "binds" true (Identity.binds_accounts ctx.identity);
  Alcotest.(check bool) "binds nothing" false (Identity.binds_accounts Identity.empty)

let () =
  run "accounts"
    [
      ("config", [ Alcotest.test_case "parsing and validation" `Quick config_parse ]);
      ("identity", [ Alcotest.test_case "precedence" `Quick precedence ]);
      ("proc", [ Alcotest.test_case "environment of one child" `Quick proc_env ]);
      ( "refresh",
        [
          Alcotest.test_case "tokens per call, cached" `Quick refresh_tokens;
          Alcotest.test_case "refresh --repo" `Quick refresh_one_account;
          Alcotest.test_case "no account: unchanged" `Quick no_account_unchanged;
          Alcotest.test_case "per-forge default" `Quick default_account;
          Alcotest.test_case "missing token: gap, no fallback" `Quick missing_token;
        ] );
      ( "local",
        [
          Alcotest.test_case "local checkout of a bound repo" `Quick local_checkout;
          Alcotest.test_case "campaign gap hides the login" `Quick campaign_gap;
        ] );
      ( "register",
        [
          Alcotest.test_case "register-repo account" `Quick register_account;
          Alcotest.test_case "default and none" `Quick register_without_account;
          Alcotest.test_case "register-source account" `Quick register_source_account;
        ] );
    ]
