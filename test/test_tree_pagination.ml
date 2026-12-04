(* Forge tree listing, a page at a time (issue 3): keyset pages, the offset fallback,
   rate-limit pacing, a rate limit or timeout mid-listing, the page and time budgets, a
   truncated GitHub tree, and the rule that a partial listing never removes a stored
   document. The fake forge answers; no process, no network, no real sleep. *)

open Library_index
open Test_support.Support
module Fake_forge = Test_support.Fake_forge
module F = Test_support.Doc_fixture

let first = F.gl_first_page
let page_path tok = first ^ "&page_token=" ^ tok

let blobs l =
  "["
  ^ String.concat ","
      (List.map
         (fun p -> Printf.sprintf {|{"path":"%s","type":"blob","id":"id-%s"}|} p p)
         l)
  ^ "]"

let resp ?(headers = []) body =
  "HTTP/2.0 200 OK\n"
  ^ String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\n") headers)
  ^ "\n" ^ body

let link tok =
  ( "Link",
    Printf.sprintf
      "<https://gitlab.com/api/v4/projects/42/repository/tree?id=42&page=1&page_token=%s&pagination=keyset&per_page=100&recursive=true>; \
       rel=\"next\""
      tok )

let target ?(host = "gitlab") () : Doc_fetch.target =
  {
    repo_id = 1;
    key = host ^ ":acme/big";
    host;
    full_name = "acme/big";
    gl_id = Some 42;
    default_branch = Some "main";
    local_dir = None;
    pushed_at = Some "2026-10-01T00:00:00Z";
    docs_pushed_at = None;
    stored_blobs = [];
    stored_scan_blobs = [];
    stored_manifests = [];
    language = None;
  }

let file forge p text =
  Fake_forge.ok forge
    (Printf.sprintf "projects/42/repository/files/%s/raw?ref=main" (Commands.gl_encode p))
    text

let three_pages forge =
  Fake_forge.ok forge first (resp ~headers:[ link "T1" ] (blobs [ "README.md" ]));
  Fake_forge.ok forge (page_path "T1")
    (resp ~headers:[ link "T2" ] (blobs [ "docs/a.md" ]));
  Fake_forge.ok forge (page_path "T2") (resp (blobs [ "docs/b.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  file forge "docs/b.md" "# B\n\nb\n"

let tree_calls forge =
  List.length
    (List.filter
       (fun a -> Re.execp (Re.compile (Re.str "/repository/tree")) (Fake_forge.key_of a))
       (Fake_forge.calls forge))

let run ?(sleep = fun _ -> ()) ?now ?tree_budget forge =
  Doc_fetch.run ~sleep ?now ?tree_budget
    ~call:(Repo_refresh.call (Fake_forge.env forge) (Repo_refresh.limiter ()))
    ~full:false ~workers:1 (target ())

let paths (r : Doc_fetch.result) =
  List.sort compare (List.map (fun (d : Doc_store.doc) -> d.path) r.docs)

let strs = Alcotest.(list string)

let multi_page () =
  let forge = Fake_forge.create () in
  three_pages forge;
  let r = run forge in
  Alcotest.check strs "documents of every page"
    [ "README.md"; "docs/a.md"; "docs/b.md" ]
    (paths r);
  Alcotest.(check int) "three tree calls" 3 (tree_calls forge);
  Alcotest.(check bool) "complete" true r.complete;
  Alcotest.(check bool) "no gap" true (r.tree_gap = None);
  Alcotest.(check bool) "removal allowed" true (r.keep <> None);
  List.iter Fake_forge.assert_get (Fake_forge.calls forge)

let small_repo_plain_and_headers () =
  (* A one-page listing, with headers or (legacy output) without: same result. *)
  List.iter
    (fun answer ->
      let forge = Fake_forge.create () in
      Fake_forge.ok forge first answer;
      file forge "README.md" "# R\n\nr\n";
      let r = run forge in
      Alcotest.check strs "document" [ "README.md" ] (paths r);
      Alcotest.(check int) "one tree call" 1 (tree_calls forge);
      Alcotest.(check bool) "complete" true r.complete)
    [ resp (blobs [ "README.md" ]); blobs [ "README.md" ] ]

let offset_fallback () =
  (* A server that ignores keyset answers X-Next-Page: follow page=N. *)
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first
    (resp ~headers:[ ("X-Next-Page", "2") ] (blobs [ "README.md" ]));
  Fake_forge.ok forge "projects/42/repository/tree?recursive=true&per_page=100&page=2"
    (resp ~headers:[ ("X-Next-Page", "") ] (blobs [ "docs/a.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  let r = run forge in
  Alcotest.check strs "both pages" [ "README.md"; "docs/a.md" ] (paths r);
  Alcotest.(check bool) "complete" true r.complete

let percent_encoded_token () =
  (* GitLab percent-encodes the padding of the token: it must be passed on whole. *)
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first (resp ~headers:[ link "eyJm%3D" ] (blobs [ "README.md" ]));
  Fake_forge.ok forge (page_path "eyJm%3D") (resp (blobs [ "docs/a.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  let r = run forge in
  Alcotest.check strs "both pages" [ "README.md"; "docs/a.md" ] (paths r);
  Alcotest.(check bool) "complete" true r.complete

let repeated_cursor () =
  (* T1 links back to T1: stop at once instead of looping to the budget. *)
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first (resp ~headers:[ link "T1" ] (blobs [ "README.md" ]));
  Fake_forge.ok forge (page_path "T1")
    (resp ~headers:[ link "T1" ] (blobs [ "docs/a.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  let r = run forge in
  Alcotest.(check (option string))
    "gap" (Some "tree listing incomplete after 2 pages (cursor repeated)") r.tree_gap;
  Alcotest.(check int) "two tree calls" 2 (tree_calls forge);
  Alcotest.(check bool)
    "partial, other" true
    ((not r.complete) && r.keep = None && r.failures = [ (Commands.Doc_tree, `Other) ]);
  (* The same for the offset fallback. *)
  let forge = Fake_forge.create () in
  let off = "projects/42/repository/tree?recursive=true&per_page=100&page=2" in
  Fake_forge.ok forge first
    (resp ~headers:[ ("X-Next-Page", "2") ] (blobs [ "README.md" ]));
  Fake_forge.ok forge off (resp ~headers:[ ("X-Next-Page", "2") ] (blobs [ "docs/a.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  let r = run forge in
  Alcotest.(check (option string))
    "offset gap" (Some "tree listing incomplete after 2 pages (cursor repeated)")
    r.tree_gap;
  Alcotest.(check int) "two tree calls" 2 (tree_calls forge)

let foreign_host_valid_token () =
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first
    (resp
       ~headers:[ ("Link", "<https://evil.example/x?page_token=ABC>; rel=\"next\"") ]
       (blobs [ "README.md" ]));
  Fake_forge.ok forge (page_path "ABC") (resp (blobs [ "docs/a.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  let r = run forge in
  Alcotest.check strs "both pages" [ "README.md"; "docs/a.md" ] (paths r);
  List.iter
    (fun argv ->
      Array.iter
        (fun a ->
          Alcotest.(check bool)
            "no foreign host in argv" false
            (Re.execp (Re.compile (Re.str "evil.example")) a))
        argv)
    (Fake_forge.calls forge);
  Alcotest.(check bool)
    "second call on our own path" true
    (Fake_forge.called forge (page_path "ABC"))

let token_parameter_name () =
  (* Only a parameter named exactly page_token counts. *)
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first
    (resp
       ~headers:[ ("Link", "<https://gitlab.com/x?xpage_token=ABC&id=1>; rel=\"next\"") ]
       (blobs [ "README.md" ]));
  file forge "README.md" "# R\n\nr\n";
  let r = run forge in
  Alcotest.(check int) "no second call" 1 (tree_calls forge);
  Alcotest.(check bool) "complete" true r.complete;
  Alcotest.check_raises "Commands rejects a bad token"
    (Invalid_argument "gl_doc_tree: bad page token") (fun () ->
      ignore
        (Commands.gl_doc_tree ~cursor:(Commands.Token "a&b") ~id:(Some 1) ~full_name:"g/p"
           ()))

let budget_env () =
  let b = Doc_fetch.resolve_tree_budget in
  let d = Doc_fetch.default_tree_budget in
  Alcotest.(check int) "default pages" 1000 d.max_pages;
  Alcotest.(check (float 0.)) "default seconds" 600. d.max_seconds;
  let check what (p, s) (ep, es) =
    let r = b ~max_pages:p ~max_seconds:s in
    Alcotest.(check int) (what ^ " pages") ep r.max_pages;
    Alcotest.(check (float 0.)) (what ^ " seconds") es r.max_seconds
  in
  check "unset" (None, None) (1000, 600.);
  check "valid" (Some " 50 ", Some "90") (50, 90.);
  check "bounds" (Some "100000", Some "86400") (100000, 86400.);
  check "zero" (Some "0", Some "0") (1000, 600.);
  check "too large" (Some "100001", Some "86401") (1000, 600.);
  check "junk" (Some "x", Some "1e3") (1000, 600.)

(* Two repositories listed by two threads never list their trees at the same time. *)
let trees_serialized () =
  let forge = Fake_forge.create () in
  three_pages forge;
  let env = Fake_forge.env forge in
  let inflight = ref 0 and peak = ref 0 and lock = Mutex.create () in
  let slow : Proc.runner =
   fun ?env:e ~timeout argv ->
    let tree =
      Re.execp (Re.compile (Re.str "/repository/tree")) (Fake_forge.key_of argv)
    in
    if tree then (
      Mutex.protect lock (fun () ->
          incr inflight;
          peak := max !peak !inflight);
      Unix.sleepf 0.01);
    let r = env.run ?env:e ~timeout argv in
    if tree then Mutex.protect lock (fun () -> decr inflight);
    r
  in
  let call = Repo_refresh.call { env with run = slow } (Repo_refresh.limiter ()) in
  let one () =
    ignore (Doc_fetch.run ~sleep:(fun _ -> ()) ~call ~full:false ~workers:1 (target ()))
  in
  let ts = List.init 3 (fun _ -> Thread.create one ()) in
  List.iter Thread.join ts;
  Alcotest.(check int) "one tree listing at a time" 1 !peak

let hostile_link_is_not_followed () =
  (* Only a plain page_token is used; the URL the server sends is never followed. *)
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first
    (resp
       ~headers:[ ("Link", "<https://evil.example/x?page_token=../c>; rel=\"next\"") ]
       (blobs [ "README.md" ]));
  file forge "README.md" "# R\n\nr\n";
  let r = run forge in
  Alcotest.(check int) "no second call" 1 (tree_calls forge);
  Alcotest.(check bool) "complete" true r.complete

let rate_pacing () =
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first
    (resp
       ~headers:[ link "T1"; ("Ratelimit-Remaining", "1"); ("Ratelimit-Reset", "1010") ]
       (blobs [ "README.md" ]));
  Fake_forge.ok forge (page_path "T1") (resp (blobs [ "docs/a.md" ]));
  file forge "README.md" "# R\n\nr\n";
  file forge "docs/a.md" "# A\n\na\n";
  let slept = ref [] in
  let r = run ~sleep:(fun d -> slept := d :: !slept) ~now:(fun () -> 1000.) forge in
  Alcotest.(check (list (float 0.01))) "waits for the window" [ 11. ] !slept;
  Alcotest.(check bool) "complete" true r.complete;
  (* A wait that does not fit the time budget stops the listing, as a rate limit gap. *)
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first
    (resp
       ~headers:[ link "T1"; ("Ratelimit-Remaining", "0"); ("Ratelimit-Reset", "1060") ]
       (blobs [ "README.md" ]));
  file forge "README.md" "# R\n\nr\n";
  let r =
    run
      ~tree_budget:{ Doc_fetch.max_pages = 10; max_seconds = 30. }
      ~now:(fun () -> 1000.)
      forge
  in
  Alcotest.(check (option string))
    "gap"
    (Some
       "tree listing incomplete after 1 page (rate limit window not reopened within the \
        time budget)")
    r.tree_gap;
  Alcotest.(check int) "no further call" 1 (tree_calls forge)

let rate_limited_mid_listing () =
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first (resp ~headers:[ link "T1" ] (blobs [ "README.md" ]));
  Fake_forge.fail forge (page_path "T1") `Rate_limit;
  file forge "README.md" "# R\n\nr\n";
  let r = run forge in
  Alcotest.(check (option string))
    "gap" (Some "tree listing incomplete after 1 page (rate-limit)") r.tree_gap;
  Alcotest.(check int) "never retried" 2 (tree_calls forge);
  Alcotest.(check bool) "not complete" false r.complete;
  Alcotest.(check bool) "removes nothing" true (r.keep = None && r.scan = None);
  (* The refresh stops glab for the rest of the run on a rate limit: no file is read. *)
  Alcotest.check strs "no document read once rate limited" [] (paths r)

let timeout_mid_listing () =
  let forge = Fake_forge.create () in
  Fake_forge.ok forge first (resp ~headers:[ link "T1" ] (blobs [ "README.md" ]));
  Fake_forge.fail forge (page_path "T1") `Network;
  file forge "README.md" "# R\n\nr\n";
  let slept = ref [] in
  let r = run ~sleep:(fun d -> slept := d :: !slept) forge in
  Alcotest.(check (list (float 0.01))) "backoff" [ 2.; 1. ] !slept;
  Alcotest.(check int) "first page and three attempts" 4 (tree_calls forge);
  Alcotest.(check (option string))
    "gap" (Some "tree listing incomplete after 1 page (network)") r.tree_gap;
  Alcotest.(check bool) "not complete" false r.complete;
  (* A transient failure that the retry survives is invisible. *)
  let forge = Fake_forge.create () in
  three_pages forge;
  let n = ref 0 in
  let env = Fake_forge.env forge in
  let flaky : Proc.runner =
   fun ?env:e ~timeout argv ->
    if Fake_forge.key_of argv = page_path "T1" && !n = 0 then (
      incr n;
      Error `Network)
    else env.run ?env:e ~timeout argv
  in
  let r =
    Doc_fetch.run
      ~sleep:(fun _ -> ())
      ~call:(Repo_refresh.call { env with run = flaky } (Repo_refresh.limiter ()))
      ~full:false ~workers:1 (target ())
  in
  Alcotest.(check bool) "complete after one retry" true r.complete

let first_page_failure () =
  let forge = Fake_forge.create () in
  Fake_forge.fail forge first `Network;
  let r = run forge in
  Alcotest.(check bool)
    "failure kept as before" true
    (r.failures = [ (Commands.Doc_tree, `Network) ] && r.tree_gap = None);
  Alcotest.(check bool) "not complete" false r.complete;
  let forge = Fake_forge.create () in
  let r = run forge in
  Alcotest.(check bool)
    "unknown project: no documents, no failure" true
    (r.failures = [] && r.complete)

let page_budget () =
  let forge = Fake_forge.create () in
  three_pages forge;
  let r = run ~tree_budget:{ Doc_fetch.max_pages = 2; max_seconds = 600. } forge in
  Alcotest.(check (option string))
    "gap" (Some "tree listing incomplete after 2 pages (page budget of 2 reached)")
    r.tree_gap;
  Alcotest.(check int) "stops at the budget" 2 (tree_calls forge);
  Alcotest.check strs "documents of the pages read" [ "README.md"; "docs/a.md" ] (paths r);
  Alcotest.(check bool) "removes nothing" true (r.keep = None && not r.complete)

let time_budget () =
  let forge = Fake_forge.create () in
  three_pages forge;
  let clock = ref 0. in
  let now () =
    let t = !clock in
    clock := t +. 100.;
    t
  in
  let r = run ~now ~tree_budget:{ Doc_fetch.max_pages = 100; max_seconds = 150. } forge in
  Alcotest.(check bool)
    "time budget gap" true
    (match r.tree_gap with
    | Some m -> Re.execp (Re.compile (Re.str "time budget of 150 s reached")) m
    | None -> false);
  Alcotest.(check bool) "fewer than three pages" true (tree_calls forge < 3);
  Alcotest.(check bool)
    "recorded as other, not network" true
    (r.failures = [ (Commands.Doc_tree, `Other) ])

let github_truncated () =
  let forge = Fake_forge.create () in
  let fn = "example-user/huge" in
  Fake_forge.json forge (F.tree_path fn)
    (match F.gh_tree [ ("README.md", "r") ] with
    | `Assoc l ->
        `Assoc
          (List.map (fun (k, v) -> if k = "truncated" then (k, `Bool true) else (k, v)) l)
    | j -> j);
  Fake_forge.ok forge (F.file_path fn "README.md") "# R\n\nr\n";
  let t = { (target ~host:"github" ()) with full_name = fn; key = "github:" ^ fn } in
  let r =
    Doc_fetch.run
      ~call:(Repo_refresh.call (Fake_forge.env forge) (Repo_refresh.limiter ()))
      ~full:false ~workers:1 t
  in
  Alcotest.(check (option string))
    "gap"
    (Some
       "tree listing incomplete after 1 page (truncated by GitHub: more than 100,000 \
        entries or 7 MB)")
    r.tree_gap;
  Alcotest.(check bool)
    "not complete, nothing removed" true
    ((not r.complete) && r.keep = None && r.scan = None && r.packages = None);
  Alcotest.check strs "listed documents still read" [ "README.md" ] (paths r)

(* End to end through the store: a partial listing keeps every stored document and the
   run is not stamped complete; the gap names the pages and the reason. *)
let partial_keeps_stored () =
  let ctx = empty_ctx () in
  let key = F.insert_repo ctx ~host:"gitlab" ~gl_id:42 ~owner:"acme" "big" in
  let forge = Fake_forge.create () in
  three_pages forge;
  let ingest ?(full = false) () =
    let call = Repo_refresh.call (Fake_forge.env forge) (Repo_refresh.limiter ()) in
    Doc_refresh.run ctx.db ~call ~now:(ctx.now ()) ~full ~workers:1 ~file_workers:1
      ~sleep:(fun _ -> ())
      ()
  in
  let s = ingest () in
  Alcotest.(check int) "no gap" 0 (List.length s.gaps);
  Alcotest.(check int) "three documents" 3 (List.length (F.docs_without_fiches ctx key));
  let stamped () =
    Db.query_one ctx.db "SELECT docs_pushed_at FROM repos WHERE key = ?"
      [ Db.text key ]
      (fun r -> Db.to_string_opt r.(0))
  in
  let before = stamped () in
  (* The next listing loses its third page (and the repository is re-read in full). *)
  Fake_forge.fail forge (page_path "T2") `Network;
  let s = ingest ~full:true () in
  Alcotest.(check (list string))
    "gap"
    [
      key
      ^ ": docs tree listing incomplete after 2 pages (network); previous documents kept";
    ]
    s.gaps;
  Alcotest.(check int)
    "previous documents kept" 3
    (List.length (F.docs_without_fiches ctx key));
  Alcotest.(check bool) "still stamped by the complete run only" true (stamped () = before)

let () =
  Alcotest.run "tree-pagination"
    [
      ( "listing",
        [
          Alcotest.test_case "multi-page keyset" `Quick multi_page;
          Alcotest.test_case "small repository" `Quick small_repo_plain_and_headers;
          Alcotest.test_case "offset fallback" `Quick offset_fallback;
          Alcotest.test_case "encoded token" `Quick percent_encoded_token;
          Alcotest.test_case "repeated cursor" `Quick repeated_cursor;
          Alcotest.test_case "foreign host, valid token" `Quick foreign_host_valid_token;
          Alcotest.test_case "token parameter name" `Quick token_parameter_name;
          Alcotest.test_case "serialized trees" `Quick trees_serialized;
          Alcotest.test_case "link not followed" `Quick hostile_link_is_not_followed;
          Alcotest.test_case "first page failure" `Quick first_page_failure;
        ] );
      ( "rate limits",
        [
          Alcotest.test_case "pacing" `Quick rate_pacing;
          Alcotest.test_case "429 mid-listing" `Quick rate_limited_mid_listing;
          Alcotest.test_case "timeout mid-listing" `Quick timeout_mid_listing;
        ] );
      ( "budget",
        [
          Alcotest.test_case "pages" `Quick page_budget;
          Alcotest.test_case "time" `Quick time_budget;
          Alcotest.test_case "environment" `Quick budget_env;
        ] );
      ("github", [ Alcotest.test_case "truncated" `Quick github_truncated ]);
      ("store", [ Alcotest.test_case "partial keeps stored" `Quick partial_keeps_stored ]);
    ]
