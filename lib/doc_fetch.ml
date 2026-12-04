type target = {
  repo_id : int;
  key : string;
  host : string;
  full_name : string;
  gl_id : int option;
  default_branch : string option;
  local_dir : string option;
  pushed_at : string option;
  docs_pushed_at : string option;
  stored_blobs : (string * string) list;
  stored_scan_blobs : (string * string) list;
  stored_manifests : Doc_store.manifest_row list;
  language : string option;
}

type mode = From_local | From_api | Not_due | No_source

let mode_name = function
  | From_local -> "local"
  | From_api -> "api"
  | Not_due -> "not-due"
  | No_source -> "no-source"

type scan_file = { path : string; text : string; blob_sha : string option }

type result = {
  target : target;
  mode : mode;
  docs : Doc_store.doc list;
  keep : string list option;
  complete : bool;
  capped : bool;
  notes : string list;
  failures : (Commands.purpose * Proc.failure) list;
  tree_gap : string option;
  aliases : string list option;
  scan : (scan_file list * string list) option;
  manifest_rows : Doc_store.manifest_row list;
  manifest_keep : string list option;
  attribution : (string * string) list;
  packages : Doc_select.package list option;
}

let max_repo_bytes = 4 * 1024 * 1024
let max_api_fetches = 60
let default_max_manifests = 600
let env_max_manifests = "LIBRARY_INDEX_MAX_MANIFESTS"

let resolve_max_manifests ?explicit ~env () =
  match explicit with
  | Some n when n >= 1 -> n
  | Some _ -> default_max_manifests
  | None -> (
      match Option.bind env (fun v -> int_of_string_opt (String.trim v)) with
      | Some n when n >= 1 && n <= 100_000 -> n
      | _ -> default_max_manifests)

let max_manifests ?explicit () =
  resolve_max_manifests ?explicit ~env:(Sys.getenv_opt env_max_manifests) ()

type manifest_plan = { reads : string list; unread : int }

let dir_of p =
  match String.rindex_opt p '/' with Some i -> String.sub p 0 i | None -> "."

let depth p = List.length (String.split_on_char '/' p) - 1

(* 1 dune-project, 2 dune, 3 package.json/Cargo.toml/pyproject.toml/go.mod, 4 *.opam. *)
let tier p =
  match Filename.basename p with
  | "dune-project" -> 1
  | "dune" -> 2
  | b when Filename.check_suffix b ".opam" -> 4
  | _ -> 3

let manifest_plan ~max_manifests paths =
  let paths = List.sort_uniq compare paths in
  let project_dirs = Hashtbl.create 16 in
  List.iter
    (fun p ->
      if Filename.basename p = "dune-project" then
        Hashtbl.replace project_dirs (dir_of p) ())
    paths;
  let rec under_project d =
    Hashtbl.mem project_dirs d || (d <> "." && under_project (dir_of d))
  in
  let candidate p =
    Ocaml_manifest.is_manifest p
    && (not (Api_item.skipped p))
    && (tier p <> 2 || under_project (dir_of p))
  in
  let ordered =
    List.filter candidate paths
    |> List.map (fun p -> ((tier p, depth p, p), p))
    |> List.sort compare |> List.map snd
  in
  let n = List.length ordered in
  let rec take k = function x :: r when k > 0 -> x :: take (k - 1) r | _ -> [] in
  let reads = take max_manifests ordered in
  { reads; unread = n - List.length reads }

let manifest_note ~key ~max_manifests plan =
  if plan.unread > 0 then
    Some
      (Printf.sprintf "%s: %d manifests not read (cap %d)" key plan.unread max_manifests)
  else None

let api_due ~full t =
  full
  ||
  match (t.docs_pushed_at, t.pushed_at) with
  | None, _ -> true
  | Some d, Some p -> d <> p
  | Some _, None -> false

let empty t mode =
  {
    target = t;
    mode;
    docs = [];
    keep = None;
    complete = true;
    capped = false;
    notes = [];
    failures = [];
    aliases = None;
    scan = None;
    manifest_rows = [];
    manifest_keep = None;
    attribution = [];
    packages = None;
    tree_gap = None;
  }

(* Keep documents in selection order while their total stays within the byte cap. *)
let within_bytes docs =
  let rec go total acc = function
    | [] -> (List.rev acc, false)
    | (d : Doc_store.doc) :: rest ->
        let total = total + min (String.length d.text) Doc_store.file_cap in
        if total > max_repo_bytes then (List.rev acc, true) else go total (d :: acc) rest
  in
  go 0 [] docs

(* ------------------------------------------------------------ local checkout *)

(* Regular files only (no symbolic link is followed), at most a little over the cap. *)
let read_regular dir path =
  let p = Filename.concat dir path in
  match Unix.lstat p with
  | { Unix.st_kind = Unix.S_REG; st_size; _ } -> (
      try
        let ic = open_in_bin p in
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () ->
            Some (really_input_string ic (min st_size (Doc_store.file_cap + 64))))
      with Sys_error _ | End_of_file -> None)
  | _ -> None
  | exception Unix.Unix_error _ -> None

(* A manifest read: absent or not a regular file (a symbolic link, a directory, a file
   deleted since the listing) is [`Gone]; a regular file that cannot be read (permission,
   I/O) is a failure, like a failed forge read: its stored row stays. *)
let read_manifest dir path =
  let p = Filename.concat dir path in
  match Unix.lstat p with
  | { Unix.st_kind = Unix.S_REG; st_size; _ } -> (
      try
        let ic = open_in_bin p in
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () -> Ok (really_input_string ic (min st_size (Doc_store.file_cap + 64))))
      with Sys_error _ | End_of_file -> Error `Failed)
  | _ -> Error `Gone
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Gone
  | exception Unix.Unix_error _ -> Error `Failed

let split_nul s = List.filter (fun p -> p <> "") (String.split_on_char '\000' s)

(* A committed virtual environment, whatever its name, is marked by a tracked non-root
   pyvenv.cfg: every path under its directory disappears for all consumers. *)
let drop_venvs paths =
  let marker p =
    if Filename.basename p = "pyvenv.cfg" && String.contains p '/' then
      Some (Filename.dirname p ^ "/")
    else None
  in
  match List.filter_map marker paths with
  | [] -> paths
  | dirs ->
      List.filter
        (fun p -> not (List.exists (fun d -> String.starts_with ~prefix:d p) dirs))
        paths

let root_manifests paths = List.filter (fun p -> List.mem p paths) Api_item.manifest_files

(* What reading one manifest of the plan gave: a row to store (fresh or reused), nothing
   (not found, unreadable: its stored row goes), or a failure (its stored row stays). *)
type manifest_outcome = Row of Doc_store.manifest_row | Gone | Failed of Proc.failure

(* The manifests every consumer sees, in read order: a summary that does not decode, or an
   unparseable manifest, is ignored. *)
let parsed_of_outcomes outcomes =
  List.filter_map
    (function
      | Row m -> (
          match Manifest.of_summary ~path:m.path m.summary with
          | Some (Manifest.Parsed t) -> Some t
          | Some (Manifest.Unparseable _) | None -> None)
      | Gone | Failed _ -> None)
    outcomes

let outcome_failures outcomes =
  List.filter_map
    (function Failed f -> Some (Commands.Doc_file, f) | Row _ | Gone -> None)
    outcomes

(* The rows to store, and the paths to keep: nothing is deleted when a read failed. *)
let manifest_state outcomes =
  let rows =
    List.filter_map (function Row m -> Some m | Gone | Failed _ -> None) outcomes
  in
  let keep =
    if outcome_failures outcomes = [] then
      Some (List.map (fun (m : Doc_store.manifest_row) -> m.path) rows)
    else None
  in
  (rows, keep)

(* Manifests feed language detection, the TypeScript entry points and the aliases (the
   root ones, plus the names of the packages that get a [packages] row). *)
let selection t paths manifests parsed =
  let sel = Doc_select.plan ?language:t.language ~manifests ~parsed paths in
  let aliases =
    Manifest.add_package_names
      (Manifest.aliases ~paths ~manifests)
      (List.map (fun (p : Doc_select.package) -> p.name) sel.packages)
  in
  (sel, aliases, Doc_select.api_paths ?language:t.language ~manifests paths)

(* Scanned files in path order while their total stays within the byte cap. *)
let scan_within_bytes files =
  let rec go total acc = function
    | [] -> (List.rev acc, false)
    | (f : scan_file) :: rest ->
        let total = total + min (String.length f.text) Doc_store.file_cap in
        if total > max_repo_bytes then (List.rev acc, true) else go total (f :: acc) rest
  in
  go 0 [] files

let from_local ~call ~cap t dir =
  match
    call
      { Commands.purpose = Local_git; account = None; argv = Commands.git_ls_files_z dir }
  with
  | Error `Not_found -> empty t From_local
  | Error f ->
      { (empty t From_local) with complete = false; failures = [ (Local_git, f) ] }
  | Ok out ->
      let paths = drop_venvs (split_nul out) in
      let plan = manifest_plan ~max_manifests:cap paths in
      (* A manifest that is absent, a symbolic link or unparseable is ignored (its stored
         row goes); an unreadable regular file keeps its row and deletes none. Each counts
         toward the cap. A local read always reads: no blob id is stored. *)
      let outcomes =
        List.map
          (fun p ->
            match read_manifest dir p with
            | Ok text ->
                Row
                  {
                    Doc_store.path = p;
                    blob_sha = None;
                    summary = Manifest.summarize ~path:p text;
                  }
            | Error `Gone -> Gone
            | Error `Failed -> Failed `Other)
          plan.reads
      in
      let parsed = parsed_of_outcomes outcomes in
      let manifest_rows, manifest_keep = manifest_state outcomes in
      let manifests =
        List.filter_map
          (fun p -> Option.map (fun text -> (p, text)) (read_regular dir p))
          (root_manifests paths)
      in
      let sel, aliases, api_paths = selection t paths manifests parsed in
      let docs =
        List.filter_map
          (fun (path, kind) ->
            Option.map
              (fun text ->
                { Doc_store.path; kind; source = Local; text; blob_sha = None })
              (match List.assoc_opt path sel.fiches with
              | Some fiche -> Some fiche
              | None -> read_regular dir path))
          sel.files
      in
      let docs, capped = within_bytes docs in
      let scanned =
        List.filter_map
          (fun path ->
            let text =
              match List.find_opt (fun (d : Doc_store.doc) -> d.path = path) docs with
              | Some d -> Some d.text
              | None -> read_regular dir path
            in
            Option.map (fun text -> { path; text; blob_sha = None }) text)
          api_paths
      in
      let scanned, scan_capped = scan_within_bytes scanned in
      let capped = capped || scan_capped in
      {
        (empty t From_local) with
        docs;
        keep = Some (List.map (fun (d : Doc_store.doc) -> d.path) docs);
        capped;
        notes = Option.to_list (manifest_note ~key:t.key ~max_manifests:cap plan);
        complete = not capped;
        aliases = Some aliases;
        scan = Some (scanned, List.map (fun (f : scan_file) -> f.path) scanned);
        manifest_rows;
        manifest_keep;
        attribution = sel.attribution;
        packages = Some sel.packages;
      }

(* ------------------------------------------------------------ forge API *)

let blob_entries ~id_field items =
  List.filter_map
    (fun j ->
      match (Jsonx.str "type" j, Jsonx.str "path" j, Jsonx.str id_field j) with
      | Some "blob", Some p, Some sha -> Some (p, sha)
      | _ -> None)
    items

(* ---- the forge tree listing: a page at a time, under a budget *)

type tree_budget = { max_pages : int; max_seconds : float }

let default_tree_budget = { max_pages = 1000; max_seconds = 600. }
let env_tree_max_pages = "LIBRARY_INDEX_TREE_MAX_PAGES"
let env_tree_max_seconds = "LIBRARY_INDEX_TREE_MAX_SECONDS"

let resolve_tree_budget ~max_pages ~max_seconds =
  let int_in lo hi = function
    | Some v -> (
        match int_of_string_opt (String.trim v) with
        | Some n when n >= lo && n <= hi -> Some n
        | _ -> None)
    | None -> None
  in
  {
    max_pages =
      Option.value (int_in 1 100000 max_pages) ~default:default_tree_budget.max_pages;
    max_seconds =
      Option.fold ~none:default_tree_budget.max_seconds ~some:float_of_int
        (int_in 1 86400 max_seconds);
  }

let tree_budget_of_env () =
  resolve_tree_budget
    ~max_pages:(Sys.getenv_opt env_tree_max_pages)
    ~max_seconds:(Sys.getenv_opt env_tree_max_seconds)

(* The blobs listed and, when the listing stopped early, why: the failure class and the
   gap sentence ("tree listing incomplete after N pages (reason)"). *)
type listing = {
  entries : (string * string) list;
  stopped : (Proc.failure * string) option;
}

let index_from s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1)
  in
  go from

(* [glab api -i] output: a status line, header lines, a blank line, the body. Plain
   bodies (no status line) have no headers. Header names are lower-cased. *)
let split_response out =
  if not (String.starts_with ~prefix:"HTTP/" out) then ([], out)
  else
    let cut =
      match (index_from out "\r\n\r\n" 0, index_from out "\n\n" 0) with
      | Some i, Some j when i < j -> Some (i, 4)
      | Some i, None -> Some (i, 4)
      | _, Some j -> Some (j, 2)
      | None, None -> None
    in
    match cut with
    | None -> ([], "")
    | Some (i, w) ->
        let head = String.sub out 0 i in
        let body = String.sub out (i + w) (String.length out - i - w) in
        let headers =
          List.filter_map
            (fun line ->
              let line = String.trim line in
              match String.index_opt line ':' with
              | Some k ->
                  Some
                    ( String.lowercase_ascii (String.sub line 0 k),
                      String.trim (String.sub line (k + 1) (String.length line - k - 1))
                    )
              | None -> None)
            (List.tl (String.split_on_char '\n' head))
        in
        (headers, body)

(* The [page_token] parameter (after [?] or [&]) of the [rel="next"] link; only a plain
   token is accepted, so the next command is built by us, never from a URL the server
   sent. *)
let rec find_param part from =
  match index_from part "page_token=" from with
  | None -> None
  | Some i when i > 0 && (part.[i - 1] = '?' || part.[i - 1] = '&') -> Some i
  | Some i -> find_param part (i + 1)

let next_token headers =
  match List.assoc_opt "link" headers with
  | None -> None
  | Some link ->
      List.find_map
        (fun part ->
          if index_from part "rel=\"next\"" 0 = None then None
          else
            match find_param part 0 with
            | None -> None
            | Some i ->
                let start = i + String.length "page_token=" in
                let stop = ref start in
                while !stop < String.length part && Commands.token_char part.[!stop] do
                  incr stop
                done;
                if !stop > start then Some (String.sub part start (!stop - start))
                else None)
        (String.split_on_char ',' link)

let next_offset_page headers =
  match List.assoc_opt "x-next-page" headers with
  | Some v -> (
      match int_of_string_opt (String.trim v) with
      | Some n when n > 0 -> Some n
      | _ -> None)
  | None -> None

(* How long to wait for the rate-limit window to reopen when few requests remain. *)
let rate_wait ~now headers =
  match
    ( Option.bind (List.assoc_opt "ratelimit-remaining" headers) int_of_string_opt,
      Option.bind (List.assoc_opt "ratelimit-reset" headers) float_of_string_opt )
  with
  | Some remaining, Some reset when remaining <= 3 -> Float.max 0. (reset -. now () +. 1.)
  | _ -> 0.

let retry_delays = [ 1.; 2. ]

let incomplete pages reason =
  Printf.sprintf "tree listing incomplete after %d page%s (%s)" pages
    (if pages = 1 then "" else "s")
    reason

(* GitLab trees are listed one at a time across threads: with several repositories
   refreshed in parallel, their pages would otherwise add up against the rate limit (and
   [RateLimit-Remaining] could not pace them). The budget starts once the lock is held. *)
let tree_lock = Mutex.create ()

let gl_tree ~call ~sleep ~now ~budget t =
  Mutex.protect tree_lock @@ fun () ->
  let started = now () in
  let fetch cursor =
    let argv = Commands.gl_doc_tree ~cursor ~id:t.gl_id ~full_name:t.full_name () in
    (* A timeout or a server error is retried twice with a short backoff; a rate limit
       never is (the refresh already stops the program for the run). *)
    let rec go delays =
      match call { Commands.purpose = Doc_tree; account = None; argv } with
      | Error `Network when delays <> [] ->
          sleep (List.hd delays);
          go (List.tl delays)
      | r -> r
    in
    go retry_delays
  in
  (* [acc] is reversed: reversed once at the end. *)
  let rec loop cursor seen pages acc =
    let finish acc stopped = Ok { entries = List.rev acc; stopped } in
    let stop f reason = finish acc (Some (f, incomplete pages reason)) in
    if pages >= budget.max_pages then
      stop `Other (Printf.sprintf "page budget of %d reached" budget.max_pages)
    else if now () -. started > budget.max_seconds then
      stop `Other (Printf.sprintf "time budget of %.0f s reached" budget.max_seconds)
    else
      match fetch cursor with
      | Error `Not_found when pages = 0 -> Error `Not_found
      | Error f when pages = 0 -> Error f
      | Error f -> stop f (Proc.describe f)
      | Ok out -> (
          let headers, body = split_response out in
          match Jsonx.parse body with
          | Some (`List items) -> (
              let acc = List.rev_append (blob_entries ~id_field:"id" items) acc in
              let pages = pages + 1 in
              let next =
                match next_token headers with
                | Some tok -> Some (Commands.Token tok)
                | None -> Option.map (fun n -> Commands.Page n) (next_offset_page headers)
              in
              match next with
              | None -> finish acc None
              | Some c when List.mem c seen ->
                  finish acc (Some (`Other, incomplete pages "cursor repeated"))
              | Some c ->
                  let wait = rate_wait ~now headers in
                  if wait > 0. && now () -. started +. wait > budget.max_seconds then
                    finish acc
                      (Some
                         ( `Rate_limit,
                           incomplete pages
                             "rate limit window not reopened within the time budget" ))
                  else (
                    if wait > 0. then sleep wait;
                    loop c (c :: seen) pages acc))
          | _ -> if pages = 0 then Error `Other else stop `Other "unreadable page")
  in
  loop Commands.First [] 0 []

let github_limit = "truncated by GitHub: more than 100,000 entries or 7 MB"

let gh_tree ~call t =
  match
    call
      {
        Commands.purpose = Doc_tree;
        account = None;
        argv = Commands.gh_doc_tree ~full_name:t.full_name ~branch:t.default_branch;
      }
  with
  | Error f -> Error f
  | Ok out -> (
      match Jsonx.parse out with
      | Some j -> (
          match Jsonx.get "tree" j with
          | `List l ->
              let entries = blob_entries ~id_field:"sha" l in
              Ok
                {
                  entries;
                  stopped =
                    (if Jsonx.get "truncated" j = `Bool true then
                       Some (`Other, incomplete 1 github_limit)
                     else None);
                }
          | _ -> Error `Other)
      | None -> Error `Other)

let tree ~call ~sleep ~now ~budget t =
  if t.host = "github" then gh_tree ~call t else gl_tree ~call ~sleep ~now ~budget t

let file_argv t path =
  if t.host = "github" then Commands.gh_doc_file ~full_name:t.full_name path
  else
    Commands.gl_doc_file ~id:t.gl_id ~full_name:t.full_name ~branch:t.default_branch path

let rec split_at n = function
  | x :: rest when n > 0 ->
      let a, b = split_at (n - 1) rest in
      (x :: a, b)
  | l -> ([], l)

let fetch_all ~call ~workers t jobs =
  let results = Hashtbl.create 16 in
  Pool.run ~workers jobs
    (fun (path, _, _) ->
      (path, call { Commands.purpose = Doc_file; account = None; argv = file_argv t path }))
    (function Ok (path, r) -> Hashtbl.replace results path r | Error _ -> ());
  List.map
    (fun ((path, _, _) as job) ->
      (job, Option.value (Hashtbl.find_opt results path) ~default:(Error `Other)))
    jobs

let file_failures results =
  List.filter_map
    (fun (_, r) ->
      match r with
      | Error `Not_found | Ok _ -> None
      | Error f -> Some (Commands.Doc_file, f))
    results

(* The root manifests (for aliases and selection) and their failures. *)
let fetch_manifests ~call ~workers t paths =
  let fetched =
    fetch_all ~call ~workers t
      (List.map (fun p -> (p, Doc_select.Doc, None)) (root_manifests paths))
  in
  let manifests =
    List.filter_map
      (fun ((p, _, _), r) -> match r with Ok text -> Some (p, text) | Error _ -> None)
      fetched
  in
  (manifests, file_failures fetched)

(* The selected documents whose blob changed (all with [full]), then the scanned API
   files that no document fetch covers. *)
let due_jobs t ~full ~entries ~selected ~api_paths =
  let unchanged stored path blob =
    (not full) && blob <> None && List.assoc_opt path stored = blob
  in
  let due =
    List.filter_map
      (fun (path, kind) ->
        let blob = List.assoc_opt path entries in
        if unchanged t.stored_blobs path blob then None else Some (path, kind, blob))
      selected
  in
  let scan_due =
    List.filter_map
      (fun path ->
        let blob = List.assoc_opt path entries in
        if
          List.exists (fun (p, _, _) -> p = path) due
          || unchanged t.stored_scan_blobs path blob
        then None
        else Some (path, Doc_select.Api, blob))
      api_paths
  in
  due @ scan_due

let scanned_of ~api_paths fetched =
  List.filter_map
    (fun ((path, _, blob_sha), r) ->
      match r with
      | Ok text when List.mem path api_paths -> Some { path; text; blob_sha }
      | _ -> None)
    fetched

(* The documents in selection order: a fiche is generated, any other one is the fetched
   one (none when its blob did not change). *)
let docs_of ~(sel : Doc_select.plan) fetched =
  let fetched =
    List.filter_map
      (fun ((path, kind, blob_sha), r) ->
        match r with
        | Ok text when List.mem_assoc path sel.files ->
            Some { Doc_store.path; kind; source = Api; text; blob_sha }
        | _ -> None)
      fetched
  in
  List.filter_map
    (fun (path, kind) ->
      match List.assoc_opt path sel.fiches with
      | Some text -> Some { Doc_store.path; kind; source = Api; text; blob_sha = None }
      | None -> List.find_opt (fun (d : Doc_store.doc) -> d.path = path) fetched)
    sel.files

(* The manifests of the plan, in read order, outside the [max_api_fetches] budget. A root
   manifest is already fetched (aliases, extractors): its text is summarised, not fetched
   again. Any other one whose tree blob id equals the stored one and whose stored summary
   decodes (version 1) is not fetched: its stored row is reused, and it counts toward the
   cap all the same. The rest is one call each: found gives a row (parse errors included),
   not found gives none, any other failure keeps the stored row. *)
let fetch_package_manifests ~call ~workers t ~entries (plan : manifest_plan) paths
    root_texts =
  let roots = root_manifests paths in
  let blob p = List.assoc_opt p entries in
  let stored p =
    List.find_opt (fun (m : Doc_store.manifest_row) -> m.path = p) t.stored_manifests
  in
  let reusable p =
    match (blob p, stored p) with
    | Some b, Some m when m.blob_sha = Some b ->
        if Manifest.of_summary ~path:p m.summary <> None then Some m else None
    | _ -> None
  in
  let to_fetch =
    List.filter (fun p -> (not (List.mem p roots)) && reusable p = None) plan.reads
  in
  let fetched =
    fetch_all ~call ~workers t (List.map (fun p -> (p, Doc_select.Doc, None)) to_fetch)
  in
  let row p text =
    Row
      { Doc_store.path = p; blob_sha = blob p; summary = Manifest.summarize ~path:p text }
  in
  let outcome p =
    if List.mem p roots then
      match List.assoc_opt p root_texts with Some text -> row p text | None -> Gone
    else
      match reusable p with
      | Some m -> Row m
      | None -> (
          match List.find_opt (fun ((q, _, _), _) -> q = p) fetched with
          | Some (_, Ok text) -> row p text
          | Some (_, Error `Not_found) | None -> Gone
          | Some (_, Error f) -> Failed f)
  in
  (List.map outcome plan.reads, file_failures fetched)

let from_entries ~call ~cap ~full ~workers t entries =
  let paths = drop_venvs (List.map fst entries) in
  let entries =
    if List.compare_lengths paths entries = 0 then entries
    else
      let kept = Hashtbl.create 1024 in
      List.iter (fun p -> Hashtbl.replace kept p ()) paths;
      List.filter (fun (p, _) -> Hashtbl.mem kept p) entries
  in
  let manifests, manifest_failures = fetch_manifests ~call ~workers t paths in
  let plan = manifest_plan ~max_manifests:cap paths in
  let outcomes, package_failures =
    fetch_package_manifests ~call ~workers t ~entries plan paths manifests
  in
  let parsed = parsed_of_outcomes outcomes in
  let manifest_rows, manifest_keep = manifest_state outcomes in
  let sel, aliases, api_paths = selection t paths manifests parsed in
  (* A fiche is generated, never fetched. *)
  let selected =
    List.filter (fun (p, _) -> not (List.mem_assoc p sel.fiches)) sel.files
  in
  let jobs, over =
    split_at max_api_fetches (due_jobs t ~full ~entries ~selected ~api_paths)
  in
  let fetched = fetch_all ~call ~workers t jobs in
  let scanned, scan_capped = scan_within_bytes (scanned_of ~api_paths fetched) in
  let docs, byte_capped = within_bytes (docs_of ~sel fetched) in
  let failures = manifest_failures @ package_failures @ file_failures fetched in
  let capped = over <> [] || byte_capped || scan_capped in
  {
    (empty t From_api) with
    docs;
    (* Without every package manifest the selection may miss documents: remove none. *)
    keep = (if package_failures = [] then Some (List.map fst sel.files) else None);
    notes = Option.to_list (manifest_note ~key:t.key ~max_manifests:cap plan);
    scan = Some (scanned, api_paths);
    capped;
    failures;
    complete = failures = [] && not capped;
    (* A manifest that could not be read must not drop its aliases. *)
    aliases =
      (if manifest_failures = [] && package_failures = [] then Some aliases else None);
    manifest_rows;
    manifest_keep = (if manifest_failures = [] then manifest_keep else None);
    attribution = sel.attribution;
    packages =
      (if package_failures = [] && manifest_failures = [] then Some sel.packages else None);
  }

let from_api ~call ~cap ~full ~workers ~sleep ~now ~budget t =
  match tree ~call ~sleep ~now ~budget t with
  | Error `Not_found -> empty t From_api (* empty or unreadable tree: no documents *)
  | Error f -> { (empty t From_api) with complete = false; failures = [ (Doc_tree, f) ] }
  | Ok { entries; stopped = None } -> from_entries ~call ~cap ~full ~workers t entries
  | Ok { entries = []; stopped = Some (f, msg) } ->
      {
        (empty t From_api) with
        complete = false;
        failures = [ (Doc_tree, f) ];
        tree_gap = Some msg;
      }
  | Ok { entries; stopped = Some (f, msg) } ->
      (* A partial tree only adds: nothing stored is removed, the run is not complete. *)
      let r = from_entries ~call ~cap ~full ~workers t entries in
      {
        r with
        keep = None;
        scan = None;
        aliases = None;
        manifest_keep = None;
        packages = None;
        complete = false;
        failures = (Doc_tree, f) :: r.failures;
        tree_gap = Some msg;
      }

let run ?max_manifests ?(sleep = Unix.sleepf) ?(now = Unix.gettimeofday) ?tree_budget
    ~call ~full ~workers t =
  let cap =
    resolve_max_manifests ?explicit:max_manifests
      ~env:(Sys.getenv_opt env_max_manifests)
      ()
  in
  try
    match t.local_dir with
    | Some dir -> from_local ~call ~cap t dir
    | None when t.host <> "github" && t.host <> "gitlab" -> empty t No_source
    | None when not (api_due ~full t) -> empty t Not_due
    | None ->
        from_api ~call ~cap ~full ~workers ~sleep ~now
          ~budget:(match tree_budget with Some b -> b | None -> tree_budget_of_env ())
          t
  with
  | Unix.Unix_error _ | Sys_error _ | Failure _ | Not_found | Invalid_argument _
  | Yojson.Json_error _
  ->
    (* An I/O or decoding failure of one repository is a recorded gap; anything else
       (a programming error, Out_of_memory, Stack_overflow) propagates. *)
    { (empty t From_api) with complete = false; failures = [ (Doc_tree, `Other) ] }
