(** Fetching one repository's documents (spec FR-081, FR-082, FR-084). Does not touch the
    DB: the caller writes the result ({!Doc_refresh}).

    A local checkout is preferred: its tracked files come from [git ls-files -z] and are
    read from disk (regular files only, never through a symbolic link) on every refresh.
    Without a checkout, documents come from the forge through GET-only commands
    ({!Commands.gh_doc_tree} / {!Commands.gl_doc_tree} and the raw file commands), and
    only when they are due ({!api_due}). A file whose forge blob id equals the stored one
    is not fetched again (unless [full]).

    The files the API extractors select are read too, for the scanned API items
    ({!Api_store}), even when the documents are markdown: locally on every refresh, from
    the forge when their blob id changed (after the documents, in the same caps).

    Caps: {!Doc_select.max_files} files and {!max_repo_bytes} bytes per repository (for
    documents and for scanned files each), {!max_api_fetches} file fetches per repository
    and run (shared). Hitting a cap makes the result [capped] (and so not [complete]). The
    root manifests ({!Api_item.manifest_files}) are read on every local refresh and on
    every due API fetch (outside the fetch cap): they choose the API extractors and give
    the package aliases. Every manifest the [Ocaml_manifest] registry recognises is read
    too ({!manifest_plan}: at most [max_manifests] reads, locally and from the forge
    alike; a forge read is one call outside the fetch cap, made only when the repository
    is due) and summarised ({!Manifest.summarize}); they give the package documents of
    {!Doc_select.select}. A local read always reads and stores the row with no blob id. On
    the forge a manifest whose tree blob id equals the stored row's and whose stored
    summary decodes ({!Manifest.of_summary}, version 1) is not fetched: its stored summary
    is reused, counted toward the cap as a read, with a result identical to a fresh read.
    The root manifests ({!Api_item.manifest_files}) are still fetched on every due run
    (aliases and extractors need their text); only their summary is derived. A manifest
    read failure other than [`Not_found] makes the result incomplete and removes no
    document ([keep = None]). A [`Not_found] answer (empty repository, missing file) means
    "no such document" and is not a failure; it removes nothing. *)

type target = {
  repo_id : int;
  key : string;
  host : string;  (** [github], [gitlab] or [local]. *)
  full_name : string;
  gl_id : int option;
  default_branch : string option;
  local_dir : string option;  (** An existing checkout directory, if any. *)
  pushed_at : string option;
  docs_pushed_at : string option;  (** [pushed_at] at the last complete API fetch. *)
  stored_blobs : (string * string) list;  (** {!Doc_store.blobs}. *)
  stored_scan_blobs : (string * string) list;  (** {!Api_store.blobs}. *)
  stored_manifests : Doc_store.manifest_row list;  (** {!Doc_store.manifests}. *)
  language : string option;  (** Primary language, for extractor detection. *)
}

type mode =
  | From_local
  | From_api
  | Not_due  (** API documents are current (pushed_at unchanged). *)
  | No_source  (** A [local:] row without a checkout. *)

val mode_name : mode -> string
(** ["local"], ["api"], ["not-due"] or ["no-source"]. *)

type scan_file = {
  path : string;
  text : string;  (** Raw text; {!Api_store.write_file} prepares it. *)
  blob_sha : string option;  (** Forge blob id (API only). *)
}
(** A file read for the scanned API items. *)

type result = {
  target : target;
  mode : mode;
  docs : Doc_store.doc list;  (** Documents read or fetched in this run. *)
  keep : string list option;
      (** The selected paths when the listing succeeded: stored documents outside it are
          removed. [None] when nothing may be removed. *)
  complete : bool;  (** Listing and every due fetch succeeded, no cap was hit. *)
  capped : bool;
  notes : string list;
      (** Per-repository remarks that are not failures: the manifest cap note
          ({!manifest_note}). *)
  failures : (Commands.purpose * Proc.failure) list;
  tree_gap : string option;
      (** Set when the forge tree listing stopped early (a failed page, the
          {!tree_budget}, GitHub's truncation):
          ["tree listing incomplete after N pages (reason)"]. The documents of the partial
          listing are fetched but nothing stored is removed ([keep], [scan], [aliases],
          [manifest_keep] and [packages] are [None]) and the result is not [complete]. *)
  aliases : string list option;
      (** Package names of the root manifests ({!Manifest.aliases}) and of the packages
          that get a [packages] row ({!Manifest.add_package_names}, at most 200 more) when
          the listing and every manifest read succeeded; [None] keeps the stored ones. *)
  scan : (scan_file list * string list) option;
      (** The files read for the scanned API items ({!Doc_select.api_paths}, whatever the
          documentation gating) and every selected API path (scanned files outside it are
          removed); [None] when the listing failed. A local read takes them all; an API
          fetch takes those whose blob id changed, after the documents and within the same
          fetch and byte caps. *)
  manifest_rows : Doc_store.manifest_row list;
      (** The manifests of the plan that gave a summary this run, fresh or reused: stored
          in the repository's transaction ({!Doc_store.write_manifest}). *)
  manifest_keep : string list option;
      (** The paths of [manifest_rows] when no manifest read failed: stored rows outside
          it are deleted. [None] (a read failed, or the listing did) deletes none. *)
  attribution : (string * string) list;
      (** {!Doc_select.plan}: the package of each package README, package document and
          fiche ({!Doc_store.write} stores it; {!Doc_store.apply_packages} applies it to
          the documents not fetched again). *)
  packages : Doc_select.package list option;
      (** The qualifying packages when the listing and every manifest read succeeded: they
          replace the repository's [packages] rows ({!Doc_store.replace_packages}). [None]
          keeps the stored ones. *)
}

val max_repo_bytes : int
(** [4194304] bytes (4 MiB) per repository and run. *)

val max_api_fetches : int
(** [60] file fetches per repository and run. *)

val drop_venvs : string list -> string list
(** [drop_venvs paths] removes every path under a non-root directory [d] that holds a
    [pyvenv.cfg] (prefix [d ^ "/"], so [py3/] does not match [py3x/]). It is applied once
    to the path list of a local checkout and of a forge tree before any selection, so the
    documents, the manifests and the API extractors never see a committed virtual
    environment. A root-level [pyvenv.cfg] is ignored. *)

val default_max_manifests : int
(** [600]. *)

val resolve_max_manifests : ?explicit:int -> env:string option -> unit -> int
(** [resolve_max_manifests ?explicit ~env ()] is [explicit] when given and at least 1 (a
    smaller one is {!default_max_manifests}), else [env] (the value of
    [LIBRARY_INDEX_MAX_MANIFESTS]) parsed as a trimmed integer and accepted when
    [1 <= n <= 100000], else {!default_max_manifests}. *)

val max_manifests : ?explicit:int -> unit -> int
(** {!resolve_max_manifests} with the environment variable [LIBRARY_INDEX_MAX_MANIFESTS].
*)

type manifest_plan = {
  reads : string list;  (** The manifests to read, in read order, at most the cap. *)
  unread : int;  (** Candidates left unread by the cap. *)
}

val manifest_plan : max_manifests:int -> string list -> manifest_plan
(** [manifest_plan ~max_manifests paths] orders the manifest candidates of an (already
    {!drop_venvs}-filtered) path list and applies the cap. A candidate is a path the
    [Ocaml_manifest] registry recognises, outside {!Api_item.skipped} directories (so
    never under [test] or [examples]); a [dune] file is a candidate only under a directory
    (or itself) holding a [dune-project] of [paths], read or not. Four tiers, each ordered
    by (depth, path): [dune-project]; [dune]; [package.json], [Cargo.toml],
    [pyproject.toml], [go.mod]; [*.opam]. Local and remote refreshes use the same plan. *)

val manifest_note : key:string -> max_manifests:int -> manifest_plan -> string option
(** [manifest_note ~key ~max_manifests plan] is ["<key>: N manifests not read (cap M)"]
    when the cap left candidates unread. Not a failure. *)

val api_due : full:bool -> target -> bool
(** [api_due ~full t] is the README rule applied to documents (FR-084): [full], no
    complete API fetch yet, or a [pushed_at] that differs from [docs_pushed_at]. *)

type tree_budget = { max_pages : int; max_seconds : float }
(** The cap on one repository's forge tree listing: pages fetched and wall-clock seconds.
*)

val resolve_tree_budget :
  max_pages:string option -> max_seconds:string option -> tree_budget
(** The budget from the values of [LIBRARY_INDEX_TREE_MAX_PAGES] (an integer from 1 to
    100000) and [LIBRARY_INDEX_TREE_MAX_SECONDS] (an integer from 1 to 86400); a missing,
    malformed or out-of-range value is the default of its field. {!run} reads them from
    the environment when [tree_budget] is not given. *)

val default_tree_budget : tree_budget
(** [1000] pages (100,000 entries, GitHub's own recursive-tree limit) and [600.] seconds.
*)

val run :
  ?max_manifests:int ->
  ?sleep:(float -> unit) ->
  ?now:(unit -> float) ->
  ?tree_budget:tree_budget ->
  call:Fetch.call ->
  full:bool ->
  workers:int ->
  target ->
  result
(** [run ?max_manifests ?sleep ?now ?tree_budget ~call ~full ~workers t] lists and reads
    [t]'s documents. API file fetches run on at most [workers] threads. Never raises.

    The GitLab tree is listed one page per call ([per_page=100], keyset pagination with
    [page_token] from the [Link] header; offset [page=N] from [X-Next-Page] when the
    server ignores keyset), each call under the usual short timeout. A [`Network] page
    failure is retried twice (1 s, 2 s), a rate limit never. When the response carries
    [RateLimit-Remaining] at 3 or less, the next page waits for [RateLimit-Reset]. The
    listing stops at [tree_budget] (a budget stop is recorded as [`Other]); a repeated
    cursor stops it too. GitLab tree listings are serialized across threads (one at a
    time). A GitHub tree with [truncated: true] is a partial listing too. See
    {!result.tree_gap}. [sleep] and [now] default to the real ones. *)
