(** Which files of a repository become documents, and how they are chunked (spec FR-081,
    FR-083, FR-084). Pure: works on a list of repository-relative paths (from
    [git ls-files] or a forge tree listing) and, for package documents, on the manifests
    parsed by [Ocaml_manifest].

    Order of selection:
    + the README (a root [README], [README.md], [README.markdown], [README.org],
      [README.txt] or [README.rst], case-insensitive; [.md] preferred), kind [readme];
    + [docs/**/*.md], kind [doc];
    + other root [*.md], except LICENSE, CHANGELOG, CODE_OF_CONDUCT and CONTRIBUTING
      (case-insensitive), kind [doc].

    Only when there is no markdown besides the README, public interface files are taken
    instead, kind [api]: those the detected per-language extractors select
    ({!Extract.select}, spec FR-120: OCaml, TypeScript/JavaScript, Rust, Go, Python,
    C/C++, Quint, Rocq; {!Api_item.skipped} paths never). A repository of no detected
    language gets none. The fallback is decided by these root documents alone.

    Package documents ([?parsed] given) come after, in this order:
    + the package READMEs, kind [readme]: for each anchor directory (the directory of a
      non-internal dune target, or the package directory of a [package.json],
      [Cargo.toml], [pyproject.toml] or [go.mod] package; never ["."], never an [*.opam]
      directory) the nearest README walking up from it to, excluding, the root, even when
      it sits in another package's directory; the root README is never one, and a README
      in a directory that is not an ancestor-or-self of an anchor (a directory whose only
      targets are internal) is not retained;
    + the package documents, kind [doc]: the direct [*.md] children of [docs/] next to a
      retained package README (one level, no deeper).

    A package README or document under a [specs] or [formal] directory is never retained
    (the root, [docs/] included, is unchanged). Several READMEs in one directory give the
    best-ranked name only (case-insensitive); an extension-less README is Markdown. Each
    path is retained once, in the first group that has it. At most {!max_files} paths are
    selected, by one cut over the whole ordered list (root README, root documents, package
    READMEs, package documents, then the API files of the fallback, so the cap never drops
    package documents). Paths are sorted within each group. *)

type kind = Readme | Doc | Api

val kind_name : kind -> string
(** ["readme"], ["doc"] or ["api"]. *)

val kinds : string list
(** [["readme"; "doc"; "api"]]. *)

val max_files : int
(** [200] files per repository. *)

val select :
  ?language:string ->
  ?manifests:(string * string) list ->
  ?parsed:Manifest_core.t list ->
  string list ->
  (string * kind) list
(** [select ?language ?manifests ?parsed paths] is the selected [(path, kind)] list, in
    the order above. [parsed] are the manifests of the repository (every one read, in read
    order; default none, which gives the root documents alone): they are merged once with
    [Manifest_core.merge], and selection uses each target's own directory and each
    package's own directory, never the first-wins fields of the merge. An anchor under an
    {!Api_item.skipped} directory segment (for example [deps/] or [test/]) is ignored.
    Duplicates, empty paths and absolute or [..] paths are ignored. [language] is the
    repository's primary language (default: {!Classify.language_of_files} of [paths]);
    [manifests] the root manifest files read ({!Api_item.manifest_files}), which detection
    and the TypeScript entry points use. *)

val api_paths :
  ?language:string -> ?manifests:(string * string) list -> string list -> string list
(** [api_paths ?language ?manifests paths] is every file the detected extractors select
    ({!Extract.select}), whatever the documentation gating above: the files scanned for
    the [api_items] of source [scan]. At most {!max_files}, sorted. *)

type format = Markdown | Mli | Plain

val format : string -> format
(** [format path]: [.md]/[.markdown] and an extension-less README (at any depth) are
    [Markdown]; [.mli] is [Mli]; anything else is [Plain]. *)

val title : string -> string -> string
(** [title path text] is the document title: the first level-1 heading of a markdown file,
    the module name of an OCaml [.mli] / [.ml] (["Itf"] for [src/itf.mli]), else [path].
*)

val chunks : string -> string -> Chunk.t list
(** [chunks path text] chunks markdown at its headings; a source or interface file an
    extractor handles gives one chunk per API item ({!Extract.chunks}, titled
    [kind qualified_path]); anything else is one plain chunk titled with its path. *)
