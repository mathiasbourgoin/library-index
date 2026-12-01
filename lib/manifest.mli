(** Package names declared by a repository's manifests, recorded as its [aliases] so that
    a library is found under its package name (spec Amendment 2 S14b, S12 deviation 5: the
    package [json-kit] of the repository [ocaml-json]). Pure. *)

val aliases : paths:string list -> manifests:(string * string) list -> string list
(** [aliases ~paths ~manifests] is, lowercased, deduplicated and sorted: the basename of
    every root [*.opam] of [paths], the [name] of [package.json] (a scoped [@s/n] gives
    both [@s/n] and [n]), the [[package]] name of [Cargo.toml], the [[project]] (or
    [[tool.poetry]]) name of [pyproject.toml], the last segment of [go.mod]'s module path
    (a [vN] suffix skipped) and the [(name …)] of [dune-project]. [manifests] are (root
    path, text) pairs. *)

val max_package_aliases : int
(** [200]: the most package names {!add_package_names} adds to one repository. *)

val add_package_names : string list -> string list -> string list
(** [add_package_names aliases names] adds to [aliases] the names of the packages that get
    a [packages] row ({!Doc_select.plan}), so a sub-library is found under its own name:
    those not already in [aliases], lowercased, valid (at most 214 ASCII printable
    characters, no double quote), sorted and cut at {!max_package_aliases}. The result is
    sorted and without duplicates. *)

(** {1 Manifest summaries}

    What the [manifests] table stores for one manifest file: a JSON summary, never the
    manifest text.
    [{"v":1,"packages":[{name,version,synopsis,dir}],"targets":[{name,
     public_name,kind,dir,package,internal}]}], or
    [{"v":1,"error":"syntax"|"unsupported"}] for a file no parser reads. The ecosystem is
    not stored: it follows from the path (the first {!Ocaml_manifest.candidates} parser).
    The synopsis is redacted, on one line and at most {!synopsis_max} bytes. A fresh read
    and a stored summary both go through {!of_summary}, so a reused summary gives the very
    result of a fresh read.

    {b Version rule}: [summary_version] must be raised whenever the pinned
    [ocaml-manifest] parsers (or this format) change what they extract: a stored summary
    of another version is read as absent and the manifest is fetched again. *)

val summary_version : int
(** [1]. *)

val synopsis_max : int
(** [300] bytes. *)

val synopsis_line : string -> string option
(** [synopsis_line s] is [s] redacted ({!Redact.text}), reduced to one line (whitespace
    runs become one space) and cut on a UTF-8 boundary at {!synopsis_max} bytes; [None]
    when nothing is left. *)

val summarize : path:string -> string -> string
(** [summarize ~path text] parses the manifest with {!Ocaml_manifest.parse} and encodes
    the result as the JSON summary above. *)

type summary =
  | Parsed of Manifest_core.t
      (** Reduced: [description] [None], no dependencies, no members. *)
  | Unparseable of string  (** ["syntax"] or ["unsupported"]. *)

val of_summary : path:string -> string -> summary option
(** [of_summary ~path text] decodes a stored summary. [None] when it is not JSON, has a
    version other than {!summary_version}, an unknown error kind, or [path] is not a
    manifest the registry knows: the caller reads the manifest again. *)
