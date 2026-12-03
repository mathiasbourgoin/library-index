(** The documents store: [documents] and [doc_chunks] with their FTS index (spec FR-080,
    FR-084, FR-085, EC-15).

    Every text is redacted and made valid UTF-8 ({!Redact.text}) and capped at {!file_cap}
    bytes before it is hashed, stored and chunked ({!Doc_select.chunks}). A document whose
    stored [sha256] equals the new one is not re-chunked. [fetched_at] is the time its
    content last changed. Callers run these inside their own transaction. *)

type source = Local | Api

val source_name : source -> string
(** ["local"] or ["api"]. *)

type doc = {
  path : string;  (** Repository-relative path. *)
  kind : Doc_select.kind;
  source : source;
  text : string;  (** Raw text; {!write} prepares it. *)
  blob_sha : string option;  (** Forge blob id from the tree listing (API only). *)
}

val file_cap : int
(** [262144] bytes (256 KiB) per document, marker included. *)

val prepare : string -> string
(** [prepare s] is [s] redacted and sanitised, cut on a UTF-8 boundary with a marker when
    longer than {!file_cap}. *)

type change = New | Changed | Unchanged

val write : Db.t -> ?package:string -> repo_id:int -> now:string -> doc -> change
(** [write db ?package ~repo_id ~now d] upserts document [d.path] of the repository. A new
    or changed text replaces its chunks and sets [fetched_at = now]; an unchanged one only
    updates [kind], [source] and [blob_sha]. [package] (the package name only; the
    ecosystem comes from the [packages] table) is stored in all three cases, so an
    attribution that changed or disappeared is applied even when the text did not; absent
    means a repository document ([NULL]). *)

val remove_except : Db.t -> repo_id:int -> string list -> int
(** [remove_except db ~repo_id keep] deletes the repository's documents whose path is not
    in [keep], with their chunks, and returns how many were deleted. *)

val purge : Db.t -> repo_id:int -> int
(** [purge db ~repo_id] deletes every document of the repository (EC-15), with its
    [packages] and [manifests] rows (the count is the documents'). *)

val purge_key : Db.t -> string -> int
(** [purge_key db key] is {!purge} for the row whose key is [key] (EC-15 purge of a row
    that became a campaign row), and clears the aliases of that row if it is confidential.
*)

val purge_ineligible : Db.t -> int
(** [purge_ineligible db] deletes the documents of every repository that may not have any:
    campaign rows (AM-17), whitehat rows and rows whose tier is not ["1"] and that are not
    explicitly registered (FR-081, "Ownership kind"), with their [packages] and
    [manifests] rows. The package aliases of a campaign or whitehat row are cleared too:
    no package name (root or sub-package) may find a confidential row. *)

val blobs : Db.t -> repo_id:int -> (string * string) list
(** [blobs db ~repo_id] is the stored [(path, blob_sha)] of the repository's documents. *)

val count : Db.t -> repo_id:int -> int
(** [count db ~repo_id] is the number of documents of the repository. *)

(** {1 Manifest summaries}

    One row per manifest of a repository ([manifests] table): the forge blob id it was
    read at ([None] for a local read) and its JSON summary ({!Manifest.summarize}), never
    the manifest text. Callers run these inside their own transaction. *)

type manifest_row = { path : string; blob_sha : string option; summary : string }

val manifests : Db.t -> repo_id:int -> manifest_row list
(** [manifests db ~repo_id] is the stored rows of the repository, ordered by path. *)

val write_manifest : Db.t -> repo_id:int -> manifest_row -> unit
(** [write_manifest db ~repo_id m] inserts or replaces the row of [m.path]. *)

val remove_manifests_except : Db.t -> repo_id:int -> string list -> int
(** [remove_manifests_except db ~repo_id keep] deletes the repository's rows whose path is
    not in [keep] and returns how many were deleted. *)

(** {1 Packages} *)

val replace_packages : Db.t -> repo_id:int -> Doc_select.package list -> unit
(** [replace_packages db ~repo_id packages] replaces the repository's [packages] rows (the
    metadata of the [package] response object); name and synopsis are redacted, the name
    exactly as [documents.package] is ({!write}), so they join. Two packages whose names
    redact to the same value keep the first (no key violation). *)

val apply_packages : Db.t -> repo_id:int -> (string * string) list -> unit
(** [apply_packages db ~repo_id attribution] sets [documents.package] of every stored
    document of the repository to its package in [attribution] ([(path, package)]), or to
    [NULL] when it is not there: documents that were not fetched again (unchanged blob)
    follow a changed attribution too. *)
