(** Ranked document excerpts (spec FR-086, FR-088, FR-089, US-10.4, US-11).

    Chunks are ranked by [score = -bm25(doc_chunks_fts, 3, 1)] (the chunk title weighs
    three times its text), times 1.10 for a chunk of a package README or package document
    and 0.90 for a chunk of a package fiche (a document with a package; the fiche lives
    under [.library-index/packages/]); documents without a package weigh 1.0. Ties on the
    adjusted score go to kind [doc], then [readme], then [api], then path and chunk order.
    As for repository search, the AND query runs first and the OR query only when AND
    matches nothing and there are at least two tokens ({!Query}). *)

val default_limit : int
(** [5] excerpts. *)

val max_limit : int
(** [20] excerpts. *)

val fiche_prefix : string
(** [".library-index/packages/"]: the path prefix of a generated package fiche. *)

val fiche_penalty : float
(** [0.90]: the factor applied to the score of a fiche chunk. *)

val counts : Db.t -> (int, int) Hashtbl.t
(** [counts db] maps a repository id to its number of documents (absent = 0); only
    documentation-eligible repositories are counted. *)

val best_excerpt :
  Db.t ->
  repo_id:int ->
  repo_uri:(string -> string option) ->
  fts:string ->
  kind:string option ->
  Yojson.Safe.t option
(** [best_excerpt db ~repo_id ~repo_uri ~fts ~kind] is the best matching chunk of the
    repository for the FTS expression [fts] as [{title, path, kind, snippet, uri}], or
    [None] when no chunk matches (plus [package], see {!package_json}, when its document
    has one). [repo_uri path] builds the document URI. *)

val package_json : Db.t -> repo_id:int -> string option -> Yojson.Safe.t option
(** [package_json db ~repo_id package] is the [package] object
    [{name, dir, ecosystem, synopsis}] of a document whose [documents.package] is
    [package], read from the [packages] row of the repository joined to [repos] under
    {!Eligibility.docs_eligible} (the one helper every read path uses). With one name in
    several ecosystems, the smallest ecosystem wins. [None] when the document has no
    package, no row matches, or the repository is not documentation-eligible. *)

val resolve_library : Db.t -> string -> (int * string, string) result
(** [resolve_library db id] accepts an index key, [/owner/name], [owner/name], a bare name
    or a [libindex://repo/...] URI, and returns the row id and key. Unknown or ambiguous
    ids are errors that name [resolve-library-id]. *)

val query :
  Ctx.t ->
  library:string ->
  query:string ->
  limit:int option ->
  kind:string option ->
  detail:Opts.detail ->
  filters:Filters.t ->
  (Yojson.Safe.t, string) result
(** [query ctx ~library ~query ~limit ~kind ~detail ~filters] is
    [{library: {id, name, uri}, rules?, excerpts: [...], hint?}] with excerpts from that
    library only. [rules] (the curated usage rules, FR-088) comes first when set. An
    excerpt is [{title, path, kind, source, snippet, score, uri}] ([detail = Brief]:
    [{title, path, uri}]; [Full]: [text] instead of [snippet]), plus [package] (see
    {!package_json}) when its document has one; [score] is the adjusted one. [hint]
    explains an empty result: the library has no documents, or the filters exclude it.
    [limit] defaults to {!default_limit}, clamped to [1..max_limit]. *)
