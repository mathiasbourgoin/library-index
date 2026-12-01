type kind = Readme | Doc | Api

let kind_name = function Readme -> "readme" | Doc -> "doc" | Api -> "api"
let kinds = [ "readme"; "doc"; "api" ]
let max_files = 200
let lower = String.lowercase_ascii

(* README names, most preferred first. *)
let readme_names =
  [ "readme.md"; "readme.markdown"; "readme"; "readme.org"; "readme.txt"; "readme.rst" ]

let excluded_root_md = [ "license"; "changelog"; "code_of_conduct"; "contributing" ]
let is_root p = not (String.contains p '/')
let is_md p = Filename.check_suffix (lower p) ".md"
let valid p = p <> "" && p.[0] <> '/' && not (List.mem ".." (String.split_on_char '/' p))

let readme paths =
  let rank p =
    if is_root p then List.find_index (fun n -> n = lower p) readme_names else None
  in
  List.filter_map (fun p -> Option.map (fun r -> (r, p)) (rank p)) paths
  |> List.sort compare
  |> function
  | (_, p) :: _ -> Some p
  | [] -> None

let root_doc p =
  is_root p && is_md p
  && not (List.mem (Filename.remove_extension (lower p)) ("readme" :: excluded_root_md))

let rec take n = function x :: rest when n > 0 -> x :: take (n - 1) rest | _ -> []

let api_context ?language ?(manifests = []) paths =
  let language =
    match language with Some l -> Some l | None -> Classify.language_of_files paths
  in
  { Api_item.paths; manifests; language }

let api_paths ?language ?manifests paths =
  let paths = List.sort_uniq compare (List.filter valid paths) in
  take max_files (Extract.select (api_context ?language ?manifests paths))

(* ------------------------------------------------------------ package documents *)

let dir_of p =
  match String.rindex_opt p '/' with Some i -> String.sub p 0 i | None -> "."

(* Ecosystems whose package directory is an anchor: opam and dune packages are not (the
   targets of dune files are). *)
let anchor_ecosystems = [ "js"; "rust"; "python"; "go" ]

(* The directories that make a package: non-internal targets, and the package directories
   of package.json, Cargo.toml, pyproject.toml and go.mod. Never ".", never a directory
   under an excluded segment. The manifests are merged once, in read order; the merge
   serves the targets (deduplicated), the packages are read per manifest because the
   merge forgets which ecosystem a package comes from. *)
let anchors (parsed : Manifest_core.t list) =
  let merged = Manifest_core.merge parsed in
  let target_dirs =
    List.filter_map
      (fun (t : Manifest_core.target) -> if t.internal then None else Some t.dir)
      merged.targets
  in
  let package_dirs =
    List.concat_map
      (fun (m : Manifest_core.t) ->
        if List.mem m.ecosystem anchor_ecosystems then
          List.filter_map (fun (p : Manifest_core.package) -> p.dir) m.packages
        else [])
      parsed
  in
  List.sort_uniq compare (target_dirs @ package_dirs)
  |> List.filter (fun d -> d <> "." && valid d && not (Api_item.skipped (d ^ "/x")))

(* Package documents never come from these directories (specs and formal proofs). *)
let package_excluded_segments = [ "specs"; "formal" ]

let package_excluded dir =
  List.exists
    (fun s -> List.mem (lower s) package_excluded_segments)
    (String.split_on_char '/' dir)

(* The README of each directory: the best-ranked name, ties by path. *)
let readmes_by_dir paths =
  let best = Hashtbl.create 64 in
  List.iter
    (fun p ->
      match List.find_index (fun n -> n = lower (Filename.basename p)) readme_names with
      | None -> ()
      | Some r -> (
          let d = dir_of p in
          match Hashtbl.find_opt best d with
          | Some (r', p') when (r', p') <= (r, p) -> ()
          | _ -> Hashtbl.replace best d (r, p)))
    paths;
  fun d -> Option.map snd (Hashtbl.find_opt best d)

(* The package READMEs (the nearest one walking up from each anchor, root excluded), then
   the direct [*.md] children of their [docs/] directories, each sorted by path. *)
let package_documents paths parsed =
  match anchors parsed with
  | [] -> ([], [])
  | anchors ->
      let readme_of = readmes_by_dir paths in
      let rec nearest d =
        if d = "." then None
        else match readme_of d with Some r -> Some r | None -> nearest (dir_of d)
      in
      let readmes =
        List.filter_map nearest anchors
        |> List.sort_uniq compare
        |> List.filter (fun r -> not (package_excluded (dir_of r)))
      in
      let docs_dirs = List.map (fun r -> dir_of r ^ "/docs") readmes in
      let docs =
        List.filter (fun p -> List.mem (dir_of p) docs_dirs && is_md p) paths
        |> List.sort_uniq compare
      in
      (readmes, docs)

let dedup entries =
  let seen = Hashtbl.create 64 in
  List.filter
    (fun (p, _) ->
      if Hashtbl.mem seen p then false
      else (
        Hashtbl.replace seen p ();
        true))
    entries

let select ?language ?manifests ?(parsed = []) paths =
  let paths = List.sort_uniq compare (List.filter valid paths) in
  let readme = readme paths in
  let docs =
    List.filter (fun p -> String.starts_with ~prefix:"docs/" p && is_md p) paths
    @ List.filter root_doc paths
  in
  (* The Api fallback is decided by the root documents alone, but its files come last in
     the order, so that the cap never drops package documents. *)
  let root_docs = if docs <> [] then List.map (fun p -> (p, Doc)) docs else [] in
  let api =
    if docs <> [] then []
    else
      List.map
        (fun p -> (p, Api))
        (Extract.select (api_context ?language ?manifests paths))
  in
  let readmes, pkg_docs = package_documents paths parsed in
  take max_files
    (dedup
       ((match readme with Some p -> [ (p, Readme) ] | None -> [])
       @ root_docs
       @ List.map (fun p -> (p, Readme)) readmes
       @ List.map (fun p -> (p, Doc)) pkg_docs
       @ api))

type format = Markdown | Mli | Plain

let format path =
  let l = lower path in
  if Filename.check_suffix l ".md" || Filename.check_suffix l ".markdown" then Markdown
  else if Filename.check_suffix l ".mli" then Mli
  else if Filename.basename l = "readme" then Markdown
  else Plain

let module_name path =
  String.capitalize_ascii (Filename.remove_extension (Filename.basename path))

let title path text =
  match format path with
  | Markdown -> Option.value (Chunk.markdown_title text) ~default:path
  | Mli -> module_name path
  | Plain when Filename.check_suffix path ".ml" -> module_name path
  | Plain -> path

let chunks path text =
  match format path with
  | Markdown -> Chunk.markdown ~default_title:(title path text) text
  | (Mli | Plain) when Extract.for_path path <> None -> Extract.chunks ~path text
  | Mli | Plain -> Chunk.plain ~title:path text
