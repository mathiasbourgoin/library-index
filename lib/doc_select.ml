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
let skipped_dir d = d <> "." && Api_item.skipped (d ^ "/x")

(* A place a package lives in: the directory of a non-internal target (with the package its
   manifest names, when it does) or the directory of a package.json, Cargo.toml,
   pyproject.toml or go.mod package. *)
type anchor = { adir : string; apkg : string option; aeco : string }

(* Targets and packages are read per manifest (the union of the targets is the one of
   [Manifest_core.merge], deduplicated here), because a merge forgets which ecosystem a
   target or a package comes from. Never a directory under an excluded segment. *)
let all_anchors (parsed : Manifest_core.t list) =
  let of_targets =
    List.concat_map
      (fun (m : Manifest_core.t) ->
        List.filter_map
          (fun (t : Manifest_core.target) ->
            if t.internal then None
            else Some { adir = t.dir; apkg = t.package; aeco = m.ecosystem })
          m.targets)
      parsed
  in
  let of_packages =
    List.concat_map
      (fun (m : Manifest_core.t) ->
        if List.mem m.ecosystem anchor_ecosystems then
          List.filter_map
            (fun (p : Manifest_core.package) ->
              Option.map
                (fun d -> { adir = d; apkg = Some p.name; aeco = m.ecosystem })
                p.dir)
            m.packages
        else [])
      parsed
  in
  List.sort_uniq compare (of_targets @ of_packages)
  |> List.filter (fun a -> valid a.adir && not (skipped_dir a.adir))

(* The anchors that may have a package README: never ".". *)
let readme_anchors parsed = List.filter (fun a -> a.adir <> ".") (all_anchors parsed)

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

let smallest = function [] -> None | x :: rest -> Some (List.fold_left min x rest)

(* The package READMEs (the nearest one walking up from each anchor, root excluded), each
   with its package: the smallest name among the anchors that reach it, none when none of
   them names a package. Then the direct [*.md] children of their [docs/] directories
   (the package of their README), each group sorted by path. *)
let package_documents paths parsed =
  match readme_anchors parsed with
  | [] -> ([], [])
  | anchors ->
      let readme_of = readmes_by_dir paths in
      let rec nearest d =
        if d = "." then None
        else match readme_of d with Some r -> Some r | None -> nearest (dir_of d)
      in
      let reached =
        List.filter_map
          (fun a ->
            match nearest a.adir with
            | Some r when not (package_excluded (dir_of r)) -> Some (r, a.apkg)
            | _ -> None)
          anchors
      in
      let readmes =
        List.sort_uniq compare (List.map fst reached)
        |> List.map (fun r ->
            ( r,
              smallest
                (List.filter_map (fun (r', pkg) -> if r' = r then pkg else None) reached)
            ))
      in
      let docs_dirs = List.map (fun (r, pkg) -> (dir_of r ^ "/docs", pkg)) readmes in
      let docs =
        List.filter_map
          (fun p ->
            if is_md p then
              Option.map (fun pkg -> (p, pkg)) (List.assoc_opt (dir_of p) docs_dirs)
            else None)
          paths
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

(* ------------------------------------------------------------ packages and fiches *)

type package = {
  ecosystem : string;
  name : string;
  dir : string;
  synopsis : string option;
}

let tracked_index_dir = ".library-index/"
let fiche_root = tracked_index_dir ^ "packages/"

let sanitize_name name =
  String.map
    (function
      | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '_' | '-') as c -> c | _ -> '_')
    name

let split_dir d = if d = "." then [] else String.split_on_char '/' d

let longest_common_dir = function
  | [] -> "."
  | first :: rest -> (
      let rec common a b =
        match (a, b) with x :: a', y :: b' when x = y -> x :: common a' b' | _ -> []
      in
      match
        List.fold_left (fun acc d -> common acc (split_dir d)) (split_dir first) rest
      with
      | [] -> "."
      | segs -> String.concat "/" segs)

(* The packages that get a [packages] row and a fiche: every package a non-internal dune
   target names (ecosystem ocaml; its synopsis is the one of the dune-project or opam
   package of that name), and every package.json, Cargo.toml, pyproject.toml and go.mod
   package. A dune-project or opam package that no target names gets none. The directory
   of an ocaml package is the one of its README when it has one (the shallowest, then the
   smallest), else the common directory of its targets. *)
let packages_of (parsed : Manifest_core.t list) ~readmes =
  (* Only dune files give ocaml packages: a package.json's own target is no ocaml one. *)
  let targets = List.filter (fun a -> a.aeco = "ocaml") (all_anchors parsed) in
  let ocaml_names = List.sort_uniq compare (List.filter_map (fun a -> a.apkg) targets) in
  let declared name =
    List.find_map
      (fun (m : Manifest_core.t) ->
        if m.ecosystem = "ocaml" || m.ecosystem = "opam" then
          List.find_map
            (fun (p : Manifest_core.package) ->
              if p.name = name then Option.bind p.synopsis Manifest.synopsis_line
              else None)
            m.packages
        else None)
      parsed
  in
  let ocaml =
    List.map
      (fun name ->
        let readme_dirs =
          List.filter_map
            (fun (r, pkg) -> if pkg = Some name then Some (dir_of r) else None)
            readmes
          |> List.sort (fun a b ->
              compare (List.length (split_dir a), a) (List.length (split_dir b), b))
        in
        let dir =
          match readme_dirs with
          | d :: _ -> d
          | [] ->
              longest_common_dir
                (List.filter_map
                   (fun a -> if a.apkg = Some name then Some a.adir else None)
                   targets)
        in
        { ecosystem = "ocaml"; name; dir; synopsis = declared name })
      ocaml_names
  in
  let others =
    List.concat_map
      (fun (m : Manifest_core.t) ->
        if List.mem m.ecosystem anchor_ecosystems then
          List.filter_map
            (fun (p : Manifest_core.package) ->
              match p.dir with
              | Some d when valid d && not (skipped_dir d) ->
                  Some
                    {
                      ecosystem = m.ecosystem;
                      name = p.name;
                      dir = d;
                      synopsis = Option.bind p.synopsis Manifest.synopsis_line;
                    }
              | _ -> None)
            m.packages
        else [])
      parsed
  in
  List.sort_uniq
    (fun a b -> compare (a.ecosystem, a.name) (b.ecosystem, b.name))
    (ocaml @ others)

(* A fiche path per package, in (ecosystem, name) order; a collision after sanitising gets
   [_2], [_3], ... *)
let fiche_paths packages =
  let used = Hashtbl.create 16 in
  List.map
    (fun p ->
      let base = fiche_root ^ p.ecosystem ^ "/" ^ sanitize_name p.name in
      let rec free n =
        let candidate =
          if n = 1 then base ^ ".md" else Printf.sprintf "%s_%d.md" base n
        in
        if Hashtbl.mem used candidate then free (n + 1) else candidate
      in
      let path = free 1 in
      Hashtbl.replace used path ();
      (p, path))
    packages

(* The fiche text: deterministic (no date) and without dependencies. *)
let fiche_text (parsed : Manifest_core.t list) (p : package) ~documents =
  let targets =
    List.filter
      (fun (t : Manifest_core.target) ->
        (not t.internal) && p.ecosystem = "ocaml" && t.package = Some p.name)
      (List.concat_map
         (fun (m : Manifest_core.t) -> if m.ecosystem = "ocaml" then m.targets else [])
         parsed)
  in
  let item (t : Manifest_core.target) =
    Printf.sprintf "- %s (%s)" (Option.value t.public_name ~default:t.name) t.dir
  in
  let section title = function
    | [] -> [ "## " ^ title; ""; "- none"; "" ]
    | items -> ("## " ^ title) :: "" :: (items @ [ "" ])
  in
  let of_kind k =
    List.sort_uniq compare
      (List.filter_map
         (fun (t : Manifest_core.target) -> if t.kind = k then Some (item t) else None)
         targets)
  in
  String.concat "\n"
    ([
       "# " ^ p.name;
       "";
       "- Package: " ^ p.name;
       "- Ecosystem: " ^ p.ecosystem;
       "- Directory: " ^ p.dir;
     ]
    @ (match p.synopsis with Some s -> [ "- Synopsis: " ^ s ] | None -> [])
    @ [ "" ]
    @ section "Libraries" (of_kind Manifest_core.Library)
    @ section "Executables" (of_kind Manifest_core.Executable)
    @ section "Documents"
        (List.map (fun d -> "- " ^ d) (List.sort_uniq compare documents)))

type plan = {
  files : (string * kind) list;
  attribution : (string * string) list;
  packages : package list;
  fiches : (string * string) list;
}

let build ~with_fiches ?language ?manifests ?(parsed = []) paths =
  let paths =
    List.sort_uniq compare
      (List.filter
         (fun p -> valid p && not (String.starts_with ~prefix:tracked_index_dir p))
         paths)
  in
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
  let packages = if with_fiches then packages_of parsed ~readmes else [] in
  let fiche_files = fiche_paths packages in
  let root_group = Option.to_list readme @ List.map fst root_docs in
  let files =
    take max_files
      (dedup
         (List.map (fun p -> (p, Readme)) (Option.to_list readme)
         @ root_docs
         @ List.map (fun (r, _) -> (r, Readme)) readmes
         @ List.map (fun (_, path) -> (path, Doc)) fiche_files
         @ List.map (fun (d, _) -> (d, Doc)) pkg_docs
         @ api))
  in
  let kept p = List.mem_assoc p files in
  let attributed =
    List.filter_map
      (fun (path, pkg) ->
        match pkg with
        | Some name when kept path && not (List.mem path root_group) -> Some (path, name)
        | _ -> None)
      (readmes @ pkg_docs)
  in
  let kept_fiches = List.filter (fun (_, path) -> kept path) fiche_files in
  {
    files;
    attribution =
      attributed @ List.map (fun ((p : package), path) -> (path, p.name)) kept_fiches;
    packages;
    fiches =
      List.map
        (fun ((p : package), path) ->
          let documents =
            List.filter_map
              (fun (d, name) -> if name = p.name then Some d else None)
              attributed
          in
          (path, fiche_text parsed p ~documents))
        kept_fiches;
  }

let select ?language ?manifests ?parsed paths =
  (build ~with_fiches:false ?language ?manifests ?parsed paths).files

let plan ?language ?manifests ?parsed paths =
  build ~with_fiches:true ?language ?manifests ?parsed paths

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
