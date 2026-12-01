let re s = Re.compile (Re.Perl.re s)
let lower = String.lowercase_ascii

(* The first [name = "x"] of a TOML table ([package], [project], …). *)
let toml_name ~tables text =
  let header = re {|^[ \t]*\[([A-Za-z0-9_.-]+)\][ \t]*(#.*)?$|} in
  let name = re {|^[ \t]*name[ \t]*=[ \t]*["']([^"']+)["']|} in
  let current = ref "" and found = ref None in
  List.iter
    (fun l ->
      if !found = None then
        match Re.exec_opt header l with
        | Some g -> current := Re.Group.get g 1
        | None -> (
            if List.mem !current tables then
              match Re.exec_opt name l with
              | Some g -> found := Some (Re.Group.get g 1)
              | None -> ()))
    (String.split_on_char '\n' text);
  !found

let package_json text =
  match Jsonx.parse text with
  | Some j -> (
      match Jsonx.str "name" j with
      | Some n when String.length n > 0 && n.[0] = '@' -> (
          match String.index_opt n '/' with
          | Some i -> [ n; String.sub n (i + 1) (String.length n - i - 1) ]
          | None -> [ n ])
      | Some n -> [ n ]
      | None -> [])
  | None -> []

let go_mod text =
  let module_re = re {|^module[ \t]+([^ \t\r]+)|} in
  match List.find_map (Re.exec_opt module_re) (String.split_on_char '\n' text) with
  | None -> []
  | Some g -> (
      let segs = List.rev (String.split_on_char '/' (Re.Group.get g 1)) in
      match segs with
      | v :: name :: _ when Re.execp (re {|^v[0-9]+$|}) v -> [ name ]
      | name :: _ -> [ name ]
      | [] -> [])

let dune_project text =
  match Re.exec_opt (re {|\(name[ \t\r\n]+([A-Za-z0-9_.-]+)[ \t\r\n]*\)|}) text with
  | Some g -> [ Re.Group.get g 1 ]
  | None -> []

let of_manifest (path, text) =
  match path with
  | "package.json" -> package_json text
  | "Cargo.toml" -> Option.to_list (toml_name ~tables:[ "package" ] text)
  | "pyproject.toml" ->
      Option.to_list (toml_name ~tables:[ "project"; "tool.poetry" ] text)
  | "go.mod" -> go_mod text
  | "dune-project" -> dune_project text
  | _ -> []

let opam_names paths =
  List.filter_map
    (fun p ->
      if (not (String.contains p '/')) && Filename.check_suffix p ".opam" then
        Some (Filename.chop_suffix p ".opam")
      else None)
    paths

let valid a =
  a <> ""
  && String.length a <= 214
  && String.for_all (fun c -> Char.code c > 32 && Char.code c < 127 && c <> '"') a

let aliases ~paths ~manifests =
  opam_names paths @ List.concat_map of_manifest manifests
  |> List.map (fun a -> lower (String.trim a))
  |> List.filter valid |> List.sort_uniq compare

let max_package_aliases = 200
let rec take n = function x :: rest when n > 0 -> x :: take (n - 1) rest | _ -> []

let add_package_names aliases names =
  let extra =
    List.map (fun a -> lower (String.trim a)) names
    |> List.filter valid |> List.sort_uniq compare
    |> List.filter (fun n -> not (List.mem n aliases))
    |> take max_package_aliases
  in
  List.sort_uniq compare (aliases @ extra)

(* ------------------------------------------------------------ summaries *)

let summary_version = 1
let synopsis_max = 300

(* One line (every run of whitespace is one space), redacted, at most 300 bytes cut on a
   UTF-8 boundary; [None] when nothing is left. *)
let synopsis_line s =
  let s = Redact.text s in
  let words =
    String.split_on_char ' '
      (String.map (function '\n' | '\r' | '\t' -> ' ' | c -> c) s)
    |> List.filter (fun w -> w <> "")
  in
  match String.concat " " words with
  | "" -> None
  | line -> Some (Utf8.truncate_bytes line synopsis_max)

let opt_string = function Some s -> `String s | None -> `Null
let kind_name = function Manifest_core.Library -> "library" | Executable -> "executable"

let package_json (p : Manifest_core.package) =
  `Assoc
    [
      ("name", `String p.name);
      ("version", opt_string p.version);
      ("synopsis", opt_string (Option.bind p.synopsis synopsis_line));
      ("dir", opt_string p.dir);
    ]

let target_json (t : Manifest_core.target) =
  `Assoc
    [
      ("name", `String t.name);
      ("public_name", opt_string t.public_name);
      ("kind", `String (kind_name t.kind));
      ("dir", `String t.dir);
      ("package", opt_string t.package);
      ("internal", `Bool t.internal);
    ]

let encode = function
  | Ok (t : Manifest_core.t) ->
      `Assoc
        [
          ("v", `Int summary_version);
          ("packages", `List (List.map package_json t.packages));
          ("targets", `List (List.map target_json t.targets));
        ]
  | Error (Manifest_core.Syntax _) ->
      `Assoc [ ("v", `Int summary_version); ("error", `String "syntax") ]
  | Error (Manifest_core.Unsupported _) ->
      `Assoc [ ("v", `Int summary_version); ("error", `String "unsupported") ]

let summarize ~path text =
  Yojson.Safe.to_string (encode (Ocaml_manifest.parse ~path text))

type summary = Parsed of Manifest_core.t | Unparseable of string

let ecosystem_of path =
  match Ocaml_manifest.candidates path with
  | (module M : Manifest_core.S) :: _ -> Some M.ecosystem
  | [] -> None

let list_of key j = match Jsonx.get key j with `List l -> l | _ -> []

let package_of j : Manifest_core.package option =
  Option.map
    (fun name ->
      {
        Manifest_core.name;
        version = Jsonx.str "version" j;
        synopsis = Jsonx.str "synopsis" j;
        description = None;
        dependencies = [];
        dir = Jsonx.str "dir" j;
      })
    (Jsonx.str "name" j)

let target_of j : Manifest_core.target option =
  match (Jsonx.str "name" j, Jsonx.str "kind" j, Jsonx.str "dir" j) with
  | Some name, Some (("library" | "executable") as k), Some dir ->
      Some
        {
          Manifest_core.name;
          public_name = Jsonx.str "public_name" j;
          kind = (if k = "library" then Library else Executable);
          dir;
          package = Jsonx.str "package" j;
          internal = Jsonx.bool "internal" j;
        }
  | _ -> None

let of_summary ~path text =
  match (ecosystem_of path, Jsonx.parse text) with
  | Some ecosystem, Some j when Jsonx.int_opt "v" j = Some summary_version -> (
      match Jsonx.str "error" j with
      | Some (("syntax" | "unsupported") as e) -> Some (Unparseable e)
      | Some _ -> None
      | None ->
          Some
            (Parsed
               {
                 Manifest_core.ecosystem;
                 file = path;
                 packages = List.filter_map package_of (list_of "packages" j);
                 targets = List.filter_map target_of (list_of "targets" j);
                 members = [];
               }))
  | _ -> None
