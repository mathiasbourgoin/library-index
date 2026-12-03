(* Fixtures for the package tests (li-store-packages): an octarizer-like repository as a
   real local git checkout, refreshed through the documents pipeline, and readers of the
   [packages] table and of [documents.package]. Never touches the network or the real
   index. *)

open Library_index
module F = Doc_fixture

let pub_lib name = Printf.sprintf "(library (name %s) (public_name %s))" name name

(* A [dune] file is only read under a directory holding a dune-project. *)
let dune_project = ("dune-project", "(lang dune 3.13)\n")

let opam ?synopsis ?(depends = []) () =
  Printf.sprintf "opam-version: \"2.0\"\n%s%s"
    (match synopsis with Some s -> Printf.sprintf "synopsis: \"%s\"\n" s | None -> "")
    (match depends with
    | [] -> ""
    | l ->
        Printf.sprintf "depends: [ %s ]\n"
          (String.concat " " (List.map (Printf.sprintf "\"%s\"") l)))

(* The shape of the octarizer repository, reduced: a root README mentioning git, two dune
   packages declared in the dune-project, [bounty_git] and [bounty_findex] only named by
   their library, an executable of [bounty_octarizer_findex] under findex/bin, an internal
   findex/jsoo, and an opam-only package without any target. *)
let octarizer_files =
  [
    ("README.md", "# Octarizer\n\nThe octarizer tool about bounties and git history.\n");
    ( "dune-project",
      "(lang dune 3.13)\n\
       (name bounty_octarizer)\n\
       (package (name bounty_octarizer) (synopsis \"The octarizer\"))\n\
       (package (name bounty_octarizer_findex) (synopsis \"Findex\\nfor the octarizer\") \
       (allow_empty))\n" );
    ( "bounty_git.opam",
      opam ~synopsis:"Git helpers for the octarizer" ~depends:[ "zzdepfoo" ] () );
    ("sub/lonely.opam", opam ~synopsis:"Alone" ());
    ("lib/dune", "(library (name octarizer) (public_name bounty_octarizer))");
    ("libs/git/dune", pub_lib "bounty_git");
    ("libs/git/README.md", "# Git\n\nbounty_git reads commits with gitwork.\n");
    ("libs/git/docs/usage.md", "## Usage\n\nCall gitwork on a checkout.\n");
    ("libs/findex/dune", pub_lib "bounty_findex");
    ("libs/findex/README.md", "# Findex library\n\nIndex of findings.\n");
    ( "findex/bin/dune",
      "(executable (name main) (public_name octarizer-findex) (package \
       bounty_octarizer_findex))" );
    ("findex/README.md", "# Findex\n\nThe findex command line tool.\n");
    ("findex/jsoo/dune", "(executable (name findex_js))");
    ("findex/jsoo/README.md", "# Findex in the browser\n\nInternal.\n");
  ]

(* A manifest read as the refresh reads it. *)
let parsed files =
  List.filter_map
    (fun (path, text) -> Result.to_option (Ocaml_manifest.parse ~path text))
    files

let ctx_with_local ?(name = "octarizer") ?(files = octarizer_files) ?what () =
  let ctx = Support.empty_ctx () in
  let dir = Support.temp_dir () in
  F.git_checkout dir files;
  let key = F.insert_repo ctx ~host:"local" ~owner:"" ~local_dir:dir ?what name in
  (ctx, key, dir)

let refresh ?(full = false) (ctx : Ctx.t) =
  F.ingest ~full ctx (F.mixed_env (Fake_forge.create ()))

let repo_id (ctx : Ctx.t) key =
  Option.get
    (Option.join
       (Db.query_one ctx.db "SELECT id FROM repos WHERE key = ?"
          [ Db.text key ]
          (fun r -> Db.to_int_opt r.(0))))

(* [(ecosystem, name, dir, synopsis)] of the [packages] rows, in key order. *)
let packages (ctx : Ctx.t) key =
  Db.query ctx.db
    "SELECT ecosystem, name, dir, synopsis FROM packages WHERE repo_id = ? ORDER BY \
     ecosystem, name"
    [ Db.int (repo_id ctx key) ]
    (fun r ->
      let s i = Db.to_string_opt r.(i) in
      (Option.get (s 0), Option.get (s 1), s 2, s 3))

let doc_package (ctx : Ctx.t) key path =
  Option.join
    (Db.query_one ctx.db "SELECT package FROM documents WHERE repo_id = ? AND path = ?"
       [ Db.int (repo_id ctx key); Db.text path ]
       (fun r -> Db.to_string_opt r.(0)))

let doc_text (ctx : Ctx.t) key path =
  Option.join
    (Db.query_one ctx.db "SELECT text FROM documents WHERE repo_id = ? AND path = ?"
       [ Db.int (repo_id ctx key); Db.text path ]
       (fun r -> Db.to_string_opt r.(0)))

let doc_paths (ctx : Ctx.t) key = List.map (fun (p, _, _) -> p) (F.docs ctx key)
let fiche_paths ctx key = List.filter F.is_fiche (doc_paths ctx key)

let count (ctx : Ctx.t) sql params =
  Option.value ~default:(-1)
    (Option.join (Db.query_one ctx.db sql params (fun r -> Db.to_int_opt r.(0))))
