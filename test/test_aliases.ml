(* Sub-package aliases (spec li-store-packages US-6): the names of the packages that get a
   [packages] row resolve to their repository. *)

open Library_index
open Test_support.Support
module P = Test_support.Package_fixture

let strs = Alcotest.(list string)

(* The ids resolve-library-id proposes for a library name. *)
let candidates (ctx : Ctx.t) name =
  match
    Ops.resolve_library_id ctx
      (`Assoc [ ("libraryName", `String name); ("query", `String name) ])
  with
  | Ok j -> (
      match member "candidates" j with
      | `List l -> List.map (fun c -> to_str (member "id" c)) l
      | _ -> [])
  | Error _ -> []

let sub_package_resolves () =
  let ctx, key, _ = P.ctx_with_local () in
  ignore (P.refresh ctx);
  Alcotest.check strs "sub-package name" [ key ] (candidates ctx "bounty_git");
  Alcotest.check strs "another sub-package" [ key ]
    (candidates ctx "bounty_octarizer_findex");
  Alcotest.check strs "the root name still resolves" [ key ]
    (candidates ctx "bounty_octarizer");
  Alcotest.check strs "the opam-only package has no alias" [] (candidates ctx "lonely")

let cap_and_validation () =
  let roots = [ "root-a"; "root-b" ] in
  let names = List.init 250 (fun i -> Printf.sprintf "pkg%03d" i) in
  let invalid = [ String.make 215 'x'; "has\"quote"; ""; "  " ] in
  let got = Manifest.add_package_names roots (List.rev names @ invalid @ [ "Root-A" ]) in
  let extra = List.filter (fun n -> not (List.mem n roots)) got in
  Alcotest.(check int) "200 extra names" 200 (List.length extra);
  Alcotest.check strs "sorted, the smallest ones"
    (List.init 200 (fun i -> Printf.sprintf "pkg%03d" i))
    extra;
  Alcotest.(check bool) "roots kept" true (List.for_all (fun r -> List.mem r got) roots);
  Alcotest.(check bool)
    "invalid names dropped" true
    (List.for_all
       (fun n -> n <> "" && String.length n <= 214 && not (String.contains n '"'))
       got);
  Alcotest.(check bool) "sorted result" true (got = List.sort_uniq compare got);
  Alcotest.(check int)
    "a name equal to a root (case-insensitive) is no extra" 1
    (List.length (List.filter (fun n -> n = "root-a") got));
  (* Root inputs alone: unchanged. *)
  Alcotest.check strs "no packages, no change" roots (Manifest.add_package_names roots []);
  (* Through a refresh: 250 sub-packages of one repository. *)
  let files =
    P.dune_project
    :: List.map (fun n -> (Printf.sprintf "libs/%s/dune" n, P.pub_lib n)) names
  in
  let ctx, key, _ = P.ctx_with_local ~name:"many" ~files () in
  ignore (P.refresh ctx);
  let aliases =
    match
      Db.query ctx.db "SELECT aliases FROM repos WHERE key = ?"
        [ Db.text key ]
        (fun r -> Db.to_string_opt r.(0))
    with
    | [ Some j ] -> Jsonx.stored_strings (Some j)
    | _ -> []
  in
  Alcotest.(check int) "200 sub-package aliases stored" 200 (List.length aliases);
  Alcotest.check strs "the smallest ones, sorted"
    (List.init 200 (fun i -> Printf.sprintf "pkg%03d" i))
    aliases;
  Alcotest.(check int)
    "all 250 packages have a row" 250
    (List.length (P.packages ctx key))

let () =
  run "aliases"
    [
      ( "packages: sub-package resolves",
        [ Alcotest.test_case "case" `Quick sub_package_resolves ] );
      ( "packages: cap 200 and validation",
        [ Alcotest.test_case "case" `Quick cap_and_validation ] );
    ]
