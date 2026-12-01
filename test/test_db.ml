(* Schema 5 and its migration (spec li-store-packages US-1): the chain 3 -> 4 -> 5 runs in
   one transaction, rolls back whole on a failure and never writes an FTS table. *)

open Library_index
open Test_support.Support

let contains s sub = Re.execp (Re.compile (Re.str sub)) s
let key = "github:acme/lib"

(* A database holding one repository with a curated note and one indexed document. *)
let populated () =
  let ctx = empty_ctx () in
  let key = Test_support.Doc_fixture.insert_repo ctx ~owner:"acme" "lib" in
  Db.run ctx.db "UPDATE repos SET notes = 'kept' WHERE key = ?" [ Db.text key ];
  let repo_id =
    Option.get
      (Option.join
         (Db.query_one ctx.db "SELECT id FROM repos WHERE key = ?"
            [ Db.text key ]
            (fun r -> Db.to_int_opt r.(0))))
  in
  let doc : Doc_store.doc =
    {
      path = "README.md";
      kind = Doc_select.Readme;
      source = Doc_store.Local;
      text = "# Lib\n\nA library about parsing.\n\n## Usage\n\nCall parse.\n";
      blob_sha = None;
    }
  in
  ignore (Doc_store.write ctx.db ~repo_id ~now:"2026-12-01T00:00:00Z" doc);
  ctx

(* Turn a v5 database into the shape of an older schema, as a binary of that version left
   it. *)
let downgrade (ctx : Ctx.t) ~to_ =
  Db.exec ctx.db "ALTER TABLE documents DROP COLUMN package";
  Db.exec ctx.db "DROP TABLE packages";
  Db.exec ctx.db "DROP TABLE manifests";
  if to_ = 3 then Db.exec ctx.db "ALTER TABLE repos DROP COLUMN created_by_registration";
  Db.set_meta ctx.db "schema_version" (string_of_int to_);
  Db.close ctx.db;
  ctx.db_path

let table_exists db t =
  Db.query db "SELECT count(*) FROM sqlite_master WHERE type = 'table' AND name = ?"
    [ Db.text t ]
    (fun r -> Db.to_int_opt r.(0))
  = [ Some 1 ]

let has_column db table col =
  List.mem (Some 1)
    (Db.query db
       (Printf.sprintf "SELECT count(*) FROM pragma_table_info('%s') WHERE name = ?" table)
       [ Db.text col ]
       (fun r -> Db.to_int_opt r.(0)))

let scalar db sql params =
  Option.join (Db.query_one db sql params (fun r -> Db.to_string_opt r.(0)))

let v4_to_v5 () =
  let path = downgrade (populated ()) ~to_:4 in
  let db = ok_or_fail (Db.open_existing path) in
  Alcotest.(check (option string))
    "version 5" (Some "5")
    (Db.get_meta db "schema_version");
  Alcotest.(check (list (option int)))
    "every document has a NULL package" [ Some 1 ]
    (Db.query db "SELECT count(*) FROM documents WHERE package IS NULL" [] (fun r ->
         Db.to_int_opt r.(0)));
  Alcotest.(check (list (option int)))
    "the document is still there" [ Some 1 ]
    (Db.query db "SELECT count(*) FROM documents" [] (fun r -> Db.to_int_opt r.(0)));
  Alcotest.(check bool) "packages table" true (table_exists db "packages");
  Alcotest.(check bool) "manifests table" true (table_exists db "manifests");
  Alcotest.(check (option string))
    "curated note intact" (Some "kept")
    (scalar db "SELECT notes FROM repos WHERE key = ?" [ Db.text key ]);
  Db.close db

(* A database that already holds an incompatible [packages] table: the ALTER of
   [documents] runs first, then CREATE TABLE packages fails, and nothing may remain. *)
let incompatible db_path =
  let db = Sqlite3.db_open db_path in
  Db.exec db "CREATE TABLE packages (x INTEGER)";
  ignore (Sqlite3.db_close db)

let v3_to_v5_single_transaction () =
  let path = downgrade (populated ()) ~to_:3 in
  incompatible path;
  (* The 3 -> 4 step succeeds, the 4 -> 5 step fails: both are undone. *)
  (match Db.open_existing path with
  | Ok _ -> Alcotest.fail "migrated over an incompatible packages table"
  | Error e ->
      Alcotest.(check bool) "no destructive advice" false (contains e "init --force"));
  let raw = Sqlite3.db_open path in
  Alcotest.(check (option string))
    "still version 3" (Some "3")
    (scalar raw "SELECT v FROM meta WHERE k = 'schema_version'" []);
  Alcotest.(check bool)
    "3 -> 4 step rolled back" false
    (has_column raw "repos" "created_by_registration");
  Alcotest.(check bool) "no package column" false (has_column raw "documents" "package");
  Db.exec raw "DROP TABLE packages";
  ignore (Sqlite3.db_close raw);
  (* Without the obstacle the same chain completes in one open. *)
  let db = ok_or_fail (Db.open_existing path) in
  Alcotest.(check (option string))
    "version 5" (Some "5")
    (Db.get_meta db "schema_version");
  Alcotest.(check bool)
    "registration column" true
    (has_column db "repos" "created_by_registration");
  Alcotest.(check bool) "package column" true (has_column db "documents" "package");
  Alcotest.(check (option string))
    "pre-existing row not registration-created" (Some "0")
    (scalar db "SELECT created_by_registration FROM repos WHERE key = ?" [ Db.text key ]);
  Db.close db;
  (* A second open finds version 5 and migrates nothing. *)
  Db.close (ok_or_fail (Db.open_existing path))

let failure_rolls_back_chain () =
  let path = downgrade (populated ()) ~to_:4 in
  incompatible path;
  (match Db.open_existing path with
  | Ok _ -> Alcotest.fail "migrated over an incompatible packages table"
  | Error _ -> ());
  let raw = Sqlite3.db_open path in
  Alcotest.(check (option string))
    "original version" (Some "4")
    (scalar raw "SELECT v FROM meta WHERE k = 'schema_version'" []);
  Alcotest.(check bool) "no package column" false (has_column raw "documents" "package");
  Alcotest.(check bool) "no manifests table" false (table_exists raw "manifests");
  Alcotest.(check (option string))
    "the incompatible table is untouched" (Some "x")
    (scalar raw "SELECT name FROM pragma_table_info('packages')" []);
  ignore (Sqlite3.db_close raw)

(* Every byte the FTS index holds (its shadow tables) and the chunks it indexes. *)
let fts_state db =
  let dump sql =
    Db.query db sql [] (fun r ->
        String.concat "|" (List.map Sqlite3.Data.to_string_coerce (Array.to_list r)))
  in
  ( dump "SELECT id, block FROM doc_chunks_fts_data ORDER BY id",
    dump "SELECT id, doc_id, ord, title, text FROM doc_chunks ORDER BY id",
    dump "SELECT id, sz FROM doc_chunks_fts_docsize ORDER BY id" )

let fts_untouched () =
  let ctx = populated () in
  let before = fts_state ctx.db in
  let path = downgrade ctx ~to_:4 in
  let db = ok_or_fail (Db.open_existing path) in
  Alcotest.(check bool)
    "FTS shadow tables and chunks identical" true
    (before = fts_state db);
  Db.exec db "INSERT INTO doc_chunks_fts(doc_chunks_fts) VALUES('integrity-check')";
  Alcotest.(check (list (option int)))
    "the index still answers" [ Some 1 ]
    (Db.query db
       "SELECT count(*) FROM doc_chunks_fts WHERE doc_chunks_fts MATCH 'library'" []
       (fun r -> Db.to_int_opt r.(0)));
  Db.close db

let fresh_and_foreign () =
  let ctx = empty_ctx () in
  Alcotest.(check int) "this binary needs 5" 5 Db.schema_version;
  Alcotest.(check (option string))
    "fresh is 5" (Some "5")
    (Db.get_meta ctx.db "schema_version");
  Alcotest.(check bool) "package column" true (has_column ctx.db "documents" "package");
  Alcotest.(check bool) "packages table" true (table_exists ctx.db "packages");
  Alcotest.(check bool) "manifests table" true (table_exists ctx.db "manifests");
  (* A database of a newer schema is never downgraded: the foreign-version message. *)
  Db.set_meta ctx.db "schema_version" "6";
  Db.close ctx.db;
  match Db.open_existing ctx.db_path with
  | Ok _ -> Alcotest.fail "opened a schema-6 file"
  | Error e ->
      Alcotest.(check bool) "names the found version" true (contains e "schema version 6");
      Alcotest.(check bool)
        "names the needed version" true
        (contains e "needs 5" || contains e "version 5");
      Alcotest.(check bool) "foreign message" true (contains e "init --force")

(* The migration runs the very DDL a fresh database gets: same table definitions. *)
let migration_ddl_is_the_fresh_ddl () =
  let sql db =
    Db.query db
      "SELECT name, sql FROM sqlite_master WHERE name IN ('packages', 'manifests') ORDER \
       BY name"
      [] (fun r -> (Db.to_string_opt r.(0), Db.to_string_opt r.(1)))
  in
  let fresh = sql (populated ()).db in
  let path = downgrade (populated ()) ~to_:4 in
  let db = ok_or_fail (Db.open_existing path) in
  Alcotest.(check int) "both tables" 2 (List.length (sql db));
  Alcotest.(check bool) "same definitions" true (fresh = sql db);
  Alcotest.(check bool)
    "exposed DDL is among the statements" true
    (List.mem Schema_sql.packages Schema_sql.statements
    && List.mem Schema_sql.manifests Schema_sql.statements);
  Db.close db

let () =
  run "db"
    [
      ("migration: v4 to v5 no loss", [ Alcotest.test_case "v4 to v5" `Quick v4_to_v5 ]);
      ( "migration: v3 to v5 single transaction",
        [ Alcotest.test_case "v3 to v5" `Quick v3_to_v5_single_transaction ] );
      ( "migration: failure rolls back chain",
        [ Alcotest.test_case "rollback" `Quick failure_rolls_back_chain ] );
      ( "migration: ddl is the fresh ddl",
        [ Alcotest.test_case "ddl" `Quick migration_ddl_is_the_fresh_ddl ] );
      ("migration: fts untouched", [ Alcotest.test_case "fts" `Quick fts_untouched ]);
      ( "migration: fresh v5 and foreign message",
        [ Alcotest.test_case "fresh and foreign" `Quick fresh_and_foreign ] );
    ]
