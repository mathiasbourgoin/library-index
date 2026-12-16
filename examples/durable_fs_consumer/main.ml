let () =
  match Durable_fs.root (Filename.get_temp_dir_name ()) with
  | Ok _ -> print_endline "durable_fs consumer: ok"
  | Error _ -> exit 1
