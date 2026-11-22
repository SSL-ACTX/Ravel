let kind_prefix p =
  let base = Filename.basename p in
  if Filename.check_suffix base ".c" || Filename.check_suffix base ".h" then "c/" ^ base
  else
    let dir = Filename.basename (Filename.dirname p) in
    dir ^ "/" ^ base

let () =
  let inputs =
    Array.to_list Sys.argv
    |> List.tl
    |> List.filter (fun p -> Filename.basename p <> "gen_sdk.exe")
  in
  print_endline "let files : (string * string) list = [";
  List.iter (fun p ->
    let content = In_channel.with_open_bin p In_channel.input_all in
    Printf.printf "  (%S, %S);\n" (kind_prefix p) content
  ) inputs;
  print_endline "]"
