open Parseff

let field () = take_while (fun c -> c <> ',' && c <> '\n')
let record () = sep_by ~at_least:1 field (fun () -> char ',')
let guarded () =
  not_followed_by end_of_input;
  record ()

let eol () = ignore (char '\n')

let show rows =
  String.concat " | " (List.map (fun r -> String.concat "," r) rows)

let try_ name p input =
  match parse input p with
  | Ok rows -> Printf.printf "%-28s %-12S -> %d rows: %s\n" name input (List.length rows) (show rows)
  | Error e -> Printf.printf "%-28s %-12S -> error: %s\n" name input (error_message e)

let () =
  List.iter
    (fun input ->
      try_ "sep_by ~trailing:true" (fun () -> sep_by ~trailing:true record eol) input;
      try_ "same, guarded record" (fun () -> sep_by ~trailing:true guarded eol) input)
    [ "a,b\n1,2\n"; "a,b\n1,2"; "a,b\n\n1,2\n" ]
