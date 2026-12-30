open Parseff

let errors : error Diagnostics.t = Diagnostics.create ()

let integer () =
  skip_whitespace ();
  `Int (int_of_string (take_while ~at_least:1 ~label:"integer" (fun c -> c >= '0' && c <= '9')))

let table () =
  ignore (char '{');
  let xs =
    sep_by_recover errors
      ~sync:(fun () -> skip_nested [ ('{', '}') ] (fun c -> c = ','))
      integer
      (fun () -> skip_whitespace (); char ',')
      (fun _ -> `Hole)
      ()
  in
  skip_whitespace ();
  ignore (char '}');
  xs

let () =
  let input = "{1, 2,}" in
  let r = parse ~diagnostics:errors input table in
  List.iter
    (fun { Diagnostics.value = e; _ } -> print_endline ("recorded: " ^ error_message e))
    (Diagnostics.to_list errors);
  print_endline
    (match r with
    | Ok xs ->
        "parse: Ok ["
        ^ String.concat "; " (List.map (function `Int n -> string_of_int n | `Hole -> "Hole") xs)
        ^ "]"
    | Error e -> "parse: " ^ error_message e)
