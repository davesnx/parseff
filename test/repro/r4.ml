open Parseff

let errors : error Diagnostics.t = Diagnostics.create ()

let element () =
  skip_whitespace ();
  let start = position () in
  ignore (char '"');
  skip_while (fun c -> c <> '"' && c <> '\n');
  match peek_char () with
  | Some '"' -> ignore (char '"'); `Str
  | _ ->
      (match capture (fun () -> (fail ~from:start "unfinished string" : unit)) with
      | Error e -> warn ~pos:start errors e
      | Ok () -> ());
      ignore (char '"');
      `Str

let list () =
  ignore (char '[');
  let xs =
    sep_by_recover errors
      ~sync:(fun () -> skip_nested [ ('[', ']') ] (fun c -> c = ','))
      element
      (fun () -> skip_whitespace (); char ',')
      (fun _ -> `Hole)
      ()
  in
  skip_whitespace ();
  ignore (char ']');
  List.length xs

let () =
  let input = "[\"a\", \"bc\n, \"d\"]" in
  let r = parse ~diagnostics:errors input list in
  List.iter
    (fun { Diagnostics.value = e; _ } -> print_endline ("recorded: " ^ error_message e))
    (Diagnostics.to_list errors);
  print_endline
    (match r with Ok n -> Printf.sprintf "parse: Ok, %d elements" n | Error e -> "parse: " ^ error_message e)
