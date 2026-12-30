open Parseff

let () =
  let input = "function() a, b end, 3)" in
  match
    parse ~consume:`Partial input (fun () ->
        let rec func () =
          ignore (consume "function");
          rest ()
        and rest () =
          match optional (fun () -> consume "end") () with
          | Some _ -> ()
          | None ->
              (match optional (fun () -> look_ahead (fun () -> consume "function")) () with
              | Some _ -> func ()
              | None -> ignore (any_char ()));
              rest ()
        in
        skip_nested ~atom:func [ ('(', ')'); ('[', ']'); ('{', '}') ] (fun c -> c = ',');
        position ())
  with
  | Ok p ->
      Printf.printf "skip_nested stopped at offset %d, before %S\n" p
        (String.sub input p (String.length input - p))
  | Error e -> print_endline (error_message e)
