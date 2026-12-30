open Parseff

let () =
  let input = "function() a, b end, 3)" in
  match
    parse ~consume:`Partial input (fun () ->
        skip_nested [ ('(', ')'); ('[', ']'); ('{', '}') ] (fun c -> c = ',');
        position ())
  with
  | Ok p ->
      Printf.printf "skip_nested stopped at offset %d, before %S\n" p
        (String.sub input p (String.length input - p))
  | Error e -> print_endline (error_message e)
