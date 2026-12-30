open Parseff

let errors : error Diagnostics.t = Diagnostics.create ()
let ws = skip_whitespace
let is_letter c = c >= 'a' && c <= 'z'

let statement () =
  ws ();
  ignore (take_while ~at_least:1 ~label:"name" is_letter);
  ws ();
  ignore (char ';')

let body () =
  many
    (fun () ->
      ws ();
      ignore (look_ahead (fun () -> satisfy is_letter ~label:"statement"));
      recover errors
        ~sync:(fun () ->
          skip_while (fun c -> c <> ';' && c <> '}');
          ignore (optional (fun () -> char ';') ()))
        statement
        (fun _ -> ()))
    ()

let call () =
  ignore (consume "call");
  let open_paren = position () in
  ignore (char '(');
  ws ();
  context ~delimited:true ~start:open_paren "argument list" (fun () ->
      ignore (consume "fn");
      ws ();
      ignore (char '{');
      ignore (body ());
      ws ();
      ignore (char '}');
      ws ();
      ignore (char ')'))

let input = "call(fn {\n  a;\n  b;\n  c;\n  d d;\n})"

let () =
  match parse ~diagnostics:errors input call with
  | Ok () ->
      List.iter
        (fun { Diagnostics.value = e; _ } -> print_endline (render_error ~source:input e))
        (Diagnostics.to_list errors)
  | Error e -> print_endline (render_error ~source:input e)
