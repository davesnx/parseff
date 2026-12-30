type stmt = Let of string * int | Hole
let ws () = Parseff.skip_whitespace ()
let ident () = Parseff.take_while ~at_least:1 ~label:"identifier" (fun c -> c >= 'a' && c <= 'z')
let integer () = int_of_string (Parseff.take_while ~at_least:1 ~label:"integer" (fun c -> c >= '0' && c <= '9'))
let statement ~cut () =
  Parseff.context "statement" (fun () ->
      Parseff.literal "let"; if cut then Parseff.cut ();
      ws (); let name = ident () in ws ();
      let _ = Parseff.char '=' in ws ();
      let value = integer () in ws ();
      let _ = Parseff.char ';' in Let (name, value))
let skip_to_semicolon () = Parseff.skip_while (fun c -> c <> ';'); ignore (Parseff.char ';')
let go ~cut ~consume label input =
  let errors = Parseff.Diagnostics.create () in
  let p () = Parseff.many (fun () -> ws (); Parseff.recover errors ~sync:skip_to_semicolon (statement ~cut) (fun _ -> Hole)) () in
  Printf.printf "== %s\n" label;
  (match Parseff.parse ~consume ~diagnostics:errors input p with
   | Ok l -> Printf.printf "Ok, %d stmts\n" (List.length l)
   | Error e -> Printf.printf "Error %d: %s\n" e.range.start (Parseff.error_message e));
  List.iter (fun { Parseff.Diagnostics.pos; value = e; _ } -> Printf.printf "  diag at %d: %s\n" pos (Parseff.error_message e)) (Parseff.Diagnostics.to_list errors)
let () =
  let i = "let x = 1; let y 2" in
  go ~cut:true ~consume:`Partial "cut, partial" i;
  go ~cut:false ~consume:`Partial "no cut, partial" i;
  go ~cut:false ~consume:`All "no cut, complete" i
