type Parseff.custom_error += Unterminated_block of { start : int }

let region on_fail p () =
  let start = Parseff.position () in
  Parseff.or_ p (fun () -> Parseff.error ~from:start (on_fail ~start)) ()

let block () =
  let _ = Parseff.char '{' in
  let body = Parseff.many Parseff.letter () in
  let _ = Parseff.char '}' in
  body

let rblock = region (fun ~start -> Unterminated_block { start }) block

let show name p input =
  match Parseff.parse input p with
  | Ok _ -> Printf.printf "%-10s %-8S Ok\n" name input
  | Error { kind = Custom (Unterminated_block { start }); range; _ } ->
      Printf.printf "%-10s %-8S Custom start=%d range=%d-%d\n" name input start
        range.start range.stop
  | Error e -> Printf.printf "%-10s %-8S %s\n" name input (Parseff.error_message e)

let () =
  List.iter (show "region" rblock) [ "{abc}"; "{abc"; "{ab1}"; "abc" ];
  let alt () = Parseff.or_ rblock (fun () -> ignore (Parseff.char 'x'); []) () in
  show "in or_" alt "x";
  let cut_block () =
    Parseff.context "block" (fun () ->
        let _ = Parseff.char '{' in
        Parseff.cut ();
        let b = Parseff.many Parseff.letter () in
        let _ = Parseff.char '}' in
        b)
  in
  show "with cut" (region (fun ~start -> Unterminated_block { start }) cut_block) "{abc"
