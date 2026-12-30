let is_plain c = c <> ',' && c <> '"' && c <> '\r' && c <> '\n'

let quoted () =
  Parseff.context ~delimited:true "quoted field" (fun () ->
      let _ = Parseff.char '"' in
      let buf = Buffer.create 16 in
      let rec loop () =
        Buffer.add_string buf (Parseff.take_while (fun c -> c <> '"'));
        let _ = Parseff.char '"' in
        if Parseff.peek_char () = Some '"' then begin
          let _ = Parseff.char '"' in
          Buffer.add_char buf '"';
          loop ()
        end
      in
      loop ();
      Buffer.contents buf
  )

let field () =
  match Parseff.peek_char () with
  | Some '"' -> quoted ()
  | _ -> Parseff.take_while is_plain

let record () = Parseff.sep_by ~at_least:1 field (fun () -> Parseff.char ',')
let eol () = Parseff.or_ (fun () -> Parseff.literal "\r\n") (fun () -> Parseff.literal "\n")

let line () =
  let r = record () in
  Parseff.or_ eol Parseff.end_of_input;
  r

let csv () = Parseff.many ~at_least:1 line

let run name input =
  match Parseff.parse input csv with
  | Ok rows -> Ok rows
  | Error e -> Error (Parseff.render_error ~name ~source:input e)

let () =
  let good =
    "name,quote,n\r\n\"Smith, J\",\"He said \"\"hi\"\"\",3\r\n\"multi\r\nline\",,\r\n"
  in
  (match run "good.csv" good with
  | Ok rows ->
      assert (
        rows
        = [
            [ "name"; "quote"; "n" ];
            [ "Smith, J"; "He said \"hi\""; "3" ];
            [ "multi\r\nline"; ""; "" ];
          ]
      );
      print_endline "good.csv: ok"
  | Error msg ->
      print_endline msg;
      exit 1);
  List.iter
    (fun (name, input) ->
      match run name input with
      | Ok rows ->
          Printf.printf "%s: UNEXPECTED Ok (%d rows)\n" name (List.length rows)
      | Error msg -> print_endline msg)
    [
      ("unterminated.csv", "a,b\r\n1,\"open quote\r\n3,4\r\n");
      ("stray.csv", "a,b\r\n1,\"x\"y,2\r\n");
      ("bare.csv", "a,b\r\n1,x\"y\r\n");
    ]
