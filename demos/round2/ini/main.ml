open Parseff

type item = Blank | Section of string | Pair of string * string | Bad

type custom_error += Duplicate_key of string

let is_blank c = c = ' ' || c = '\t'
let is_key c = Parseff.is_ident_char c || c = '-' || c = '.'
let skip_blank () = skip_while is_blank

let rest_of_line () = String.trim (take_while (fun c -> c <> '\n'))

let quoted () =
  let _ = char '"' in
  let s = take_while ~label:"string character" (fun c -> c <> '"' && c <> '\n') in
  let _ = require (fun () -> char '"') (fun _ -> '"') in
  s

let value () =
  match peek_char () with
  | Some '"' ->
      let s = quoted () in
      skip_blank ();
      s
  | _ -> rest_of_line ()

let seen : (string * string) list Ref.t = Ref.create []
let current = Ref.create ""

let section () =
  context ~delimited:true "section header" (fun () ->
      let _ = char '[' in
      skip_blank ();
      let name = take_while ~at_least:1 ~label:"section name" is_key in
      skip_blank ();
      let _ = char ']' in
      skip_blank ();
      Ref.set current name;
      Section name)

let pair () =
  let start = position () in
  let key = take_while ~at_least:1 ~label:"key" is_key in
  let stop = position () in
  skip_blank ();
  let _ = char '=' in
  skip_blank ();
  let v = value () in
  let sec = Ref.get current in
  if List.mem (sec, key) (Ref.get seen) then
    warn ~from:start ~upto:stop (Duplicate_key key)
  else Ref.set seen ((sec, key) :: Ref.get seen);
  Pair (key, v)

let eol () = or_ (fun () -> ignore (char '\n')) end_of_input

let line () =
  skip_blank ();
  let item =
    match peek_char () with
    | Some (';' | '#') ->
        skip_while (fun c -> c <> '\n');
        Blank
    | Some '\n' | None -> Blank
    | Some '[' -> section ()
    | Some _ -> pair ()
  in
  eol ();
  item

let sync () =
  skip_while (fun c -> c <> '\n');
  ignore (optional (fun () -> char '\n'))

let file () = list ~close:(fun () -> false) ~sync line (fun _ -> Bad)

let resolve items =
  let _, acc =
    List.fold_left
      (fun (sec, acc) -> function
        | Section s -> (s, acc)
        | Pair (k, v) -> (sec, ((if sec = "" then k else sec ^ "." ^ k), v) :: acc)
        | Blank | Bad -> (sec, acc))
      ("", []) items
  in
  List.rev acc

let custom = function
  | Duplicate_key k -> Printf.sprintf "duplicate key %S" k
  | _ -> "?"

let input =
  {|; demo config
name = demo
[server]
host = example.com
port = 8080
this line has no equals sign
[database
user = admin
= orphan value
motd = "unterminated
port = 5432
[server.tls]
cert = "/etc/cert.pem"
port = 1
port = 2
last=no-newline|}

let eof_case () =
  Ref.set seen [];
  Ref.set current "";
  let src = "a = 1\nb = \"open" in
  let d = Diagnostics.create () in
  (match parse ~diagnostics:d src file with
  | Ok items ->
      Printf.printf "eof case: Ok, %d keys, %d diagnostics\n"
        (List.length (resolve items)) (Diagnostics.length d);
      assert (resolve items = [ ("a", "1"); ("b", "open") ])
  | Error e ->
      Printf.printf "eof case: Error, %d diagnostics\n%s\n" (Diagnostics.length d)
        (render_error ~name:"eof.ini" ~source:src e))

let () =
  eof_case ();
  Ref.set seen [];
  Ref.set current "";
  let d = Diagnostics.create () in
  let r = parse ~diagnostics:d input file in
  let entries = Diagnostics.to_list d in
  List.iter
    (fun { Diagnostics.value = e; _ } ->
      print_endline (render_error ~name:"demo.ini" ~source:input ~custom e))
    entries;
  match r with
  | Error e ->
      print_endline (render_error ~name:"demo.ini" ~source:input ~custom e);
      exit 1
  | Ok items ->
      let keys = resolve items in
      List.iter (fun (k, v) -> Printf.printf "%s = %S\n" k v) keys;
      let lines =
        List.map
          (fun { Diagnostics.value = e; _ } ->
            match e.location with Some l -> l.line | None -> -1)
          entries
      in
      Printf.printf "diagnostic lines: %s\n"
        (String.concat "," (List.map string_of_int lines));
      assert (lines = [ 6; 7; 9; 10; 11; 15 ]);
      assert (
        keys
        = [
            ("name", "demo");
            ("server.host", "example.com");
            ("server.port", "8080");
            ("server.user", "admin");
            ("server.motd", "unterminated");
            ("server.port", "5432");
            ("server.tls.cert", "/etc/cert.pem");
            ("server.tls.port", "1");
            ("server.tls.port", "2");
            ("server.tls.last", "no-newline");
          ]);
      print_endline "ini: ok"
