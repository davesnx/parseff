type json =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | Array of json list
  | Object of (string * json) list
  | Hole

let rec show = function
  | Null -> "null"
  | Bool b -> string_of_bool b
  | Number n -> Printf.sprintf "%g" n
  | String s -> Printf.sprintf "%S" s
  | Array xs -> "[" ^ String.concat ", " (List.map show xs) ^ "]"
  | Object kvs ->
      "{"
      ^ String.concat ", "
          (List.map (fun (k, v) -> Printf.sprintf "%S: %s" k (show v)) kvs)
      ^ "}"
  | Hole -> "<hole>"

let ws = Parseff.skip_whitespace

let string_lit () =
  let _ = Parseff.char '"' in
  let s =
    Parseff.take_while ~label:"string character" (fun c ->
        c <> '"' && c <> '\n' && c <> '\\')
  in
  let _ = Parseff.char '"' in
  s

let string_atom () = ignore (string_lit ())
let pairs = [ ('[', ']'); ('{', '}') ]
let skip_element () = Parseff.skip_nested ~atom:string_atom pairs (fun c -> c = ',')

let comma () =
  let _ = Parseff.char ',' in
  ws ()

let rec value () =
  Parseff.rec_ (fun () ->
      let v =
        match Parseff.peek_char () with
        | Some '{' -> obj ()
        | Some '[' -> arr ()
        | Some '"' -> String (string_lit ())
        | Some 't' -> Parseff.keyword "true"; Bool true
        | Some 'f' -> Parseff.keyword "false"; Bool false
        | Some 'n' -> Parseff.keyword "null"; Null
        | _ -> Parseff.expect "value" (fun () -> Number (Parseff.number ()))
      in
      ws ();
      v)

and arr () =
  Parseff.context ~delimited:true "array" (fun () ->
      let _ = Parseff.char '[' in
      ws ();
      let xs =
        Parseff.list ~sep:comma
          ~close:(fun () -> Parseff.peek_char () = Some ']')
          ~sync:skip_element value
          (fun _ -> Hole)
      in
      let _ = Parseff.require (fun () -> Parseff.char ']') (fun _ -> ']') in
      Array xs)

and obj () =
  Parseff.context ~delimited:true "object" (fun () ->
      let _ = Parseff.char '{' in
      ws ();
      let kvs =
        Parseff.list ~sep:comma
          ~close:(fun () -> Parseff.peek_char () = Some '}')
          ~sync:skip_element member
          (fun _ -> ("<hole>", Hole))
      in
      let _ = Parseff.require (fun () -> Parseff.char '}') (fun _ -> '}') in
      Object kvs)

and member () =
  let k = string_lit () in
  ws ();
  let _ = Parseff.char ':' in
  ws ();
  (k, value ())

let document () =
  ws ();
  value ()

let input =
  {|{
  "name": "parseff",
  "version": "0.6.0"
  "tags": ["ocaml", "parser",],
  "desc": "unclosed,
  "ok": true
}
|}

let () =
  let d = Parseff.Diagnostics.create () in
  let result = Parseff.parse ~diagnostics:d input document in
  (match result with
  | Ok v -> Printf.printf "partial value: %s\n" (show v)
  | Error e ->
      Printf.printf "parse failed:\n%s\n"
        (Parseff.render_error ~name:"bad.json" ~source:input e));
  let entries = Parseff.Diagnostics.to_list d in
  Printf.printf "%d diagnostics\n" (List.length entries);
  List.iter
    (fun { Parseff.Diagnostics.value = e; _ } ->
      print_endline (Parseff.render_error ~name:"bad.json" ~source:input e))
    entries;
  assert (List.length entries = 3);
  match result with
  | Ok
      (Object
         [
           ("name", String "parseff");
           ("version", String "0.6.0");
           ("tags", Array [ String "ocaml"; String "parser"; _ ]);
           (_, Hole);
           ("ok", Bool true);
         ]) ->
      print_endline "partial value: ok"
  | _ -> print_endline "partial value: NOT the expected shape"
