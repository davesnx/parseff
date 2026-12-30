open Parseff

type sexp = Atom of string | Str of string | List of sexp list | Quote of sexp

let rec show = function
  | Atom a -> a
  | Str s -> Printf.sprintf "%S" s
  | Quote s -> "'" ^ show s
  | List xs -> "(" ^ String.concat " " (List.map show xs) ^ ")"

let skip () =
  skip_whitespace ();
  while peek_char () = Some ';' do
    skip_while (fun c -> c <> '\n');
    skip_whitespace ()
  done

let is_atom c =
  not (is_whitespace c || c = '(' || c = ')' || c = '"' || c = ';' || c = '\'')

let escape () =
  let start = position () in
  let _ = char '\\' in
  match any_char () with
  | 'n' -> '\n'
  | 't' -> '\t'
  | '\\' -> '\\'
  | '"' -> '"'
  | c ->
      fail ~from:start ~upto:(position ())
        ~help:"valid escapes are \\n \\t \\\\ \\\""
        (Printf.sprintf "unknown escape \\%c" c)

let string_lit () =
  context ~delimited:true "string" (fun () ->
      let _ = char '"' in
      let buf = Buffer.create 16 in
      let rec loop () =
        Buffer.add_string buf (take_while (fun c -> c <> '"' && c <> '\\'));
        match peek_char () with
        | Some '\\' ->
            Buffer.add_char buf (escape ());
            loop ()
        | _ -> ignore (char '"')
      in
      loop ();
      Buffer.contents buf)

let rec sexp () =
  rec_ (fun () ->
      let v =
        match peek_char () with
        | Some '(' -> list_ ()
        | Some '"' -> Str (string_lit ())
        | Some '\'' ->
            let _ = char '\'' in
            skip ();
            Quote (sexp ())
        | Some ')' -> fail "unexpected ')'"
        | _ -> Atom (take_while ~at_least:1 ~label:"expression" is_atom)
      in
      skip ();
      v)

and list_ () =
  context ~delimited:true "list" (fun () ->
      let _ = char '(' in
      skip ();
      let xs = many sexp in
      let _ = char ')' in
      List xs)

let program () =
  skip ();
  many sexp

let parse_all input =
  match parse input program with
  | Ok xs -> Ok (String.concat " " (List.map show xs))
  | Error e -> Error (render_error ~name:"in.scm" ~source:input e)

let () =
  let ok = ref true in
  List.iter
    (fun (input, want) ->
      match parse_all input with
      | Ok got when got = want -> Printf.printf "ok   %s\n" got
      | Ok got ->
          ok := false;
          Printf.printf "FAIL %S => %s\n" input got
      | Error msg ->
          ok := false;
          Printf.printf "FAIL %S =>\n%s\n" input msg)
    [
      ("(define (sq x) (* x x))", "(define (sq x) (* x x))");
      ("; header\n(a ; inline\n  b) ; trailing", "(a b)");
      ({|(say "hi \"there\"\n")|}, {|(say "hi \"there\"\n")|});
      ("'(1 2 'x)", "'(1 2 'x)");
      ("()  ( () )", "() (())");
      ("", "");
    ];
  print_endline "--- errors";
  List.iter
    (fun input ->
      match parse_all input with
      | Ok got ->
          ok := false;
          Printf.printf "UNEXPECTED Ok %S => %s\n" input got
      | Error msg -> print_endline msg)
    [
      "(define (f x)\n  (+ x 1)\n";
      "(a b))";
      ")";
      {|(print "bad \q escape")|};
      {|(print "never closed)|};
      "(a 'b ')";
      String.make 200 '(' ^ String.make 200 ')';
    ];
  if not !ok then exit 1
