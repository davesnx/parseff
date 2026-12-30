type expr =
  | Num of float
  | Var of string
  | Neg of expr
  | Bin of char * expr * expr
  | Call of string * expr list

let rec show = function
  | Num n -> Printf.sprintf "%g" n
  | Var v -> v
  | Neg e -> Printf.sprintf "(-%s)" (show e)
  | Bin (op, a, b) -> Printf.sprintf "(%s %c %s)" (show a) op (show b)
  | Call (f, args) ->
      Printf.sprintf "%s(%s)" f (String.concat ", " (List.map show args))

let ws = Parseff.skip_whitespace
let tok p = Parseff.lexeme p
let sym c () = tok (fun () -> ignore (Parseff.char c))
let bin c = fun () -> sym c (); fun a b -> Bin (c, a, b)

let is_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let table =
  [
    [ Parseff.infix_left (bin '+'); Parseff.infix_left (bin '-') ];
    [ Parseff.infix_left (bin '*'); Parseff.infix_left (bin '/') ];
    [ Parseff.prefix (fun () -> sym '-' (); fun e -> Neg e) ];
    [ Parseff.infix_right (bin '^') ];
  ]

let rec expr () = Parseff.expression ~operand table

and operand () =
  Parseff.one_of_labeled
    [
      ("number", fun () -> Num (tok Parseff.number));
      ( "name",
        fun () ->
          let name = tok (fun () -> Parseff.identifier is_start Parseff.is_ident_char) in
          match Parseff.peek_char () with
          | Some '(' ->
              sym '(' ();
              let args = Parseff.sep_by (fun () -> Parseff.rec_ expr) (sym ',') in
              sym ')' ();
              Call (name, args)
          | _ -> Var name );
      ( "'('",
        fun () ->
          sym '(' ();
          let e = Parseff.rec_ expr in
          sym ')' ();
          e );
    ]

let program () =
  ws ();
  expr ()

let parse input =
  match Parseff.parse input program with
  | Ok e -> Ok (show e)
  | Error e -> Error (Parseff.render_error ~name:"expr" ~source:input e)

let () =
  List.iter
    (fun (input, want) ->
      match parse input with
      | Ok got when got = want -> Printf.printf "ok   %-24s => %s\n" input got
      | Ok got -> Printf.printf "FAIL %-24s => %s (want %s)\n" input got want
      | Error msg -> Printf.printf "FAIL %-24s =>\n%s\n" input msg)
    [
      ("1 + 2 * 3", "(1 + (2 * 3))");
      ("1 - 2 - 3", "((1 - 2) - 3)");
      ("2 ^ 3 ^ 2", "(2 ^ (3 ^ 2))");
      ("-2 ^ 2", "(-(2 ^ 2))");
      ("- -x", "(-(-x))");
      ("(1 + 2) * 3", "((1 + 2) * 3)");
      ("f(a, b + 1)", "f(a, (b + 1))");
      ("max(1, g(2), -x) * 2", "(max(1, g(2), (-x)) * 2)");
      ("f()", "f()");
      ("2 * -3", "(2 * (-3))");
      ("2 ^ -1", "(2 ^ (-1))");
    ];
  List.iter
    (fun input ->
      match parse input with
      | Ok got -> Printf.printf "UNEXPECTED Ok %s => %s\n" input got
      | Error msg -> print_endline msg)
    [ "1 + * 2"; "f(1, 2"; "1 +"; "(1 + 2" ]
