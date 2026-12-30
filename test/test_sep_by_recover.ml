open Parseff

type v = Int of int | List of v list | Call of string * v list | Hole

let rec show = function
  | Int n ->
      string_of_int n
  | List xs ->
      "[" ^ String.concat "; " (List.map show xs) ^ "]"
  | Call (f, xs) ->
      f ^ "(" ^ String.concat "; " (List.map show xs) ^ ")"
  | Hole ->
      "_"

let show_result = function
  | Ok v ->
      "Ok " ^ show v
  | Error e ->
      Printf.sprintf "Error at %d: %s" e.range.start (error_message e)

let errors d =
  List.map
    (fun { Diagnostics.value = e; _ } -> (e.range.start, error_message e))
    (Diagnostics.to_list d)

let errs = Alcotest.(list (pair int string))
let is_digit c = c >= '0' && c <= '9'
let is_lower c = c >= 'a' && c <= 'z'
let ws () = skip_whitespace ()

let comma () =
  ws ();
  ignore (char ',');
  ws ()

let rec skip_element ?(depth = 0) () =
  match peek_char () with
  | Some ('(' | '[') ->
      ignore (any_char ());
      skip_element ~depth:(depth + 1) ()
  | Some (')' | ']') when depth > 0 ->
      ignore (any_char ());
      skip_element ~depth:(depth - 1) ()
  | Some (',' | ')' | ']') when depth = 0 ->
      ()
  | Some _ ->
      ignore (any_char ());
      skip_element ~depth ()
  | None ->
      ()

let keep d (inner : error Diagnostics.entry list) =
  List.iter (fun (i : _ Diagnostics.entry) -> warn ~pos:i.pos d i.value) inner

let hole d e inner =
  keep d inner;
  if inner = [] then warn ~pos:e.range.start d e;
  skip_element ();
  Hole

let rec value d () =
  match peek_char () with
  | Some '[' ->
      ignore (char '[');
      ws ();
      let xs =
        sep_by_recover d
          ~until:(fun () -> peek_char () = Some ']')
          (value d) comma (hole d) ()
      in
      ws ();
      ignore (char ']');
      List xs
  | Some c when is_lower c ->
      let name = take_while is_lower in
      ignore (char '(');
      ws ();
      let xs =
        if peek_char () = Some ')' then
          []
        else
          sep_by_recover d (value d) comma (hole d) ()
      in
      ws ();
      ignore (char ')');
      Call (name, xs)
  | _ ->
      Int (int_of_string (take_while ~at_least:1 ~label:"integer" is_digit))

let run input =
  let d = Diagnostics.create () in
  let r = parse ~diagnostics:d input (value d) in
  (show_result r, errors d)

let case input value errors =
  let r, es = run input in
  Alcotest.(check string) (input ^ ": value") value r;
  Alcotest.check errs (input ^ ": errors") errors es

let test_valid () =
  case "[1]" "Ok [1]" [];
  case "f(1, [2, 3], g(4))" "Ok f(1; [2; 3]; g(4))" []

let test_holes () =
  case "f(1, ?, 3, @)" "Ok f(1; _; 3; _)"
    [ (5, "expected integer, found '?'"); (11, "expected integer, found '@'") ];
  case "f(?)" "Ok f(_)" [ (2, "expected integer, found '?'") ]

let test_empty_holes () =
  case "f(1, , 3)" "Ok f(1; _; 3)" [ (5, "expected integer, found ','") ];
  case "f(1,)" "Ok f(1; _)" [ (4, "expected integer, found ')'") ];
  case "f(,)" "Ok f(_; _)"
    [ (2, "expected integer, found ','"); (3, "expected integer, found ')'") ]

let test_until () =
  case "[]" "Ok []" [];
  case "[ ]" "Ok []" [];
  case "[1,]" "Ok [1]" [];
  case "[1, 2 , ]" "Ok [1; 2]" [];
  case "[1, ?, ]" "Ok [1; _]" [ (4, "expected integer, found '?'") ];
  case "[,]" "Ok [_]" [ (1, "expected integer, found ','") ]

let test_ends_at_separator () =
  case "f(1, 2 3)" "Error at 7: expected ')' or ',', found '3'" [];
  case "[1 2]" "Error at 3: expected ',' or ']', found '2'" []

let test_inner_errors () =
  case "f(1, g(? ], 3)" "Ok f(1; _; 3)" [ (7, "expected integer, found '?'") ];
  let d = Diagnostics.create () in
  let outer_only e _ =
    warn ~pos:e.range.start d e;
    skip_element ();
    Hole
  in
  let rec value () =
    match peek_char () with
    | Some c when is_lower c ->
        let name = take_while is_lower in
        ignore (char '(');
        let xs = sep_by_recover d value comma outer_only () in
        ws ();
        ignore (char ')');
        Call (name, xs)
    | _ ->
        Int (int_of_string (take_while ~at_least:1 ~label:"integer" is_digit))
  in
  let r = parse ~diagnostics:d "f(1, g(? ], 3)" value in
  Alcotest.(check string) "value" "Ok f(1; _; 3)" (show_result r);
  Alcotest.check errs "a hole that drops the inner errors keeps the outer one"
    [ (9, "expected ')' or ',', found ']'") ]
    (errors d)

let test_inner_order () =
  let d = Diagnostics.create () in
  let seen = ref [] in
  let element () =
    warn d "a";
    ignore (char 'x');
    warn d "b";
    ignore (char 'y')
  in
  let r =
    parse ~diagnostics:d "xz"
      (sep_by_recover d element comma (fun _ inner ->
           seen :=
             List.map (fun (i : _ Diagnostics.entry) -> (i.pos, i.value)) inner;
           ignore (take 2)
       )
      )
  in
  Alcotest.(check bool) "ok" true (r = Ok [ () ]);
  Alcotest.(check (list (pair int string)))
    "removed diagnostics, in order"
    [ (0, "a"); (1, "b") ]
    !seen;
  Alcotest.(check int) "they are removed" 0 (Diagnostics.length d)

let test_end_of_input () =
  case "f(1, " "Error at 5: expected integer, found end of input" [];
  case "f(1, g(" "Error at 7: expected integer, found end of input" [];
  case "[1, [2" "Error at 6: expected ',' or ']', found end of input" [];
  case "[1, " "Error at 4: expected integer, found end of input" [];
  case "f(" "Error at 2: expected integer, found end of input" []

let test_error_before_end () =
  let d = Diagnostics.create () in
  let word () =
    let start = position () in
    let w = take_while is_lower in
    if peek_char () = None then fail ~from:start "unfinished word";
    w
  in
  let r =
    parse ~diagnostics:d "ab,cd"
      (sep_by_recover d word comma (fun e _ ->
           warn ~pos:e.range.start d e;
           ignore (take_while is_lower);
           "?"
       )
      )
  in
  Alcotest.(check bool) "recovered" true (r = Ok [ "ab"; "?" ]);
  Alcotest.check errs "the error starts before the end of the input"
    [ (3, "unfinished word") ]
    (errors d)

let test_hole_fails () =
  let d = Diagnostics.create () in
  let r =
    parse ~consume:`Partial ~diagnostics:d "1,?"
      (sep_by_recover d digit comma (fun _ _ -> fail "stop"))
  in
  Alcotest.(check string)
    "the list fails" "Error at 2: stop"
    (match r with Ok _ -> "Ok" | Error e -> show_result (Error e));
  let r =
    parse ~consume:`Partial ~diagnostics:d "1,?"
      (or_
         (sep_by_recover d digit comma (fun _ _ -> digit ()))
         (fun () -> [ 0 ])
      )
  in
  Alcotest.(check bool) "a failure of hole can backtrack" true (r = Ok [ 0 ])

let test_no_progress () =
  let d = Diagnostics.create () in
  let r =
    parse ~consume:`Partial ~diagnostics:d "1?"
      (sep_by_recover d digit
         (fun () -> ())
         (fun e _ ->
           warn ~pos:e.range.start d e;
           -1
         )
      )
  in
  Alcotest.(check bool) "stops" true (r = Ok [ 1 ]);
  Alcotest.check errs "the dropped hole records nothing" [] (errors d)

let test_streaming () =
  let inputs =
    [
      "f(1, ?, 3, @)";
      "f(1, , 3)";
      "f(1, g(? ], 3)";
      "[1, ?, ]";
      "[1, [2";
      "f(1, ";
      "f(1, [2, 3], g(4))";
    ]
  in
  List.iter
    (fun input ->
      let d = Diagnostics.create () in
      let r =
        parse_source ~diagnostics:d
          (Source.of_seq (Seq.map (String.make 1) (String.to_seq input)))
          (value d)
      in
      let expected, expected_errors = run input in
      Alcotest.(check string) (input ^ ": value") expected (show_result r);
      Alcotest.check errs (input ^ ": errors") expected_errors (errors d)
    )
    inputs

let test_same_as_sep_by () =
  let plain () = sep_by ~at_least:1 (fun () -> any_char ()) comma () in
  let d = Diagnostics.create () in
  let recovering () =
    sep_by_recover d (fun () -> any_char ()) comma (fun _ _ -> '?') ()
  in
  List.iter
    (fun input ->
      let a = parse ~consume:`Partial input plain in
      let b = parse ~consume:`Partial ~diagnostics:d input recovering in
      Alcotest.(check bool) (input ^ ": same") true (a = b)
    )
    [ ""; "a"; "a,b"; "a, b ,c"; "a b" ]

let test_other_collector () =
  let d = Diagnostics.create () in
  let other = Diagnostics.create () in
  let count = ref (-1) in
  let r =
    parse ~diagnostics:d "?"
      (sep_by_recover other
         (fun () ->
           warn d "inner";
           digit ()
         )
         comma
         (fun _ inner ->
           count := List.length inner;
           ignore (any_char ());
           0
         )
      )
  in
  Alcotest.(check bool) "ok" true (r = Ok [ 0 ]);
  Alcotest.(check int) "no entries from another collector" 0 !count

let test_rollback () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "f(1, ?, 3}"
      (or_ (value d) (fun () ->
           ignore (take_while (fun _ -> true));
           Hole
       )
      )
  in
  Alcotest.(check string) "value" "Ok _" (show_result r);
  Alcotest.check errs "errors of the abandoned branch are removed" [] (errors d)

let test_doc_example () =
  let errors = Diagnostics.create () in
  let expr () = Int (digit ()) in
  let arguments () =
    let _ = char '(' in
    let args =
      sep_by_recover errors
        ~until:(fun () -> peek_char () = Some ')')
        expr
        (fun () -> char ',')
        (fun e _ ->
          warn ~pos:e.range.start errors e;
          skip_while (fun c -> c <> ',' && c <> ')');
          Hole
        )
        ()
    in
    let _ = char ')' in
    args
  in
  let r = parse ~diagnostics:errors "(1,?,4,)" arguments in
  Alcotest.(check bool) "value" true (r = Ok [ Int 1; Hole; Int 4 ]);
  Alcotest.(check int) "one error" 1 (Diagnostics.length errors)

let () =
  let open Alcotest in
  run "sep_by_recover"
    [
      ( "sep_by_recover",
        [
          test_case "valid input" `Quick test_valid;
          test_case "holes" `Quick test_holes;
          test_case "empty holes" `Quick test_empty_holes;
          test_case "until" `Quick test_until;
          test_case "ends where the separator fails" `Quick
            test_ends_at_separator;
          test_case "inner errors" `Quick test_inner_errors;
          test_case "inner errors in order" `Quick test_inner_order;
          test_case "end of input" `Quick test_end_of_input;
          test_case "error that starts before the end" `Quick
            test_error_before_end;
          test_case "hole fails" `Quick test_hole_fails;
          test_case "no progress" `Quick test_no_progress;
          test_case "streaming" `Quick test_streaming;
          test_case "same as sep_by" `Quick test_same_as_sep_by;
          test_case "other collector" `Quick test_other_collector;
          test_case "rollback" `Quick test_rollback;
          test_case "doc example" `Quick test_doc_example;
        ]
      );
    ]
