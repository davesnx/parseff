let digit_value () = Char.code (Parseff.digit ()) - Char.code '0'

let parse_with_pos input parser =
  Parseff.parse ~consume:`Partial input (fun () ->
      let value = parser () in
      (value, Parseff.position ())
  )

let test_literal_success () =
  match parse_with_pos "hello" (fun () -> Parseff.literal "hello") with
  | Ok ((), pos) ->
      Alcotest.(check int) "final position" 5 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_literal_failure () =
  match Parseff.parse "hello" (fun () -> Parseff.literal "world") with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected \"world\", found 'hello'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let check_literal_error offset suffix = function
  | Error { Parseff.kind = Expected { items = Literal s, []; _ }; range; _ } ->
      Alcotest.(check (pair int string))
        "mismatch offset and suffix" (offset, suffix) (range.start, s)
  | Error e ->
      Alcotest.fail (Parseff.error_message e)
  | Ok _ ->
      Alcotest.fail "Expected literal mismatch"

let test_literal_alignment () =
  List.iter
    (fun len ->
      let lit = String.init len (fun i -> Char.chr (65 + (i mod 26))) in
      for off = 0 to 7 do
        let input = String.make off '.' ^ lit ^ "!" in
        let parser () =
          Parseff.advance_to off;
          Parseff.literal lit
        in
        Alcotest.(check (result (pair unit int) reject))
          (Printf.sprintf "length %d at %d" len off)
          (Ok ((), off + len))
          (parse_with_pos input parser);
        for i = 0 to len - 1 do
          let changed = Bytes.of_string input in
          Bytes.set changed (off + i) '?';
          check_literal_error (off + i)
            (String.sub lit i (len - i))
            (Parseff.parse ~consume:`Partial (Bytes.to_string changed) parser)
        done
      done
    )
    [ 7; 8; 9; 15; 16; 17; 31; 32; 33 ]

let test_literal_short_reads () =
  let prefix = "abcdefghijklmno" in
  let suffix = "éqrstuvwxyz" in
  let lit = prefix ^ suffix in
  let parser () = Parseff.literal lit in
  let parse chunks =
    let unexpected () = Alcotest.fail "read past the decisive chunk" in
    let source =
      Parseff.Source.of_seq (Seq.append (List.to_seq chunks) unexpected)
    in
    Parseff.Source.parse ~consume:`Partial source parser
  in
  let len = String.length lit in
  for i = 1 to len - 1 do
    Alcotest.(check (result unit reject))
      (Printf.sprintf "split at %d" i)
      (Ok ())
      (parse [ String.sub lit 0 i; String.sub lit i (len - i) ])
  done;
  check_literal_error 0 lit (parse [ "!" ]);
  check_literal_error 11 ("lmno" ^ suffix) (parse [ "abcdefghijk!mnop" ]);
  check_literal_error 15 suffix (parse [ prefix ^ "\xc3"; "\xa8" ]);
  check_literal_error 15 suffix (Parseff.parse (prefix ^ "èqrstuvwxyz") parser);
  check_literal_error 15 suffix
    (Parseff.Source.parse
       (Parseff.Source.of_seq (List.to_seq [ prefix; "\xc3" ]))
       parser
    )

let caseless_outcome ?(stream = false) input parser =
  let r =
    if stream then
      Parseff.Source.parse
        (Parseff.Source.of_seq (Seq.map (String.make 1) (String.to_seq input)))
        parser
    else
      Parseff.parse input parser
  in
  match r with
  | Ok v ->
      "Ok " ^ v
  | Error e ->
      Printf.sprintf "Error at %d: %s" e.range.start (Parseff.error_message e)

let header () =
  Parseff.literal ~case_sensitive:false "content-length";
  Parseff.take_while (fun _ -> true)

let test_literal_caseless () =
  List.iter
    (fun stream ->
      let check ?stream_expected name input expected =
        let expected =
          match stream_expected with Some e when stream -> e | _ -> expected
        in
        Alcotest.(check string)
          (Printf.sprintf "%s%s" name
             ( if stream then
                 ", stream"
               else
                 ""
             )
          )
          expected
          (caseless_outcome ~stream input header)
      in
      check "lower" "content-length: 1" "Ok : 1";
      check "title" "Content-Length: 1" "Ok : 1";
      check "upper" "CONTENT-LENGTH: 1" "Ok : 1";
      check "mixed" "cOnTeNt-LeNgTh" "Ok ";
      check "mismatch in the middle" "Content-Lenxth"
        "Error at 11: expected \"gth\", found 'xth'"
        ~stream_expected:"Error at 11: expected \"gth\", found 'x'";
      check "a non-letter must be equal" "Content_Length"
        "Error at 7: expected \"-length\", found '_Length'"
        ~stream_expected:"Error at 7: expected \"-length\", found '_'";
      check "end of input inside the word" "CONTENT-"
        "Error at 8: expected \"length\", found end of input"
    )
    [ false; true ];
  List.iter
    (fun (stream, input) ->
      let run case_sensitive =
        caseless_outcome ~stream input (fun () ->
            Parseff.literal ~case_sensitive "content-length";
            Parseff.take_while (fun _ -> true)
        )
      in
      Alcotest.(check string)
        (Printf.sprintf "%S%s: as the default on lowercase input" input
           ( if stream then
               ", stream"
             else
               ""
           )
        )
        (run true) (run false)
    )
    (List.concat_map
       (fun input -> [ (false, input); (true, input) ])
       [
         "content-length: 1";
         "content-lenxth";
         "content_length";
         "content-";
         "";
         "x";
         "content-length\195\169";
         "content-l\195\169ngth";
       ]
    );
  let exact input lit =
    caseless_outcome input (fun () ->
        Parseff.literal ~case_sensitive:false lit;
        "matched"
    )
  in
  Alcotest.(check (list string))
    "only A-Z and a-z fold"
    [
      "Error at 0: expected \"@\", found '`'";
      "Error at 0: expected \"[\", found '{'";
      "Error at 0: expected \"^\", found '~'";
      "Ok matched";
    ]
    [ exact "`" "@"; exact "{" "["; exact "~" "^"; exact "Zz" "zZ" ]

let test_literal_caseless_or () =
  let meth () =
    Parseff.or_
      (fun () ->
        Parseff.literal ~case_sensitive:false "get";
        "GET"
      )
      (fun () ->
        Parseff.literal ~case_sensitive:false "post";
        "POST"
      )
  in
  List.iter
    (fun (input, expected, stream_expected) ->
      Alcotest.(check string) input expected (caseless_outcome input meth);
      Alcotest.(check string)
        (input ^ ", stream") stream_expected
        (caseless_outcome ~stream:true input meth)
    )
    [
      ("Get", "Ok GET", "Ok GET");
      ("pOsT", "Ok POST", "Ok POST");
      ( "Put",
        "Error at 1: expected \"ost\", found 'ut'",
        "Error at 1: expected \"ost\", found 'u'"
      );
    ]

let test_char_success () =
  match parse_with_pos "a" (fun () -> Parseff.char 'a') with
  | Ok (c, pos) ->
      Alcotest.(check char) "matched char" 'a' c;
      Alcotest.(check int) "final position" 1 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_satisfy () =
  let is_digit c = c >= '0' && c <= '9' in
  match
    Parseff.parse "7" (fun () -> Parseff.satisfy ~label:"digit" is_digit)
  with
  | Ok c ->
      Alcotest.(check char) "matched digit" '7' c
  | Error _ ->
      Alcotest.fail "Expected success"

let test_digit () =
  match Parseff.parse "9" Parseff.digit with
  | Ok c ->
      Alcotest.(check char) "parsed digit" '9' c
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sequence () =
  let parser () =
    Parseff.literal "hello";
    Parseff.literal " ";
    Parseff.literal "world"
  in
  match parse_with_pos "hello world" parser with
  | Ok ((), pos) ->
      Alcotest.(check int) "final position" 11 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alternation_left () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "foo";
        "foo"
      )
      (fun () ->
        Parseff.literal "bar";
        "bar"
      )
  in
  match Parseff.parse "foo" parser with
  | Ok s ->
      Alcotest.(check string) "matched left" "foo" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alternation_right () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "foo";
        "foo"
      )
      (fun () ->
        Parseff.literal "bar";
        "bar"
      )
  in
  match Parseff.parse "bar" parser with
  | Ok s ->
      Alcotest.(check string) "matched right" "bar" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alternation_failure () =
  let parser () =
    Parseff.or_
      (fun () -> Parseff.literal "foo")
      (fun () -> Parseff.literal "bar")
  in
  match Parseff.parse "baz" parser with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 2 pos;
      Alcotest.(check string)
        "error message" "expected \"r\", found 'z'" expected
  | Error _ ->
      Alcotest.fail "Expected `Expected error variant"

let test_one_of_failure () =
  let parser () =
    Parseff.one_of
      [
        (fun () -> Parseff.literal "if");
        (fun () -> Parseff.literal "else");
        (fun () -> Parseff.literal "while");
      ]
  in
  match Parseff.parse "xyz" parser with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected \"else\", \"if\", or \"while\", found 'xyz'"
        expected
  | Error _ ->
      Alcotest.fail "Expected `Expected"

let test_many_empty () =
  match Parseff.parse "" (fun () -> Parseff.many Parseff.digit) with
  | Ok lst ->
      Alcotest.(check int) "empty list" 0 (List.length lst)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_many_several () =
  match parse_with_pos "123" (fun () -> Parseff.many Parseff.digit) with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "digits" [ '1'; '2'; '3' ] lst;
      Alcotest.(check int) "final position" 3 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_many1_success () =
  match
    Parseff.parse "456" (fun () -> Parseff.many ~at_least:1 Parseff.digit)
  with
  | Ok lst ->
      Alcotest.(check (list char)) "digits" [ '4'; '5'; '6' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_many1_failure () =
  match
    Parseff.parse "abc" (fun () -> Parseff.many ~at_least:1 Parseff.digit)
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected digit, found 'abc'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_optional_some () =
  match Parseff.parse "x" (fun () -> Parseff.optional Parseff.letter) with
  | Ok (Some c) ->
      Alcotest.(check char) "letter" 'x' c
  | Ok None ->
      Alcotest.fail "Expected Some"
  | Error _ ->
      Alcotest.fail "Expected success"

let test_optional_none () =
  match parse_with_pos "123" (fun () -> Parseff.optional Parseff.letter) with
  | Ok (None, pos) ->
      Alcotest.(check int) "position unchanged" 0 pos
  | Ok (Some _, _) ->
      Alcotest.fail "Expected None"
  | Error _ ->
      Alcotest.fail "Expected success"

let test_end_of_input_success () =
  match Parseff.parse "" Parseff.end_of_input with
  | Ok () ->
      ()
  | Error _ ->
      Alcotest.fail "Expected success"

let test_end_of_input_failure () =
  match Parseff.parse "x" Parseff.end_of_input with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected end of input, found 'x'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_look_ahead_success () =
  let parser () =
    let _ = Parseff.look_ahead Parseff.digit in
    let d = Parseff.digit () in
    d
  in
  match Parseff.parse "5" parser with
  | Ok c ->
      Alcotest.(check char) "digit" '5' c
  | Error _ ->
      Alcotest.fail "Expected success"

let test_look_ahead_no_consume () =
  let parser () =
    let _ = Parseff.look_ahead (fun () -> Parseff.literal "hello") in
    Parseff.literal "hello";
    "hello"
  in
  match Parseff.parse "hello" parser with
  | Ok s ->
      Alcotest.(check string) "matched" "hello" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_commit_noop_outside_frame () =
  match
    parse_with_pos "a" (fun () ->
        Parseff.commit ();
        Parseff.char 'a'
    )
  with
  | Ok (c, pos) ->
      Alcotest.(check char) "char" 'a' c;
      Alcotest.(check int) "position" 1 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_commit_blocks_or_backtracking () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "ab";
        Parseff.commit ();
        let _ = Parseff.char 'x' in
        "left"
      )
      (fun () ->
        Parseff.literal "abcd";
        "abcd"
      )
  in
  match Parseff.parse "abcd" parser with
  | Ok _ ->
      Alcotest.fail "Expected committed branch failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let msg = Parseff.error_message e in
      Alcotest.(check int) "error position" 2 pos;
      Alcotest.(check string) "error message" "expected 'x', found 'cd'" msg
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_commit_stops_many_from_succeeding () =
  let item () =
    let _ = Parseff.char 'a' in
    let _ = Parseff.char ',' in
    Parseff.commit ();
    Parseff.char 'b'
  in
  match Parseff.parse "a,ba,c" (fun () -> Parseff.many item) with
  | Ok _ ->
      Alcotest.fail "Expected committed repetition failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let msg = Parseff.error_message e in
      Alcotest.(check int) "error position" 5 pos;
      Alcotest.(check string) "error message" "expected 'b', found 'c'" msg
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_commit_does_not_escape_look_ahead () =
  let parser () =
    Parseff.or_
      (fun () ->
        let _ =
          Parseff.look_ahead (fun () ->
              Parseff.literal "ab";
              Parseff.commit ();
              Parseff.char 'x'
          )
        in
        Parseff.literal "abcd";
        "abcd"
      )
      (fun () ->
        Parseff.literal "abcd";
        "abcd"
      )
  in
  match Parseff.parse "abcd" parser with
  | Ok s ->
      Alcotest.(check string) "fallback branch" "abcd" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_empty () =
  match
    Parseff.parse "" (fun () ->
        Parseff.sep_by Parseff.digit (fun () -> Parseff.char ',')
    )
  with
  | Ok lst ->
      Alcotest.(check (list char)) "empty" [] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_one () =
  match
    Parseff.parse "5" (fun () ->
        Parseff.sep_by Parseff.digit (fun () -> Parseff.char ',')
    )
  with
  | Ok lst ->
      Alcotest.(check (list char)) "one element" [ '5' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_several () =
  match
    Parseff.parse "1,2,3" (fun () ->
        Parseff.sep_by Parseff.digit (fun () -> Parseff.char ',')
    )
  with
  | Ok lst ->
      Alcotest.(check (list char)) "three elements" [ '1'; '2'; '3' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_between () =
  let parser () =
    Parseff.between
      (fun () -> Parseff.char '(')
      (fun () -> Parseff.char ')')
      Parseff.digit
  in
  match parse_with_pos "(7)" parser with
  | Ok (c, pos) ->
      Alcotest.(check char) "parsed value" '7' c;
      Alcotest.(check int) "final position" 3 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_between_failure_missing_close () =
  let parser () =
    Parseff.between
      (fun () -> Parseff.char '(')
      (fun () -> Parseff.char ')')
      Parseff.digit
  in
  match Parseff.parse "(7" parser with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected ')', found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 2 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_end_by () =
  let parser () = Parseff.end_by Parseff.digit (fun () -> Parseff.char ',') in
  match parse_with_pos "1,2,3," parser with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "parsed list" [ '1'; '2'; '3' ] lst;
      Alcotest.(check int) "final position" 6 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_end_by_empty () =
  let parser () = Parseff.end_by Parseff.digit (fun () -> Parseff.char ',') in
  match parse_with_pos "" parser with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "empty" [] lst;
      Alcotest.(check int) "final position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_end_by1_failure () =
  let parser () =
    Parseff.end_by ~at_least:1 Parseff.digit (fun () -> Parseff.char ',')
  in
  match Parseff.parse "" parser with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected digit, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_end_by1_success () =
  let parser () =
    Parseff.end_by ~at_least:1 Parseff.digit (fun () -> Parseff.char ',')
  in
  match parse_with_pos "1,2,3," parser with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "parsed list" [ '1'; '2'; '3' ] lst;
      Alcotest.(check int) "final position" 6 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_left_left_assoc () =
  let num = Parseff.integer in
  let sub_op () =
    let _ = Parseff.char '-' in
    ( - )
  in
  match parse_with_pos "9-3-1" (fun () -> Parseff.fold_left num sub_op) with
  | Ok (value, pos) ->
      Alcotest.(check int) "left associative" 5 value;
      Alcotest.(check int) "final position" 5 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_right_right_assoc () =
  let num = Parseff.integer in
  let sub_op () =
    let _ = Parseff.char '-' in
    ( - )
  in
  match parse_with_pos "9-3-1" (fun () -> Parseff.fold_right num sub_op) with
  | Ok (value, pos) ->
      Alcotest.(check int) "right associative" 7 value;
      Alcotest.(check int) "final position" 5 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_left_otherwise () =
  let parser () =
    Parseff.fold_left Parseff.integer
      (fun () ->
        let _ = Parseff.char '+' in
        ( + )
      )
      ~otherwise:42
  in
  match parse_with_pos "" parser with
  | Ok (value, pos) ->
      Alcotest.(check int) "otherwise value" 42 value;
      Alcotest.(check int) "final position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_left_non_otherwise () =
  let parser () =
    Parseff.fold_left Parseff.integer
      (fun () ->
        let _ = Parseff.char '+' in
        ( + )
      )
      ~otherwise:42
  in
  match parse_with_pos "1+2+3" parser with
  | Ok (value, pos) ->
      Alcotest.(check int) "combined value" 6 value;
      Alcotest.(check int) "final position" 5 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_right_otherwise () =
  let parser () =
    Parseff.fold_right Parseff.integer
      (fun () ->
        let _ = Parseff.char '+' in
        ( + )
      )
      ~otherwise:42
  in
  match parse_with_pos "" parser with
  | Ok (value, pos) ->
      Alcotest.(check int) "otherwise value" 42 value;
      Alcotest.(check int) "final position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_right_non_otherwise () =
  let parser () =
    Parseff.fold_right Parseff.integer
      (fun () ->
        let _ = Parseff.char '^' in
        fun l r -> int_of_float (float_of_int l ** float_of_int r)
      )
      ~otherwise:42
  in
  match parse_with_pos "2^3^2" parser with
  | Ok (value, pos) ->
      Alcotest.(check int) "combined value" 512 value;
      Alcotest.(check int) "final position" 5 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_right_failing_build () =
  let parser () =
    Parseff.fold_right digit_value (fun () ->
        let _ = Parseff.char '^' in
        fun l r ->
          if l = 0 then
            Char.code (Parseff.char '!')
          else
            (l * 10) + r
    )
  in
  match parse_with_pos "1^2^0^3" parser with
  | Ok (value, pos) ->
      Alcotest.(check int) "chain stops before the third '^'" 30 value;
      Alcotest.(check int) "final position" 5 pos
  | Error e ->
      Alcotest.fail (Parseff.error_message e)

let test_fold_right_long_chain () =
  let n = 10_000 in
  let input = String.concat "^" (List.init n (fun _ -> "1")) in
  let parser () =
    Parseff.fold_right digit_value (fun () ->
        let _ = Parseff.char '^' in
        ( + )
    )
  in
  match Parseff.parse input parser with
  | Ok value ->
      Alcotest.(check int) "sum" n value
  | Error e ->
      Alcotest.fail (Parseff.error_message e)

let test_fold_left_requires_one () =
  let parser () =
    Parseff.fold_left digit_value (fun () ->
        let _ = Parseff.char '+' in
        ( + )
    )
  in
  match Parseff.parse "" parser with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected digit, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_fold_right_requires_one () =
  let parser () =
    Parseff.fold_right digit_value (fun () ->
        let _ = Parseff.char '+' in
        ( + )
    )
  in
  match Parseff.parse "" parser with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected digit, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_count () =
  match Parseff.parse "abc" (fun () -> Parseff.count 3 Parseff.letter) with
  | Ok lst ->
      Alcotest.(check (list char)) "three letters" [ 'a'; 'b'; 'c' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_count_insufficient () =
  match Parseff.parse "ab" (fun () -> Parseff.count 3 Parseff.letter) with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected letter, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 2 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_parse_partial () =
  match
    Parseff.parse ~consume:`Partial "abcXYZ" (fun () ->
        Parseff.literal "abc";
        "abc"
    )
  with
  | Ok s ->
      Alcotest.(check string) "parsed prefix" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_parse_consume_all_requires_eof () =
  let diagnostics = Parseff.Diagnostics.create () in
  let outcome =
    Parseff.parse ~diagnostics "abcXYZ" (fun () -> Parseff.literal "abc")
  in
  match outcome with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error
      ( {
          kind = Expected { items = End_of_input, []; found = Text "XYZ"; _ };
          _;
        } as e
      ) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 3 pos;
      Alcotest.(check int)
        "no diagnostics" 0
        (Parseff.Diagnostics.length diagnostics)
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let diag_list d =
  List.map
    (fun (value : Parseff.error) ->
      let pos = value.range.start in
      (pos, Warning.text value)
    )
    (Parseff.Diagnostics.to_list d)

let test_parse_consume_all_collects_diagnostics () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    Parseff.warn (Warning.W "start");
    Parseff.literal "ok";
    Parseff.warn ~from:0 (Warning.W "forced");
    42
  in
  let outcome = Parseff.parse ~diagnostics "ok" parser in
  match outcome with
  | Ok n ->
      Alcotest.(check int) "value" 42 n;
      let got = diag_list diagnostics in
      Alcotest.(check (list (pair int string)))
        "diagnostics"
        [ (0, "start"); (0, "forced") ]
        got
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_or () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.warn (Warning.W "left");
        Parseff.literal "x"
      )
      (fun () ->
        Parseff.warn (Warning.W "right");
        Parseff.literal "b"
      )
  in
  let outcome = Parseff.parse ~diagnostics "b" parser in
  match outcome with
  | Ok _ ->
      let got = List.map snd (diag_list diagnostics) in
      Alcotest.(check (list string)) "only right diagnostic" [ "right" ] got
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_look_ahead () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    let _ =
      Parseff.look_ahead (fun () ->
          Parseff.warn (Warning.W "peek");
          Parseff.literal "a"
      )
    in
    Parseff.literal "a"
  in
  let outcome = Parseff.parse ~diagnostics "a" parser in
  match outcome with
  | Ok _ ->
      Alcotest.(check int)
        "no leaked diagnostics" 0
        (Parseff.Diagnostics.length diagnostics)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_many_stop () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    let ds =
      Parseff.many (fun () ->
          Parseff.warn (Warning.W "iter");
          Parseff.digit ()
      )
    in
    let _ = Parseff.char 'a' in
    ds
  in
  let outcome = Parseff.parse ~diagnostics "12a" parser in
  match outcome with
  | Ok ds ->
      Alcotest.(check (list char)) "digits" [ '1'; '2' ] ds;
      Alcotest.(check int)
        "only successful iterations" 2
        (Parseff.Diagnostics.length diagnostics)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_zero_width_stop () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    Parseff.many (fun () ->
        Parseff.warn (Warning.W "iter");
        Parseff.optional (fun () -> Parseff.char 'x')
    )
  in
  match Parseff.parse ~diagnostics "xx" parser with
  | Ok items ->
      Alcotest.(check int) "items" 2 (List.length items);
      Alcotest.(check int)
        "the stopping iteration leaves no diagnostic" 2
        (Parseff.Diagnostics.length diagnostics)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_error_contains_diagnostics () =
  let diagnostics = Parseff.Diagnostics.create () in
  let outcome =
    Parseff.parse ~diagnostics "y" (fun () ->
        Parseff.warn (Warning.W "before-failure");
        Parseff.literal "x"
    )
  in
  match outcome with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 0 pos;
      let got = List.map snd (diag_list diagnostics) in
      Alcotest.(check (list string))
        "diagnostics preserved" [ "before-failure" ] got
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_parse_consume_all_preserves_end_of_input_semantics () =
  let ok_outcome =
    Parseff.parse "a" (fun () ->
        let _ = Parseff.char 'a' in
        Parseff.end_of_input ();
        "ok"
    )
  in
  ( match ok_outcome with
  | Ok s ->
      Alcotest.(check string) "explicit eof still works" "ok" s
  | Error _ ->
      Alcotest.fail "Expected success"
  );
  let fail_outcome =
    Parseff.parse "ab" (fun () ->
        let _ = Parseff.char 'a' in
        Parseff.end_of_input ();
        "unreachable"
    )
  in
  match fail_outcome with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "fails at explicit eof position" 1 pos
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_satisfy_failure () =
  match
    Parseff.parse "a" (fun () ->
        Parseff.satisfy ~label:"digit" (fun c -> c >= '0' && c <= '9')
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected digit, found 'a'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_satisfy_default_label () =
  let message input =
    match
      Parseff.parse input (fun () ->
          Parseff.satisfy (fun c -> c >= '0' && c <= '9')
      )
    with
    | Ok _ ->
        Alcotest.fail "Expected failure"
    | Error e ->
        Parseff.error_message e
  in
  Alcotest.(check string)
    "wrong character" "expected matching character, found 'x'" (message "x");
  Alcotest.(check string)
    "end of input" "expected matching character, found end of input" (message "")

let test_satisfy_eof () =
  match
    Parseff.parse "" (fun () ->
        Parseff.satisfy ~label:"digit" (fun c -> c >= '0' && c <= '9')
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected digit, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_char_failure () =
  match Parseff.parse "b" (fun () -> Parseff.char 'a') with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string) "error message" "expected 'a', found 'b'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_look_ahead_failure () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.look_ahead (fun () -> Parseff.literal "xyz")
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected \"xyz\", found 'abc'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_one_of_success () =
  let parser () =
    Parseff.one_of
      [
        (fun () ->
          Parseff.literal "if";
          "if"
        );
        (fun () ->
          Parseff.literal "else";
          "else"
        );
        (fun () ->
          Parseff.literal "while";
          "while"
        );
      ]
  in
  match Parseff.parse "else" parser with
  | Ok s ->
      Alcotest.(check string) "matched second" "else" s
  | Error _ ->
      Alcotest.fail "Expected success"

let raises_invalid_argument f =
  match f () with _ -> false | exception Invalid_argument _ -> true

let test_warn_without_collector () =
  match
    Parseff.parse "ab" (fun () ->
        Parseff.warn (Warning.W "x");
        Parseff.warn ~from:0 ~upto:2 ~help:"h" (Warning.W "y");
        Parseff.literal "ab";
        1
    )
  with
  | Ok n ->
      Alcotest.(check int) "value" 1 n
  | Error e ->
      Alcotest.fail (Parseff.error_message e)

type Parseff.custom_error += Leading_zero

let leading_zero_printer = function
  | Leading_zero ->
      "leading zero"
  | _ ->
      "other"

let severity_name (e : Parseff.error) =
  match e.severity with `Error -> "error" | `Warning -> "warning"

let digits_with_warning () =
  let start = Parseff.position () in
  let s =
    Parseff.take_while ~at_least:1 ~label:"digit" (fun c -> c >= '0' && c <= '9')
  in
  if String.length s > 1 && s.[0] = '0' then
    Parseff.warn ~from:start ~upto:(Parseff.position ()) Leading_zero;
  int_of_string s

let test_warning_next_to_recovered_error () =
  let d = Parseff.Diagnostics.create () in
  let sync () = Parseff.skip_while (fun c -> c <> ';') in
  let item () = Parseff.recover ~sync digits_with_warning (fun _ -> -1) in
  let r =
    Parseff.parse ~diagnostics:d "07;x" (fun () ->
        let a = item () in
        ignore (Parseff.char ';');
        let b = item () in
        (a, b)
    )
  in
  Alcotest.(check (result (pair int int) reject)) "value" (Ok (7, -1)) r;
  Alcotest.(check (list (pair string (triple int int string))))
    "severity, range and message of each entry"
    [
      ("warning", (0, 2, "leading zero"));
      ("error", (3, 4, "expected digit, found 'x'"));
    ]
    (List.map
       (fun (value : Parseff.error) ->
         let pos = value.range.start in
         ( severity_name value,
           ( pos,
             value.range.stop,
             Parseff.error_message ~custom:leading_zero_printer value
           )
         )
       )
       (Parseff.Diagnostics.to_list d)
    );
  match Parseff.Diagnostics.to_list d with
  | [ { kind = Custom Leading_zero; _ }; _ ] ->
      ()
  | _ ->
      Alcotest.fail "expected Custom Leading_zero first"

let test_render_warning () =
  let d = Parseff.Diagnostics.create () in
  let input = "x = 007" in
  ignore
    (Parseff.parse ~diagnostics:d input (fun () ->
         Parseff.context "assignment" (fun () ->
             ignore (Parseff.literal "x = ");
             digits_with_warning ()
         )
     )
    );
  Alcotest.(check (list string))
    "render_error"
    [
      "input:1:5: [warning] leading zero\n\
       1 | x = 007\n\
      \  |     ^^^\n\
      \  * while parsing assignment, from 1:1";
    ]
    (List.map
       (fun (value : Parseff.error) ->
         Parseff.render_error ~name:"input" ~source:input
           ~custom:leading_zero_printer value
       )
       (Parseff.Diagnostics.to_list d)
    )

let test_warning_removed_by_or () =
  let d = Parseff.Diagnostics.create () in
  let r =
    Parseff.parse ~diagnostics:d "07" (fun () ->
        Parseff.or_
          (fun () ->
            ignore (digits_with_warning ());
            Parseff.char 'a'
          )
          (fun () ->
            ignore (Parseff.char '0');
            Parseff.char '7'
          )
    )
  in
  Alcotest.(check (result char reject)) "value" (Ok '7') r;
  Alcotest.(check int) "warning removed" 0 (Parseff.Diagnostics.length d)

let test_warn_range () =
  let d = Parseff.Diagnostics.create () in
  ignore
    (Parseff.parse ~diagnostics:d "abcdef" (fun () ->
         Parseff.literal "abc";
         Parseff.warn (Warning.W "here");
         Parseff.warn ~from:1 (Warning.W "from");
         Parseff.warn ~upto:5 (Warning.W "upto");
         Parseff.warn ~from:5 ~upto:1 (Warning.W "swapped");
         Parseff.literal "def"
     )
    );
  Alcotest.(check (list (triple string int int)))
    "ranges"
    [ ("from", 1, 3); ("swapped", 1, 5); ("here", 3, 3); ("upto", 3, 5) ]
    (List.map
       (fun (value : Parseff.error) ->
         let pos = value.range.start in
         Alcotest.(check int) "pos is the range start" value.range.start pos;
         (Warning.text value, value.range.start, value.range.stop)
       )
       (Parseff.Diagnostics.to_list d)
    )

let test_collector_is_reset_by_each_parse () =
  let diagnostics = Parseff.Diagnostics.create () in
  let run () =
    ignore
      (Parseff.parse ~diagnostics "" (fun () -> Parseff.warn (Warning.W "w")))
  in
  run ();
  run ();
  Alcotest.(check int) "one per parse" 1 (Parseff.Diagnostics.length diagnostics)

let test_collector_in_use_by_a_nested_parse () =
  let diagnostics = Parseff.Diagnostics.create () in
  Alcotest.(check bool)
    "nested parse" true
    (raises_invalid_argument (fun () ->
         Parseff.parse ~diagnostics "" (fun () ->
             Parseff.parse ~diagnostics "" (fun () -> ())
         )
     )
    );
  Alcotest.(check bool)
    "clear while in use" true
    (raises_invalid_argument (fun () ->
         Parseff.parse ~diagnostics "" (fun () ->
             Parseff.Diagnostics.clear diagnostics
         )
     )
    );
  Parseff.Diagnostics.clear diagnostics;
  ignore (Parseff.parse ~diagnostics "" (fun () -> ()));
  Alcotest.(check bool)
    "usable again" true
    (Parseff.Diagnostics.is_empty diagnostics)

type Parseff.custom_error += Duplicate_key of string

let key_value () =
  let seen = ref [] in
  let pair () =
    let k = Parseff.take_while ~at_least:1 ~label:"key" (fun c -> c <> '=') in
    ignore (Parseff.char '=');
    let v = Parseff.take_while ~at_least:1 ~label:"value" (fun c -> c <> ';') in
    if List.mem k !seen then Parseff.warn (Duplicate_key k);
    seen := k :: !seen;
    (k, v)
  in
  Parseff.sep_by pair (fun () -> ignore (Parseff.char ';'))

let duplicates diagnostics =
  List.map
    (fun (e : Parseff.error) ->
      match e.kind with
      | Custom (Duplicate_key k) ->
          (e.range.start, k)
      | _ ->
          Alcotest.fail "expected Duplicate_key"
    )
    (Parseff.Diagnostics.to_list diagnostics)

let test_key_value_duplicates_on_ok () =
  let diagnostics = Parseff.Diagnostics.create () in
  match Parseff.parse ~diagnostics "a=1;b=2;a=3" key_value with
  | Ok pairs ->
      Alcotest.(check (list (pair string string)))
        "pairs"
        [ ("a", "1"); ("b", "2"); ("a", "3") ]
        pairs;
      Alcotest.(check (list (pair int string)))
        "warnings"
        [ (11, "a") ]
        (duplicates diagnostics)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_key_value_duplicates_on_error () =
  let diagnostics = Parseff.Diagnostics.create () in
  match Parseff.parse ~diagnostics "a=1;a=2;b" key_value with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error e ->
      Alcotest.(check int) "error position" 9 e.range.start;
      Alcotest.(check (list (pair int string)))
        "warnings survive the failure"
        [ (7, "a") ]
        (duplicates diagnostics)

type Parseff.custom_error += Bad_value of string

let test_custom_error_extensible () =
  let parser () =
    Parseff.literal "ab";
    Parseff.error (Bad_value "ab")
  in
  match Parseff.parse "abc" parser with
  | Error ({ kind = Custom (Bad_value v); _ } as e) ->
      Alcotest.(check string) "payload" "ab" v;
      Alcotest.(check string)
        "message without a printer" "custom error (no ~custom printer given)"
        (Parseff.error_message e);
      let custom = function
        | Bad_value v ->
            "bad value " ^ v
        | _ ->
            "unknown"
      in
      Alcotest.(check string)
        "message with a printer" "bad value ab"
        (Parseff.error_message ~custom e);
      Alcotest.(check bool)
        "render with a printer" true
        (String.starts_with ~prefix:"1:3: [error] bad value ab"
           (Parseff.render_error ~custom e)
        );
      Alcotest.(check bool)
        "render without a printer" true
        (String.starts_with
           ~prefix:"1:3: [error] custom error (no ~custom printer"
           (Parseff.render_error e)
        )
  | _ ->
      Alcotest.fail "Expected a Bad_value custom error"

let check_trailing_rejected ~found:expected name = function
  | Error
      {
        Parseff.kind =
          Expected { items = End_of_input, []; found = Text found; _ };
        range;
        _;
      } ->
      Alcotest.(check string) (name ^ " found") expected found;
      Alcotest.(check int) (name ^ " offset") 3 range.start
  | Error e ->
      Alcotest.failf "%s: unexpected error %s" name (Parseff.error_message e)
  | Ok _ ->
      Alcotest.failf "%s: expected failure" name

let test_consume_default_and_partial () =
  let parser () =
    Parseff.literal "abc";
    "abc"
  in
  check_trailing_rejected ~found:"XYZ" "parse" (Parseff.parse "abcXYZ" parser);
  ( match Parseff.parse "abc" parser with
  | Ok s ->
      Alcotest.(check string) "all consumed" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success"
  );
  ( match Parseff.parse ~consume:`Partial "abcXYZ" parser with
  | Ok s ->
      Alcotest.(check string) "partial" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success"
  );
  let source () =
    Parseff.Source.of_seq (List.to_seq [ "a"; "bc"; "X"; "YZ" ])
  in
  check_trailing_rejected ~found:"X" "Source.parse"
    (Parseff.Source.parse (source ()) parser);
  match Parseff.Source.parse ~consume:`Partial (source ()) parser with
  | Ok s ->
      Alcotest.(check string) "partial streaming" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_warn_pos_nonzero () =
  let diagnostics = Parseff.Diagnostics.create () in
  let outcome =
    Parseff.parse ~diagnostics "ab" (fun () ->
        Parseff.literal "ab";
        Parseff.warn ~from:5 ~upto:5 (Warning.W "at-five");
        42
    )
  in
  match outcome with
  | Ok n ->
      Alcotest.(check int) "value" 42 n;
      let got = diag_list diagnostics in
      Alcotest.(check (list (pair int string)))
        "diagnostics"
        [ (5, "at-five") ]
        got
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_in_source_order () =
  let diagnostics = Parseff.Diagnostics.create () in
  let outcome =
    Parseff.parse ~diagnostics "abcd" (fun () ->
        Parseff.literal "abcd";
        Parseff.warn ~from:3 (Warning.W "third");
        Parseff.warn ~from:1 (Warning.W "first");
        Parseff.warn ~from:2 (Warning.W "same-a");
        Parseff.warn ~from:2 (Warning.W "same-b");
        Parseff.warn ~from:0 (Warning.W "zero")
    )
  in
  match outcome with
  | Ok () ->
      Alcotest.(check (list (pair int string)))
        "diagnostics"
        [
          (0, "zero"); (1, "first"); (2, "same-a"); (2, "same-b"); (3, "third");
        ]
        (diag_list diagnostics)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_success () =
  match Parseff.parse "a" Parseff.letter with
  | Ok c ->
      Alcotest.(check char) "lowercase" 'a' c
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_failure () =
  match Parseff.parse "1" Parseff.letter with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected letter, found '1'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_skip_while () =
  match
    parse_with_pos "   hello" (fun () ->
        Parseff.skip_while (fun c -> c = ' ');
        Parseff.literal "hello";
        "hello"
    )
  with
  | Ok (s, pos) ->
      Alcotest.(check string) "matched" "hello" s;
      Alcotest.(check int) "final position" 8 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_expect_relabels_parse_error () =
  match
    Parseff.parse "abc" (fun () -> Parseff.expect "a digit (0-9)" Parseff.digit)
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected a digit (0-9), found 'abc'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_expect_success () =
  match
    Parseff.parse "5" (fun () -> Parseff.expect "a digit (0-9)" Parseff.digit)
  with
  | Ok c ->
      Alcotest.(check char) "digit" '5' c
  | Error _ ->
      Alcotest.fail "Expected success"

type Parseff.custom_error +=
  | Too_big of int
  | Custom_error of string
  | Boom_msg of string

let test_expect_custom_error_passthrough () =
  match
    Parseff.parse "5" (fun () ->
        Parseff.expect "a small number" (fun () ->
            let n = Parseff.integer () in
            if n > 3 then
              Parseff.error (Too_big n)
            else
              n
        )
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Custom (Too_big n); _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 1 pos;
      Alcotest.(check int) "custom error value" 5 n
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "Custom error was swallowed by expect"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_expect_relabels_or_error () =
  match
    Parseff.parse "xyz" (fun () ->
        Parseff.expect "a keyword" (fun () ->
            Parseff.one_of
              [
                (fun () -> Parseff.literal "if");
                (fun () -> Parseff.literal "else");
              ]
        )
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected a keyword, found 'xyz'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_one_of_labeled_success () =
  match
    Parseff.parse "hello" (fun () ->
        Parseff.one_of_labeled
          [
            ( "number",
              fun () ->
                Parseff.literal "123";
                "123"
            );
            ( "greeting",
              fun () ->
                Parseff.literal "hello";
                "hello"
            );
          ]
    )
  with
  | Ok s ->
      Alcotest.(check string) "matched second" "hello" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_one_of_labeled_failure () =
  match
    Parseff.parse "xyz" (fun () ->
        Parseff.one_of_labeled
          [
            ("number", fun () -> Parseff.literal "123");
            ("greeting", fun () -> Parseff.literal "hello");
          ]
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected greeting or number, found 'xyz'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_one_of_labeled_custom_error_passthrough () =
  match
    Parseff.parse "5" (fun () ->
        Parseff.one_of_labeled
          [
            ( "validated",
              fun () ->
                let n = Parseff.integer () in
                if n > 3 then
                  Parseff.error (Too_big n)
                else
                  n
            );
          ]
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error { kind = Custom (Too_big n); _ } ->
      Alcotest.(check int) "custom error value" 5 n
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "Custom error was swallowed by one_of_labeled"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_error_custom_type () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.literal "abc";
        Parseff.error (Custom_error "bad")
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Custom (Custom_error msg); _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 3 pos;
      Alcotest.(check string) "error message" "bad" msg
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "error should not produce `Expected"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_error_distinct_from_fail () =
  let fail_result = Parseff.parse "" (fun () -> Parseff.fail "boom") in
  let error_result =
    Parseff.parse "" (fun () -> Parseff.error (Boom_msg "boom"))
  in
  ( match fail_result with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "fail message" "boom" msg
  | _ ->
      Alcotest.fail "Expected Failed from fail"
  );
  match error_result with
  | Error { kind = Custom (Boom_msg msg); _ } ->
      Alcotest.(check string) "error message" "boom" msg
  | _ ->
      Alcotest.fail "Expected `Boom from error"

let test_fail_produces_failure () =
  match Parseff.parse "abc" (fun () -> Parseff.fail "bad value") with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "bad value" msg
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "fail should not produce `Expected"
  | _ ->
      Alcotest.fail "Expected Failed error"

let test_failure_punches_through_or () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "abc";
            Parseff.fail "validation failed"
          )
          (fun () -> "fallback")
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "validation failed" msg
  | Ok v ->
      Alcotest.fail
        (Printf.sprintf
           "Expected Failed but got Ok %S — or_ should not catch Failed" v
        )
  | Error _ ->
      Alcotest.fail "Expected Failed error"

let test_expected_caught_by_or () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "xyz";
            "xyz"
          )
          (fun () ->
            Parseff.literal "abc";
            "abc"
          )
    )
  with
  | Ok s ->
      Alcotest.(check string) "or_ backtracks on Expected" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success from or_ backtracking"

let test_failure_punches_through_many () =
  let counter = ref 0 in
  match
    Parseff.parse "aaab" (fun () ->
        Parseff.many (fun () ->
            incr counter;
            if !counter > 2 then
              Parseff.fail "too many"
            else
              Parseff.literal "a"
        )
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "too many" msg
  | Ok _ ->
      Alcotest.fail "Expected Failed but got Ok — many should not catch Failed"
  | Error _ ->
      Alcotest.fail "Expected Failed error"

let test_failure_punches_through_optional () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.optional (fun () ->
            Parseff.literal "abc";
            Parseff.fail "nope"
        )
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "nope" msg
  | Ok _ ->
      Alcotest.fail
        "Expected Failed but got Ok — optional should not catch Failed"
  | Error _ ->
      Alcotest.fail "Expected Failed error"

let test_failure_punches_through_look_ahead () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.look_ahead (fun () ->
            Parseff.literal "abc";
            Parseff.fail "look_ahead fail"
        )
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "look_ahead fail" msg
  | Ok _ ->
      Alcotest.fail
        "Expected Failed but got Ok — look_ahead should not catch Failed"
  | Error _ ->
      Alcotest.fail "Expected Failed error"

let test_failure_punches_through_expect () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.expect "a number" (fun () ->
            Parseff.literal "abc";
            Parseff.fail "not a valid number"
        )
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "not a valid number" msg
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "expect should not catch Failed"
  | Ok _ ->
      Alcotest.fail "Expected Failed error"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_failure_punches_through_one_of_labeled () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.one_of_labeled
          [
            ( "first",
              fun () ->
                Parseff.literal "abc";
                Parseff.fail "bad value"
            );
            ("second", fun () -> Parseff.literal "xyz");
          ]
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "bad value" msg
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "one_of_labeled should not catch Failed"
  | Ok _ ->
      Alcotest.fail "Expected Failed error"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_literal_produces_expected () =
  match Parseff.parse "abc" (fun () -> Parseff.literal "xyz") with
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      ()
  | _ ->
      Alcotest.fail "literal mismatch should produce `Expected"

let test_satisfy_produces_expected () =
  match
    Parseff.parse "a" (fun () ->
        Parseff.satisfy ~label:"digit" (fun c -> c >= '0' && c <= '9')
    )
  with
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let msg = Parseff.error_message e in
      Alcotest.(check string) "expected message" "expected digit, found 'a'" msg
  | _ ->
      Alcotest.fail "satisfy mismatch should produce `Expected"

let test_one_of_produces_expected () =
  match
    Parseff.parse "c" (fun () ->
        Parseff.one_of
          [ (fun () -> Parseff.literal "a"); (fun () -> Parseff.literal "b") ]
    )
  with
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      ()
  | _ ->
      Alcotest.fail "one_of failure should produce `Expected"

let test_take_while_at_least_produces_expected () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.take_while ~at_least:1
          (fun c -> c >= '0' && c <= '9')
          ~label:"digit"
    )
  with
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let msg = Parseff.error_message e in
      Alcotest.(check string)
        "expected message" "expected digit, found 'abc'" msg
  | _ ->
      Alcotest.fail "take_while ~at_least failure should produce `Expected"

let test_failure_with_streaming () =
  let src = Parseff.Source.of_string "abc" in
  match
    Parseff.Source.parse src (fun () ->
        Parseff.literal "abc";
        Parseff.fail "stream fail"
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "stream fail" msg
  | Ok _ ->
      Alcotest.fail "Expected Failed error"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_failure_punches_through_or_streaming () =
  let src = Parseff.Source.of_string "abc" in
  match
    Parseff.Source.parse src (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "abc";
            Parseff.fail "stream validation failed"
          )
          (fun () -> "fallback")
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "stream validation failed" msg
  | Ok _ ->
      Alcotest.fail
        "Expected Failed — or_ should not catch Failed in streaming mode"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_whitespace () =
  for n = 31 to 65 do
    let spaces = String.make n ' ' in
    let input = spaces ^ "\t\nX" ^ spaces in
    let parser () =
      Parseff.skip_whitespace ();
      Parseff.literal "X";
      Parseff.whitespace ()
    in
    Alcotest.(check (result string reject))
      "stop at first non-whitespace" (Ok spaces)
      (Result.map_error Parseff.error_message (Parseff.parse input parser))
  done;
  match
    Parseff.parse ~consume:`Partial "  \t\nX" (fun () -> Parseff.whitespace ())
  with
  | Ok s ->
      Alcotest.(check string) "whitespace" "  \t\n" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_whitespace_empty () =
  match
    Parseff.parse ~consume:`Partial "abc" (fun () -> Parseff.whitespace ())
  with
  | Ok s ->
      Alcotest.(check string) "no whitespace" "" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_whitespace1_success () =
  match
    Parseff.parse ~consume:`Partial "  \tX" (fun () ->
        Parseff.whitespace ~at_least:1 ()
    )
  with
  | Ok s ->
      Alcotest.(check string) "whitespace" "  \t" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_whitespace1_failure () =
  match Parseff.parse "abc" (fun () -> Parseff.whitespace ~at_least:1 ()) with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected whitespace, found 'abc'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_alphanum_letter () =
  match Parseff.parse "a" Parseff.alphanum with
  | Ok c ->
      Alcotest.(check char) "letter" 'a' c
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alphanum_digit () =
  match Parseff.parse "5" Parseff.alphanum with
  | Ok c ->
      Alcotest.(check char) "digit" '5' c
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alphanum_failure () =
  match Parseff.parse "!" Parseff.alphanum with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected alphanumeric, found '!'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_sep_by_take_empty () =
  let is_alpha c = c >= 'a' && c <= 'z' in
  match
    Parseff.parse "" (fun () ->
        Parseff.sep_by_take ~ws:Parseff.is_whitespace ~sep:',' is_alpha
    )
  with
  | Ok lst ->
      Alcotest.(check (list string)) "empty" [] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_take_single () =
  let is_alpha c = c >= 'a' && c <= 'z' in
  match
    Parseff.parse "hello" (fun () ->
        Parseff.sep_by_take ~ws:Parseff.is_whitespace ~sep:',' is_alpha
    )
  with
  | Ok lst ->
      Alcotest.(check (list string)) "single" [ "hello" ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_take_several () =
  let is_alpha c = c >= 'a' && c <= 'z' in
  match
    Parseff.parse "a , b , c" (fun () ->
        Parseff.sep_by_take ~ws:Parseff.is_whitespace ~sep:',' is_alpha
    )
  with
  | Ok lst ->
      Alcotest.(check (list string)) "three items" [ "a"; "b"; "c" ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_take_span_empty () =
  let is_alpha c = c >= 'a' && c <= 'z' in
  match
    Parseff.parse "" (fun () ->
        Parseff.Slice.sep_by_take ~ws:Parseff.is_whitespace ~sep:',' is_alpha
    )
  with
  | Ok lst ->
      Alcotest.(check int) "empty" 0 (List.length lst)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_take_span_several () =
  let is_alpha c = c >= 'a' && c <= 'z' in
  match
    Parseff.parse "aa , bb , cc" (fun () ->
        Parseff.Slice.sep_by_take ~ws:Parseff.is_whitespace ~sep:',' is_alpha
    )
  with
  | Ok spans ->
      let strs = List.map Parseff.Slice.to_string spans in
      Alcotest.(check (list string)) "three items" [ "aa"; "bb"; "cc" ] strs;
      let lengths = List.map Parseff.Slice.length spans in
      Alcotest.(check (list int)) "lengths" [ 2; 2; 2 ] lengths
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_span () =
  match
    parse_with_pos "aaabbb" (fun () ->
        let sp = Parseff.Slice.take_while (fun c -> c = 'a') in
        (Parseff.Slice.to_string sp, Parseff.Slice.length sp)
    )
  with
  | Ok ((s, len), pos) ->
      Alcotest.(check string) "span string" "aaa" s;
      Alcotest.(check int) "span length" 3 len;
      Alcotest.(check int) "parser position" 3 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_span_empty () =
  match
    Parseff.parse ~consume:`Partial "xyz" (fun () ->
        let sp = Parseff.Slice.take_while (fun c -> c = 'a') in
        (Parseff.Slice.to_string sp, Parseff.Slice.length sp)
    )
  with
  | Ok (s, len) ->
      Alcotest.(check string) "empty span" "" s;
      Alcotest.(check int) "zero length" 0 len
  | Error _ ->
      Alcotest.fail "Expected success"

let span_at buf off len =
  match
    Parseff.parse ~consume:`Partial buf (fun () ->
        ignore (Parseff.take off);
        Parseff.Slice.take len
    )
  with
  | Ok sp ->
      sp
  | Error e ->
      Alcotest.fail (Parseff.error_message e)

let test_span_to_string_valid () =
  let buf = "abcdefghijk" in
  List.iter
    (fun (off, len, expected) ->
      Alcotest.(check string)
        (Printf.sprintf "off %d len %d" off len)
        expected
        (Parseff.Slice.to_string (span_at buf off len))
    )
    [
      (3, 0, "");
      (11, 0, "");
      (4, 1, "e");
      (1, 2, "bc");
      (2, 8, "cdefghij");
      (1, 9, "bcdefghij");
      (0, 11, buf);
    ]

let test_span_get () =
  let sp = span_at "abcdef" 2 3 in
  Alcotest.(check (list char))
    "bytes" [ 'c'; 'd'; 'e' ]
    (List.init (Parseff.Slice.length sp) (Parseff.Slice.get sp));
  List.iter
    (fun i ->
      Alcotest.check_raises (Printf.sprintf "index %d" i)
        (Invalid_argument "Parseff.Slice.get") (fun () ->
          ignore (Parseff.Slice.get sp i)
      )
    )
    [ -1; 3; 4; max_int; min_int ]

let check_location msg (offset, line, col) (actual : Parseff.location) =
  Alcotest.(check int) (msg ^ " offset") offset actual.offset;
  Alcotest.(check int) (msg ^ " line") line actual.line;
  Alcotest.(check int) (msg ^ " col") col actual.byte_col

let test_location_at_start () =
  match
    Parseff.parse ~consume:`Partial "hello" (fun () -> Parseff.location ())
  with
  | Ok loc ->
      check_location "start" (0, 1, 1) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_after_literal () =
  let parser () =
    Parseff.literal "hello";
    Parseff.location ()
  in
  match Parseff.parse ~consume:`Partial "hello world" parser with
  | Ok loc ->
      check_location "after literal" (5, 1, 6) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_multiline () =
  let input = "aaa\nbbb\nccc" in
  let parser () =
    Parseff.literal "aaa\nbbb\nc";
    Parseff.location ()
  in
  match Parseff.parse ~consume:`Partial input parser with
  | Ok loc ->
      check_location "multiline" (9, 3, 2) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_column_resets () =
  let input = "abc\nde" in
  let parser () =
    Parseff.literal "abc\nd";
    Parseff.location ()
  in
  match Parseff.parse ~consume:`Partial input parser with
  | Ok loc ->
      check_location "col reset" (5, 2, 2) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_multiple_calls () =
  let input = "aa\nbb\ncc" in
  let parser () =
    Parseff.literal "aa";
    let loc1 = Parseff.location () in
    Parseff.literal "\nbb\nc";
    let loc2 = Parseff.location () in
    (loc1, loc2)
  in
  match Parseff.parse ~consume:`Partial input parser with
  | Ok (loc1, loc2) ->
      check_location "first" (2, 1, 3) loc1;
      check_location "second" (7, 3, 2) loc2
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_at_newline () =
  let input = "ab\ncd" in
  let parser () =
    Parseff.literal "ab";
    let loc1 = Parseff.location () in
    Parseff.literal "\n";
    let loc2 = Parseff.location () in
    (loc1, loc2)
  in
  match Parseff.parse ~consume:`Partial input parser with
  | Ok (loc1, loc2) ->
      check_location "before newline" (2, 1, 3) loc1;
      check_location "after newline" (3, 2, 1) loc2
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_backtracking () =
  let input = "aaa\nbbb" in
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "aaa\nbbb\nccc";
        ()
      )
      (fun () ->
        Parseff.literal "aaa\nb";
        ()
      );
    Parseff.location ()
  in
  match Parseff.parse ~consume:`Partial input parser with
  | Ok loc ->
      check_location "after backtrack" (5, 2, 2) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_empty_input () =
  match Parseff.parse "" (fun () -> Parseff.location ()) with
  | Ok loc ->
      check_location "empty" (0, 1, 1) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let test_location_of_position_basic () =
  let input = "aaa\nbbb\nccc" in
  let loc = Parseff.location_of_position input 0 in
  check_location "start" (0, 1, 1) loc;
  let loc = Parseff.location_of_position input 3 in
  check_location "end of line 1" (3, 1, 4) loc;
  let loc = Parseff.location_of_position input 4 in
  check_location "start of line 2" (4, 2, 1) loc;
  let loc = Parseff.location_of_position input 8 in
  check_location "start of line 3" (8, 3, 1) loc;
  let loc = Parseff.location_of_position input 10 in
  check_location "end of input" (10, 3, 3) loc

let test_location_of_position_empty () =
  let loc = Parseff.location_of_position "" 0 in
  check_location "empty" (0, 1, 1) loc

let test_location_of_position_single_line () =
  let input = "hello" in
  let loc = Parseff.location_of_position input 3 in
  check_location "mid" (3, 1, 4) loc

let test_location_with_position () =
  let input = "aa\nbb" in
  let parser () =
    Parseff.literal "aa\nb";
    let pos = Parseff.position () in
    let loc = Parseff.location () in
    (pos, loc)
  in
  match Parseff.parse ~consume:`Partial input parser with
  | Ok (pos, loc) ->
      Alcotest.(check int) "position matches" pos loc.offset;
      check_location "loc" (4, 2, 2) loc
  | Error _ ->
      Alcotest.fail "Expected success"

let () =
  let open Alcotest in
  run "Parseff Primitives"
    [
      ( "basic",
        [
          test_case "literal success" `Quick test_literal_success;
          test_case "literal failure" `Quick test_literal_failure;
          test_case "literal alignment and mismatches" `Quick
            test_literal_alignment;
          test_case "literal short reads and UTF-8" `Quick
            test_literal_short_reads;
          test_case "literal, case insensitive" `Quick test_literal_caseless;
          test_case "literal, case insensitive, in or_" `Quick
            test_literal_caseless_or;
          test_case "char success" `Quick test_char_success;
          test_case "char failure" `Quick test_char_failure;
          test_case "satisfy" `Quick test_satisfy;
          test_case "satisfy failure" `Quick test_satisfy_failure;
          test_case "satisfy default label" `Quick test_satisfy_default_label;
          test_case "satisfy eof" `Quick test_satisfy_eof;
          test_case "digit" `Quick test_digit;
          test_case "letter success" `Quick test_letter_success;
          test_case "letter failure" `Quick test_letter_failure;
          test_case "alphanum letter" `Quick test_alphanum_letter;
          test_case "alphanum digit" `Quick test_alphanum_digit;
          test_case "alphanum failure" `Quick test_alphanum_failure;
          test_case "any_char" `Quick (fun () ->
              match Parseff.parse "x" Parseff.any_char with
              | Ok c ->
                  Alcotest.(check char) "any" 'x' c
              | Error _ ->
                  Alcotest.fail "Expected success"
          );
        ]
      );
      ( "sequencing",
        [
          test_case "sequence" `Quick test_sequence;
          test_case "alternation left" `Quick test_alternation_left;
          test_case "alternation right" `Quick test_alternation_right;
          test_case "alternation failure" `Quick test_alternation_failure;
          test_case "one_of success" `Quick test_one_of_success;
          test_case "one_of failure" `Quick test_one_of_failure;
        ]
      );
      ( "repetition",
        [
          test_case "many empty" `Quick test_many_empty;
          test_case "many several" `Quick test_many_several;
          test_case "many1 success" `Quick test_many1_success;
          test_case "many1 failure" `Quick test_many1_failure;
          test_case "optional some" `Quick test_optional_some;
          test_case "optional none" `Quick test_optional_none;
          test_case "count" `Quick test_count;
          test_case "count insufficient" `Quick test_count_insufficient;
        ]
      );
      ( "separators",
        [
          test_case "sep_by empty" `Quick test_sep_by_empty;
          test_case "sep_by one" `Quick test_sep_by_one;
          test_case "sep_by several" `Quick test_sep_by_several;
          test_case "between" `Quick test_between;
          test_case "between missing close" `Quick
            test_between_failure_missing_close;
          test_case "end_by" `Quick test_end_by;
          test_case "end_by empty" `Quick test_end_by_empty;
          test_case "end_by1 failure" `Quick test_end_by1_failure;
          test_case "end_by1 success" `Quick test_end_by1_success;
          test_case "fold_left left assoc" `Quick test_fold_left_left_assoc;
          test_case "fold_right right assoc" `Quick test_fold_right_right_assoc;
          test_case "fold_left otherwise" `Quick test_fold_left_otherwise;
          test_case "fold_left non-otherwise" `Quick
            test_fold_left_non_otherwise;
          test_case "fold_right otherwise" `Quick test_fold_right_otherwise;
          test_case "fold_right non-otherwise" `Quick
            test_fold_right_non_otherwise;
          test_case "fold_right failing build" `Quick
            test_fold_right_failing_build;
          test_case "fold_right long chain" `Quick test_fold_right_long_chain;
          test_case "fold_left requires one" `Quick test_fold_left_requires_one;
          test_case "fold_right requires one" `Quick
            test_fold_right_requires_one;
        ]
      );
      ( "special",
        [
          test_case "end_of_input success" `Quick test_end_of_input_success;
          test_case "end_of_input failure" `Quick test_end_of_input_failure;
          test_case "look_ahead success" `Quick test_look_ahead_success;
          test_case "look_ahead no consume" `Quick test_look_ahead_no_consume;
          test_case "look_ahead failure" `Quick test_look_ahead_failure;
          test_case "commit noop outside frame" `Quick
            test_commit_noop_outside_frame;
          test_case "commit blocks alternation" `Quick
            test_commit_blocks_or_backtracking;
          test_case "commit stops many" `Quick
            test_commit_stops_many_from_succeeding;
          test_case "commit stays inside look_ahead" `Quick
            test_commit_does_not_escape_look_ahead;
          test_case "skip_while" `Quick test_skip_while;
        ]
      );
      ( "expect",
        [
          test_case "relabels parse error" `Quick
            test_expect_relabels_parse_error;
          test_case "success passthrough" `Quick test_expect_success;
          test_case "custom error passthrough" `Quick
            test_expect_custom_error_passthrough;
          test_case "relabels or_ error" `Quick test_expect_relabels_or_error;
        ]
      );
      ( "one_of_labeled",
        [
          test_case "success" `Quick test_one_of_labeled_success;
          test_case "failure message" `Quick test_one_of_labeled_failure;
          test_case "custom error passthrough" `Quick
            test_one_of_labeled_custom_error_passthrough;
        ]
      );
      ( "error combinator",
        [
          test_case "custom error type" `Quick test_error_custom_type;
          test_case "distinct from fail" `Quick test_error_distinct_from_fail;
        ]
      );
      ( "fail / Failed semantics",
        [
          test_case "fail produces Failed" `Quick test_fail_produces_failure;
          test_case "Failed punches through or_" `Quick
            test_failure_punches_through_or;
          test_case "Expected caught by or_" `Quick test_expected_caught_by_or;
          test_case "Failed punches through many" `Quick
            test_failure_punches_through_many;
          test_case "Failed punches through optional" `Quick
            test_failure_punches_through_optional;
          test_case "Failed punches through look_ahead" `Quick
            test_failure_punches_through_look_ahead;
          test_case "Failed punches through expect" `Quick
            test_failure_punches_through_expect;
          test_case "Failed punches through one_of_labeled" `Quick
            test_failure_punches_through_one_of_labeled;
          test_case "literal produces Expected" `Quick
            test_literal_produces_expected;
          test_case "satisfy produces Expected" `Quick
            test_satisfy_produces_expected;
          test_case "one_of produces Expected" `Quick
            test_one_of_produces_expected;
          test_case "take_while at_least produces Expected" `Quick
            test_take_while_at_least_produces_expected;
          test_case "Failed with streaming" `Quick test_failure_with_streaming;
          test_case "Failed punches through or_ streaming" `Quick
            test_failure_punches_through_or_streaming;
        ]
      );
      ( "whitespace",
        [
          test_case "whitespace" `Quick test_whitespace;
          test_case "whitespace empty" `Quick test_whitespace_empty;
          test_case "whitespace1 success" `Quick test_whitespace1_success;
          test_case "whitespace1 failure" `Quick test_whitespace1_failure;
        ]
      );
      ( "fused operations",
        [
          test_case "sep_by_take empty" `Quick test_sep_by_take_empty;
          test_case "sep_by_take single" `Quick test_sep_by_take_single;
          test_case "sep_by_take several" `Quick test_sep_by_take_several;
          test_case "Slice.sep_by_take empty" `Quick test_sep_by_take_span_empty;
          test_case "Slice.sep_by_take several" `Quick
            test_sep_by_take_span_several;
          test_case "Slice.take_while" `Quick test_take_while_span;
          test_case "Slice.take_while empty" `Quick test_take_while_span_empty;
          test_case "Slice.to_string valid" `Quick test_span_to_string_valid;
          test_case "Slice.get" `Quick test_span_get;
        ]
      );
      ( "diagnostics",
        [
          test_case "parse partial" `Quick test_parse_partial;
          test_case "parse_consume_all requires eof" `Quick
            test_parse_consume_all_requires_eof;
          test_case "collect diagnostics" `Quick
            test_parse_consume_all_collects_diagnostics;
          test_case "rollback on or" `Quick test_diagnostics_rollback_on_or;
          test_case "rollback on look_ahead" `Quick
            test_diagnostics_rollback_on_look_ahead;
          test_case "rollback on many stop" `Quick
            test_diagnostics_rollback_on_many_stop;
          test_case "rollback on zero-width stop" `Quick
            test_diagnostics_rollback_on_zero_width_stop;
          test_case "error includes diagnostics" `Quick
            test_error_contains_diagnostics;
          test_case "preserves end_of_input semantics" `Quick
            test_parse_consume_all_preserves_end_of_input_semantics;
          test_case "warn after the position" `Quick test_warn_pos_nonzero;
          test_case "source order, stable at equal positions" `Quick
            test_diagnostics_in_source_order;
          test_case "warn without a collector" `Quick
            test_warn_without_collector;
          test_case "warning next to a recovered error" `Quick
            test_warning_next_to_recovered_error;
          test_case "render a warning" `Quick test_render_warning;
          test_case "warning removed by or_" `Quick test_warning_removed_by_or;
          test_case "warn range" `Quick test_warn_range;
          test_case "collector reset by each parse" `Quick
            test_collector_is_reset_by_each_parse;
          test_case "collector in use by a nested parse" `Quick
            test_collector_in_use_by_a_nested_parse;
          test_case "key=value duplicates on Ok" `Quick
            test_key_value_duplicates_on_ok;
          test_case "key=value duplicates on Error" `Quick
            test_key_value_duplicates_on_error;
          test_case "custom error through an extensible variant" `Quick
            test_custom_error_extensible;
          test_case "consume default and Partial" `Quick
            test_consume_default_and_partial;
        ]
      );
      ( "location",
        [
          test_case "at start" `Quick test_location_at_start;
          test_case "after literal" `Quick test_location_after_literal;
          test_case "multiline" `Quick test_location_multiline;
          test_case "column resets after newline" `Quick
            test_location_column_resets;
          test_case "multiple calls" `Quick test_location_multiple_calls;
          test_case "at newline boundary" `Quick test_location_at_newline;
          test_case "after backtracking" `Quick test_location_backtracking;
          test_case "empty input" `Quick test_location_empty_input;
          test_case "with position" `Quick test_location_with_position;
        ]
      );
      ( "location_of_position",
        [
          test_case "basic" `Quick test_location_of_position_basic;
          test_case "empty input" `Quick test_location_of_position_empty;
          test_case "single line" `Quick test_location_of_position_single_line;
        ]
      );
    ]
