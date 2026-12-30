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
      ()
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
      ()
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
      ()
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
  let parser =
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
  match Parseff.parse "" (Parseff.many Parseff.digit) with
  | Ok lst ->
      Alcotest.(check int) "empty list" 0 (List.length lst)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_many_several () =
  match parse_with_pos "123" (Parseff.many Parseff.digit) with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "digits" [ '1'; '2'; '3' ] lst;
      Alcotest.(check int) "final position" 3 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_many1_success () =
  match Parseff.parse "456" (Parseff.many ~at_least:1 Parseff.digit) with
  | Ok lst ->
      Alcotest.(check (list char)) "digits" [ '4'; '5'; '6' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_many1_failure () =
  match Parseff.parse "abc" (Parseff.many ~at_least:1 Parseff.digit) with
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
  match Parseff.parse "x" (Parseff.optional Parseff.letter) with
  | Ok (Some c) ->
      Alcotest.(check char) "letter" 'x' c
  | Ok None ->
      Alcotest.fail "Expected Some"
  | Error _ ->
      Alcotest.fail "Expected success"

let test_optional_none () =
  match parse_with_pos "123" (Parseff.optional Parseff.letter) with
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
      ()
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
  match Parseff.parse "a,ba,c" (Parseff.many item) with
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
      ()
  in
  match Parseff.parse "abcd" parser with
  | Ok s ->
      Alcotest.(check string) "fallback branch" "abcd" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_empty () =
  match
    Parseff.parse "" (Parseff.sep_by Parseff.digit (fun () -> Parseff.char ','))
  with
  | Ok lst ->
      Alcotest.(check (list char)) "empty" [] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_one () =
  match
    Parseff.parse "5" (Parseff.sep_by Parseff.digit (fun () -> Parseff.char ','))
  with
  | Ok lst ->
      Alcotest.(check (list char)) "one element" [ '5' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_sep_by_several () =
  match
    Parseff.parse "1,2,3"
      (Parseff.sep_by Parseff.digit (fun () -> Parseff.char ','))
  with
  | Ok lst ->
      Alcotest.(check (list char)) "three elements" [ '1'; '2'; '3' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_between () =
  let parser =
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
  let parser =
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
  let parser = Parseff.end_by Parseff.digit (fun () -> Parseff.char ',') in
  match parse_with_pos "1,2,3," parser with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "parsed list" [ '1'; '2'; '3' ] lst;
      Alcotest.(check int) "final position" 6 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_end_by_empty () =
  let parser = Parseff.end_by Parseff.digit (fun () -> Parseff.char ',') in
  match parse_with_pos "" parser with
  | Ok (lst, pos) ->
      Alcotest.(check (list char)) "empty" [] lst;
      Alcotest.(check int) "final position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_end_by1_failure () =
  let parser =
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
  let parser =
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
  match parse_with_pos "9-3-1" (Parseff.fold_left num sub_op) with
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
  match parse_with_pos "9-3-1" (Parseff.fold_right num sub_op) with
  | Ok (value, pos) ->
      Alcotest.(check int) "right associative" 7 value;
      Alcotest.(check int) "final position" 5 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_fold_left_otherwise () =
  let parser =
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
  let parser =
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
  let parser =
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
  let parser =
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
  let parser =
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
  let parser =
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
  let parser =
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
  let parser =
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
  match Parseff.parse "abc" (Parseff.count 3 Parseff.letter) with
  | Ok lst ->
      Alcotest.(check (list char)) "three letters" [ 'a'; 'b'; 'c' ] lst
  | Error _ ->
      Alcotest.fail "Expected success"

let test_count_insufficient () =
  match Parseff.parse "ab" (Parseff.count 3 Parseff.letter) with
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
  let outcome =
    Parseff.parse ~recover:true "abcXYZ" (fun () -> Parseff.literal "abc")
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
        (List.length (Parseff.get_diagnostics ()))
  | Error _ ->
      Alcotest.fail "Unexpected error type"

type Parseff.diagnostic += Note of string | Duplicate_key of string

let diag_list () =
  List.map
    (function
      | { Parseff.pos; value = Note s } ->
          (pos, s)
      | _ ->
          Alcotest.fail "a diagnostic that is not a Note"
      )
    (Parseff.get_diagnostics ())

let test_parse_consume_all_collects_diagnostics () =
  let parser () =
    Parseff.warn (Note "start");
    Parseff.literal "ok";
    Parseff.warn ~pos:0 (Note "forced");
    42
  in
  let outcome = Parseff.parse "ok" parser in
  match outcome with
  | Ok n ->
      Alcotest.(check int) "value" 42 n;
      let got = diag_list () in
      Alcotest.(check (list (pair int string)))
        "diagnostics"
        [ (0, "start"); (0, "forced") ]
        got
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_or () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.warn (Note "left");
        Parseff.literal "x"
      )
      (fun () ->
        Parseff.warn (Note "right");
        Parseff.literal "b"
      )
      ()
  in
  let outcome = Parseff.parse "b" parser in
  match outcome with
  | Ok _ ->
      let got = List.map snd (diag_list ()) in
      Alcotest.(check (list string)) "only right diagnostic" [ "right" ] got
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_look_ahead () =
  let parser () =
    let _ =
      Parseff.look_ahead (fun () ->
          Parseff.warn (Note "peek");
          Parseff.literal "a"
      )
    in
    Parseff.literal "a"
  in
  let outcome = Parseff.parse "a" parser in
  match outcome with
  | Ok _ ->
      Alcotest.(check int)
        "no leaked diagnostics" 0
        (List.length (Parseff.get_diagnostics ()))
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_many_stop () =
  let parser () =
    let ds =
      Parseff.many
        (fun () ->
          Parseff.warn (Note "iter");
          Parseff.digit ()
        )
        ()
    in
    let _ = Parseff.char 'a' in
    ds
  in
  let outcome = Parseff.parse "12a" parser in
  match outcome with
  | Ok ds ->
      Alcotest.(check (list char)) "digits" [ '1'; '2' ] ds;
      Alcotest.(check int)
        "only successful iterations" 2
        (List.length (Parseff.get_diagnostics ()))
  | Error _ ->
      Alcotest.fail "Expected success"

let test_diagnostics_rollback_on_zero_width_stop () =
  let parser () =
    Parseff.many
      (fun () ->
        Parseff.warn (Note "iter");
        Parseff.optional (fun () -> Parseff.char 'x') ()
      )
      ()
  in
  match Parseff.parse "xx" parser with
  | Ok items ->
      Alcotest.(check int) "items" 2 (List.length items);
      Alcotest.(check int)
        "the stopping iteration leaves no diagnostic" 2
        (List.length (Parseff.get_diagnostics ()))
  | Error _ ->
      Alcotest.fail "Expected success"

let test_error_contains_diagnostics () =
  let outcome =
    Parseff.parse "y" (fun () ->
        Parseff.warn (Note "before-failure");
        Parseff.literal "x"
    )
  in
  match outcome with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 0 pos;
      let got = List.map snd (diag_list ()) in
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
  let parser =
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

let during_parse =
  Invalid_argument "Parseff.get_diagnostics: called during a parse"

let test_get_diagnostics_during_a_parse_raises () =
  Alcotest.check_raises "from a parser" during_parse (fun () ->
      ignore
        (Parseff.parse "" (fun () ->
             Parseff.warn (Note "w");
             ignore (Parseff.get_diagnostics ())
         )
        )
  );
  let seen = ref None in
  let trace _ =
    if !seen = None then
      seen :=
        Some
          ( match Parseff.get_diagnostics () with
          | _ ->
              "returned"
          | exception Invalid_argument msg ->
              msg
          )
  in
  ignore
    (Parseff.parse ~trace "a" (fun () ->
         Parseff.context "c" (fun () -> Parseff.char 'a')
     )
    );
  Alcotest.(check (option string))
    "from a ~trace callback"
    (Some "Parseff.get_diagnostics: called during a parse") !seen

let test_get_diagnostics_after_ok_and_error () =
  ( match
      Parseff.parse "ab" (fun () ->
          Parseff.warn (Note "first");
          Parseff.literal "a";
          Parseff.warn (Note "second");
          Parseff.literal "b";
          Parseff.warn ~pos:0 (Note "third")
      )
    with
  | Ok () ->
      Alcotest.(check (list (pair int string)))
        "after Ok"
        [ (0, "first"); (1, "second"); (0, "third") ]
        (diag_list ())
  | Error _ ->
      Alcotest.fail "Expected success"
  );
  match
    Parseff.parse "ax" (fun () ->
        Parseff.literal "a";
        Parseff.warn (Note "before");
        Parseff.literal "b"
    )
  with
  | Ok () ->
      Alcotest.fail "Expected failure"
  | Error e ->
      Alcotest.(check int) "error position" 1 e.range.start;
      Alcotest.(check (list (pair int string)))
        "after Error"
        [ (1, "before") ]
        (diag_list ())

let test_next_parse_replaces_diagnostics () =
  let run () = ignore (Parseff.parse "" (fun () -> Parseff.warn (Note "w"))) in
  run ();
  run ();
  Alcotest.(check (list (pair int string)))
    "one per parse"
    [ (0, "w") ]
    (diag_list ());
  ignore (Parseff.parse "" (fun () -> ()));
  Alcotest.(check (list (pair int string))) "a parse with none" [] (diag_list ())

let test_nested_parse_diagnostics () =
  let inner_raised = ref false in
  ( match
      Parseff.parse "" (fun () ->
          Parseff.warn (Note "outer");
          ignore (Parseff.parse "" (fun () -> Parseff.warn (Note "inner")));
          match Parseff.get_diagnostics () with
          | _ ->
              ()
          | exception Invalid_argument _ ->
              inner_raised := true
      )
    with
  | Ok () ->
      ()
  | Error _ ->
      Alcotest.fail "Expected success"
  );
  Alcotest.(check bool)
    "get_diagnostics in the outer parse raises" true !inner_raised;
  Alcotest.(check (list (pair int string)))
    "the outer parse finished last"
    [ (0, "outer") ]
    (diag_list ())

let test_warn_records_without_recover () =
  ( match
      Parseff.parse ~recover:false "a" (fun () ->
          Parseff.warn (Note "w");
          Parseff.char 'a'
      )
    with
  | Ok _ ->
      ()
  | Error _ ->
      Alcotest.fail "Expected success"
  );
  Alcotest.(check (list (pair int string)))
    "recorded"
    [ (0, "w") ]
    (diag_list ())

let test_recover_false_stops_at_first_error () =
  let item () =
    Parseff.recover
      ~sync:(fun () -> Parseff.skip_while (fun c -> c <> ';'))
      (fun () -> Parseff.digit ())
      (fun _ -> '?')
  in
  let program () =
    let xs =
      Parseff.list
        ~sep:(fun () -> ignore (Parseff.char ';'))
        ~close:(fun () -> Parseff.peek_char () = Some ')')
        ~sync:(fun () -> Parseff.skip_while (fun c -> c <> ';' && c <> ')'))
        item
        (fun _ -> '!')
        ()
    in
    Parseff.require (fun () -> ignore (Parseff.char ')')) ignore;
    String.of_seq (List.to_seq xs)
  in
  let recovered () =
    List.map
      (function
        | { Parseff.pos; value = Parseff.Recovered e } ->
            (pos, Parseff.error_message e)
        | _ ->
            Alcotest.fail "a diagnostic that is not Recovered"
        )
      (Parseff.get_diagnostics ())
  in
  let show = function
    | Ok s ->
        "Ok " ^ s
    | Error e ->
        Printf.sprintf "Error at %d: %s" e.Parseff.range.start
          (Parseff.error_message e)
  in
  let input = "1;x;2" in
  Alcotest.(check string)
    "recover:true value" "Ok 1?2"
    (show (Parseff.parse ~recover:true input program));
  Alcotest.(check (list (pair int string)))
    "recover:true records"
    [
      (2, "expected digit, found 'x'");
      (5, "expected ')' or ';', found end of input");
    ]
    (recovered ());
  Alcotest.(check string)
    "recover:false fails at the first error"
    "Error at 2: expected digit, found 'x'"
    (show (Parseff.parse ~recover:false input program));
  Alcotest.(check (list (pair int string)))
    "recover:false records nothing" [] (recovered ());
  Alcotest.(check string)
    "default is recover:false" "Error at 2: expected digit, found 'x'"
    (show (Parseff.parse input program))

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
  Parseff.sep_by pair (fun () -> ignore (Parseff.char ';')) ()

let duplicates () =
  List.map
    (function
      | { Parseff.pos; value = Duplicate_key k } ->
          (pos, k)
      | _ ->
          Alcotest.fail "a diagnostic that is not Duplicate_key"
      )
    (Parseff.get_diagnostics ())

let test_key_value_duplicates_on_ok () =
  match Parseff.parse "a=1;b=2;a=3" key_value with
  | Ok pairs ->
      Alcotest.(check (list (pair string string)))
        "pairs"
        [ ("a", "1"); ("b", "2"); ("a", "3") ]
        pairs;
      Alcotest.(check (list (pair int string)))
        "warnings"
        [ (11, "a") ]
        (duplicates ())
  | Error _ ->
      Alcotest.fail "Expected success"

let test_key_value_duplicates_on_error () =
  match Parseff.parse "a=1;a=2;b" key_value with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error e ->
      Alcotest.(check int) "error position" 9 e.range.start;
      Alcotest.(check (list (pair int string)))
        "warnings survive the failure"
        [ (7, "a") ]
        (duplicates ())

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
  check_trailing_rejected ~found:"X" "parse_source"
    (Parseff.parse_source (source ()) parser);
  match Parseff.parse_source ~consume:`Partial (source ()) parser with
  | Ok s ->
      Alcotest.(check string) "partial streaming" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_warn_pos_nonzero () =
  let outcome =
    Parseff.parse "ab" (fun () ->
        Parseff.literal "ab";
        Parseff.warn ~pos:5 (Note "at-five");
        42
    )
  in
  match outcome with
  | Ok n ->
      Alcotest.(check int) "value" 42 n;
      let got = diag_list () in
      Alcotest.(check (list (pair int string)))
        "diagnostics"
        [ (5, "at-five") ]
        got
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

(* --- expect --- *)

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
        Parseff.expect "a keyword"
          (Parseff.one_of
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

(* --- one_of_labeled --- *)

let test_one_of_labeled_success () =
  match
    Parseff.parse "hello"
      (Parseff.one_of_labeled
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
    Parseff.parse "xyz"
      (Parseff.one_of_labeled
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
    Parseff.parse "5"
      (Parseff.one_of_labeled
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

(* --- error --- *)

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

(* --- fail / Failed semantics --- *)

(* fail produces `Failed, not `Expected *)
let test_fail_produces_failure () =
  match Parseff.parse "abc" (fun () -> Parseff.fail "bad value") with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "bad value" msg
  | Error { kind = Expected { found = Text _; _ }; _ } ->
      Alcotest.fail "fail should not produce `Expected"
  | _ ->
      Alcotest.fail "Expected Failed error"

(* Failed punches through or_ *)
let test_failure_punches_through_or () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "abc";
            Parseff.fail "validation failed"
          )
          (fun () -> "fallback")
          ()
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

(* Expected IS caught by or_ (backtracking still works for Expected) *)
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
          ()
    )
  with
  | Ok s ->
      Alcotest.(check string) "or_ backtracks on Expected" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success from or_ backtracking"

(* Failed punches through many *)
let test_failure_punches_through_many () =
  let counter = ref 0 in
  match
    Parseff.parse "aaab" (fun () ->
        Parseff.many
          (fun () ->
            incr counter;
            if !counter > 2 then
              Parseff.fail "too many"
            else
              Parseff.literal "a"
          )
          ()
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "too many" msg
  | Ok _ ->
      Alcotest.fail "Expected Failed but got Ok — many should not catch Failed"
  | Error _ ->
      Alcotest.fail "Expected Failed error"

(* Failed punches through optional *)
let test_failure_punches_through_optional () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.optional
          (fun () ->
            Parseff.literal "abc";
            Parseff.fail "nope"
          )
          ()
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "nope" msg
  | Ok _ ->
      Alcotest.fail
        "Expected Failed but got Ok — optional should not catch Failed"
  | Error _ ->
      Alcotest.fail "Expected Failed error"

(* Failed punches through look_ahead *)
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

(* Failed punches through expect *)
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

(* Failed punches through one_of_labeled *)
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
          ()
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

(* Internal combinators still produce Expected *)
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
          ()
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

(* Failed works with parse_source (streaming) *)
let test_failure_with_streaming () =
  let src = Parseff.Source.of_string "abc" in
  match
    Parseff.parse_source src (fun () ->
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

(* Failed punches through or_ in streaming mode *)
let test_failure_punches_through_or_streaming () =
  let src = Parseff.Source.of_string "abc" in
  match
    Parseff.parse_source src (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "abc";
            Parseff.fail "stream validation failed"
          )
          (fun () -> "fallback")
          ()
    )
  with
  | Error { kind = Failed msg; _ } ->
      Alcotest.(check string) "failure message" "stream validation failed" msg
  | Ok _ ->
      Alcotest.fail
        "Expected Failed — or_ should not catch Failed in streaming mode"
  | Error _ ->
      Alcotest.fail "Unexpected error type"

(* --- whitespace / whitespace1 --- *)

let test_whitespace () =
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

(* --- alphanum --- *)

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

(* --- sep_by_take --- *)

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

(* --- sep_by_take_span --- *)

let test_sep_by_take_span_empty () =
  let is_alpha c = c >= 'a' && c <= 'z' in
  match
    Parseff.parse "" (fun () ->
        Parseff.sep_by_take_span ~ws:Parseff.is_whitespace ~sep:',' is_alpha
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
        Parseff.sep_by_take_span ~ws:Parseff.is_whitespace ~sep:',' is_alpha
    )
  with
  | Ok spans ->
      let strs = List.map Parseff.span_to_string spans in
      Alcotest.(check (list string)) "three items" [ "aa"; "bb"; "cc" ] strs;
      let lengths = List.map Parseff.span_length spans in
      Alcotest.(check (list int)) "lengths" [ 2; 2; 2 ] lengths
  | Error _ ->
      Alcotest.fail "Expected success"

(* --- take_while_span --- *)

let test_take_while_span () =
  match
    parse_with_pos "aaabbb" (fun () ->
        let sp = Parseff.take_while_span (fun c -> c = 'a') in
        (Parseff.span_to_string sp, Parseff.span_length sp)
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
        let sp = Parseff.take_while_span (fun c -> c = 'a') in
        (Parseff.span_to_string sp, Parseff.span_length sp)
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
        Parseff.take_span len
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
        (Parseff.span_to_string (span_at buf off len))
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
    (List.init (Parseff.span_length sp) (Parseff.span_get sp));
  List.iter
    (fun i ->
      Alcotest.check_raises (Printf.sprintf "index %d" i)
        (Invalid_argument "Parseff.span_get") (fun () ->
          ignore (Parseff.span_get sp i)
      )
    )
    [ -1; 3; 4; max_int; min_int ]

let check_location msg (offset, line, col) (actual : Parseff.location) =
  Alcotest.(check int) (msg ^ " offset") offset actual.offset;
  Alcotest.(check int) (msg ^ " line") line actual.line;
  Alcotest.(check int) (msg ^ " col") col actual.col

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
      )
      ();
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
          test_case "sep_by_take_span empty" `Quick test_sep_by_take_span_empty;
          test_case "sep_by_take_span several" `Quick
            test_sep_by_take_span_several;
          test_case "take_while_span" `Quick test_take_while_span;
          test_case "take_while_span empty" `Quick test_take_while_span_empty;
          test_case "span_to_string valid" `Quick test_span_to_string_valid;
          test_case "span_get" `Quick test_span_get;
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
          test_case "warn ~pos nonzero" `Quick test_warn_pos_nonzero;
          test_case "get_diagnostics during a parse raises" `Quick
            test_get_diagnostics_during_a_parse_raises;
          test_case "get_diagnostics after Ok and after Error" `Quick
            test_get_diagnostics_after_ok_and_error;
          test_case "the next parse replaces the diagnostics" `Quick
            test_next_parse_replaces_diagnostics;
          test_case "nested parse" `Quick test_nested_parse_diagnostics;
          test_case "warn records with ~recover:false" `Quick
            test_warn_records_without_recover;
          test_case "~recover:false stops at the first error" `Quick
            test_recover_false_stops_at_first_error;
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
