let contains text needle =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length text && (String.sub text i n = needle || go (i + 1))
  in
  go 0

let check_parseff_error exn =
  let msg = Printexc.to_string exn in
  Alcotest.(check bool)
    "starts with Parseff:" true
    (String.length msg >= 7 && String.sub msg 0 7 = "Parseff");
  Alcotest.(check bool)
    "mentions parse context" true
    (contains msg "parse context")

let test_byte_col_counts_bytes () =
  let input = "\195\169 = 1" in
  let parser () =
    ignore (Parseff.take_while (fun c -> c <> ' '));
    Parseff.skip_whitespace ();
    ignore (Parseff.char ':')
  in
  match Parseff.parse input parser with
  | Error ({ location = Some l; _ } as e) ->
      Alcotest.(check (triple int int int))
        "offset, line, byte_col" (3, 1, 4)
        (l.offset, l.line, l.byte_col);
      Alcotest.(check int)
        "location_of_position" 4 (Parseff.location_of_position input 3).byte_col;
      Alcotest.(check string)
        "the header counts characters" "1:3: [error] expected ':', found '='"
        (List.hd (String.split_on_char '\n' (Parseff.render_error e)))
  | Error _ ->
      Alcotest.fail "expected an error with a location"
  | Ok () ->
      Alcotest.fail "expected an error"

let test_limit_exceeded_kind () =
  let byte_source input =
    Parseff.Source.of_seq (Seq.map (String.make 1) (String.to_seq input))
  in
  let check name input parser limit range =
    List.iter
      (fun (runner, r) ->
        match r with
        | Error ({ Parseff.kind = Parseff.Limit_exceeded { limit = l }; _ } as e)
          ->
            Alcotest.(check int) (name ^ ", " ^ runner ^ ": limit") limit l;
            Alcotest.(check (pair int int))
              (name ^ ", " ^ runner ^ ": range")
              range
              (e.range.start, e.range.stop);
            Alcotest.(check string)
              (name ^ ", " ^ runner ^ ": message")
              (Printf.sprintf "limit of %d exceeded" limit)
              (Parseff.error_message e)
        | Error e ->
            Alcotest.failf "%s, %s: expected Limit_exceeded, got %s" name runner
              (Parseff.error_message e)
        | Ok _ ->
            Alcotest.failf "%s, %s: expected Limit_exceeded, got Ok" name runner
      )
      [
        ("parse", Parseff.parse input parser);
        ("Source.parse", Parseff.Source.parse (byte_source input) parser);
      ]
  in
  check "take_while" "aaaa"
    (fun () -> ignore (Parseff.take_while ~at_most:3 (fun c -> c = 'a')))
    3 (0, 4);
  check "many" "aaa"
    (fun () -> ignore (Parseff.many ~at_most:2 (fun () -> Parseff.char 'a')))
    2 (2, 3)

let test_fold_left_user_exception () =
  let op () =
    ignore (Parseff.char '+');
    fun a b ->
      if a = 2 then
        raise Exit
      else
        a + b
  in
  ( match
      Parseff.parse "1+1+1" (fun () -> Parseff.fold_left Parseff.integer op)
    with
  | _ ->
      Alcotest.fail "expected Exit"
  | exception Exit ->
      ()
  | exception exn ->
      Alcotest.failf "wrong exception: %s" (Printexc.to_string exn)
  );
  match Parseff.position () with
  | _ ->
      Alcotest.fail "expected failure outside parse"
  | exception _ ->
      ()

let test_outside_parse_digit () =
  match Parseff.digit () with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_outside_parse_literal () =
  match Parseff.literal "hello" with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_outside_parse_position () =
  match Parseff.position () with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_outside_parse_many () =
  match Parseff.many Parseff.digit with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_outside_parse_satisfy () =
  match Parseff.satisfy ~label:"digit" (fun c -> c >= '0' && c <= '9') with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_outside_parse_end_of_input () =
  match Parseff.end_of_input () with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_outside_parse_message_content () =
  match Parseff.digit () with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      let msg = Printexc.to_string exn in
      Alcotest.(check bool)
        "mentions Parseff.parse" true
        (contains msg "Parseff.parse");
      Alcotest.(check bool)
        "mentions Source.parse" true
        (contains msg "Parseff.Source.parse")

let check_outside_parse () =
  match Parseff.position () with
  | _ ->
      Alcotest.fail "Expected Not_in_parse_context"
  | exception exn ->
      check_parseff_error exn

let test_escaping_exception_leaves_context () =
  ( match
      Parseff.parse "abc" (fun () ->
          ignore (Parseff.char 'a');
          failwith "boom"
      )
    with
  | _ ->
      Alcotest.fail "Expected Failure"
  | exception Failure _ ->
      ()
  );
  check_outside_parse ()

let test_escaping_exception_leaves_context_source () =
  let src = Parseff.Source.of_string "abc" in
  ( match
      Parseff.Source.parse src (fun () ->
          ignore (Parseff.char 'a');
          failwith "boom"
      )
    with
  | _ ->
      Alcotest.fail "Expected Failure"
  | exception Failure _ ->
      ()
  );
  check_outside_parse ()

let test_nested_parse_exception_keeps_outer_state () =
  match
    Parseff.parse ~consume:`Partial "abcdef" (fun () ->
        ignore (Parseff.char 'a');
        ( try
            ignore
              (Parseff.parse "zzzzzz" (fun () ->
                   ignore (Parseff.take 4);
                   failwith "x"
               )
              )
          with Failure _ -> ()
        );
        Parseff.position ()
    )
  with
  | Ok pos ->
      Alcotest.(check int) "outer position" 1 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_nested_parse_source_exception_keeps_outer_state () =
  match
    Parseff.parse ~consume:`Partial "abcdef" (fun () ->
        ignore (Parseff.char 'a');
        ( try
            ignore
              (Parseff.Source.parse (Parseff.Source.of_string "zzzzzz")
                 (fun () ->
                   ignore (Parseff.take 4);
                   failwith "x"
               )
              )
          with Failure _ -> ()
        );
        Parseff.position ()
    )
  with
  | Ok pos ->
      Alcotest.(check int) "outer position" 1 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_or_right_commit_stops_at_or () =
  match
    Parseff.parse "z" (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "x";
            "x"
          )
          (fun () ->
            Parseff.commit ();
            ignore (Parseff.char 'y');
            "y"
          )
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let msg = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string) "right error only" "expected 'y', found 'z'" msg
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_or_right_commit_does_not_seal_many () =
  match
    Parseff.parse "abd" (fun () ->
        let items =
          Parseff.many (fun () ->
              Parseff.or_
                (fun () ->
                  Parseff.literal "a";
                  "a"
                )
                (fun () ->
                  ignore (Parseff.char 'b');
                  Parseff.commit ();
                  ignore (Parseff.char 'c');
                  "bc"
                )
          )
        in
        String.concat "|" items ^ "|"
        ^
        ( Parseff.literal "bd";
          "bd"
        )
    )
  with
  | Ok s ->
      Alcotest.(check string) "result" "a|bd" s
  | Error _ ->
      Alcotest.fail "Expected success"

type Parseff.custom_error +=
  | Cause_e
  | Boom
  | Unit_user
  | Unterminated
  | Too_large of int

let show_error (e : Parseff.error) =
  match e.kind with
  | Expected _ ->
      Printf.sprintf "Expected %S" (Parseff.error_message e)
  | Failed s ->
      Printf.sprintf "Failed %S" s
  | Custom Cause_e ->
      "E"
  | _ ->
      "other"

let show_result show_v = function
  | Ok v ->
      "Ok " ^ show_v v
  | Error e ->
      Printf.sprintf "Error@%d %s" e.Parseff.range.start (show_error e)

let show_unit () = "()"
let ws () = Parseff.skip_whitespace ()

let comma () =
  ws ();
  ignore (Parseff.char ',')

let rec json_value () =
  Parseff.rec_ (fun () ->
      ws ();
      Parseff.expect "value" (fun () ->
          Parseff.one_of
            [
              (fun () -> Parseff.literal "null");
              json_array;
              json_object;
              (fun () ->
                ignore
                  (Parseff.take_while ~at_least:1 ~label:"number" (fun c ->
                       c >= '0' && c <= '9'
                   )
                  )
              );
            ]
      )
  )

and json_array () =
  ignore (Parseff.char '[');
  ws ();
  ignore (Parseff.sep_by json_value comma);
  ws ();
  ignore (Parseff.char ']')

and json_object () =
  ignore (Parseff.char '{');
  ws ();
  ignore (Parseff.sep_by json_member comma);
  ws ();
  ignore (Parseff.char '}')

and json_member () =
  ignore (Parseff.char '"');
  ignore (Parseff.take_while (fun c -> c <> '"'));
  ignore (Parseff.char '"');
  ws ();
  ignore (Parseff.char ':');
  json_value ()

let both_runners show_v input parser expected =
  Alcotest.(check string)
    "parse" expected
    (show_result show_v (Parseff.parse ~consume:`Partial input parser));
  Alcotest.(check string)
    "Source.parse" expected
    (show_result show_v
       (Parseff.Source.parse ~consume:`Partial
          (Parseff.Source.of_string input)
          parser
       )
    )

let test_trailing_comma_reports_value () =
  both_runners show_unit "[1, 2, 3,]" json_value
    {|Error@9 Expected "expected value, found ']'"|}

let test_missing_colon () =
  both_runners show_unit {|{"a" 1}|} json_value
    {|Error@5 Expected "expected ':', found '1'"|}

let test_unclosed_array_end_of_input () =
  both_runners show_unit "[1, 2" json_value
    {|Error@5 Expected "expected ',' or ']', found end of input"|}

let test_loop_exit_failure_is_furthest () =
  let parser () =
    ignore (Parseff.sep_by (fun () -> Parseff.literal "ab") comma);
    Parseff.end_of_input ()
  in
  both_runners show_unit "ab,ab,ax" parser
    {|Error@7 Expected "expected \"b\", found 'x'"|}

let test_loop_exit_ties_with_next_item () =
  let parser () =
    ignore (Parseff.many Parseff.digit);
    Parseff.end_of_input ()
  in
  both_runners show_unit "12x" parser
    {|Error@2 Expected "expected digit or end of input, found 'x'"|}

let test_duplicate_labels_once () =
  let parser () =
    ignore (Parseff.or_ Parseff.digit Parseff.digit);
    ()
  in
  both_runners show_unit "x" parser
    {|Error@0 Expected "expected digit, found 'x'"|}

let test_alternatives_sorted () =
  let keyword k () = Parseff.literal k in
  let order_a () =
    Parseff.one_of [ keyword "if"; keyword "else"; keyword "while" ]
  and order_b () =
    Parseff.one_of [ keyword "while"; keyword "if"; keyword "else" ]
  in
  let expected =
    {|Error@0 Expected "expected \"else\", \"if\", or \"while\", found 'xyz'"|}
  in
  both_runners show_unit "xyz" order_a expected;
  both_runners show_unit "xyz" order_b expected

let test_literal_suffix_after_matched_prefix () =
  both_runners show_unit "ax"
    (fun () -> Parseff.literal "ab")
    {|Error@1 Expected "expected \"b\", found 'x'"|};
  both_runners show_unit "hel"
    (fun () -> Parseff.literal "hello")
    {|Error@3 Expected "expected \"lo\", found end of input"|}

let test_expect_relabels_at_start_only () =
  let parser () =
    Parseff.expect "key" (fun () ->
        Parseff.literal "id:";
        ignore (Parseff.digit ())
    )
  in
  both_runners show_unit "foo" parser
    {|Error@0 Expected "expected key, found 'foo'"|};
  both_runners show_unit "id:x" parser
    {|Error@3 Expected "expected digit, found 'x'"|}

let test_one_of_labeled_relabels_at_start_only () =
  let number () = ignore (Parseff.take_while ~at_least:1 (fun c -> c = '1')) in
  let string_ () =
    ignore (Parseff.char '"');
    ignore (Parseff.take_while (fun c -> c <> '"'));
    ignore (Parseff.char '"')
  in
  let parser () =
    Parseff.one_of_labeled [ ("number", number); ("string", string_) ]
  in
  both_runners show_unit "?" parser
    {|Error@0 Expected "expected number or string, found '?'"|};
  both_runners show_unit {|"abc|} parser
    {|Error@4 Expected "expected '\"', found end of input"|}

let test_commit_forgets_earlier_alternative () =
  let parser () =
    Parseff.or_
      (fun () -> Parseff.literal "ab")
      (fun () ->
        Parseff.literal "a";
        Parseff.commit ();
        Parseff.literal "z"
      )
  in
  both_runners show_unit "ax" parser
    {|Error@1 Expected "expected \"z\", found 'x'"|}

let show_ints l = String.concat "," (List.map string_of_int l)

let show_int_option = function
  | None ->
      "None"
  | Some n ->
      "Some " ^ string_of_int n

let test_fail_absorbed_by_or () =
  both_runners string_of_int "x"
    (fun () -> Parseff.or_ (fun () -> Parseff.fail "x") (fun () -> 1))
    "Ok 1"

let test_fail_stops_many () =
  let small_digit () =
    let d = Char.code (Parseff.digit ()) - Char.code '0' in
    if d > 5 then
      Parseff.fail "too big"
    else
      d
  in
  both_runners show_ints "129" (fun () -> Parseff.many small_digit) "Ok 1,2"

let test_fail_in_optional_is_none () =
  both_runners show_int_option "x"
    (fun () -> Parseff.optional (fun () -> Parseff.fail "x"))
    "Ok None"

let test_fail_absorbed_by_one_of_labeled () =
  both_runners
    (fun s -> s)
    "x"
    (fun () ->
      Parseff.one_of_labeled
        [
          ("a", fun () -> Parseff.fail "boom");
          ( "b",
            fun () ->
              Parseff.literal "x";
              "x"
          );
        ]
    )
    "Ok x"

let test_fail_reported_when_furthest () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "ab";
        Parseff.fail "deep"
      )
      (fun () ->
        Parseff.literal "q";
        "q"
      )
  in
  both_runners (fun s -> s) "abc" parser {|Error@2 Failed "deep"|};
  let parser () =
    Parseff.or_
      (fun () -> Parseff.fail "shallow")
      (fun () ->
        Parseff.literal "ab";
        Parseff.fail "deep"
      )
  in
  both_runners (fun s -> s) "abc" parser {|Error@2 Failed "deep"|}

let test_fail_behind_furthest_ignored () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "abc";
        "left"
      )
      (fun () -> Parseff.fail "shallow")
  in
  both_runners
    (fun s -> s)
    "abq" parser {|Error@2 Expected "expected \"c\", found 'q'"|}

let test_fail_ties () =
  let boom () = Parseff.fail "boom" in
  both_runners show_unit "z"
    (fun () -> Parseff.or_ boom (fun () -> Parseff.literal "q"))
    {|Error@0 Failed "boom"|};
  both_runners show_unit "z"
    (fun () -> Parseff.or_ (fun () -> Parseff.literal "q") boom)
    {|Error@0 Failed "boom"|};
  both_runners show_unit "z"
    (fun () -> Parseff.or_ boom (fun () -> Parseff.fail "second"))
    {|Error@0 Failed "boom"|};
  both_runners show_unit "z"
    (fun () -> Parseff.or_ boom (fun () -> Parseff.error Cause_e))
    {|Error@0 Failed "boom"|};
  both_runners show_unit "z"
    (fun () -> Parseff.or_ (fun () -> Parseff.error Cause_e) boom)
    "Error@0 E"

let test_expect_keeps_failure () =
  let boom () = Parseff.fail "boom" in
  both_runners show_unit "x"
    (fun () -> Parseff.expect "thing" boom)
    {|Error@0 Failed "boom"|};
  both_runners show_unit "x"
    (fun () ->
      Parseff.expect "thing" (fun () ->
          Parseff.or_ boom (fun () -> Parseff.literal "q")
      )
    )
    {|Error@0 Failed "boom"|};
  both_runners show_unit "x"
    (fun () -> ignore (Parseff.one_of_labeled [ ("a", boom) ]))
    {|Error@0 Failed "boom"|}

let test_cut_fail_is_final () =
  let final () =
    Parseff.literal "a";
    Parseff.cut ();
    Parseff.fail "bad"
  in
  both_runners string_of_int "ab"
    (fun () -> Parseff.or_ final (fun () -> 1))
    {|Error@1 Failed "bad"|};
  both_runners show_ints "aab"
    (fun () -> Parseff.many final)
    {|Error@1 Failed "bad"|};
  both_runners show_int_option "ab"
    (fun () -> Parseff.optional final)
    {|Error@1 Failed "bad"|};
  let in_context () =
    Parseff.context "item" (fun () ->
        Parseff.literal "a";
        Parseff.cut ();
        Parseff.fail "bad"
    )
  in
  both_runners string_of_int "ab"
    (fun () -> Parseff.or_ in_context (fun () -> 1))
    {|Error@1 Failed "bad"|};
  both_runners show_ints "ab"
    (fun () -> Parseff.many in_context)
    {|Error@1 Failed "bad"|};
  both_runners show_int_option "ab"
    (fun () -> Parseff.optional in_context)
    {|Error@1 Failed "bad"|}

let test_cut_fail_keeps_contexts () =
  match
    Parseff.parse "[ab" (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.context ~delimited:true "list" (fun () ->
                Parseff.literal "[";
                Parseff.context "item" (fun () ->
                    Parseff.literal "a";
                    Parseff.cut ();
                    Parseff.fail ~help:"use a digit" "bad item"
                )
            )
          )
          (fun () -> ())
    )
  with
  | Stdlib.Error { kind = Failed "bad item"; range; contexts; help; _ } ->
      Alcotest.(check (pair int int)) "range" (2, 2) (range.start, range.stop);
      Alcotest.(check (list string))
        "contexts" [ "list"; "item" ]
        (List.map (fun (c : Parseff.context) -> c.name) contexts);
      Alcotest.(check (option string)) "help" (Some "use a digit") help
  | _ ->
      Alcotest.fail "expected the failure of the cut context"

let test_cut_keeps_the_furthest_failure () =
  let deeper_then_cut final () =
    ignore (Parseff.optional (fun () -> Parseff.literal "abX"));
    Parseff.literal "a";
    Parseff.cut ();
    final ()
  in
  both_runners string_of_int "abc"
    (fun () ->
      Parseff.or_ (deeper_then_cut (fun () -> Parseff.fail "bad")) (fun () -> 1)
    )
    {|Error@2 Expected "expected \"X\", found 'c'"|};
  both_runners string_of_int "abc"
    (fun () ->
      Parseff.or_
        (deeper_then_cut (fun () -> Parseff.error Cause_e))
        (fun () -> 1)
    )
    {|Error@2 Expected "expected \"X\", found 'c'"|};
  both_runners show_unit "abc"
    (deeper_then_cut (fun () -> Parseff.literal "z"))
    {|Error@2 Expected "expected \"X\", found 'c'"|}

let test_cut_keeps_failures_at_position () =
  both_runners show_unit "az"
    (fun () ->
      Parseff.literal "a";
      ignore (Parseff.optional (fun () -> Parseff.char 'x'));
      Parseff.cut ();
      ignore (Parseff.char 'y')
    )
    {|Error@1 Expected "expected 'x' or 'y', found 'z'"|};
  both_runners show_unit "az"
    (fun () ->
      Parseff.literal "a";
      ignore (Parseff.optional (fun () -> Parseff.char 'x'));
      Parseff.cut ();
      Parseff.fail "bad"
    )
    {|Error@1 Failed "bad"|};
  both_runners show_unit "x"
    (fun () ->
      Parseff.or_
        (fun () -> Parseff.fail "first")
        (fun () ->
          Parseff.cut ();
          Parseff.fail "second"
        )
    )
    {|Error@0 Failed "first"|}

let test_custom_error_absorbed_by_or () =
  both_runners
    (fun s -> s)
    "x"
    (fun () ->
      Parseff.or_
        (fun () -> Parseff.error Cause_e)
        (fun () ->
          Parseff.literal "x";
          "x"
        )
    )
    {|Ok x|}

let test_custom_error_reported_when_furthest () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "ab";
        Parseff.error Cause_e
      )
      (fun () ->
        Parseff.literal "q";
        "q"
      )
  in
  both_runners (fun s -> s) "abc" parser "Error@2 E"

let test_custom_error_beats_expected_at_tie () =
  let parser () =
    Parseff.or_
      (fun () -> Parseff.error Cause_e)
      (fun () ->
        Parseff.literal "q";
        "q"
      )
  in
  both_runners (fun s -> s) "z" parser "Error@0 E"

let test_behind_failure_ignored () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "abc";
        Parseff.literal "d";
        "left"
      )
      (fun () ->
        Parseff.literal "x";
        "x"
      )
  in
  both_runners
    (fun s -> s)
    "abq" parser {|Error@2 Expected "expected \"c\", found 'q'"|}

let overflow_message total =
  let shown = List.init 8 (fun i -> Printf.sprintf "\"item%03d\"" i) in
  "expected " ^ String.concat ", " shown
  ^ Printf.sprintf ", or %d more alternatives, found 'zzz'" (total - 8)

let test_item_buffer_overflow () =
  let alternatives =
    List.init 100 (fun i () -> Parseff.literal (Printf.sprintf "item%03d" i))
  in
  match Parseff.parse "zzz" (fun () -> Parseff.one_of alternatives) with
  | Error ({ kind = Expected { items = _, rest; more; _ }; _ } as e)
    when e.range.start = 0 ->
      Alcotest.(check int) "items kept" 64 (List.length rest + 1);
      Alcotest.(check int) "items counted" 36 more;
      Alcotest.(check string)
        "message" (overflow_message 100) (Parseff.error_message e)
  | _ ->
      Alcotest.fail "Expected an Expected error at 0"

let test_item_buffer_overflow_counts_distinct () =
  let alternatives =
    List.init 300 (fun i () ->
        Parseff.literal (Printf.sprintf "item%03d" (i mod 100))
    )
  in
  match Parseff.parse "zzz" (fun () -> Parseff.one_of alternatives) with
  | Error e ->
      Alcotest.(check string)
        "duplicates are not counted twice" (overflow_message 100)
        (Parseff.error_message e)
  | Ok _ ->
      Alcotest.fail "expected an error"

let test_item_buffer_dedupes_on_overflow () =
  let alternatives =
    List.init 200 (fun i () ->
        Parseff.literal (Printf.sprintf "item%d" (i mod 3))
    )
  in
  match Parseff.parse "zzz" (fun () -> Parseff.one_of alternatives) with
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e)
    when e.range.start = 0 ->
      let msg = Parseff.error_message e in
      Alcotest.(check string)
        "three items" {|expected "item0", "item1", or "item2", found 'zzz'|} msg
  | _ ->
      Alcotest.fail "Expected an Expected error at 0"

let test_utf8_char_does_not_format_labels () =
  let u = Uchar.of_int 0x61 in
  let words = ref 0. in
  match
    Parseff.parse (String.make 1000 'a') (fun () ->
        let before = Gc.minor_words () in
        for _ = 1 to 1000 do
          ignore (Parseff.Utf8.char u)
        done;
        words := Gc.minor_words () -. before
    )
  with
  | Ok () ->
      Alcotest.(check bool) "no formatting per call" true (!words /. 1000. < 20.)
  | Error _ ->
      Alcotest.fail "Expected success"

let test_utf8_char_error_text () =
  both_runners show_unit "b"
    (fun () -> ignore (Parseff.Utf8.char (Uchar.of_int 0x61)))
    {|Error@0 Expected "expected 'a', found 'b'"|};
  both_runners show_unit "b"
    (fun () -> ignore (Parseff.Utf8.char (Uchar.of_int 0xE9)))
    {|Error@0 Expected "expected '\195\169', found 'b'"|}

let test_recorded_failures_do_not_fail_success () =
  let parser () =
    ignore
      (Parseff.optional (fun () ->
           Parseff.look_ahead (fun () ->
               Parseff.literal "ab";
               "ab"
           )
       )
      );
    Parseff.literal "a"
  in
  both_runners show_unit "ax" parser "Ok ()"

let contexts_of input parser =
  match Parseff.parse input parser with
  | Stdlib.Ok _ ->
      "ok"
  | Stdlib.Error (e : Parseff.error) ->
      String.concat "; "
        (List.map
           (fun (f : Parseff.context) ->
             Printf.sprintf "%s@%d%s" f.name f.start
               ( if f.delimited then
                   "!"
                 else
                   ""
               )
           )
           e.contexts
        )

let ctx_array_parser () =
  let rec value () =
    Parseff.rec_ (fun () ->
        ws ();
        Parseff.expect "value" (fun () ->
            Parseff.one_of
              [
                array;
                (fun () ->
                  ignore
                    (Parseff.take_while ~at_least:1 ~label:"number" (fun c ->
                         c >= '0' && c <= '9'
                     )
                    )
                );
              ]
        )
    )
  and array () =
    Parseff.context ~delimited:true "array" (fun () ->
        ignore (Parseff.char '[');
        ws ();
        ignore (Parseff.sep_by value comma);
        ws ();
        ignore (Parseff.char ']')
    )
  in
  value ()

let test_context_chain_at_advance () =
  Alcotest.(check string)
    "contexts that start at the failure are dropped" "array@0!"
    (contexts_of "[1, 2, 3,]" ctx_array_parser);
  Alcotest.(check string)
    "nested contexts" "array@0!; array@1!"
    (contexts_of "[[1,]]" ctx_array_parser)

let test_context_chain_without_context () =
  Alcotest.(check string)
    "no contexts" ""
    (contexts_of "x" (fun () -> ignore (Parseff.char 'a')))

let test_context_chain_after_frame_closes () =
  let parser () =
    Parseff.context "outer" (fun () ->
        ignore
          (Parseff.optional (fun () ->
               Parseff.context "inner" (fun () ->
                   Parseff.literal "ab";
                   Parseff.literal "c"
               )
           )
          );
        Parseff.literal "ax"
    )
  in
  Alcotest.(check string)
    "chain copied when inner closed" "outer@0; inner@0"
    (contexts_of "abx" parser);
  match Parseff.parse "abx" parser with
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e)
    when e.range.start = 2 ->
      Alcotest.(check string)
        "message" "expected \"c\", found 'x'" (Parseff.error_message e)
  | _ ->
      Alcotest.fail "unexpected error"

let test_context_start_offsets () =
  let parser () =
    Parseff.literal "ab";
    Parseff.context "second" (fun () ->
        Parseff.literal "cd";
        Parseff.context "third" ~delimited:true (fun () -> Parseff.literal "!")
    )
  in
  Alcotest.(check string) "offsets" "second@2" (contexts_of "abcdx" parser)

let test_context_given_start () =
  let input = "call ( x y )" in
  let word () =
    Parseff.skip_whitespace ();
    Parseff.take_while ~at_least:1 ~label:"word" (fun c -> c >= 'a' && c <= 'z')
  in
  let parser () =
    ignore (word ());
    Parseff.skip_whitespace ();
    let opener = Parseff.position () in
    ignore (Parseff.char '(');
    ignore (word ());
    Parseff.context ~delimited:true ~start:opener "argument list" (fun () ->
        Parseff.skip_whitespace ();
        ignore (Parseff.char ')')
    )
  in
  Alcotest.(check string) "start" "argument list@5!" (contexts_of input parser);
  ( match Parseff.parse input parser with
  | Error e ->
      Alcotest.(check string)
        "rendering"
        "1:10: [error] expected ')', found 'y'\n\
         1 | call ( x y )\n\
        \  |          ^\n\
        \  * while parsing argument list, from 1:6"
        (Parseff.render_error ~source:input e)
  | Ok () ->
      Alcotest.fail "expected an error"
  );
  let fails_at_entry () =
    Parseff.literal "ab";
    Parseff.context ~start:0 "early" (fun () -> Parseff.literal "c")
  in
  Alcotest.(check string)
    "reported when the failure is at the entry" "early@0"
    (contexts_of "abx" fails_at_entry);
  let invalid start () =
    Parseff.literal "ab";
    Parseff.context ~start "bad" (fun () -> ())
  in
  List.iter
    (fun start ->
      Alcotest.check_raises (Printf.sprintf "start %d" start)
        (Invalid_argument
           "Parseff.context: start is not between 0 and the position"
        ) (fun () -> ignore (Parseff.parse "ab" (invalid start))
      )
    )
    [ -1; 3 ];
  match Parseff.parse "ab" (invalid 2) with
  | Ok () ->
      ()
  | Error _ ->
      Alcotest.fail "start at the position is valid"

let test_context_siblings_do_not_leak () =
  let parser () =
    Parseff.context "a" (fun () -> Parseff.literal "x");
    Parseff.context "b" (fun () -> Parseff.literal "yy")
  in
  Alcotest.(check string)
    "only the open context" "b@1" (contexts_of "xyz" parser)

let test_context_tie_keeps_first_chain () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.context "left" (fun () ->
            ignore (Parseff.char 'a');
            ignore (Parseff.char 'q')
        )
      )
      (fun () ->
        Parseff.context "right" (fun () ->
            ignore (Parseff.char 'a');
            ignore (Parseff.char 'r')
        )
      )
  in
  Alcotest.(check string)
    "first group's chain" "left@0" (contexts_of "az" parser)

let test_context_after_user_exception () =
  let parser () =
    ( try
        Parseff.context "broken" (fun () ->
            ignore (Parseff.char 'a');
            raise Exit
        )
      with Exit -> ()
    );
    Parseff.context "fine" (fun () -> Parseff.literal "xz")
  in
  Alcotest.(check string)
    "stack is consistent" "fine@1" (contexts_of "axy" parser)

let test_context_grows_deep () =
  let rec nest n () =
    ignore (Parseff.char 'a');
    if n = 0 then
      ignore (Parseff.char 'x')
    else
      Parseff.context (string_of_int n) (nest (n - 1))
  in
  let contexts = contexts_of (String.make 42 'a') (nest 40) in
  Alcotest.(check bool)
    "forty contexts" true
    (String.length contexts > 0
    && List.length (String.split_on_char ';' contexts) = 40
    )

let test_context_does_not_change_result () =
  both_runners show_unit "[1, 2, 3,]" ctx_array_parser
    {|Error@9 Expected "expected value, found ']'"|}

let let_statement_parser () =
  let ident () =
    ignore
      (Parseff.take_while ~at_least:1 ~label:"identifier" (fun c ->
           c >= 'a' && c <= 'z'
       )
      )
  in
  let expr () =
    Parseff.expect "expression" (fun () ->
        Parseff.one_of
          [
            (fun () ->
              ignore
                (Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9'))
            );
            ident;
          ]
    )
  in
  let let_stmt () =
    Parseff.literal "let";
    Parseff.cut ();
    ws ();
    ident ();
    ws ();
    ignore (Parseff.char '=');
    ws ();
    expr ();
    ignore (Parseff.char ';')
  in
  let expr_stmt () =
    expr ();
    ignore (Parseff.char ';')
  in
  let stmt () =
    Parseff.context "statement" (fun () -> Parseff.or_ let_stmt expr_stmt)
  in
  let stmts =
    Parseff.many (fun () ->
        ws ();
        stmt ()
    )
  in
  List.length stmts

let test_cut_seals_whole_construct () =
  both_runners string_of_int "let x = ;" let_statement_parser
    {|Error@8 Expected "expected expression, found ';'"|};
  both_runners string_of_int "let x = 1; 2;" let_statement_parser "Ok 2";
  Alcotest.(check string)
    "contexts" "statement@0"
    (contexts_of "let x = ;" (fun () -> ignore (let_statement_parser ())))

let test_cut_without_context () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.literal "a";
        Parseff.cut ();
        Parseff.literal "b";
        "b"
      )
      (fun () ->
        Parseff.literal "ac";
        "ac"
      )
  in
  both_runners
    (fun s -> s)
    "ac" parser {|Error@1 Expected "expected \"b\", found 'c'"|};
  both_runners (fun s -> s) "ab" parser "Ok b"

let test_cut_stops_at_look_ahead () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.look_ahead (fun () ->
            Parseff.literal "a";
            Parseff.cut ();
            Parseff.literal "b";
            "b"
        )
      )
      (fun () ->
        Parseff.literal "ac";
        "ac"
      )
  in
  both_runners (fun s -> s) "ac" parser "Ok ac"

let test_cut_does_not_leave_context_on_success () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.context "c" (fun () ->
            Parseff.literal "a";
            Parseff.cut ()
        );
        Parseff.literal "b";
        "b"
      )
      (fun () ->
        Parseff.literal "ac";
        "ac"
      )
  in
  both_runners (fun s -> s) "ac" parser "Ok ac"

let test_cut_seals_outer_frames_only_on_failure () =
  let item () =
    Parseff.context "item" (fun () ->
        Parseff.literal "k";
        Parseff.cut ();
        Parseff.literal "v"
    )
  in
  let parser () = List.length (Parseff.many item) in
  both_runners string_of_int "kvkv" parser "Ok 2";
  both_runners string_of_int "kvkx" parser
    {|Error@3 Expected "expected \"v\", found 'x'"|}

let test_cut_inside_nested_context_keeps_outer_open () =
  let parser () =
    Parseff.or_
      (fun () ->
        Parseff.context "outer" (fun () ->
            Parseff.literal "a";
            Parseff.context "inner" (fun () ->
                Parseff.literal "b";
                Parseff.cut ();
                Parseff.literal "c"
            )
        )
      )
      (fun () -> Parseff.literal "abd")
  in
  both_runners
    (fun _ -> "ok")
    "abd" parser {|Error@2 Expected "expected \"c\", found 'd'"|}

let lines l = String.concat "\n" l

let render ?(name = "input.json") ?source input parser =
  match
    Parseff.parse input (fun () ->
        let v = parser () in
        Parseff.end_of_input ();
        v
    )
  with
  | Stdlib.Ok _ ->
      "ok"
  | Stdlib.Error (e : Parseff.error) ->
      Parseff.render_error ~name ?source e

let check_render label expected actual =
  Alcotest.(check string) label expected actual

let ctx_json_parser =
  let ws () = Parseff.skip_whitespace () in
  let comma () =
    ws ();
    ignore (Parseff.char ',')
  in
  let rec value () =
    Parseff.rec_ (fun () ->
        ws ();
        Parseff.expect "value" (fun () ->
            Parseff.one_of
              [
                (fun () -> Parseff.literal "null");
                array;
                object_;
                string_;
                (fun () ->
                  ignore
                    (Parseff.take_while ~at_least:1 ~label:"number" (fun c ->
                         c >= '0' && c <= '9'
                     )
                    )
                );
              ]
        )
    )
  and array () =
    Parseff.context ~delimited:true "array" (fun () ->
        ignore (Parseff.char '[');
        ws ();
        ignore (Parseff.sep_by value comma);
        ws ();
        ignore (Parseff.char ']')
    )
  and object_ () =
    Parseff.context ~delimited:true "object" (fun () ->
        ignore (Parseff.char '{');
        ws ();
        ignore (Parseff.sep_by member comma);
        ws ();
        ignore (Parseff.char '}')
    )
  and member () =
    string_ ();
    ws ();
    ignore (Parseff.char ':');
    ws ();
    value ()
  and string_ () =
    ignore (Parseff.char '"');
    ignore (Parseff.take_while (fun c -> c <> '"'));
    ignore (Parseff.char '"')
  in
  value

let test_render_trailing_comma () =
  check_render "A"
    (lines
       [
         "input.json:1:10: [error] expected value, found ']'";
         "1 | [1, 2, 3,]";
         "  |          ^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1, 2, 3,]" ctx_json_parser)

let test_render_missing_colon () =
  check_render "B"
    (lines
       [
         "input.json:1:6: [error] expected ':', found '1'";
         "1 | {\"a\" 1}";
         "  |      ^";
         "  * while parsing object, from 1:1";
       ]
    )
    (render {|{"a" 1}|} ctx_json_parser)

let test_render_missing_comma_opened_here () =
  check_render "C"
    (lines
       [
         "input.json:3:3: [error] expected ',' or '}', found '\"'";
         "1 |   {";
         "  | ╭─╯";
         "2 | │   \"a\": 1";
         "3 | │   \"b\": 2";
         "  | ╰───^";
         "  * while parsing object, from 1:1";
       ]
    )
    (render "{\n  \"a\": 1\n  \"b\": 2\n}" ctx_json_parser)

let test_render_opener_mid_line () =
  check_render "mid-line opener"
    (lines
       [
         "input.json:4:5: [error] expected ',' or '}', found '\"'";
         "2 |     \"config\": {";
         "  | ╭─────────────╯";
         "3 | │     \"a\": 1";
         "4 | │     \"b\": 2";
         "  | ╰─────^";
         "  * while parsing object, from 2:13";
         "  * while parsing object, from 1:1";
       ]
    )
    (render "{\n  \"config\": {\n    \"a\": 1\n    \"b\": 2\n  }\n}"
       ctx_json_parser
    )

let test_render_opener_tab () =
  check_render "tab before the opener"
    (lines
       [
         "input.json:3:4: [error] expected ',' or ']', found '3'";
         "2 |   \t[1,";
         "  | ╭───╯";
         "3 | │ \t2 3]";
         "  | ╰─────^";
         "  * while parsing array, from 2:2";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[\n\t[1,\n\t2 3]\n]" ctx_json_parser)

let test_render_opener_utf8 () =
  check_render "multi-byte char before the opener"
    (lines
       [
         "input.json:2:3: [error] expected ',' or ']', found '3'";
         "1 |   [\"é\", [1,";
         "  | ╭───────╯";
         "2 | │ 2 3]]";
         "  | ╰───^";
         "  * while parsing array, from 1:7";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[\"é\", [1,\n2 3]]" ctx_json_parser)

let test_render_loop_exit_literal () =
  let parser () =
    ignore (Parseff.sep_by (fun () -> Parseff.literal "ab") comma)
  in
  check_render "D"
    (lines
       [
         "input.json:1:8: [error] expected \"b\", found 'x'";
         "1 | ab,ab,ax";
         "  |        ^";
       ]
    )
    (render "ab,ab,ax" (fun () ->
         parser ();
         Parseff.end_of_input ()
     )
    )

let test_render_duplicates_and_sorting () =
  check_render "E digit"
    (lines
       [ "input.json:1:1: [error] expected digit, found 'x'"; "1 | x"; "  | ^" ]
    )
    (render "x" (fun () -> ignore (Parseff.or_ Parseff.digit Parseff.digit)));
  let keyword k () = Parseff.literal k in
  let expected =
    lines
      [
        "input.json:1:1: [error] expected \"else\", \"if\", or \"while\", \
         found 'xyz'";
        "1 | xyz";
        "  | ^^^";
      ]
  in
  check_render "E keywords" expected
    (render "xyz" (fun () ->
         Parseff.one_of [ keyword "if"; keyword "else"; keyword "while" ]
     )
    );
  check_render "E keywords reordered" expected
    (render "xyz" (fun () ->
         Parseff.one_of [ keyword "while"; keyword "if"; keyword "else" ]
     )
    )

let test_render_relabel_at_start_only () =
  let key () =
    Parseff.expect "key" (fun () ->
        Parseff.literal "id:";
        ignore (Parseff.digit ())
    )
  in
  check_render "F start"
    (lines
       [
         "input.json:1:1: [error] expected key, found 'foo'";
         "1 | foo";
         "  | ^^^";
       ]
    )
    (render "foo" key);
  check_render "F deeper"
    (lines
       [
         "input.json:1:4: [error] expected digit, found 'x'";
         "1 | id:x";
         "  |    ^";
       ]
    )
    (render "id:x" key);
  let scalar () =
    ignore
      (Parseff.one_of_labeled
         [
           ( "number",
             fun () ->
               ignore
                 (Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9'))
           );
           ( "string",
             fun () ->
               ignore (Parseff.char '"');
               ignore (Parseff.take_while (fun c -> c <> '"'));
               ignore (Parseff.char '"')
           );
         ]
      )
  in
  check_render "F labeled"
    (lines
       [
         "input.json:1:1: [error] expected number or string, found '?'";
         "1 | ?";
         "  | ^";
       ]
    )
    (render "?" scalar);
  check_render "F unterminated string"
    (lines
       [
         "input.json:1:5: [error] expected '\"', found end of input";
         "1 | \"abc";
         "  |     ^";
       ]
    )
    (render "\"abc" scalar)

let test_render_end_of_input () =
  check_render "G array"
    (lines
       [
         "input.json:1:6: [error] expected ',' or ']', found end of input";
         "1 | [1, 2";
         "  |      ^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1, 2" ctx_json_parser);
  check_render "G literal"
    (lines
       [
         "input.json:1:4: [error] expected \"lo\", found end of input";
         "1 | hel";
         "  |    ^";
       ]
    )
    (render "hel" (fun () -> Parseff.literal "hello"))

let test_render_spans_and_columns () =
  check_render "H identifier run"
    (lines
       [
         "input.json:1:7: [error] expected ',' or ']', found 'foo'";
         "1 | [1, 2 foo]";
         "  |       ^^^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1, 2 foo]" ctx_json_parser);
  let input = "[\"\xC3\xA9\" \"b\"]" in
  let body =
    [
      "1 | [\"\xC3\xA9\" \"b\"]";
      "  |      ^";
      "  * while parsing array, from 1:1";
    ]
  in
  let expected =
    lines ("input.json:1:6: [error] expected ',' or ']', found '\"'" :: body)
  in
  check_render "H code points" expected (render input ctx_json_parser);
  check_render "H code points with ~source" expected
    (render ~source:input input ctx_json_parser)

let let_stmt_parser () = ignore (let_statement_parser ())

let test_render_cut_statement () =
  check_render "I"
    (lines
       [
         "input.json:1:9: [error] expected expression, found ';'";
         "1 | let x = ;";
         "  |         ^";
         "  * while parsing statement, from 1:1";
       ]
    )
    (render "let x = ;" let_stmt_parser)

let test_render_without_name () =
  match Parseff.parse "x" (fun () -> ignore (Parseff.digit ())) with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check string)
        "no name"
        (lines [ "1:1: [error] expected digit, found 'x'"; "1 | x"; "  | ^" ])
        (Parseff.render_error e);
      Alcotest.(check string)
        "message" "expected digit, found 'x'" (Parseff.error_message e);
      Alcotest.(check int) "pos" 0 e.range.start
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_render_tabs () =
  check_render "tabs"
    (lines
       [
         "input.json:1:7: [error] expected ',' or ']', found '3'";
         "1 | [1,\t2\t3]";
         "  |    \t \t^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1,\t2\t3]" ctx_json_parser)

let test_render_crlf () =
  check_render "crlf"
    (lines
       [
         "input.json:3:3: [error] expected ',' or '}', found '\"'";
         "1 |   {";
         "  | ╭─╯";
         "2 | │   \"a\": 1";
         "3 | │   \"b\": 2";
         "  | ╰───^";
         "  * while parsing object, from 1:1";
       ]
    )
    (render "{\r\n  \"a\": 1\r\n  \"b\": 2\r\n}" ctx_json_parser)

let test_render_empty_line () =
  check_render "empty line before"
    (lines
       [
         "input.json:3:3: [error] expected ',' or ']', found '2'";
         "1 |   [";
         "  | ╭─╯";
         "2 | │";
         "3 | │ 1 2]";
         "  | ╰───^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[\n\n1 2]" ctx_json_parser)

let test_render_eof_at_line_end () =
  check_render "eof after newline"
    (lines
       [
         "input.json:2:1: [error] expected value, found end of input";
         "1 |   [1,";
         "  | ╭─╯";
         "2 | │";
         "  | ╰─^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1,\n" ctx_json_parser);
  check_render "empty input"
    (lines
       [
         "input.json:1:1: [error] expected value, found end of input";
         "1 |";
         "  | ^";
       ]
    )
    (render "" ctx_json_parser)

let test_render_eof_after_blank_lines () =
  let trivia () =
    Parseff.skip_whitespace ();
    while Parseff.peek_char () = Some '#' do
      Parseff.skip_while (fun c -> c <> '\n');
      Parseff.skip_whitespace ()
    done
  in
  let a_then_b () =
    trivia ();
    Parseff.literal "a";
    trivia ();
    Parseff.literal "b"
  in
  let stream ~read_size input =
    let pos = ref 0 in
    let read buf off len =
      let n = min (min read_size len) (String.length input - !pos) in
      Bytes.blit_string input !pos buf off n;
      pos := !pos + n;
      n
    in
    match Parseff.Source.parse (Parseff.Source.of_function read) a_then_b with
    | Stdlib.Ok () ->
        "ok"
    | Stdlib.Error e ->
        Parseff.render_error ~name:"input.json" e
  in
  let push input =
    let t = Parseff.Push.parse a_then_b in
    let result =
      match Parseff.Push.feed t input with
      | Parseff.Push.Done result ->
          result
      | Parseff.Push.Await ->
          Parseff.Push.finish t
    in
    match result with
    | Stdlib.Ok _ ->
        "ok"
    | Stdlib.Error e ->
        Parseff.render_error ~name:"input.json" e
  in
  let check label expected input =
    check_render label expected (render input a_then_b);
    check_render (label ^ ", ~source") expected
      (render ~source:input input a_then_b);
    check_render (label ^ ", stream") expected (stream ~read_size:4096 input);
    check_render (label ^ ", push") expected (push input)
  in
  check "several blank lines"
    (lines
       [
         "input.json:5:1: [error] expected \"b\", found end of input";
         "2 |  a";
         "  | ...";
         "5 |";
         "  | ^";
       ]
    )
    "\n a\n\n\n";
  check "one blank line"
    (lines
       [
         "input.json:4:1: [error] expected \"b\", found end of input";
         "2 |  a";
         "3 |";
         "4 |";
         "  | ^";
       ]
    )
    "\n a\n\n";
  check "lines of spaces and tabs"
    (lines
       [
         "input.json:5:1: [error] expected \"b\", found end of input";
         "2 |  a";
         "  | ...";
         "5 |";
         "  | ^";
       ]
    )
    "\n a\n  \n\t\n";
  check "only blank lines"
    (lines
       [
         "input.json:4:1: [error] expected \"a\", found end of input";
         "3 |";
         "4 |";
         "  | ^";
       ]
    )
    "\n\n\n";
  check "before the end of input"
    (lines
       [
         "input.json:5:1: [error] expected \"b\", found 'c'";
         "4 |";
         "5 | c";
         "  | ^";
       ]
    )
    "\n a\n\n\nc\n";
  check "a comment counts as text"
    (lines
       [
         "input.json:5:1: [error] expected \"b\", found end of input";
         "3 | # c";
         "4 |";
         "5 |";
         "  | ^";
       ]
    )
    "\n a\n# c\n\n";
  check "an error line with text"
    (lines
       [
         "input.json:5:5: [error] expected \"b\", found end of input";
         "2 |  a";
         "  | ...";
         "5 |   #x";
         "  |     ^";
       ]
    )
    "\n a\n\n\n  #x";
  check "CRLF"
    (lines
       [
         "input.json:5:1: [error] expected \"b\", found end of input";
         "2 |  a";
         "  | ...";
         "5 |";
         "  | ^";
       ]
    )
    "\r\n a\r\n\r\n\r\n";
  let array = "[1,\n\n\n\n" in
  let framed =
    lines
      [
        "input.json:5:1: [error] expected value, found end of input";
        "1 |   [1,";
        "  | \xe2\x95\xad\xe2\x94\x80\xe2\x95\xaf";
        "  | \xe2\x94\x82 ...";
        "5 | \xe2\x94\x82";
        "  | \xe2\x95\xb0\xe2\x94\x80^";
        "  * while parsing array, from 1:1";
      ]
  in
  check_render "opener" framed (render array ctx_json_parser);
  check_render "opener, ~source" framed
    (render ~source:array array ctx_json_parser);
  (* A stream keeps the lines that open frames need, so after one-byte reads
     the line with "a" is gone when the error is built, and the line above
     stays the one before the error. *)
  check_render "one-byte reads"
    (lines
       [
         "input.json:5:1: [error] expected \"b\", found end of input";
         "4 |";
         "5 |";
         "  | ^";
       ]
    )
    (stream ~read_size:1 "\n a\n\n\n");
  check_render "one-byte reads, line cut before the buffer"
    (lines
       [
         "input.json:3:1: [error] expected \"b\", found end of input";
         "2 |";
         "3 |";
         "  | ^";
       ]
    )
    (stream ~read_size:1 " a\n\n")

(* Issue #165: without [~source], a context that starts after the error, and a
   single blank line between the line above and an opener at end of input,
   render as with [~source]. *)
let test_render_issue_165 () =
  let both label expected input parser =
    match Parseff.parse input parser with
    | Stdlib.Ok _ ->
        Alcotest.failf "%s: expected an error" label
    | Stdlib.Error e ->
        check_render label expected (Parseff.render_error e);
        check_render (label ^ ", ~source") expected
          (Parseff.render_error ~source:input e)
  in
  both "context after the error"
    (lines
       [
         "1:1: [error] from"; "1 |"; "  | ^"; "  * while parsing ctx, from 4:1";
       ]
    )
    "\n\n\nab"
    (fun () ->
      Parseff.literal "\n\n\n";
      Parseff.context "ctx" (fun () ->
          let _ = Parseff.any_char () in
          Parseff.fail ~from:0 "from"
      )
    );
  both "one blank line before an opener at end of input"
    (lines
       [
         "4:1: [error] expected 4 bytes, found end of input";
         "1 | a";
         "2 |";
         "3 |";
         "  | \xe2\x95\xad\xe2\x94\x80\xe2\x95\xaf";
         "4 | \xe2\x94\x82";
         "  | \xe2\x95\xb0\xe2\x94\x80^";
         "  * while parsing ctx, from 3:1";
       ]
    )
    "a\n\n\n"
    (fun () ->
      Parseff.literal "a\n\n";
      Parseff.context ~delimited:true "ctx" (fun () ->
          Parseff.Iter.take 5 ignore
      )
    )

let test_render_gap () =
  let many_lines = String.concat "" (List.init 40 (fun _ -> "1,\n")) in
  check_render "many hidden lines"
    (lines
       [
         "input.json:42:1: [error] expected value, found 'x'";
         " 1 |   [";
         "   | ╭─╯";
         "   | │ ...";
         "41 | │ 1,";
         "42 | │ x]";
         "   | ╰─^";
         "   * while parsing array, from 1:1";
       ]
    )
    (render ("[\n" ^ many_lines ^ "x]") ctx_json_parser);
  check_render "exactly one hidden line"
    (lines
       [
         "input.json:4:2: [error] expected value, found 'x'";
         "1 |   [";
         "  | ╭─╯";
         "2 | │ 1,";
         "3 | │ 2,";
         "4 | │  x]";
         "  | ╰──^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[\n1,\n2,\n x]" ctx_json_parser)

let test_render_context_cap () =
  let rec nest n () =
    ignore (Parseff.char 'a');
    if n = 0 then
      ignore (Parseff.char 'x')
    else
      Parseff.context (Printf.sprintf "level%d" n) (nest (n - 1))
  in
  check_render "six contexts are all printed"
    (lines
       [
         "input.json:1:8: [error] expected 'x', found end of input";
         "1 | aaaaaaa";
         "  |        ^";
         "  * while parsing level1, from 1:7";
         "  * while parsing level2, from 1:6";
         "  * while parsing level3, from 1:5";
         "  * while parsing level4, from 1:4";
         "  * while parsing level5, from 1:3";
         "  * while parsing level6, from 1:2";
       ]
    )
    (render (String.make 7 'a') (nest 6));
  check_render "seven contexts hide two"
    (lines
       [
         "input.json:1:9: [error] expected 'x', found end of input";
         "1 | aaaaaaaa";
         "  |         ^";
         "  * while parsing level1, from 1:8";
         "  * while parsing level2, from 1:7";
         "  * while parsing level3, from 1:6";
         "  * while parsing level4, from 1:5";
         "  * while parsing level5, from 1:4";
         "  * ... and 2 more";
       ]
    )
    (render (String.make 8 'a') (nest 7))

let test_render_invalid_utf8_and_controls () =
  check_render "invalid byte"
    (lines
       [
         "input.json:1:5: [error] expected value, found '\\xFF'";
         "1 | [1, \\xFF 2]";
         "  |     ^^^^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1, \xFF 2]" ctx_json_parser);
  check_render "control byte"
    (lines
       [
         "input.json:1:3: [error] expected ',' or ']', found '\\x01'";
         "1 | [1\\x01]";
         "  |   ^^^^";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[1\x01]" ctx_json_parser)

let test_render_window_cut () =
  let input = "[" ^ String.concat ", " (List.init 200 string_of_int) ^ " x]" in
  let out = render input ctx_json_parser in
  match String.split_on_char '\n' out with
  | _ :: row :: caret :: _ ->
      Alcotest.(check bool)
        "row is cut on the left" true
        (String.length row > 7 && String.sub row 0 7 = "1 | ...");
      Alcotest.(check bool)
        "row is at most the window plus markers" true
        (String.length row <= 4 + 3 + 240 + 3);
      let at s c = String.rindex s c in
      Alcotest.(check int) "caret under the error" (at row 'x') (at caret '^')
  | _ ->
      Alcotest.fail "unexpected rendering"

let test_render_source () =
  let input = "{\n  \"a\": 1\n  \"b\": 2\n}" in
  match Parseff.parse input ctx_json_parser with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check string)
        "source gives the same text"
        (Parseff.render_error ~name:"input.json" e)
        (Parseff.render_error ~name:"input.json" ~source:input e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_render_every_position_with_source () =
  let check input pos =
    let parser () =
      Parseff.context "outer" (fun () ->
          ignore (Parseff.take pos);
          Parseff.fail
            ~notes:
              [
                { Parseff.at = Some { start = pos; stop = pos }; text = "here" };
              ]
            "boom"
      )
    in
    match Parseff.parse input parser with
    | Stdlib.Error e ->
        check_render
          (Printf.sprintf "%S at %d" input pos)
          (Parseff.render_error e)
          (Parseff.render_error ~source:input e)
    | Stdlib.Ok _ ->
        Alcotest.fail "expected an error"
  in
  List.iter
    (fun input ->
      for pos = 0 to String.length input do
        check input pos
      done
    )
    [
      "";
      "\n";
      "one\ntwo\n\nfour";
      "é世 = 1\n  ñ = é\n";
      "short\n" ^ String.make 239 'x' ^ "é" ^ String.make 300 'y' ^ "\nend";
      String.make 241 'z';
    ]

let test_render_other_kinds () =
  ( match Parseff.parse "abc" (fun () -> Parseff.fail "boom") with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check string)
        "fail"
        (lines [ "1:1: [error] boom"; "1 | abc"; "  | ^" ])
        (Parseff.render_error e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  ( match
      Parseff.parse ~max_depth:2 "[[[" (fun () ->
          let rec f () =
            Parseff.rec_ (fun () ->
                ignore (Parseff.char '[');
                f ()
            )
          in
          f ()
      )
    with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check string)
        "depth"
        (lines
           [
             "1:3: [error] maximum nesting depth 2 exceeded";
             "1 | [[[";
             "  |   ^";
             "  * help: raise ~max_depth";
           ]
        )
        (Parseff.render_error e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  match Parseff.parse "z" (fun () -> Parseff.error Boom) with
  | Stdlib.Error e ->
      Alcotest.(check string)
        "user"
        (lines [ "1:1: [error] boom!"; "1 | z"; "  | ^" ])
        (Parseff.render_error ~custom:(function Boom -> "boom!" | _ -> "?") e);
      Alcotest.(check string)
        "user without printer"
        (lines
           [
             "1:1: [error] custom error (no ~custom printer given)";
             "1 | z";
             "  | ^";
           ]
        )
        (Parseff.render_error e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let streaming_list_parser () =
  Parseff.context ~delimited:true "list" (fun () ->
      Parseff.literal "[";
      ignore (Parseff.many (fun () -> Parseff.literal "ab\n"));
      Parseff.literal "]"
  )

let test_render_streaming_opener_dropped () =
  let input = "[" ^ String.concat "" (List.init 500 (fun _ -> "ab\n")) ^ "x" in
  let chunked =
    let pos = ref 0 in
    Parseff.Source.of_function (fun buf off len ->
        let n = min (min 7 len) (String.length input - !pos) in
        Bytes.blit_string input !pos buf off n;
        pos := !pos + n;
        n
    )
  in
  match
    Parseff.Source.parse ~backtrack_window:64 chunked streaming_list_parser
  with
  | Stdlib.Error (e : Parseff.error) ->
      let out = Parseff.render_error ~name:"stream" e in
      let has sub =
        let n = String.length sub in
        let rec go i =
          i + n <= String.length out && (String.sub out i n = sub || go (i + 1))
        in
        go 0
      in
      Alcotest.(check bool)
        "header" true
        (has "stream:501:1: [error] expected \"]\" or \"ab\\n\", found 'x'");
      Alcotest.(check bool) "error line" true (has "501 | x...");
      Alcotest.(check bool)
        "context start is a byte offset" true
        (has "* while parsing list, from byte 0");
      Alcotest.(check bool) "no opener corner" false (has "╭");
      Alcotest.(check bool) "no gutter bar" false (has "│");
      Alcotest.(check bool) "plain caret row" true (has "501 | x...\n    | ^");
      let full = Parseff.render_error ~name:"stream" ~source:input e in
      let has_full sub =
        let n = String.length sub in
        let rec go i =
          i + n <= String.length full
          && (String.sub full i n = sub || go (i + 1))
        in
        go 0
      in
      Alcotest.(check bool) "source restores the opener" true (has_full "╭─╯");
      Alcotest.(check bool)
        "source restores the context position" true
        (has_full "* while parsing list, from 1:1")
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let render_error ?(name = "input.json") input parser =
  match Parseff.parse input parser with
  | Stdlib.Ok _ ->
      "ok"
  | Stdlib.Error (e : Parseff.error) ->
      Parseff.render_error ~name e

let digits_parser () =
  ignore
    (Parseff.take_while ~at_least:1 ~label:"number" (fun c ->
         c >= '0' && c <= '9'
     )
    )

let test_fail_from_span () =
  let parser () =
    Parseff.literal "x = ";
    let start = Parseff.position () in
    digits_parser ();
    Parseff.fail ~from:start "number is too large"
  in
  check_render "span from"
    (lines
       [
         "input.json:1:5: [error] number is too large";
         "1 | x = 300;";
         "  |     ^^^";
       ]
    )
    (render_error "x = 300;" parser);
  match Parseff.parse "x = 300;" parser with
  | Error ({ kind = Failed "number is too large"; _ } as e)
    when e.range.start = 4 ->
      ()
  | _ ->
      Alcotest.fail "expected a Failed error positioned at the span start"

let test_fail_from_after_position_is_normalized () =
  let parser () = Parseff.fail ~from:5 "backwards" in
  check_render "span is never reversed"
    (lines [ "input.json:1:1: [error] backwards"; "1 | abcdef"; "  | ^^^^^" ])
    (render_error "abcdef" parser);
  let parser () =
    Parseff.literal "abc";
    Parseff.fail ~from:1 "short"
  in
  check_render "span covers from to position"
    (lines [ "input.json:1:2: [error] short"; "1 | abcdef"; "  |  ^^" ])
    (render_error "abcdef" parser)

let range_of input parser =
  match Parseff.parse ~consume:`Partial input parser with
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  | Stdlib.Error (e : Parseff.error) ->
      (e.range.start, e.range.stop)

let check_range label expected actual =
  Alcotest.(check (pair int int)) label expected actual

let test_fail_upto_before_position () =
  let parser () =
    Parseff.literal "abcd";
    Parseff.fail ~from:1 ~upto:3 "inner"
  in
  check_range "from and upto" (1, 3) (range_of "abcdef" parser);
  check_render "underline ends at upto"
    (lines [ "input.json:1:2: [error] inner"; "1 | abcdef"; "  |  ^^" ])
    (render_error "abcdef" parser);
  let parser () =
    Parseff.literal "abcd";
    Parseff.fail ~upto:1 "upto only"
  in
  check_range "upto alone ends at the position" (1, 4) (range_of "abcdef" parser);
  check_render "upto alone"
    (lines [ "input.json:1:2: [error] upto only"; "1 | abcdef"; "  |  ^^^" ])
    (render_error "abcdef" parser)

let test_fail_upto_after_position () =
  let parser () =
    Parseff.literal "ab";
    Parseff.fail ~upto:5 "ahead"
  in
  check_range "upto after the position" (2, 5) (range_of "abcdef" parser);
  check_render "underline reaches past the position"
    (lines [ "input.json:1:3: [error] ahead"; "1 | abcdef"; "  |   ^^^" ])
    (render_error "abcdef" parser);
  let parser () = Parseff.fail ~from:4 ~upto:6 "both ahead" in
  check_range "from and upto after the position" (4, 6)
    (range_of "abcdef" parser);
  check_render "both ahead"
    (lines [ "input.json:1:5: [error] both ahead"; "1 | abcdef"; "  |     ^^" ])
    (render_error "abcdef" parser)

let test_upto_reversed_pair_is_swapped () =
  let parser () =
    Parseff.literal "abc";
    Parseff.fail ~from:5 ~upto:1 "reversed"
  in
  check_range "fail swaps the pair" (1, 5) (range_of "abcdef" parser);
  check_render "reversed pair"
    (lines [ "input.json:1:2: [error] reversed"; "1 | abcdef"; "  |  ^^^^" ])
    (render_error "abcdef" parser);
  let parser () =
    Parseff.literal "ab";
    Parseff.error ~from:4 ~upto:0 Boom
  in
  match Parseff.parse ~consume:`Partial "abcdef" parser with
  | Stdlib.Error ({ kind = Custom Boom; _ } as e) ->
      check_range "error swaps the pair" (0, 4) (e.range.start, e.range.stop);
      check_render "custom error"
        (lines [ "1:1: [error] boom!"; "1 | abcdef"; "  | ^^^^" ])
        (Parseff.render_error ~custom:(function Boom -> "boom!" | _ -> "?") e)
  | _ ->
      Alcotest.fail "expected a Custom error"

let test_error_upto_through_backtracking () =
  let parser () =
    Parseff.or_
      (fun () -> Parseff.error ~from:2 ~upto:0 Boom)
      (fun () -> Parseff.char 'z')
  in
  check_range "absorbed custom error keeps its range" (0, 2)
    (range_of "abc" parser);
  let captured () =
    match
      Parseff.capture (fun () ->
          Parseff.literal "ab";
          Parseff.fail ~upto:0 "captured"
      )
    with
    | Stdlib.Error (e : Parseff.error) ->
        (e.range.start, e.range.stop)
    | Stdlib.Ok () ->
        (-1, -1)
  in
  match Parseff.parse ~consume:`Partial "abc" captured with
  | Stdlib.Ok r ->
      check_range "capture keeps the range" (0, 2) r
  | Stdlib.Error _ ->
      Alcotest.fail "expected capture to return the error"

let test_error_inside_a_code_point_points_at_it () =
  let input = "\xce\xbb\xc3\xa9x" in
  let parser () =
    ignore (Parseff.take 3);
    Parseff.char 'y'
  in
  match Parseff.parse input parser with
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check string)
        "column and caret use the character start"
        "1:2: [error] expected 'y', found '\\xA9'\n\
         1 | \xce\xbb\xc3\xa9x\n\
        \  |  ^"
        (Parseff.render_error ~source:input e)

let test_loose_note () =
  let parser () =
    Parseff.fail
      ~notes:[ { Parseff.at = None; text = "keys must be unique" } ]
      "duplicate key"
  in
  check_render "note line"
    (lines
       [
         "input.json:1:1: [error] duplicate key";
         "1 | abc";
         "  | ^";
         "  * note: keys must be unique";
       ]
    )
    (render_error "abc" parser)

let paren_note start =
  {
    Parseff.at = Some { Parseff.start; stop = start + 1 };
    text = "to match this";
  }

let test_secondary_underline_same_line () =
  let parser () =
    Parseff.literal "foo(1, 2";
    Parseff.fail ~notes:[ paren_note 3 ] "missing )"
  in
  check_render "underline under the error line"
    (lines
       [
         "input.json:1:9: [error] missing )";
         "1 | foo(1, 2";
         "  |         ^";
         "  |    - to match this";
       ]
    )
    (render_error "foo(1, 2" parser)

let test_secondary_underline_earlier_lines () =
  let input = "foo(\na,\nb,\nc,\nd" in
  let parser () =
    Parseff.literal input;
    Parseff.fail ~notes:[ paren_note 3 ] "missing )"
  in
  check_render "far line gets its own row and a gap"
    (lines
       [
         "input.json:5:2: [error] missing )";
         "1 | foo(";
         "  |    - to match this";
         "  | ...";
         "4 | c,";
         "5 | d";
         "  |  ^";
       ]
    )
    (render_error input parser);
  let input = "foo(\na,\nb" in
  let parser () =
    Parseff.literal input;
    Parseff.fail ~notes:[ paren_note 3 ] "missing )"
  in
  check_render "one hidden line is shown"
    (lines
       [
         "input.json:3:2: [error] missing )";
         "1 | foo(";
         "  |    - to match this";
         "2 | a,";
         "3 | b";
         "  |  ^";
       ]
    )
    (render_error input parser)

let test_error_from_and_notes () =
  let parser () =
    Parseff.literal "ab";
    Parseff.error ~from:0
      ~notes:[ { Parseff.at = None; text = "see the manual" } ]
      Boom
  in
  ( match Parseff.parse "abcd" parser with
  | Stdlib.Error e ->
      Alcotest.(check string)
        "custom error"
        (lines
           [
             "1:1: [error] boom!";
             "1 | abcd";
             "  | ^^";
             "  * note: see the manual";
           ]
        )
        (Parseff.render_error ~custom:(function Boom -> "boom!" | _ -> "?") e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  match Parseff.parse "abcd" parser with
  | Error ({ kind = Custom Boom; _ } as e) when e.range.start = 0 ->
      ()
  | _ ->
      Alcotest.fail "expected a Custom error positioned at the span start"

let test_fail_help () =
  let parser () =
    Parseff.context "comparison" (fun () ->
        Parseff.literal "a ";
        let start = Parseff.position () in
        Parseff.literal "!=";
        Parseff.fail ~from:start
          ~notes:[ { Parseff.at = None; text = "'!' is not an operator" } ]
          ~help:"write '~=' for \"not equal\"" "unexpected '!='"
    )
  in
  match Parseff.parse "a != b" parser with
  | Stdlib.Error e ->
      Alcotest.(check (option string))
        "help field" (Some "write '~=' for \"not equal\"") e.help;
      Alcotest.(check string)
        "rendered"
        (lines
           [
             "1:3: [error] unexpected '!='";
             "1 | a != b";
             "  |   ^^";
             "  * while parsing comparison, from 1:1";
             "  * note: '!' is not an operator";
             "  * help: write '~=' for \"not equal\"";
           ]
        )
        (Parseff.render_error e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_error_help () =
  let input = String.concat "\n" (List.init 12 (fun _ -> "x")) in
  let parser () =
    ignore (Parseff.take_while (fun c -> c <> 'z'));
    Parseff.error ~help:"add a final newline" Boom
  in
  ( match Parseff.parse input parser with
  | Stdlib.Error ({ kind = Custom Boom; _ } as e) ->
      Alcotest.(check string)
        "gutter follows the line number width"
        (lines
           [
             "12:2: [error] boom!";
             "11 | x";
             "12 | x";
             "   |  ^";
             "   * help: add a final newline";
           ]
        )
        (Parseff.render_error ~custom:(function Boom -> "boom!" | _ -> "?") e)
  | _ ->
      Alcotest.fail "expected a Custom error"
  );
  ( match
      Parseff.parse ~consume:`Partial input (fun () ->
          Parseff.capture (fun () ->
              Parseff.or_ parser (fun () ->
                  Parseff.literal "q";
                  "q"
              )
          )
      )
    with
  | Stdlib.Ok (Stdlib.Error e) ->
      Alcotest.(check (option string))
        "kept by capture" (Some "add a final newline") e.help
  | _ ->
      Alcotest.fail "expected a captured error"
  );
  match Parseff.parse "x" (fun () -> Parseff.error Boom) with
  | Stdlib.Error e ->
      Alcotest.(check (option string)) "no help" None e.help
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_fail_frames () =
  let parser () =
    Parseff.context ~delimited:true "outer" (fun () ->
        Parseff.literal "a";
        Parseff.context "inner" (fun () ->
            Parseff.literal "b";
            Parseff.context "empty" (fun () -> Parseff.fail "boom")
        )
    )
  in
  check_render "fail goes through the contexts it unwinds"
    (lines
       [
         "input.json:1:3: [error] boom";
         "1 | abc";
         "  |   ^";
         "  * while parsing inner, from 1:2";
         "  * while parsing outer, from 1:1";
       ]
    )
    (render_error "abc" parser);
  Alcotest.(check string)
    "contexts" "outer@0!; inner@1" (contexts_of "abc" parser)

let test_note_on_dropped_line () =
  let input = String.make 2000 'a' ^ "!" in
  let chunked =
    let pos = ref 0 in
    Parseff.Source.of_function (fun buf off len ->
        let n = min (min 5 len) (String.length input - !pos) in
        Bytes.blit_string input !pos buf off n;
        pos := !pos + n;
        n
    )
  in
  let parser () =
    ignore (Parseff.many (fun () -> Parseff.char 'a'));
    Parseff.fail ~notes:[ paren_note 0 ] "stray"
  in
  match Parseff.Source.parse ~backtrack_window:64 chunked parser with
  | Stdlib.Error (e : Parseff.error) ->
      let out = Parseff.render_error e in
      Alcotest.(check bool)
        "falls back to a note line" true
        (List.mem "  * note: to match this" (String.split_on_char '\n' out))
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let describe_kind (e : Parseff.error) =
  match e.kind with
  | Parseff.Expected { items = _, rest; found; _ } ->
      Printf.sprintf "expected %d more, found %s" (List.length rest)
        ( match found with
        | Parseff.Text t ->
            t
        | Parseff.End ->
            "end"
        | _ ->
            "other"
        )
  | Parseff.Failed m ->
      "message " ^ m
  | Parseff.Custom _ ->
      "user"
  | Parseff.Limit_exceeded { limit } ->
      Printf.sprintf "limit %d" limit
  | Parseff.Depth_limit_exceeded { limit } ->
      Printf.sprintf "depth %d" limit
  | Parseff.Backtrack_window_exceeded { limit; _ } ->
      Printf.sprintf "window %d" limit

let kind_of ?max_depth input parser =
  match Parseff.parse ?max_depth input parser with
  | Stdlib.Ok _ ->
      "ok"
  | Stdlib.Error e ->
      describe_kind e

let test_exhaustive_kind_match () =
  Alcotest.(check string)
    "expected" "expected 1 more, found x"
    (kind_of "x" (fun () ->
         ignore
           (Parseff.or_ Parseff.digit (fun () ->
                ignore (Parseff.char '1');
                '0'
            )
           )
     )
    );
  Alcotest.(check string)
    "message" "message boom"
    (kind_of "x" (fun () -> Parseff.fail "boom"));
  Alcotest.(check string)
    "user" "user"
    (kind_of "x" (fun () -> Parseff.error Unit_user));
  Alcotest.(check string)
    "depth" "depth 2"
    (kind_of ~max_depth:2 "[[[" (fun () ->
         let rec f () =
           Parseff.rec_ (fun () ->
               ignore (Parseff.char '[');
               f ()
           )
         in
         f ()
     )
    );
  let chunked =
    let pos = ref 0 in
    let input = String.make 500 'a' in
    Parseff.Source.of_function (fun buf off len ->
        let n = min (min 5 len) (String.length input - !pos) in
        Bytes.blit_string input !pos buf off n;
        pos := !pos + n;
        n
    )
  in
  match
    Parseff.Source.parse ~backtrack_window:16 chunked (fun () ->
        ignore (Parseff.take_while (fun c -> c = 'a'))
    )
  with
  | Stdlib.Error e ->
      Alcotest.(check string) "window" "window 16" (describe_kind e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected the window to be exceeded"

let test_end_of_input_keeps_expected_set () =
  match Parseff.parse "[1, 2" ctx_json_parser with
  | Stdlib.Error
      {
        kind =
          Parseff.Expected
            {
              items = Parseff.Char a, [ Parseff.Char b ];
              found = Parseff.End;
              more = 0;
            };
        range = { start = 5; stop = 5 };
        _;
      } ->
      Alcotest.(check (list int))
        "comma and bracket"
        [ Char.code ','; Char.code ']' ]
        [ Uchar.to_int a; Uchar.to_int b ]
  | _ ->
      Alcotest.fail "expected the set of the array separator and closer"

let number_checked () =
  let n =
    int_of_string
      (Parseff.take_while ~at_least:1 ~label:"digit" (fun c ->
           c >= '0' && c <= '9'
       )
      )
  in
  if n > 255 then
    Parseff.error (Too_large n)
  else
    n

let test_custom_errors_by_pattern () =
  ( match Parseff.parse "300" number_checked with
  | Stdlib.Error { kind = Parseff.Custom (Too_large n); range; _ } ->
      Alcotest.(check int) "payload" 300 n;
      Alcotest.(check int) "position" 3 range.start
  | _ ->
      Alcotest.fail "expected a custom error"
  );
  ( match
      Parseff.parse "300" (fun () ->
          Parseff.expect "octet" (fun () -> number_checked ())
      )
    with
  | Stdlib.Error { kind = Parseff.Custom (Too_large 300); _ } ->
      ()
  | _ ->
      Alcotest.fail "expect must not relabel a custom error"
  );
  ( match
      Parseff.parse "300" (fun () ->
          Parseff.or_ number_checked (fun () -> Parseff.fail "second")
      )
    with
  | Stdlib.Error { kind = Parseff.Custom (Too_large 300); _ } ->
      ()
  | _ ->
      Alcotest.fail "the furthest custom error wins over an earlier fail"
  );
  ( match
      Parseff.parse "300" (fun () ->
          Parseff.or_ number_checked (fun () ->
              ignore (Parseff.char 'x');
              0
          )
      )
    with
  | Stdlib.Error { kind = Parseff.Custom (Too_large 300); _ } ->
      ()
  | _ ->
      Alcotest.fail "the furthest custom error is reported"
  );
  match Parseff.parse "x" (fun () -> Parseff.fail "boom") with
  | Stdlib.Error { kind = Parseff.Failed "boom"; _ } ->
      ()
  | _ ->
      Alcotest.fail "fail gives a message"

let test_migration_pattern () =
  let migrate input =
    match Parseff.parse input number_checked with
    | Stdlib.Ok n ->
        Printf.sprintf "ok %d" n
    | Stdlib.Error e ->
        Parseff.error_message
          ~custom:(function
            | Too_large n -> Printf.sprintf "%d is too large" n | _ -> "?"
            )
          e
  in
  Alcotest.(check string) "ok" "ok 12" (migrate "12");
  Alcotest.(check string) "user" "300 is too large" (migrate "300");
  Alcotest.(check string)
    "expected" "expected digit, found end of input" (migrate "")

let test_diagnostics_carry_the_error () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    Parseff.warn (Warning.W "careful");
    Parseff.literal "ab";
    Parseff.literal "c";
    "c"
  in
  match Parseff.parse ~diagnostics "abx" parser with
  | Stdlib.Error error -> (
      Alcotest.(check string)
        "message" "expected \"c\", found 'x'"
        (Parseff.error_message error);
      match Parseff.Diagnostics.to_list diagnostics with
      | [ { kind = Custom (Warning.W "careful"); range = { start = 0; _ }; _ } ]
        ->
          ()
      | _ ->
          Alcotest.fail "expected the diagnostic"
    )
  | _ ->
      Alcotest.fail "expected an error with its diagnostics"

let chunk_source ?(chunk = 100) input =
  let pos = ref 0 in
  Parseff.Source.of_chunks (fun () ->
      if !pos >= String.length input then
        None
      else begin
        let k = min chunk (String.length input - !pos) in
        let c = String.sub input !pos k in
        pos := !pos + k;
        Some c
      end
  )

let render_all e input =
  ignore (Parseff.render_error e);
  ignore (Parseff.render_error ~source:input e)

let test_backtrack_window_error_renders () =
  let long = String.make 5000 'a' in
  let check label input =
    match
      Parseff.Source.parse ~backtrack_window:1000 (chunk_source input)
        (fun () -> ignore (Parseff.take 5000)
      )
    with
    | Error ({ kind = Backtrack_window_exceeded _; _ } as e) ->
        render_all e input
    | _ ->
        Alcotest.failf "%s: expected the window error" label
  in
  check "one long line" long;
  check "long second line" (String.make 100 'a' ^ "\n" ^ String.make 5000 'b');
  match
    Parseff.Source.parse ~backtrack_window:1000 (chunk_source long) (fun () ->
        ignore (Parseff.take 5000);
        Parseff.fail
          ~notes:
            [
              {
                Parseff.at = Some { Parseff.start = 9000; stop = 9001 };
                text = "far";
              };
            ]
          "x"
    )
  with
  | Error e ->
      render_all e long
  | Ok _ ->
      Alcotest.fail "expected an error"

let test_notes_past_the_line_end () =
  let input = String.make 600 'a' in
  match
    Parseff.parse input (fun () ->
        ignore (Parseff.take 600);
        Parseff.fail
          ~notes:
            [
              {
                Parseff.at = Some { Parseff.start = 5000; stop = 5001 };
                text = "far";
              };
            ]
          "x"
    )
  with
  | Error e ->
      render_all e input
  | Ok _ ->
      Alcotest.fail "expected an error"

let lines_text =
  String.concat "" (List.init 400 (fun i -> Printf.sprintf "line %d\n" i))

let from_before_the_buffer_parser kind () =
  Parseff.literal "line 0\n";
  let from = Parseff.position () in
  Parseff.skip_while (fun _ -> true);
  match kind with
  | `Fail ->
      Parseff.fail ~from "unterminated"
  | `Error ->
      Parseff.error ~from Unterminated

let check_location_agrees label input (e : Parseff.error) =
  let at = Parseff.location_of_position input e.range.start in
  match e.location with
  | Some location ->
      Alcotest.(check (pair int int))
        (label ^ " line and column")
        (at.line, at.byte_col)
        (location.line, location.byte_col);
      Alcotest.(check int) (label ^ " offset") e.range.start location.offset
  | None ->
      Alcotest.failf "%s has no location" label

let test_from_older_than_the_buffer () =
  ( match Parseff.parse lines_text (from_before_the_buffer_parser `Fail) with
  | Error e ->
      Alcotest.(check int) "string mode keeps the offset" 7 e.range.start;
      check_location_agrees "string" lines_text e
  | Ok _ ->
      Alcotest.fail "expected an error"
  );
  let streaming kind =
    Parseff.Source.parse ~backtrack_window:200
      (chunk_source ~chunk:64 lines_text)
      (from_before_the_buffer_parser kind)
  in
  let check label = function
    | Error (e : Parseff.error) -> (
        Alcotest.(check int) (label ^ " keeps the span start") 7 e.range.start;
        Alcotest.(check int) (label ^ " keeps the position") 7 e.range.start;
        Alcotest.(check bool)
          (label ^ " has no position")
          true (e.location = None);
        let header =
          List.hd (String.split_on_char '\n' (Parseff.render_error e))
        in
        Alcotest.(check bool)
          (label ^ " says byte, not a line")
          true
          (String.starts_with ~prefix:"byte 7: [error] " header);
        Alcotest.(check bool)
          (label ^ " shows no excerpt")
          true
          (not (String.contains (Parseff.render_error e) '|'));
        let exact =
          Parseff.parse lines_text (from_before_the_buffer_parser `Fail)
        in
        match exact with
        | Error (x : Parseff.error) when label = "fail" ->
            Alcotest.(check string)
              (label ^ " with the source gives the exact line")
              (Parseff.render_error ~source:lines_text x)
              (Parseff.render_error ~source:lines_text e)
        | _ ->
            ()
      )
    | Ok _ ->
        Alcotest.fail "expected an error"
  in
  check "fail" (streaming `Fail);
  check "error" (streaming `Error)

let test_look_ahead_probe_does_not_leak () =
  let parser () =
    ignore
      (Parseff.look_ahead (fun () -> Parseff.many (fun () -> Parseff.char 'a')));
    ignore (Parseff.char 'b')
  in
  check_render "probe failures are forgotten"
    (lines
       [
         "input.json:1:1: [error] expected 'b', found 'aac'";
         "1 | aac";
         "  | ^^^";
       ]
    )
    (render_error "aac" parser);
  let guarded () =
    Parseff.or_
      (fun () ->
        ignore (Parseff.look_ahead (fun () -> Parseff.char 'a'));
        ignore (Parseff.char 'b')
      )
      (fun () -> ignore (Parseff.char 'c'))
  in
  check_render "a successful guard adds nothing"
    (lines
       [
         "input.json:1:1: [error] expected 'b' or 'c', found 'ad'";
         "1 | ad";
         "  | ^^";
       ]
    )
    (render_error "ad" guarded);
  check_render "a failing look_ahead is a failure"
    (lines
       [
         "input.json:1:2: [error] expected \"b\", found 'x'"; "1 | ax"; "  |  ^";
       ]
    )
    (render_error "ax" (fun () ->
         ignore (Parseff.look_ahead (fun () -> Parseff.literal "ab"))
     )
    );
  check_render "a failing look_ahead merges with the earlier group"
    (lines
       [
         "input.json:1:1: [error] expected 'q' or 'r', found 'z'";
         "1 | z";
         "  | ^";
       ]
    )
    (render_error "z" (fun () ->
         Parseff.or_
           (fun () -> ignore (Parseff.char 'q'))
           (fun () -> ignore (Parseff.look_ahead (fun () -> Parseff.char 'r')))
     )
    )

let test_multibyte_literal_mismatch () =
  check_render "two byte character"
    (lines
       [
         "input.json:1:1: [error] expected \"\xC3\xA9\", found '\xC3\xA8'";
         "1 | \xC3\xA8";
         "  | ^";
       ]
    )
    (render_error "\xC3\xA8" (fun () -> Parseff.literal "\xC3\xA9"));
  check_render "three byte character after a prefix"
    (lines
       [
         "input.json:1:2: [error] expected \"\xE2\x82\xAC\", found \
          '\xE2\x82\xAD'";
         "1 | x\xE2\x82\xAD";
         "  |  ^";
       ]
    )
    (render_error "x\xE2\x82\xAD" (fun () -> Parseff.literal "x\xE2\x82\xAC"));
  check_render "input ends inside the character"
    (lines
       [
         "input.json:1:1: [error] expected \"\xC3\xA9\", found '\\xC3'";
         "1 | \\xC3";
         "  | ^^^^";
       ]
    )
    (render_error "\xC3" (fun () -> Parseff.literal "\xC3\xA9"))

let test_literal_with_stray_continuation_bytes () =
  let check label input pattern expected =
    let actual =
      match Parseff.parse input (fun () -> Parseff.literal pattern) with
      | Stdlib.Ok () ->
          "ok"
      | Stdlib.Error (e : Parseff.error) ->
          Printf.sprintf "%d: %s" e.range.start (Parseff.error_message e)
    in
    Alcotest.(check string) label expected actual
  in
  check "after a two-byte character" "\xC3\xA9" "\xC3\xA9\xA8"
    "2: expected '\\xA8', found end of input";
  check "more continuation bytes than the lead allows" "\xC3\xA8\xA8\xA8"
    "\xC3\xA8\xA8\xA8\xA8" "4: expected '\\xA8', found end of input";
  check "after an ASCII byte" "a" "a\xA8\xA8\xA8\xA8"
    "1: expected \"\\xA8\\xA8\\xA8\\xA8\", found end of input";
  check "valid four-byte character" "\xF0\x9F\x98\x81" "\xF0\x9F\x98\x80"
    "0: expected \"\xF0\x9F\x98\x80\", found '\xF0\x9F\x98\x81'"

let test_expect_with_commit_inside () =
  let with_commit body () =
    Parseff.or_
      (fun () -> ignore (Parseff.char 'a'))
      (fun () ->
        Parseff.expect "thing" (fun () ->
            Parseff.commit ();
            body ()
        )
      )
  in
  check_render "items before the commit are forgotten, the rest is relabeled"
    (lines
       [ "input.json:1:1: [error] expected thing, found 'z'"; "1 | z"; "  | ^" ]
    )
    (render_error "z"
       (with_commit (fun () ->
            ignore
              (Parseff.or_
                 (fun () -> Parseff.char 'x')
                 (fun () -> Parseff.char 'y')
              )
        )
       )
    );
  check_render "a single failure is relabeled too"
    (lines
       [ "input.json:1:1: [error] expected thing, found 'z'"; "1 | z"; "  | ^" ]
    )
    (render_error "z" (with_commit (fun () -> ignore (Parseff.char 'x'))));
  check_render "without commit the earlier alternative stays"
    (lines
       [
         "input.json:1:1: [error] expected thing or 'a', found 'z'";
         "1 | z";
         "  | ^";
       ]
    )
    (render_error "z" (fun () ->
         Parseff.or_
           (fun () -> ignore (Parseff.char 'a'))
           (fun () ->
             Parseff.expect "thing" (fun () -> ignore (Parseff.char 'x'))
           )
     )
    )

let test_commit_without_frame_keeps_the_group () =
  check_render "nothing sealed, nothing forgotten"
    (lines
       [
         "input.json:1:3: [error] expected \"cd\", found 'XY'";
         "1 | abXY";
         "  |   ^^";
       ]
    )
    (render_error "abXY" (fun () ->
         ignore (Parseff.optional (fun () -> Parseff.literal "abcd"));
         Parseff.commit ();
         Parseff.literal "q"
     )
    )

let test_expect_after_far_buffer_overflow () =
  let originals =
    List.init 50 (fun i () -> ignore (Parseff.char (Char.chr (77 + i))))
  in
  let parser () =
    Parseff.or_
      (fun () -> Parseff.one_of originals)
      (fun () ->
        Parseff.expect "thing" (fun () ->
            for _ = 1 to 20 do
              ignore (Parseff.optional (fun () -> Parseff.char 'A'))
            done;
            ignore (Parseff.char 'A')
        )
      )
  in
  match Parseff.parse "0" parser with
  | Error e ->
      let chars =
        List.init 50 (fun i -> Printf.sprintf "'%c'" (Char.chr (77 + i)))
      in
      let shown = List.filteri (fun i _ -> i < 7) chars in
      Alcotest.(check string)
        "originals kept, inner items replaced"
        ("expected thing, " ^ String.concat ", " shown
       ^ ", or 43 more alternatives, found '0'"
        )
        (Parseff.error_message e)
  | Ok _ ->
      Alcotest.fail "expected an error"

let test_window_markers_agree () =
  let digits n =
    String.init n (fun i -> Char.chr (Char.code '0' + (i mod 10)))
  in
  let check label input pos =
    match
      Parseff.parse input (fun () ->
          ignore (Parseff.take pos);
          ignore (Parseff.char '!')
      )
    with
    | Error e ->
        Alcotest.(check string)
          label
          (Parseff.render_error ~source:input e)
          (Parseff.render_error e)
    | Ok _ ->
        Alcotest.failf "%s: expected an error" label
  in
  check "long line" (digits 400) 279;
  check "line of 241 bytes" (digits 241 ^ "\nb") 0;
  check "line of 241 bytes, error late" (digits 241 ^ "\nb") 200;
  check "multi-byte characters at the cut"
    (String.concat "" (List.init 150 (fun _ -> "\xE2\x82\xAC")))
    3;
  check "multi-byte characters, error late"
    (String.concat "" (List.init 150 (fun _ -> "\xE2\x82\xAC")))
    300

let test_window_end_marker () =
  let input =
    String.init 400 (fun i -> Char.chr (Char.code 'a' + (i mod 26)))
  in
  match
    Parseff.parse input (fun () ->
        ignore (Parseff.take 279);
        ignore (Parseff.char '!')
    )
  with
  | Error e ->
      let row =
        List.nth (String.split_on_char '\n' (Parseff.render_error e)) 1
      in
      Alcotest.(check bool)
        "row ends with a marker" true
        (String.ends_with ~suffix:"..." row)
  | Ok _ ->
      Alcotest.fail "expected an error"

let test_lone_carriage_return () =
  match
    Parseff.parse "ab\r" (fun () ->
        Parseff.literal "ab\r";
        ignore (Parseff.char 'c')
    )
  with
  | Error e ->
      let expected =
        lines
          [
            "1:4: [error] expected 'c', found end of input";
            "1 | ab";
            "  |    ^";
          ]
      in
      Alcotest.(check string)
        "caret under the header column" expected (Parseff.render_error e);
      Alcotest.(check string)
        "same with the source" expected
        (Parseff.render_error ~source:"ab\r" e)
  | Ok _ ->
      Alcotest.fail "expected an error"

let test_found_with_data_left () =
  let parser () =
    ignore
      (Parseff.or_
         (fun () -> Parseff.take 5)
         (fun () -> String.make 1 (Parseff.char 'x'))
      )
  in
  check_render "bytes remain"
    (lines
       [
         "input.json:1:1: [error] expected 5 bytes or 'x', found 'abc'";
         "1 | abc";
         "  | ^^^";
       ]
    )
    (render_error "abc" parser);
  check_render "nothing remains"
    (lines
       [
         "input.json:1:1: [error] expected 5 bytes or 'x', found end of input";
         "1 |";
         "  | ^";
       ]
    )
    (render_error "" parser)

let test_c1_controls_are_escaped () =
  match Parseff.parse "\xC2\x85" (fun () -> ignore (Parseff.char 'a')) with
  | Error e ->
      Alcotest.(check string)
        "message" "expected 'a', found '\\u{0085}'" (Parseff.error_message e)
  | Ok _ ->
      Alcotest.fail "expected an error"

let test_built_in_failures_are_expected_items () =
  let message input parser =
    match Parseff.parse input parser with
    | Error e ->
        Parseff.error_message e
    | Ok _ ->
        "ok"
  in
  Alcotest.(check string)
    "int16 mismatch" "expected int16be 0x0203 or \"x\", found '\\x00'"
    (message "\x00\x01" (fun () ->
         ignore
           (Parseff.or_
              (fun () ->
                Parseff.BE.int16 0x0203;
                ""
              )
              (fun () ->
                Parseff.literal "x";
                "x"
              )
           )
     )
    );
  Alcotest.(check string)
    "invalid UTF-8" "expected valid UTF-8 or 'x', found '\\xFF'"
    (message "\xFF" (fun () ->
         ignore
           (Parseff.or_
              (fun () ->
                ignore (Parseff.Utf8.satisfy ~label:"letter" (fun _ -> true));
                'a'
              )
              (fun () -> Parseff.char 'x')
           )
     )
    );
  Alcotest.(check string)
    "empty one_of" "no alternative matched"
    (message "z" (fun () -> Parseff.one_of []))

let source_of_chunks ?(chunk = 7) input =
  let pos = ref 0 in
  Parseff.Source.of_chunks (fun () ->
      if !pos >= String.length input then
        None
      else begin
        let n = min chunk (String.length input - !pos) in
        let s = String.sub input !pos n in
        pos := !pos + n;
        Some s
      end
  )

let numbered_lines n =
  String.concat "\n" (List.init n (fun i -> Printf.sprintf "line %d" (i + 1)))

let render_stream ?name ?source ?(window = 16) input parser =
  match
    Parseff.Source.parse ~backtrack_window:window (source_of_chunks input)
      parser
  with
  | Stdlib.Ok _ ->
      "ok"
  | Stdlib.Error (e : Parseff.error) ->
      Parseff.render_error ?name ?source e

let message_of input parser =
  match Parseff.parse input parser with
  | Stdlib.Ok _ ->
      "ok"
  | Stdlib.Error (e : Parseff.error) ->
      Parseff.error_message e

let test_unknown_line_has_byte_header () =
  let input = numbered_lines 100 in
  let line_loop () =
    ignore
      (Parseff.many (fun () ->
           ignore (Parseff.take_while (fun c -> c <> '\n') ~label:"x");
           ignore (Parseff.char '\n')
       )
      );
    ignore (Parseff.take_while (fun _ -> true) ~label:"x")
  in
  let parser () =
    line_loop ();
    Parseff.fail ~from:3 "span starts long ago"
  in
  check_render "name and byte offset"
    "input: byte 3: [error] span starts long ago"
    (render_stream ~name:"input" input parser);
  check_render "no name" "byte 3: [error] span starts long ago"
    (render_stream input parser);
  check_render "~source gives the real line"
    (lines
       [ "input:1:4: [error] span starts long ago"; "1 | line 1"; "  |    ^^^" ]
    )
    (render_stream ~name:"input" ~source:input input parser)
  |> ignore;
  let small = "ab\ncd\nef" in
  let small_parser () =
    ignore (Parseff.take 6);
    ignore (Parseff.char 'q')
  in
  check_render "a known line is correct"
    "input:3:1: [error] expected 'q', found 'e'"
    (List.hd
       (String.split_on_char '\n'
          (render_stream ~name:"input" ~window:4096 small small_parser)
       )
    )

let test_known_line_without_a_buffered_start () =
  let input = String.make 60 'a' ^ "!" in
  let parser () =
    ignore
      (Parseff.many (fun () ->
           ignore (Parseff.char 'a');
           Parseff.cut ()
       )
      );
    ignore (Parseff.char 'b')
  in
  match
    Parseff.Source.parse ~backtrack_window:16 (source_of_chunks input) parser
  with
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check bool) "the line is known" true (e.location <> None);
      Alcotest.(check string)
        "line and column header with the cut excerpt"
        (lines
           [
             "input:1:61: [error] expected 'a' or 'b', found '!'";
             "1 | ...aaaaaaaaaaaa!...";
             "  |                ^";
           ]
        )
        (Parseff.render_error ~name:"input" e)

let header_of s = List.hd (String.split_on_char '\n' s)

let test_render_many_errors_with_source () =
  let input = "é = 1\r\nab = x\r\n\r\nñé = y\nlast" in
  let error_at pos =
    match
      Parseff.parse input (fun () ->
          let _ = Parseff.take pos in
          Parseff.fail
            ~notes:[ { Parseff.at = Some { start = 0; stop = 2 }; text = "n" } ]
            "bad"
      )
    with
    | Stdlib.Error e ->
        e
    | Stdlib.Ok _ ->
        Alcotest.fail "expected an error"
  in
  let errors = List.map error_at [ 0; 6; 8; 13; 16; 25; 27; 31 ] in
  let check name source expected =
    Alcotest.(check (list string))
      name
      (List.map (fun at -> at ^ ": [error] bad") expected)
      (List.map (fun e -> header_of (Parseff.render_error ~source e)) errors)
  in
  let whole = [ "1:1"; "1:6"; "2:1"; "2:6"; "3:1"; "4:6"; "5:1"; "5:5" ] in
  check "whole source" input whole;
  check "truncated source" (String.sub input 0 10)
    [ "1:1"; "1:6"; "2:1"; "2:3"; "2:3"; "2:3"; "2:3"; "2:3" ];
  check "empty source" "" (List.init 8 (fun _ -> "1:1"));
  check "trailing newline" (input ^ "\n") whole;
  check "whole source again" input whole

let source_with_error lines =
  let source = String.make lines '\n' ^ "x" in
  match
    Parseff.parse source (fun () ->
        let _ = Parseff.take lines in
        Parseff.fail "bad"
    )
  with
  | Stdlib.Error e ->
      (source, e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_render_large_sources_from_domains () =
  let cases =
    List.map
      (fun (lines, expected) -> (source_with_error lines, expected))
      [
        (2000, "2001:1: [error] bad");
        (3000, "3001:1: [error] bad");
        (4000, "4001:1: [error] bad");
      ]
  in
  let render () =
    List.concat
      (List.init 200 (fun _ ->
           List.filter
             (fun ((source, e), expected) ->
               header_of (Parseff.render_error ~source e) <> expected
             )
             cases
       )
      )
  in
  let wrong = render () in
  let domains = List.init 4 (fun _ -> Domain.spawn render) in
  let wrong = wrong @ List.concat_map Domain.join domains in
  Alcotest.(check int) "wrong headers" 0 (List.length wrong)

let test_render_releases_source () =
  let released = Weak.create 1 in
  let[@inline never] render () =
    let source, e = source_with_error 2000 in
    let copy = String.sub source 0 (String.length source) in
    Weak.set released 0 (Some copy);
    Alcotest.(check string)
      "header" "2001:1: [error] bad"
      (header_of (Parseff.render_error ~source:copy e))
  in
  render ();
  Gc.full_major ();
  Gc.full_major ();
  Alcotest.(check bool) "source collected" false (Weak.check released 0)

let test_cut_line_keeps_line_and_column () =
  let statement () =
    Parseff.skip_whitespace ();
    ignore
      (Parseff.take_while ~at_least:1 ~label:"name" (fun c ->
           c >= 'a' && c <= 'z'
       )
      );
    Parseff.skip_whitespace ();
    ignore (Parseff.char '=');
    Parseff.skip_whitespace ();
    ignore
      (Parseff.take_while ~at_least:1 ~label:"number" (fun c ->
           c >= '0' && c <= '9'
       )
      )
  in
  let input = "x = 1 y = = 2\n" in
  let headers source =
    Parseff.Source.parse_each source statement
    |> Seq.filter_map (function
      | Stdlib.Ok () ->
          None
      | Stdlib.Error (e : Parseff.error) ->
          Some
            ( Option.map
                (fun (l : Parseff.location) -> (l.line, l.byte_col))
                e.location,
              header_of (Parseff.render_error ~name:"stdin" e)
            )
    )
    |> List.of_seq
  in
  let expected =
    [ (Some (1, 11), "stdin:1:11: [error] expected number, found '='") ]
  in
  Alcotest.(check (list (pair (option (pair int int)) string)))
    "one chunk" expected
    (headers (Parseff.Source.of_string input));
  Alcotest.(check (list (pair (option (pair int int)) string)))
    "3-byte chunks" expected
    (headers (source_of_chunks ~chunk:3 input))

let test_cut_line_column_counts_characters () =
  let units =
    [
      ("ascii", "a");
      ("two bytes", "\xC3\xA9");
      ("three bytes", "\xE2\x82\xAC");
      ("four bytes", "\xF0\x9F\x98\x80");
      ("lone continuation", "\x80");
      ("lone lead", "\xE2");
      ("cut sequence", "\xE2\x82");
      ("overlong two bytes", "\xC0\x80");
      ("overlong three bytes", "\xE0\x80\x80");
      ("surrogate", "\xED\xA0\x80");
      ("above the range", "\xF4\x90\x80\x80");
      ("cut four bytes", "\xF0\x9F\x98");
      ("invalid lead", "\xF5\x80");
      ("first of each range", "\xE0\xA0\x80\xF0\x90\x80\x80");
      ("last of each range", "\xED\x9F\xBF\xF4\x8F\xBF\xBF");
      ("mixed", "a\xC3\xA9\x80\xF0\x9F\x98\x80\xE2");
    ]
  in
  let parser () =
    Parseff.skip_while (fun c -> c <> '!');
    ignore (Parseff.char '!');
    Parseff.cut ();
    ignore (Parseff.char '?')
  in
  List.iter
    (fun (label, unit) ->
      List.iter
        (fun prefix ->
          let line = String.concat "" (List.init 30 (fun _ -> unit)) in
          let input = prefix ^ line ^ "!x" in
          List.iter
            (fun chunk ->
              List.iter
                (fun backtrack_window ->
                  let label =
                    Printf.sprintf "%s, prefix %S, chunk %d, window %d" label
                      prefix chunk backtrack_window
                  in
                  match
                    Parseff.Source.parse ~backtrack_window
                      (source_of_chunks ~chunk input)
                      parser
                  with
                  | Stdlib.Ok _ ->
                      Alcotest.fail (label ^ ": expected an error")
                  | Stdlib.Error (e : Parseff.error) ->
                      Alcotest.(check string)
                        label
                        (header_of (Parseff.render_error ~source:input e))
                        (header_of (Parseff.render_error e))
                )
                [ 2; 3; 4; 5; 8; 64 ]
            )
            [ 1; 2; 3; 4; 5; 7; 16 ]
        )
        [ ""; "first\n"; "first\r\n\xC3\xA9\n" ]
    )
    units

let test_cut_line_column_random_bytes () =
  let pieces =
    [|
      "a";
      "b ";
      "\xC3\xA9";
      "\xDF\xBF";
      "\xE2\x82\xAC";
      "\xE1\x80\x80";
      "\xEF\xBF\xBD";
      "\xE0\xA0\x80";
      "\xED\x9F\xBF";
      "\xF0\x9F\x98\x80";
      "\xF4\x8F\xBF\xBF";
      "\x80";
      "\xBF";
      "\xC0";
      "\xC1";
      "\xC2";
      "\xE0";
      "\xE0\x9F";
      "\xED";
      "\xED\xA0";
      "\xEE";
      "\xF0";
      "\xF0\x8F";
      "\xF4\x90";
      "\xF5";
      "\xFF";
    |]
  in
  let state = Random.State.make [| 19 |] in
  let parser () =
    Parseff.skip_while (fun c -> c <> '!');
    ignore (Parseff.char '!');
    Parseff.cut ();
    ignore (Parseff.char '?')
  in
  for case = 1 to 4000 do
    let valid_only = Random.State.int state 3 > 0 in
    let b = Buffer.create 256 in
    for _ = 1 to 10 + Random.State.int state 120 do
      let k =
        if valid_only then
          Random.State.int state 11
        else if Random.State.bool state then
          Random.State.int state 7
        else
          Random.State.int state (Array.length pieces)
      in
      Buffer.add_string b pieces.(k)
    done;
    let input = Buffer.contents b ^ "!x" in
    let chunk = 1 + Random.State.int state 48 in
    let backtrack_window =
      if Random.State.bool state then
        2 + Random.State.int state 40
      else
        64 + Random.State.int state 200
    in
    match
      Parseff.Source.parse ~backtrack_window
        (source_of_chunks ~chunk input)
        parser
    with
    | Stdlib.Ok _ ->
        Alcotest.fail "expected an error"
    | Stdlib.Error (e : Parseff.error) ->
        Alcotest.(check string)
          (Printf.sprintf "case %d, chunk %d, window %d, input %S" case chunk
             backtrack_window input
          )
          (header_of (Parseff.render_error ~source:input e))
          (header_of (Parseff.render_error e))
  done

let test_cut_line_context_column () =
  let line = String.concat "" (List.init 40 (fun _ -> "\xC3\xA9")) in
  let input = line ^ "[x" in
  let parser () =
    Parseff.skip_while (fun c -> c <> '[');
    Parseff.cut ();
    Parseff.context "list" (fun () ->
        ignore (Parseff.char '[');
        ignore (Parseff.char ']')
    )
  in
  match
    Parseff.Source.parse ~backtrack_window:8
      (source_of_chunks ~chunk:3 input)
      parser
  with
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  | Stdlib.Error (e : Parseff.error) ->
      let rendered = Parseff.render_error e in
      Alcotest.(check string)
        "header" "1:42: [error] expected ']', found 'x'" (header_of rendered);
      Alcotest.(check bool)
        "context column" true
        (List.mem "  * while parsing list, from 1:41"
           (String.split_on_char '\n' rendered)
        )

let test_error_start_in_dropped_input () =
  let ascii = "x := 1\nelse := some long value here\n" in
  let wide = "x := 1\n\xC3\xA9\xC3\xA9 else := some long value here\n" in
  let error_line prefix finish () =
    Parseff.literal prefix;
    let start = Parseff.position () in
    ignore (Parseff.take_while ~at_least:1 ~label:"name" (fun c -> c <> ' '));
    finish start
  in
  let reserved start =
    Parseff.skip_while (fun c -> c <> '\n');
    Parseff.fail ~from:start ~upto:(start + 4) "this name is reserved"
  in
  let reaching start =
    Parseff.skip_while (fun c -> c <> 'h');
    Parseff.fail ~from:start ~upto:(Parseff.position () + 2) "too long"
  in
  let noted start =
    Parseff.skip_while (fun c -> c <> '\n');
    let p = Parseff.position () in
    Parseff.fail ~from:start ~upto:(start + 4)
      ~notes:[ { at = Some { start = p - 2; stop = p }; text = "this" } ]
      "this name is reserved"
  in
  let render ?source ?chunk input parser =
    let s =
      match chunk with
      | Some chunk ->
          source_of_chunks ~chunk input
      | None ->
          Parseff.Source.of_string input
    in
    match Parseff.Source.parse ~consume:`Partial s parser with
    | Stdlib.Ok () ->
        Alcotest.fail "expected an error"
    | Stdlib.Error (e : Parseff.error) ->
        Parseff.render_error ~name:"input" ?source e
  in
  let whole =
    lines
      [
        "input:2:1: [error] this name is reserved";
        "1 | x := 1";
        "2 | else := some long value here";
        "  | ^^^^";
      ]
  in
  let issue = error_line "x := 1\n" reserved in
  Alcotest.(check string) "one read" whole (render ascii issue);
  Alcotest.(check string)
    "3-byte reads with ~source" whole
    (render ~source:ascii ~chunk:3 ascii issue);
  Alcotest.(check string)
    "range all dropped: no caret row"
    (lines [ "input:2:1: [error] this name is reserved"; "2 | ...ere" ])
    (render ~chunk:3 ascii issue);
  Alcotest.(check string)
    "range reaches kept text: carets under the kept part"
    (lines
       [ "input:2:1: [error] too long"; "2 | ...alue he..."; "  |    ^^^^^^^" ]
    )
    (render ~chunk:3 ascii (error_line "x := 1\n" reaching));
  Alcotest.(check string)
    "note in kept text keeps its underline"
    (lines
       [
         "input:2:1: [error] this name is reserved";
         "2 | ...ere";
         "  |     -- this";
       ]
    )
    (render ~chunk:3 ascii (error_line "x := 1\n" noted));
  let wide_issue = error_line "x := 1\n\xC3\xA9\xC3\xA9 " reserved in
  Alcotest.(check string)
    "non-ASCII line: byte column"
    (lines [ "input:2:6: [error] this name is reserved"; "2 | ...re" ])
    (render ~chunk:3 wide wide_issue);
  Alcotest.(check string)
    "non-ASCII line with ~source: character column"
    "input:2:4: [error] this name is reserved"
    (header_of (render ~source:wide ~chunk:3 wide wide_issue));
  let framed_input = "{\n" ^ String.make 300 '\x80' ^ "tail\n" in
  let framed () =
    Parseff.context ~delimited:true "block" (fun () ->
        Parseff.literal "{\n";
        ignore (Parseff.take 100);
        Parseff.fail "here"
    )
  in
  let framed_render =
    lines
      [
        "input:2:101: [error] here";
        "1 |   {";
        "  | \xE2\x95\xAD\xE2\x94\x80\xE2\x95\xAF";
        "2 | \xE2\x94\x82 ..."
        ^ String.concat "" (List.init 200 (fun _ -> "\\x80"))
        ^ "tail";
        "  | \xE2\x95\xB0\xE2\x94\x80\xE2\x94\x80\xE2\x94\x80\xE2\x94\x80^";
        "  * while parsing block, from 1:1";
      ]
  in
  Alcotest.(check string)
    "framed, no ~source" framed_render
    (render framed_input framed);
  Alcotest.(check string)
    "framed, ~source" framed_render
    (render ~source:framed_input framed_input framed)

let test_excerpt_contains_error () =
  let render ?source input =
    match
      Parseff.Source.parse ~consume:`Partial (Parseff.Source.of_string input)
        (fun () ->
          ignore (Parseff.take 100);
          Parseff.fail "here"
      )
    with
    | Stdlib.Ok () ->
        Alcotest.fail "expected an error"
    | Stdlib.Error (e : Parseff.error) ->
        Parseff.render_error ~name:"input" ?source e
  in
  let escapes n = String.concat "" (List.init n (fun _ -> "\\x80")) in
  let check ?(caret = "  |    ^") label input row =
    let expected = lines [ "input:1:101: [error] here"; row; caret ] in
    Alcotest.(check string) label expected (render input);
    Alcotest.(check string)
      (label ^ ", ~source") expected
      (render ~source:input input)
  in
  check "run of continuation bytes before the error"
    (String.make 300 '\x80' ^ "tail\n")
    ("1 | ..." ^ escapes 200 ^ "tail");
  check "continuation bytes to the window end"
    (String.make 600 '\x80' ^ "\n")
    ("1 | ..." ^ escapes 240 ^ "...");
  check "stray continuation byte at the window end"
    ~caret:("  | " ^ String.make 100 ' ' ^ "^")
    (String.make 236 'a' ^ "\xF0\x9F\x98\x80\x80" ^ String.make 60 'b' ^ "\n")
    ("1 | " ^ String.make 236 'a' ^ "\xF0\x9F\x98\x80...")

let render_after_stale ?backtrack_window ~read stale input parser =
  let off = ref 0 in
  let source =
    Parseff.Source.of_function (fun buf o len ->
        let n = min (min len read) (String.length input - !off) in
        Bytes.blit_string input !off buf o n;
        off := !off + n;
        n
    )
  in
  Gc.minor ();
  for _ = 1 to 1000 do
    ignore (Sys.opaque_identity (Bytes.make 1000 stale))
  done;
  Gc.minor ();
  match Parseff.Source.parse ?backtrack_window source parser with
  | Stdlib.Ok () ->
      Alcotest.fail "expected an error"
  | Stdlib.Error (e : Parseff.error) ->
      ( header_of (Parseff.render_error e),
        header_of (Parseff.render_error ~source:input e)
      )

let stale_bytes = [ '\x82'; '\xAC'; 'a' ]

let test_unread_bytes_column () =
  let input = "a\xE2\x82\xAC\xE2\x82\xAC" in
  List.iter
    (fun stale ->
      let label = Printf.sprintf "stale %C" stale in
      let streamed, with_source =
        render_after_stale ~read:6 stale input (fun () ->
            ignore (Parseff.take 5);
            Parseff.fail "here"
        )
      in
      Alcotest.(check string)
        (label ^ ": ~source") "1:3: [error] here" with_source;
      Alcotest.(check string) label with_source streamed
    )
    stale_bytes

let test_unread_bytes_found () =
  let input = "a\xE2\x82\xAC\xE2\x82\xAC" in
  List.iter
    (fun stale ->
      Alcotest.(check string)
        (Printf.sprintf "stale %C" stale)
        "1:3: [error] expected 'x'"
        (fst
           (render_after_stale ~read:6 stale input (fun () ->
                ignore (Parseff.take 4);
                ignore (Parseff.char 'x')
            )
           )
        )
    )
    stale_bytes

let test_unread_bytes_cut_line () =
  let input = String.concat "" (List.init 20 (fun _ -> "\xE2\x82\xAC")) in
  List.iter
    (fun stale ->
      let label = Printf.sprintf "stale %C" stale in
      let streamed, with_source =
        render_after_stale ~backtrack_window:8 ~read:2 stale input (fun () ->
            for _ = 1 to 10 do
              ignore (Parseff.take 3)
            done;
            ignore (Parseff.take 2);
            Parseff.fail "here"
        )
      in
      Alcotest.(check string)
        (label ^ ": ~source") "1:11: [error] here" with_source;
      Alcotest.(check string) label with_source streamed
    )
    stale_bytes

let test_location_after_dropped_lines () =
  let input = "ab\ncd\n" ^ String.make 50 'e' ^ "\nf" in
  let parser () =
    Parseff.skip_while (fun c -> c <> 'f');
    Parseff.cut ();
    let l = Parseff.location () in
    ignore (Parseff.char 'f');
    (l.line, l.byte_col)
  in
  match
    Parseff.Source.parse ~backtrack_window:4
      (source_of_chunks ~chunk:3 input)
      parser
  with
  | Stdlib.Ok at ->
      Alcotest.(check (pair int int)) "line and byte column" (4, 1) at
  | Stdlib.Error e ->
      Alcotest.fail (Parseff.render_error e)

let test_context_column_in_code_points () =
  let input = "\xCE\xBB\xCE\xBB\xCE\xBB[x" in
  let parser () =
    ignore (Parseff.take 6);
    Parseff.context ~delimited:true "arr" (fun () ->
        ignore (Parseff.char '[');
        ignore (Parseff.char 'q')
    )
  in
  let expected =
    lines
      [
        "input.json:1:5: [error] expected 'q', found 'x'";
        "1 | \xCE\xBB\xCE\xBB\xCE\xBB[x";
        "  |     ^";
        "  * while parsing arr, from 1:4";
      ]
  in
  check_render "code points" expected (render input parser);
  check_render "code points with ~source" expected
    (render ~source:input input parser)

let test_take_reports_what_is_left () =
  let take n () = ignore (Parseff.take n) in
  Alcotest.(check string)
    "fewer bytes" "expected 5 bytes, found only 3 (end of input)"
    (message_of "abc" (take 5));
  Alcotest.(check string)
    "nothing left" "expected 5 bytes, found end of input"
    (message_of "" (take 5));
  Alcotest.(check string)
    "a newline is not shown" "expected 5 bytes, found only 1 (end of input)"
    (message_of "\n" (take 5));
  Alcotest.(check string)
    "the rest holds a newline" "expected 5 bytes, found only 3 (end of input)"
    (message_of "ab\n" (take 5));
  Alcotest.(check string)
    "a huge count is exact"
    "expected 4611686018427387903 bytes, found only 2 (end of input)"
    (message_of "abc" (fun () ->
         ignore (Parseff.any_char ());
         ignore (Parseff.take max_int)
     )
    );
  check_render "rendered"
    (lines
       [
         "input.json:1:1: [error] expected 5 bytes, found only 3 (end of input)";
         "1 | abc";
         "  | ^^^";
       ]
    )
    (render_error "abc" (take 5));
  ( match Parseff.parse "abc" (take (-1)) with
  | Ok _ ->
      Alcotest.fail "expected an error"
  | Error e ->
      Alcotest.(check string)
        "negative count" "expected non-negative length, found -1"
        (Parseff.error_message e);
      Alcotest.(check int) "negative count offset" 0 e.range.start
  );
  Alcotest.(check string)
    "streaming" "expected 5 bytes, found only 3 (end of input)"
    ( match Parseff.Source.parse (source_of_chunks "abc") (take 5) with
    | Stdlib.Error (e : Parseff.error) ->
        Parseff.error_message e
    | Stdlib.Ok _ ->
        "ok"
    )

let test_int_mismatch_shows_the_value () =
  let check label expected input parser =
    Alcotest.(check string) label expected (message_of input parser)
  in
  check "BE.int16" "expected int16be 0x0001, found 0x0002" "\x00\x02" (fun () ->
      Parseff.BE.int16 1
  );
  check "LE.int16" "expected int16le 0x0001, found 0x0200" "\x00\x02" (fun () ->
      Parseff.LE.int16 1
  );
  check "BE.int32" "expected int32be 0x00000001, found 0x00000002"
    "\x00\x00\x00\x02" (fun () -> Parseff.BE.int32 1l
  );
  check "LE.int32" "expected int32le 0x00000001, found 0x02000000"
    "\x00\x00\x00\x02" (fun () -> Parseff.LE.int32 1l
  );
  check "BE.int64"
    "expected int64be 0x0000000000000001, found 0x0000000000000002"
    "\x00\x00\x00\x00\x00\x00\x00\x02" (fun () -> Parseff.BE.int64 1L
  );
  check "LE.int64"
    "expected int64le 0x0000000000000001, found 0x0200000000000000"
    "\x00\x00\x00\x00\x00\x00\x00\x02" (fun () -> Parseff.LE.int64 1L
  );
  check "short input" "expected 2 bytes, found only 1 (end of input)" "\x00"
    (fun () -> Parseff.BE.int16 1
  );
  check_render "rendered"
    (lines
       [
         "input.json:1:1: [error] expected int16be 0x0001, found 0x0002";
         "1 | \\x00\\x02";
         "  | ^^^^^^^^";
       ]
    )
    (render_error "\x00\x02" (fun () -> Parseff.BE.int16 1))

let test_quote_escapes () =
  let check label expected input parser =
    Alcotest.(check string) label expected (message_of input parser)
  in
  check "single quote expected" "expected '\\'', found 'x'" "x" (fun () ->
      ignore (Parseff.char '\'')
  );
  check "single quote found" "expected 'a', found '\\''" "'x" (fun () ->
      ignore (Parseff.char 'a')
  );
  check "raw byte expected" "expected '\\xE9', found 'x'" "x" (fun () ->
      ignore (Parseff.char '\xE9')
  );
  check "double quote literal" "expected \"it's\", found 'x'" "x" (fun () ->
      Parseff.literal "it's"
  )

let test_custom_error_without_printer () =
  match Parseff.parse "x" (fun () -> Parseff.error Boom) with
  | Stdlib.Error e ->
      Alcotest.(check string)
        "message" "custom error (no ~custom printer given)"
        (Parseff.error_message e);
      check_render "render"
        (lines
           [
             "input:1:1: [error] custom error (no ~custom printer given)";
             "1 | x";
             "  | ^";
           ]
        )
        (Parseff.render_error ~name:"input" e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_expected_list_is_capped () =
  let alternatives n =
    List.init n (fun i () -> Parseff.literal (Printf.sprintf "w%02d" (i + 1)))
  in
  let shown k =
    String.concat ", "
      (List.init k (fun i -> Printf.sprintf "\"w%02d\"" (i + 1)))
  in
  Alcotest.(check string)
    "eight items are all listed"
    ("expected " ^ shown 7 ^ ", or \"w08\", found 'zzz'")
    (message_of "zzz" (fun () -> Parseff.one_of (alternatives 8)));
  Alcotest.(check string)
    "one more is singular"
    ("expected " ^ shown 8 ^ ", or 1 more alternative, found 'zzz'")
    (message_of "zzz" (fun () -> Parseff.one_of (alternatives 9)));
  Alcotest.(check string)
    "several more are plural"
    ("expected " ^ shown 8 ^ ", or 4 more alternatives, found 'zzz'")
    (message_of "zzz" (fun () -> Parseff.one_of (alternatives 12)));
  check_render "the header follows"
    (lines
       [
         "input.json:1:1: [error] expected " ^ shown 8
         ^ ", or 1 more alternative, found 'zzz'";
         "1 | zzz";
         "  | ^^^";
       ]
    )
    (render_error "zzz" (fun () -> Parseff.one_of (alternatives 9)))

let test_excerpt_escapes () =
  let expect_char = fun () -> ignore (Parseff.char 'a') in
  check_render "escape byte"
    (lines
       [
         "input.json:1:1: [error] expected 'a', found '\\x1B'";
         "1 | \\x1B[0m";
         "  | ^^^^";
       ]
    )
    (render_error "\x1b[0m" expect_char);
  check_render "invalid byte before the error"
    (lines
       [
         "input.json:1:4: [error] expected 'q', found 'cd'";
         "1 | ab\\xFFcd";
         "  |       ^^";
       ]
    )
    (render_error "ab\xFFcd" (fun () ->
         ignore (Parseff.take 3);
         ignore (Parseff.char 'q')
     )
    );
  check_render "invalid byte under the caret"
    (lines
       [
         "input.json:1:3: [error] expected 'q', found '\\xFF'";
         "1 | ab\\xFFcd";
         "  |   ^^^^";
       ]
    )
    (render_error "ab\xFFcd" (fun () ->
         ignore (Parseff.take 2);
         ignore (Parseff.char 'q')
     )
    );
  check_render "C1 control"
    (lines
       [
         "input.json:1:1: [error] expected 'a', found '\\u{0085}'";
         "1 | \\u{0085}";
         "  | ^^^^^^^^";
       ]
    )
    (render_error "\xC2\x85" expect_char);
  check_render "lone carriage return"
    (lines
       [
         "input.json:1:5: [error] expected 'q', found 'd'";
         "1 | ab\\rcd";
         "  |      ^";
       ]
    )
    (render_error "ab\rcd" (fun () ->
         ignore (Parseff.take 4);
         ignore (Parseff.char 'q')
     )
    );
  check_render "corner bar after an escape"
    (lines
       [
         "input.json:3:3: [error] expected ']', found 'x'";
         "1 |   \\x01[";
         "  | ╭─────╯";
         "2 | │   1,";
         "3 | │   x";
         "  | ╰───^";
         "  * while parsing list, from 1:2";
       ]
    )
    (render_error "\x01[\n  1,\n  x" (fun () ->
         ignore (Parseff.take 1);
         Parseff.context ~delimited:true "list" (fun () ->
             ignore (Parseff.char '[');
             Parseff.literal "\n  1,\n  ";
             ignore (Parseff.char ']')
         )
     )
    )

let test_invisible_code_points_are_escaped () =
  let found input = message_of input (fun () -> ignore (Parseff.char 'a')) in
  let expect label code input =
    Alcotest.(check string)
      label
      (Printf.sprintf "expected 'a', found '\\u{%s}'" code)
      (found input)
  in
  expect "no-break space" "00A0" "\xC2\xA0x";
  expect "zero width space" "200B" "\xE2\x80\x8Bx";
  expect "byte order mark" "FEFF" "\xEF\xBB\xBFx";
  expect "line separator" "2028" "\xE2\x80\xA8x";
  expect "paragraph separator" "2029" "\xE2\x80\xA9x";
  expect "combining mark first" "0301" "\xCC\x81x";
  let expected input = message_of "x" (fun () -> Parseff.literal input) in
  Alcotest.(check string)
    "combining mark first in a literal" "expected \"\\u{0301}a\", found 'x'"
    (expected "\xCC\x81a");
  Alcotest.(check string)
    "combining mark inside a literal stays" "expected \"e\xCC\x81\", found 'x'"
    (expected "e\xCC\x81");
  Alcotest.(check string)
    "Utf8.char" "expected '\\u{200B}', found 'x'"
    (message_of "x" (fun () -> ignore (Parseff.Utf8.char (Uchar.of_int 0x200B))))

let test_no_row_has_trailing_spaces () =
  let outputs =
    [
      render_error "a\n\nx" (fun () ->
          ignore (Parseff.take 3);
          ignore (Parseff.char 'q')
      );
      render_error "" (fun () -> ignore (Parseff.char 'q'));
      render_error "[\n\n1 2]" ctx_json_parser;
      render_error "abc" (fun () ->
          ignore (Parseff.take 1);
          Parseff.fail ""
      );
    ]
  in
  List.iter
    (fun out ->
      List.iter
        (fun row ->
          Alcotest.(check bool)
            ("no trailing space in " ^ String.escaped row)
            false
            (String.length row > 0 && row.[String.length row - 1] = ' ')
        )
        (String.split_on_char '\n' out)
    )
    outputs;
  check_render "empty source row"
    (lines
       [
         "input.json:3:1: [error] expected 'q', found 'x'";
         "2 |";
         "3 | x";
         "  | ^";
       ]
    )
    (render_error "a\n\nx" (fun () ->
         ignore (Parseff.take 3);
         ignore (Parseff.char 'q')
     )
    );
  check_render "empty message"
    (lines [ "input.json:1:2: [error]"; "1 | abc"; "  |  ^" ])
    (render_error "abc" (fun () ->
         ignore (Parseff.take 1);
         Parseff.fail ""
     )
    )

let test_truncated_found_keeps_quotes_closed () =
  Alcotest.(check string)
    "dots outside the quotes"
    ("expected 'q', found '" ^ String.make 32 'x' ^ "'...")
    (message_of (String.make 40 'x') (fun () -> ignore (Parseff.char 'q')))

let test_no_excerpt_rows_are_indented_by_two () =
  let input = numbered_lines 100 in
  let line_loop () =
    ignore
      (Parseff.many (fun () ->
           ignore (Parseff.take_while (fun c -> c <> '\n') ~label:"x");
           ignore (Parseff.char '\n')
       )
      );
    ignore (Parseff.take_while (fun _ -> true) ~label:"x")
  in
  check_render "note"
    (lines [ "input: byte 3: [error] span starts long ago"; "  * note: hint" ])
    (render_stream ~name:"input" input (fun () ->
         line_loop ();
         Parseff.fail ~from:3
           ~notes:[ { Parseff.at = None; text = "hint" } ]
           "span starts long ago"
     )
    );
  check_render "context"
    (lines
       [
         "input: byte 3: [error] span starts long ago";
         "  * while parsing block, from byte 0";
       ]
    )
    (render_stream ~name:"input" input (fun () ->
         Parseff.context "block" (fun () ->
             line_loop ();
             Parseff.fail ~from:3 "span starts long ago"
         )
     )
    )

let test_upto_past_the_buffer () =
  let input = "hello world, this is a long line\nnext line" in
  let parser () =
    Parseff.literal "hel";
    Parseff.fail ~upto:20 "ahead"
  in
  ( match
      Parseff.Source.parse ~backtrack_window:16 (source_of_chunks input) parser
    with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check (pair int int))
        "range is kept as given" (3, 20)
        (e.range.start, e.range.stop);
      Alcotest.(check (option (pair int int)))
        "location is the range start"
        (Some (1, 4))
        (Option.map
           (fun (l : Parseff.location) -> (l.line, l.byte_col))
           e.location
        )
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  check_render "underline stops at the buffered text"
    (lines [ "input:1:4: [error] ahead"; "1 | hello w..."; "  |    ^^^^" ])
    (render_stream ~name:"input" input parser);
  check_render "~source underlines the whole range"
    (lines
       [
         "input:1:4: [error] ahead";
         "1 | hello world, this is a long line";
         "  |    ^^^^^^^^^^^^^^^^^";
       ]
    )
    (render_stream ~name:"input" ~source:input input parser)

let test_limits_keep_frames_and_give_help () =
  let rec nest () =
    Parseff.rec_ (fun () ->
        Parseff.context "nest" (fun () ->
            ignore (Parseff.char '[');
            nest ()
        )
    )
  in
  ( match Parseff.parse ~max_depth:3 "[[[[[[" nest with
  | Stdlib.Error (e : Parseff.error) ->
      check_render "depth"
        (lines
           [
             "1:4: [error] maximum nesting depth 3 exceeded";
             "1 | [[[[[[";
             "  |    ^";
             "  * while parsing nest, from 1:3";
             "  * while parsing nest, from 1:2";
             "  * while parsing nest, from 1:1";
             "  * help: raise ~max_depth";
           ]
        )
        (Parseff.render_error e)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  let input = numbered_lines 100 in
  let parser () =
    ignore (Parseff.take 7);
    Parseff.context ~delimited:true "block" (fun () ->
        ignore (Parseff.take 7);
        ignore (Parseff.take 100000)
    )
  in
  check_render "backtrack window"
    (lines
       [
         "input:3:1: [error] backtrack window of 16 bytes exceeded";
         "3 | line 3";
         "  | ^";
         "  * while parsing block, from byte 7";
         "  * help: call commit or cut earlier, or raise ~backtrack_window";
       ]
    )
    (render_stream ~name:"input" input parser)

let test_one_hidden_frame_is_printed () =
  let rec nest n () =
    ignore (Parseff.char 'a');
    if n = 0 then
      ignore (Parseff.char 'x')
    else
      Parseff.context (Printf.sprintf "level%d" n) (nest (n - 1))
  in
  let out = render (String.make 7 'a') (nest 6) in
  Alcotest.(check bool)
    "no 'and 1 more' row" false
    (List.mem "  * ... and 1 more" (String.split_on_char '\n' out));
  Alcotest.(check bool)
    "the sixth context is printed" true
    (List.mem "  * while parsing level6, from 1:2"
       (String.split_on_char '\n' out)
    )

let test_built_in_labels () =
  let message input parser = message_of input parser in
  Alcotest.(check (list string))
    "labels"
    [
      "expected digit, found 'x'";
      "expected letter, found '1'";
      "expected alphanumeric, found '!'";
      "expected whitespace, found 'x'";
      "expected any character, found end of input";
    ]
    [
      message "x" (fun () -> ignore (Parseff.digit ()));
      message "1" (fun () -> ignore (Parseff.letter ()));
      message "!" (fun () -> ignore (Parseff.alphanum ()));
      message "x" (fun () -> ignore (Parseff.whitespace ~at_least:1 ()));
      message "" (fun () -> ignore (Parseff.any_char ()));
    ]

let test_gap_row_is_in_the_gutter () =
  let input =
    "foo(\n" ^ String.concat "" (List.init 10 (fun _ -> "a,\n")) ^ "d"
  in
  let parser () =
    Parseff.literal input;
    Parseff.fail ~notes:[ paren_note 3 ] "missing )"
  in
  check_render "gap outside a bar"
    (lines
       [
         "input.json:12:2: [error] missing )";
         " 1 | foo(";
         "   |    - to match this";
         "   | ...";
         "11 | a,";
         "12 | d";
         "   |  ^";
       ]
    )
    (render_error input parser)

let test_empty_one_of_adds_no_item () =
  Alcotest.(check string)
    "alone" "no alternative matched"
    (message_of "x" (fun () -> Parseff.one_of []));
  check_render "alone, rendered"
    (lines
       [ "input.json:1:1: [error] no alternative matched"; "1 | x"; "  | ^" ]
    )
    (render_error "x" (fun () -> Parseff.one_of []));
  ( match Parseff.parse ~consume:`Partial "x" (fun () -> Parseff.one_of []) with
  | Stdlib.Error { kind = Failed m; _ } ->
      Alcotest.(check string) "kind" "no alternative matched" m
  | _ ->
      Alcotest.fail "expected a Failed error"
  );
  Alcotest.(check string)
    "next to another failure" "expected \"a\", found 'x'"
    (message_of "x" (fun () ->
         ignore
           (Parseff.or_
              (fun () -> Parseff.one_of [])
              (fun () ->
                Parseff.literal "a";
                "a"
              )
           )
     )
    );
  Alcotest.(check string)
    "inside one_of" "expected 'b' or \"a\", found 'x'"
    (message_of "x" (fun () ->
         ignore
           (Parseff.one_of
              [
                (fun () -> Parseff.one_of []);
                (fun () -> Parseff.literal "a");
                (fun () -> ignore (Parseff.char 'b'));
              ]
           )
     )
    );
  Alcotest.(check string)
    "still backtracks" "ok"
    ( match
        Parseff.parse ~consume:`Partial "x" (fun () ->
            Parseff.or_ (fun () -> Parseff.one_of []) (fun () -> "ok")
        )
      with
    | Stdlib.Ok s ->
        s
    | Stdlib.Error _ ->
        "error"
    )

let test_position_is_known_or_absent () =
  ( match
      Parseff.parse "ab\n\xCE\xBB!" (fun () ->
          ignore (Parseff.take 5);
          ignore (Parseff.char 'q')
      )
    with
  | Stdlib.Error (e : Parseff.error) -> (
      match e.location with
      | Some location ->
          Alcotest.(check (pair int int))
            "line and column" (2, 3)
            (location.line, location.byte_col);
          Alcotest.(check string)
            "the header column counts characters" "2:2: [error]"
            (String.sub (Parseff.render_error e) 0 12)
      | None ->
          Alcotest.fail "expected a position"
    )
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  ( match
      Parseff.Source.parse ~backtrack_window:200
        (chunk_source ~chunk:64 lines_text)
        (from_before_the_buffer_parser `Fail)
    with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check bool)
        "past the buffer has no position" true (e.location = None)
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  );
  match
    Parseff.Source.parse ~backtrack_window:4096 (source_of_chunks "ab\ncd")
      (fun () ->
        ignore (Parseff.take 4);
        ignore (Parseff.char 'q')
    )
  with
  | Stdlib.Error (e : Parseff.error) -> (
      match e.location with
      | Some location ->
          Alcotest.(check (pair int int))
            "a known line is exact" (2, 2)
            (location.line, location.byte_col)
      | None ->
          Alcotest.fail "expected a position"
    )
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_overflow_count_is_an_int () =
  let alternatives =
    List.init 100 (fun i () -> Parseff.literal (Printf.sprintf "item%03d" i))
  in
  match Parseff.parse "zzz" (fun () -> Parseff.one_of alternatives) with
  | Stdlib.Error (e : Parseff.error) -> (
      match e.kind with
      | Expected { items = _, rest; more; _ } ->
          Alcotest.(check (pair int int))
            "items and more" (64, 36)
            (List.length rest + 1, more);
          Alcotest.(check bool)
            "no item is a count label" false
            (List.exists (function Parseff.Label _ -> true | _ -> false) rest)
      | _ ->
          Alcotest.fail "expected Expected"
    )
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_mixed_int_widths_fall_back_to_text () =
  let message ?(input = "\x00\x00\x00\x02") parser = message_of input parser in
  Alcotest.(check string)
    "different widths"
    "expected int16be 0x0001 or int32be 0x00000001, found '\\x00'"
    (message (fun () ->
         ignore
           (Parseff.or_
              (fun () -> Parseff.BE.int16 1)
              (fun () -> Parseff.BE.int32 1l)
           )
     )
    );
  Alcotest.(check string)
    "different endianness"
    "expected int16be 0x0001 or int16le 0x0001, found '\\x00'"
    (message ~input:"\x00\x02\x00\x00" (fun () ->
         ignore
           (Parseff.or_
              (fun () -> Parseff.BE.int16 1)
              (fun () -> Parseff.LE.int16 1)
           )
     )
    );
  Alcotest.(check string)
    "same width and value"
    "expected int16be 0x0001 or int16be 0x0003, found 0x0000"
    (message (fun () ->
         ignore
           (Parseff.or_
              (fun () -> Parseff.BE.int16 1)
              (fun () -> Parseff.BE.int16 3)
           )
     )
    )

let test_source_and_user_text_keep_trailing_spaces () =
  check_render "source line ending in spaces"
    (lines
       [
         "input.json:1:6: [error] expected 'q', found end of input";
         "1 | ab   ";
         "  |      ^";
       ]
    )
    (render_error "ab   " (fun () ->
         ignore (Parseff.take 5);
         ignore (Parseff.char 'q')
     )
    );
  check_render "found spaces"
    (lines
       [
         "input.json:1:3: [error] expected 'q', found ' '";
         "1 | ab   ";
         "  |   ^";
       ]
    )
    (render_error "ab   " (fun () ->
         ignore (Parseff.take 2);
         ignore (Parseff.char 'q')
     )
    );
  check_render "user text"
    (lines [ "input.json:1:1: [error] msg "; "1 | x"; "  | ^"; "  * note: n " ])
    (render_error "x" (fun () ->
         Parseff.fail ~notes:[ { Parseff.at = None; text = "n " } ] "msg "
     )
    )

let test_excerpt_escapes_invisible_code_points () =
  let expect_char = fun () -> ignore (Parseff.char 'a') in
  check_render "no-break space"
    (lines
       [
         "input.json:1:1: [error] expected 'a', found '\\u{00A0}'";
         "1 | \\u{00A0}x";
         "  | ^^^^^^^^";
       ]
    )
    (render_error "\xC2\xA0x" expect_char);
  check_render "zero width space before the error"
    (lines
       [
         "input.json:1:2: [error] expected 'q', found 'x'";
         "1 | \\u{200B}x";
         "  |         ^";
       ]
    )
    (render_error "\xE2\x80\x8Bx" (fun () ->
         ignore (Parseff.take 3);
         ignore (Parseff.char 'q')
     )
    );
  check_render "combining mark at the start of the row"
    (lines
       [
         "input.json:1:1: [error] expected 'a', found '\\u{0301}'";
         "1 | \\u{0301}x";
         "  | ^^^^^^^^";
       ]
    )
    (render_error "\xCC\x81x" expect_char);
  check_render "combining mark after a base character stays"
    (lines
       [
         "input.json:1:3: [error] expected 'q', found 'x'";
         "1 | e\xCC\x81x";
         "  |  ^";
       ]
    )
    (render_error "e\xCC\x81x" (fun () ->
         ignore (Parseff.take 3);
         ignore (Parseff.char 'q')
     )
    )

let test_excerpt_counts_terminal_cells () =
  check_render "wide characters before the error"
    (lines
       [
         "input.json:1:8: [error] expected ';', found 'x'";
         "1 | 名前 = 3 x";
         "  |          ^";
       ]
    )
    (render_error "名前 = 3 x" (fun () ->
         ignore
           (Parseff.Utf8.take_while ~at_least:1 (fun u -> Uchar.to_int u > 127));
         Parseff.skip_whitespace ();
         ignore (Parseff.char '=');
         Parseff.skip_whitespace ();
         ignore (Parseff.digit ());
         Parseff.skip_whitespace ();
         ignore (Parseff.char ';')
     )
    );
  check_render "wide character found"
    (lines
       [ "input.json:1:1: [error] expected 'a', found '名'"; "1 | 名x"; "  | ^^" ]
    )
    (render_error "名x" (fun () -> ignore (Parseff.char 'a')));
  check_render "wide characters before the opener"
    (lines
       [
         "input.json:2:3: [error] expected ',' or ']', found '3'";
         "1 |   [\"名前\", [1,";
         "  | ╭──────────╯";
         "2 | │ 2 3]]";
         "  | ╰───^";
         "  * while parsing array, from 1:8";
         "  * while parsing array, from 1:1";
       ]
    )
    (render "[\"名前\", [1,\n2 3]]" ctx_json_parser)

let test_window_error_points_at_the_parser () =
  let input = numbered_lines 100 in
  let parser () =
    ignore (Parseff.take 7);
    Parseff.context ~delimited:true "block" (fun () ->
        ignore (Parseff.take 7);
        ignore (Parseff.take 100000)
    )
  in
  match
    Parseff.Source.parse ~backtrack_window:16 (source_of_chunks input) parser
  with
  | Stdlib.Error (e : Parseff.error) ->
      Alcotest.(check int) "position is the parser's" 14 e.range.start;
      Alcotest.(check bool) "the line is known" true (e.location <> None);
      Alcotest.(check bool)
        "no byte header" false
        (String.starts_with ~prefix:"byte" (Parseff.render_error e))
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"

let test_duplicates_do_not_hide_alternatives () =
  let parser () =
    for _ = 1 to 70 do
      ignore (Parseff.optional (fun () -> Parseff.char 'a'))
    done;
    Parseff.one_of
      [
        (fun () -> Parseff.char 'x');
        (fun () -> Parseff.char 'y');
        (fun () -> Parseff.char 'z');
      ]
  in
  Alcotest.(check string)
    "every distinct alternative is listed"
    "expected 'a', 'x', 'y', or 'z', found '!'" (message_of "!" parser)

let test_expect_relabels_after_duplicates () =
  let parser () =
    for _ = 1 to 70 do
      ignore (Parseff.optional (fun () -> Parseff.char 'a'))
    done;
    Parseff.expect "thing" (fun () ->
        Parseff.one_of
          [
            (fun () -> Parseff.char 'x');
            (fun () -> Parseff.char 'y');
            (fun () -> Parseff.char 'z');
          ]
    )
  in
  Alcotest.(check string)
    "expect still relabels" "expected thing or 'a', found '!'"
    (message_of "!" parser)

let test_expect_relabels_after_duplicate_overflow () =
  List.iter
    (fun n ->
      let parser () =
        Parseff.one_of
          (List.init n (fun _ () -> Parseff.char 'x')
          @ [ (fun () -> Parseff.expect "wrap" (fun () -> Parseff.char 'x')) ]
          )
      in
      Alcotest.(check string)
        (Printf.sprintf "%d duplicates" n)
        "expected wrap or 'x', found '!'" (message_of "!" parser)
    )
    [ 62; 63; 64; 100 ]

let test_large_alternatives_keep_errors () =
  let literals prefix n =
    List.init n (fun i () -> Parseff.literal (Printf.sprintf "%s%04d" prefix i))
  in
  let check name expected parser =
    match Parseff.parse "!" parser with
    | Stdlib.Error { kind = Expected { items = first, rest; more; _ }; _ } ->
        let items =
          List.map
            (function
              | Parseff.Literal s | Parseff.Label s ->
                  s
              | _ ->
                  Alcotest.fail "expected a literal or a label"
              )
            (first :: rest)
        in
        Alcotest.(check (list string))
          (name ^ ": first items")
          (List.init 64 (Printf.sprintf "k%04d"))
          items;
        Alcotest.(check int) (name ^ ": total") expected (64 + more)
    | _ ->
        Alcotest.fail "expected Expected"
  in
  List.iter
    (fun (n, distinct, with_label, with_reused) ->
      let alternatives = literals "k" n in
      let one_of ps () = Parseff.one_of ps in
      let labeled () =
        Parseff.expect "label" (one_of (literals "k" 70 @ literals "x" 5))
      in
      let name = Printf.sprintf "%d alternatives" n in
      check name distinct (one_of alternatives);
      check (name ^ " twice") distinct (one_of (alternatives @ alternatives));
      check (name ^ " and a label") with_label
        (one_of (alternatives @ [ labeled; labeled ]));
      check
        (name ^ ", a label and its items")
        with_reused
        (one_of (alternatives @ [ labeled ] @ literals "x" 5))
    )
    [
      (70, 70, 71, 76);
      (200, 200, 201, 206);
      (1000, 1000, 1001, 1006);
      (1060, 1060, 1061, 1064);
      (1400, 1064, 1064, 1064);
    ]

let test_char_and_one_byte_literal_print_once () =
  Alcotest.(check string)
    "one item" "expected ',', found '!'"
    (message_of "!" (fun () ->
         Parseff.one_of
           [
             (fun () -> ignore (Parseff.char ','));
             (fun () -> Parseff.literal ",");
           ]
     )
    )

let json_error input =
  match
    Parseff.parse input (fun () ->
        let v = ctx_json_parser () in
        Parseff.end_of_input ();
        v
    )
  with
  | Stdlib.Ok _ ->
      Alcotest.fail "expected an error"
  | Stdlib.Error e ->
      e

let opener_lines =
  lines
    [
      "input.json:4:5: [error] expected ',' or '}', found '\"'";
      "2 |     \"config\": {";
      "  | ╭─────────────╯";
      "3 | │     \"a\": 1";
      "4 | │     \"b\": 2";
      "  | ╰─────^";
      "  * while parsing object, from 2:13";
      "  * while parsing object, from 1:1";
    ]

let test_render_after_input_dropped () =
  let error =
    json_error
      (Bytes.to_string
         (Bytes.of_string
            "{\n  \"config\": {\n    \"a\": 1\n    \"b\": 2\n  }\n}"
         )
      )
  in
  Gc.full_major ();
  let other = json_error "[1, 2,, 3]" in
  Gc.compact ();
  check_render "rendered after the input went out of scope" opener_lines
    (Parseff.render_error ~name:"input.json" error);
  check_render "the other error"
    (lines
       [
         "input.json:1:7: [error] expected value, found ','";
         "1 | [1, 2,, 3]";
         "  |       ^";
         "  * while parsing array, from 1:1";
       ]
    )
    (Parseff.render_error ~name:"input.json" other);
  check_render "rendered a second time" opener_lines
    (Parseff.render_error ~name:"input.json" error)

let reused_source scratch text =
  let off = ref 0 in
  Parseff.Source.of_function ~initial_buffer_size:4 (fun buf o len ->
      let n =
        min (min len (Bytes.length scratch)) (String.length text - !off)
      in
      Bytes.blit_string text !off scratch 0 n;
      Bytes.blit scratch 0 buf o n;
      off := !off + n;
      n
  )

let test_stream_render_after_reuse () =
  let scratch = Bytes.create 4 in
  let captured = ref None in
  let parser () =
    ( match
        Parseff.capture (fun () ->
            Parseff.literal "key: valuX";
            "key: valuX"
        )
      with
    | Ok _ ->
        ()
    | Error e ->
        captured := Some e
    );
    Parseff.literal "key: ";
    ignore (Parseff.take_while (fun c -> c <> '\n'));
    ignore (Parseff.char '\n');
    Parseff.literal "next: ";
    Parseff.digit ()
  in
  let error =
    match
      Parseff.Source.parse ~backtrack_window:16
        (reused_source scratch "key: value\nnext: x\n")
        parser
    with
    | Stdlib.Ok _ ->
        Alcotest.fail "expected an error"
    | Stdlib.Error e ->
        e
  in
  Bytes.fill scratch 0 (Bytes.length scratch) '#';
  ignore
    (Parseff.Source.parse ~backtrack_window:16
       (reused_source scratch "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz") (fun () ->
         Parseff.char 'a'
     )
    );
  Gc.full_major ();
  check_render "the parse error"
    (lines
       [
         "2:7: [error] expected digit, found 'x'";
         "1 | key: value";
         "2 | next: x";
         "  |       ^";
       ]
    )
    (Parseff.render_error error);
  match !captured with
  | None ->
      Alcotest.fail "expected a captured error"
  | Some e ->
      check_render "the captured error"
        (lines
           [
             "1:10: [error] expected \"X\", found 'e'";
             "1 | key: value";
             "  |          ^";
           ]
        )
        (Parseff.render_error e)

let marshal_error delimited =
  let parser () =
    ignore (Parseff.take 14);
    Parseff.context ~delimited "c"
      (fun () ->
        ignore (Parseff.take 4);
        Parseff.fail "boom"
      )
      ()
  in
  match Parseff.parse "first line\nsecond é line\nthird" parser with
  | Stdlib.Ok () ->
      Alcotest.fail "expected an error"
  | Stdlib.Error e ->
      e

let test_marshal_before_render () =
  List.iter
    (fun delimited ->
      let e = marshal_error delimited in
      let copy : Parseff.error =
        Marshal.from_string (Marshal.to_string e []) 0
      in
      ignore (Hashtbl.hash e);
      Alcotest.(check bool) "equal copy" true (copy = e);
      Alcotest.(check int) "compare copy" 0 (compare copy e);
      let copied = Parseff.render_error copy in
      check_render
        (Printf.sprintf "copy before render, delimited %b" delimited)
        (Parseff.render_error (marshal_error delimited))
        copied;
      Alcotest.(check bool)
        "shows the error line" true
        (String.length copied > 40)
    )
    [ true; false ]

let test_context_after_captured_error () =
  let parser () =
    ignore (Parseff.capture (fun () -> Parseff.literal "a\nb\nc\nX"));
    Parseff.literal "a\nb\n";
    Parseff.context "ctx"
      (fun () ->
        ignore (Parseff.char 'c');
        Parseff.fail ~from:0 ~upto:1 "ranged"
      )
      ()
  in
  check_render "context line after a captured error"
    (lines
       [
         "1:1: [error] ranged";
         "1 | a";
         "  | ^";
         "  * while parsing ctx, from 3:1";
       ]
    )
    ( match Parseff.parse "a\nb\nc\nd" parser with
    | Stdlib.Ok () ->
        "ok"
    | Stdlib.Error e ->
        Parseff.render_error e
    )

let () =
  let open Alcotest in
  run "Errors"
    [
      ( "late rendering",
        [
          test_case "marshal before the first render" `Quick
            test_marshal_before_render;
          test_case "context after a captured error" `Quick
            test_context_after_captured_error;
          test_case "after the input went out of scope" `Quick
            test_render_after_input_dropped;
          test_case "stream error after the buffer was reused" `Quick
            test_stream_render_after_reuse;
        ]
      );
      ( "context restoration",
        [
          test_case "exception leaves context" `Quick
            test_escaping_exception_leaves_context;
          test_case "exception leaves context (source)" `Quick
            test_escaping_exception_leaves_context_source;
          test_case "nested exception keeps outer state" `Quick
            test_nested_parse_exception_keeps_outer_state;
          test_case "nested source exception keeps outer state" `Quick
            test_nested_parse_source_exception_keeps_outer_state;
          test_case "or_ right commit stops at or_" `Quick
            test_or_right_commit_stops_at_or;
          test_case "or_ right commit does not seal many" `Quick
            test_or_right_commit_does_not_seal_many;
        ]
      );
      ( "furthest failure",
        [
          test_case "trailing comma reports value" `Quick
            test_trailing_comma_reports_value;
          test_case "missing colon" `Quick test_missing_colon;
          test_case "unclosed array at end of input" `Quick
            test_unclosed_array_end_of_input;
          test_case "loop exit failure is furthest" `Quick
            test_loop_exit_failure_is_furthest;
          test_case "loop exit ties with next item" `Quick
            test_loop_exit_ties_with_next_item;
          test_case "duplicate labels once" `Quick test_duplicate_labels_once;
          test_case "alternatives sorted" `Quick test_alternatives_sorted;
          test_case "literal suffix after matched prefix" `Quick
            test_literal_suffix_after_matched_prefix;
          test_case "expect relabels at start only" `Quick
            test_expect_relabels_at_start_only;
          test_case "one_of_labeled relabels at start only" `Quick
            test_one_of_labeled_relabels_at_start_only;
          test_case "commit forgets earlier alternative" `Quick
            test_commit_forgets_earlier_alternative;
          test_case "fail absorbed by or_" `Quick test_fail_absorbed_by_or;
          test_case "fail stops many" `Quick test_fail_stops_many;
          test_case "fail in optional is None" `Quick
            test_fail_in_optional_is_none;
          test_case "fail absorbed by one_of_labeled" `Quick
            test_fail_absorbed_by_one_of_labeled;
          test_case "fail reported when furthest" `Quick
            test_fail_reported_when_furthest;
          test_case "fail behind furthest ignored" `Quick
            test_fail_behind_furthest_ignored;
          test_case "fail ties" `Quick test_fail_ties;
          test_case "expect keeps failure" `Quick test_expect_keeps_failure;
          test_case "cut then fail is final" `Quick test_cut_fail_is_final;
          test_case "cut then fail keeps contexts" `Quick
            test_cut_fail_keeps_contexts;
          test_case "cut keeps the furthest failure" `Quick
            test_cut_keeps_the_furthest_failure;
          test_case "cut keeps failures at position" `Quick
            test_cut_keeps_failures_at_position;
          test_case "custom error absorbed by or_" `Quick
            test_custom_error_absorbed_by_or;
          test_case "custom error reported when furthest" `Quick
            test_custom_error_reported_when_furthest;
          test_case "custom error beats expected at tie" `Quick
            test_custom_error_beats_expected_at_tie;
          test_case "behind failure ignored" `Quick test_behind_failure_ignored;
          test_case "item buffer overflow" `Quick test_item_buffer_overflow;
          test_case "item buffer overflow counts distinct" `Quick
            test_item_buffer_overflow_counts_distinct;
          test_case "item buffer dedupes on overflow" `Quick
            test_item_buffer_dedupes_on_overflow;
          test_case "Utf8.char does not format labels" `Quick
            test_utf8_char_does_not_format_labels;
          test_case "Utf8.char error text" `Quick test_utf8_char_error_text;
          test_case "recorded failures do not fail a success" `Quick
            test_recorded_failures_do_not_fail_success;
        ]
      );
      ( "context",
        [
          test_case "chain at advance" `Quick test_context_chain_at_advance;
          test_case "no context, no contexts" `Quick
            test_context_chain_without_context;
          test_case "chain after a context closes" `Quick
            test_context_chain_after_frame_closes;
          test_case "start offsets" `Quick test_context_start_offsets;
          test_case "given start" `Quick test_context_given_start;
          test_case "siblings do not leak" `Quick
            test_context_siblings_do_not_leak;
          test_case "tie keeps the first chain" `Quick
            test_context_tie_keeps_first_chain;
          test_case "user exception leaves the stack consistent" `Quick
            test_context_after_user_exception;
          test_case "deep nesting" `Quick test_context_grows_deep;
          test_case "does not change the result" `Quick
            test_context_does_not_change_result;
        ]
      );
      ( "cut",
        [
          test_case "seals the whole construct" `Quick
            test_cut_seals_whole_construct;
          test_case "without context" `Quick test_cut_without_context;
          test_case "stops at look_ahead" `Quick test_cut_stops_at_look_ahead;
          test_case "success leaves outer contexts" `Quick
            test_cut_does_not_leave_context_on_success;
          test_case "outer contexts sealed on failure only" `Quick
            test_cut_seals_outer_frames_only_on_failure;
          test_case "nested context" `Quick
            test_cut_inside_nested_context_keeps_outer_open;
        ]
      );
      ( "rendering",
        [
          test_case "A trailing comma" `Quick test_render_trailing_comma;
          test_case "B missing colon" `Quick test_render_missing_colon;
          test_case "C opened here" `Quick test_render_missing_comma_opened_here;
          test_case "C opener mid-line" `Quick test_render_opener_mid_line;
          test_case "C opener after a tab" `Quick test_render_opener_tab;
          test_case "C opener after a multi-byte char" `Quick
            test_render_opener_utf8;
          test_case "D literal after a loop" `Quick
            test_render_loop_exit_literal;
          test_case "E duplicates and sorting" `Quick
            test_render_duplicates_and_sorting;
          test_case "F relabel at start only" `Quick
            test_render_relabel_at_start_only;
          test_case "G end of input" `Quick test_render_end_of_input;
          test_case "H spans and columns" `Quick test_render_spans_and_columns;
          test_case "I cut statement" `Quick test_render_cut_statement;
          test_case "no name, message, pos" `Quick test_render_without_name;
          test_case "tabs" `Quick test_render_tabs;
          test_case "CRLF" `Quick test_render_crlf;
          test_case "empty line" `Quick test_render_empty_line;
          test_case "end of input at line end" `Quick
            test_render_eof_at_line_end;
          test_case "end of input after blank lines" `Quick
            test_render_eof_after_blank_lines;
          test_case "issue 165" `Quick test_render_issue_165;
          test_case "gap" `Quick test_render_gap;
          test_case "context cap" `Quick test_render_context_cap;
          test_case "invalid UTF-8 and control bytes" `Quick
            test_render_invalid_utf8_and_controls;
          test_case "window cut" `Quick test_render_window_cut;
          test_case "source" `Quick test_render_source;
          test_case "every position with source" `Quick
            test_render_every_position_with_source;
          test_case "many errors with source" `Quick
            test_render_many_errors_with_source;
          test_case "large sources from domains" `Quick
            test_render_large_sources_from_domains;
          test_case "rendering releases the source" `Quick
            test_render_releases_source;
          test_case "other kinds" `Quick test_render_other_kinds;
          test_case "streaming opener dropped" `Quick
            test_render_streaming_opener_dropped;
        ]
      );
      ( "error extras",
        [
          test_case "fail ~from span" `Quick test_fail_from_span;
          test_case "span is normalized" `Quick
            test_fail_from_after_position_is_normalized;
          test_case "fail ~upto before the position" `Quick
            test_fail_upto_before_position;
          test_case "fail ~upto after the position" `Quick
            test_fail_upto_after_position;
          test_case "reversed ~from ~upto is swapped" `Quick
            test_upto_reversed_pair_is_swapped;
          test_case "error ~upto through backtracking" `Quick
            test_error_upto_through_backtracking;
          test_case "note line" `Quick test_loose_note;
          test_case "error inside a code point" `Quick
            test_error_inside_a_code_point_points_at_it;
          test_case "underline on the error line" `Quick
            test_secondary_underline_same_line;
          test_case "underline on earlier lines" `Quick
            test_secondary_underline_earlier_lines;
          test_case "error ~from ~notes" `Quick test_error_from_and_notes;
          test_case "fail ~help" `Quick test_fail_help;
          test_case "error ~help" `Quick test_error_help;
          test_case "fail contexts" `Quick test_fail_frames;
          test_case "note on a dropped line" `Quick test_note_on_dropped_line;
          test_case "~upto past the buffered input" `Quick
            test_upto_past_the_buffer;
        ]
      );
      ( "public errors",
        [
          test_case "exhaustive kind match" `Quick test_exhaustive_kind_match;
          test_case "end of input keeps the expected set" `Quick
            test_end_of_input_keeps_expected_set;
          test_case "custom errors by pattern" `Quick
            test_custom_errors_by_pattern;
          test_case "migration pattern" `Quick test_migration_pattern;
          test_case "diagnostics carry the error" `Quick
            test_diagnostics_carry_the_error;
        ]
      );
      ( "review fixes",
        [
          test_case "window error builds" `Quick
            test_backtrack_window_error_renders;
          test_case "notes past the line end" `Quick
            test_notes_past_the_line_end;
          test_case "from older than the buffer" `Quick
            test_from_older_than_the_buffer;
          test_case "look_ahead probes are forgotten" `Quick
            test_look_ahead_probe_does_not_leak;
          test_case "multi-byte literal mismatch" `Quick
            test_multibyte_literal_mismatch;
          test_case "literal with stray continuation bytes" `Quick
            test_literal_with_stray_continuation_bytes;
          test_case "expect with commit inside" `Quick
            test_expect_with_commit_inside;
          test_case "commit without a frame" `Quick
            test_commit_without_frame_keeps_the_group;
          test_case "expect after far buffer overflow" `Quick
            test_expect_after_far_buffer_overflow;
          test_case "window markers agree" `Quick test_window_markers_agree;
          test_case "window end marker" `Quick test_window_end_marker;
          test_case "lone carriage return" `Quick test_lone_carriage_return;
          test_case "found with data left" `Quick test_found_with_data_left;
          test_case "C1 controls" `Quick test_c1_controls_are_escaped;
          test_case "built-in failures are expected items" `Quick
            test_built_in_failures_are_expected_items;
        ]
      );
      ( "output polish",
        [
          test_case "unknown line has a byte header" `Quick
            test_unknown_line_has_byte_header;
          test_case "known line without a buffered start" `Quick
            test_known_line_without_a_buffered_start;
          test_case "cut line keeps line and column" `Quick
            test_cut_line_keeps_line_and_column;
          test_case "cut line column counts characters" `Quick
            test_cut_line_column_counts_characters;
          test_case "cut line column, random bytes" `Quick
            test_cut_line_column_random_bytes;
          test_case "cut line context column" `Quick
            test_cut_line_context_column;
          test_case "error start in dropped input" `Quick
            test_error_start_in_dropped_input;
          test_case "excerpt contains the error" `Quick
            test_excerpt_contains_error;
          test_case "location after dropped lines" `Quick
            test_location_after_dropped_lines;
          test_case "unread bytes: column" `Quick test_unread_bytes_column;
          test_case "unread bytes: found" `Quick test_unread_bytes_found;
          test_case "unread bytes: dropped line start" `Quick
            test_unread_bytes_cut_line;
          test_case "context column in code points" `Quick
            test_context_column_in_code_points;
          test_case "take reports what is left" `Quick
            test_take_reports_what_is_left;
          test_case "int mismatch shows the value" `Quick
            test_int_mismatch_shows_the_value;
          test_case "quote escapes" `Quick test_quote_escapes;
          test_case "custom error without printer" `Quick
            test_custom_error_without_printer;
          test_case "expected list is capped" `Quick
            test_expected_list_is_capped;
          test_case "excerpt escapes" `Quick test_excerpt_escapes;
          test_case "invisible code points" `Quick
            test_invisible_code_points_are_escaped;
          test_case "no trailing spaces" `Quick test_no_row_has_trailing_spaces;
          test_case "truncated found" `Quick
            test_truncated_found_keeps_quotes_closed;
          test_case "no-excerpt rows" `Quick
            test_no_excerpt_rows_are_indented_by_two;
          test_case "limits keep contexts and give help" `Quick
            test_limits_keep_frames_and_give_help;
          test_case "one hidden context is printed" `Quick
            test_one_hidden_frame_is_printed;
          test_case "built-in labels" `Quick test_built_in_labels;
          test_case "gap row in the gutter" `Quick test_gap_row_is_in_the_gutter;
          test_case "empty one_of adds no item" `Quick
            test_empty_one_of_adds_no_item;
          test_case "position is known or absent" `Quick
            test_position_is_known_or_absent;
          test_case "overflow count is an int" `Quick
            test_overflow_count_is_an_int;
          test_case "mixed int widths fall back to text" `Quick
            test_mixed_int_widths_fall_back_to_text;
          test_case "trailing spaces of source and user text" `Quick
            test_source_and_user_text_keep_trailing_spaces;
          test_case "excerpt escapes invisible code points" `Quick
            test_excerpt_escapes_invisible_code_points;
          test_case "excerpt counts terminal cells" `Quick
            test_excerpt_counts_terminal_cells;
          test_case "window error points at the parser" `Quick
            test_window_error_points_at_the_parser;
          test_case "duplicates do not hide alternatives" `Quick
            test_duplicates_do_not_hide_alternatives;
          test_case "expect relabels after duplicates" `Quick
            test_expect_relabels_after_duplicates;
          test_case "expect relabels after duplicate overflow" `Quick
            test_expect_relabels_after_duplicate_overflow;
          test_case "large alternatives keep errors" `Quick
            test_large_alternatives_keep_errors;
          test_case "char and one-byte literal print once" `Quick
            test_char_and_one_byte_literal_print_once;
        ]
      );
      ("limit exceeded", [ test_case "kind" `Quick test_limit_exceeded_kind ]);
      ( "location",
        [ test_case "byte_col counts bytes" `Quick test_byte_col_counts_bytes ]
      );
      ( "fold exceptions",
        [
          test_case "fold_left user exception propagates" `Quick
            test_fold_left_user_exception;
        ]
      );
      ( "outside parse message",
        [
          test_case "digit outside parse" `Quick test_outside_parse_digit;
          test_case "literal outside parse" `Quick test_outside_parse_literal;
          test_case "position outside parse" `Quick test_outside_parse_position;
          test_case "many outside parse" `Quick test_outside_parse_many;
          test_case "satisfy outside parse" `Quick test_outside_parse_satisfy;
          test_case "end_of_input outside parse" `Quick
            test_outside_parse_end_of_input;
          test_case "message mentions runner functions" `Quick
            test_outside_parse_message_content;
        ]
      );
    ]
