let uchar_testable =
  Alcotest.testable
    (fun fmt u -> Format.fprintf fmt "U+%04X" (Uchar.to_int u))
    Uchar.equal

let parse_with_pos input parser =
  Parseff.parse ~consume:`Partial input (fun () ->
      let value = parser () in
      (value, Parseff.position ())
  )

let test_satisfy_ascii () =
  match
    Parseff.parse "a" (fun () ->
        Parseff.Utf8.satisfy ~label:"'a'" (fun u -> Uchar.to_int u = 0x61)
    )
  with
  | Ok u ->
      Alcotest.(check uchar_testable) "matched 'a'" (Uchar.of_int 0x61) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_satisfy_multibyte () =
  match
    parse_with_pos "\xCE\xBB" (fun () ->
        Parseff.Utf8.satisfy ~label:"lambda" (fun u -> Uchar.to_int u = 0x03BB)
    )
  with
  | Ok (u, pos) ->
      Alcotest.(check uchar_testable) "matched lambda" (Uchar.of_int 0x03BB) u;
      Alcotest.(check int) "advanced 2 bytes" 2 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_satisfy_3byte () =
  match
    parse_with_pos "\xE4\xB8\xAD" (fun () ->
        Parseff.Utf8.satisfy ~label:"any" (fun _ -> true)
    )
  with
  | Ok (u, pos) ->
      Alcotest.(check uchar_testable) "matched CJK" (Uchar.of_int 0x4E2D) u;
      Alcotest.(check int) "advanced 3 bytes" 3 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_satisfy_4byte () =
  match
    parse_with_pos "\xF0\x9F\x98\x80" (fun () ->
        Parseff.Utf8.satisfy ~label:"any" (fun _ -> true)
    )
  with
  | Ok (u, pos) ->
      Alcotest.(check uchar_testable) "matched emoji" (Uchar.of_int 0x1F600) u;
      Alcotest.(check int) "advanced 4 bytes" 4 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_satisfy_failure () =
  match
    Parseff.parse "a" (fun () ->
        Parseff.Utf8.satisfy ~label:"non-ASCII" (fun u -> Uchar.to_int u > 0x7F)
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected non-ASCII, found 'a'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_satisfy_default_label () =
  match
    Parseff.parse "\xC3\xA9" (fun () ->
        Parseff.Utf8.satisfy (fun u -> Uchar.to_int u < 0x80)
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error e ->
      Alcotest.(check string)
        "error message" "expected matching character, found '\xC3\xA9'"
        (Parseff.error_message e)

let test_satisfy_eof () =
  match
    Parseff.parse "" (fun () ->
        Parseff.Utf8.satisfy ~label:"any" (fun _ -> true)
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected any, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 0 pos
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_satisfy_invalid_utf8 () =
  match
    Parseff.parse "\xFF" (fun () ->
        Parseff.Utf8.satisfy ~label:"any" (fun _ -> true)
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 0 pos;
      Alcotest.(check string)
        "error message" "expected valid UTF-8, found '\\xFF'"
        (Parseff.error_message e)
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_char_ascii () =
  match
    parse_with_pos "a" (fun () -> Parseff.Utf8.char (Uchar.of_int 0x61))
  with
  | Ok (u, pos) ->
      Alcotest.(check uchar_testable) "matched" (Uchar.of_int 0x61) u;
      Alcotest.(check int) "position" 1 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_char_multibyte () =
  match
    parse_with_pos "\xC3\xA9" (fun () -> Parseff.Utf8.char (Uchar.of_int 0xE9))
  with
  | Ok (u, pos) ->
      Alcotest.(check uchar_testable) "matched" (Uchar.of_int 0xE9) u;
      Alcotest.(check int) "position" 2 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_char_failure () =
  match Parseff.parse "a" (fun () -> Parseff.Utf8.char (Uchar.of_int 0x62)) with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error position" 0 pos
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_any_char_ascii () =
  match Parseff.parse "x" Parseff.Utf8.any_char with
  | Ok u ->
      Alcotest.(check uchar_testable) "matched" (Uchar.of_int 0x78) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_any_char_multibyte () =
  match Parseff.parse "\xC3\xB1" Parseff.Utf8.any_char with
  | Ok u ->
      Alcotest.(check uchar_testable) "matched" (Uchar.of_int 0xF1) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_any_char_eof () =
  match Parseff.parse "" Parseff.Utf8.any_char with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      Alcotest.(check string)
        "expected items" "expected any character, found end of input"
        (Parseff.error_message e);
      ()
  | Error _ ->
      Alcotest.fail "Expected an end of input error"

let test_take_while_ascii () =
  match
    parse_with_pos "abc123" (fun () ->
        Parseff.Utf8.take_while (fun u ->
            let i = Uchar.to_int u in
            (i >= 0x61 && i <= 0x7A) || (i >= 0x41 && i <= 0x5A)
        )
    )
  with
  | Ok (s, pos) ->
      Alcotest.(check string) "matched letters" "abc" s;
      Alcotest.(check int) "position at digits" 3 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_unicode () =
  let input = "こんにちは世界!" in
  match
    parse_with_pos input (fun () ->
        Parseff.Utf8.take_while (fun u -> Uchar.to_int u > 0x7F)
    )
  with
  | Ok (s, pos) ->
      Alcotest.(check string) "matched CJK" "こんにちは世界" s;
      Alcotest.(check int) "position" 21 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_empty () =
  match
    Parseff.parse ~consume:`Partial "123" (fun () ->
        Parseff.Utf8.take_while Uucp.Alpha.is_alphabetic
    )
  with
  | Ok s ->
      Alcotest.(check string) "empty" "" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_at_least () =
  match
    Parseff.parse "abc" (fun () ->
        Parseff.Utf8.take_while ~at_least:2 ~label:"letters"
          Uucp.Alpha.is_alphabetic
    )
  with
  | Ok s ->
      Alcotest.(check string) "matched" "abc" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_at_least_failure () =
  match
    Parseff.parse "a" (fun () ->
        Parseff.Utf8.take_while ~at_least:2 ~label:"letters"
          Uucp.Alpha.is_alphabetic
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check string)
        "expected items" "expected letters, found end of input"
        (Parseff.error_message e);
      Alcotest.(check int) "error position" 1 pos
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_take_while_at_least_failure_message () =
  match
    Parseff.parse "a1" (fun () ->
        Parseff.Utf8.take_while ~at_least:2 ~label:"letters"
          Uucp.Alpha.is_alphabetic
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 1 pos;
      Alcotest.(check string)
        "error message" "expected letters, found '1'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_take_while_at_least_without_label () =
  match
    Parseff.parse "a1" (fun () ->
        Parseff.Utf8.take_while ~at_least:2 Uucp.Alpha.is_alphabetic
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      let expected = Parseff.error_message e in
      Alcotest.(check int) "error position" 1 pos;
      Alcotest.(check string)
        "error message" "expected at least 2 characters, found '1'" expected
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_take_while_at_least_counts_codepoints () =
  match
    Parseff.parse "\xC3\xA9\xC3\xA0" (fun () ->
        Parseff.Utf8.take_while ~at_least:2 ~label:"letters"
          Uucp.Alpha.is_alphabetic
    )
  with
  | Ok s ->
      Alcotest.(check string) "matched" "\xC3\xA9\xC3\xA0" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_at_least_codepoint_count_fail () =
  match
    Parseff.parse "\xC3\xA9" (fun () ->
        Parseff.Utf8.take_while ~at_least:2 ~label:"letters"
          Uucp.Alpha.is_alphabetic
    )
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = End; _ }; _ } as e) ->
      Alcotest.(check string)
        "expected items" "expected letters, found end of input"
        (Parseff.error_message e);
      ()
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let check_all_splits input check =
  check "string" (Parseff.parse ~consume:`Partial input);
  let len = String.length input in
  for i = 0 to len do
    let chunks = [ String.sub input 0 i; String.sub input i (len - i) ] in
    check (Printf.sprintf "pull %d" i) (fun parser ->
        let source = Parseff.Source.of_seq (List.to_seq chunks) in
        Parseff.Source.parse ~consume:`Partial source parser
    );
    check (Printf.sprintf "push %d" i) (fun parser ->
        let t = Parseff.Push.parse parser in
        let rec feed = function
          | [] ->
              Parseff.Push.finish t
          | chunk :: rest -> (
              match Parseff.Push.feed t chunk with
              | Await ->
                  feed rest
              | Done result ->
                  result
            )
        in
        Result.map fst (feed chunks)
    )
  done

let test_take_while_minimum_splits () =
  let check ?frame ?at_most at_least input calls expected =
    check_all_splits input (fun mode run ->
        let id = Printf.sprintf "%s %S min=%d" mode input at_least in
        let seen = Buffer.create 16 in
        let scan () =
          Parseff.Utf8.take_while ~at_least ?at_most ~label:"word" (fun u ->
              Buffer.add_utf_8_uchar seen u;
              Uchar.to_int u <> 0x21
          )
        in
        let parser () =
          let s =
            match frame with None -> scan () | Some n -> Parseff.within n scan
          in
          (s, Parseff.position ())
        in
        let error (e : Parseff.error) =
          match e.kind with
          | Expected { items = Label label, []; _ } ->
              (e.range.start, e.range.stop, label)
          | _ ->
              Alcotest.failf "%s: %s" id (Parseff.error_message e)
        in
        let actual = Result.map_error error (run parser) in
        Alcotest.(check string)
          (id ^ " predicate calls") calls (Buffer.contents seen);
        Alcotest.(check (result (pair string int) (triple int int string)))
          id expected actual
    )
  in
  check 1 "" "" (Error (0, 0, "word"));
  check 1 "abc!x" "abc!" (Ok ("abc", 3));
  for i = 0 to 7 do
    let prefix = String.make i 'a' in
    let word = prefix ^ "é世😀" in
    check 0 (prefix ^ "!\xFFabcde") (prefix ^ "!") (Ok (prefix, i));
    check 0 (word ^ "!abcde") (word ^ "!") (Ok (word, String.length word));
    check 0 (prefix ^ "\xFFabcde") prefix (Error (i, i + 1, "valid UTF-8"))
  done;
  check 2 "😀" "😀" (Error (4, 4, "word"));
  let mixed = "aé世😀" in
  List.iter
    (fun n -> check n (mixed ^ "!x") (mixed ^ "!") (Ok (mixed, 10)))
    [ 0; 1; 2; 4 ];
  check 5 (mixed ^ "!") (mixed ^ "!") (Error (10, 11, "word"));
  check ~frame:3 1 mixed "aé" (Ok ("aé", 3));
  List.iter
    (fun n ->
      check n "é\xFF" "é" (Error (2, 3, "valid UTF-8"));
      check n "é\xF0\x9F" "é" (Error (2, 3, "valid UTF-8"))
    )
    [ 1; 2 ];
  let edges =
    "\u{80}\u{7FF}\u{800}\u{D7FF}\u{E000}\u{FFFF}\u{10000}\u{3FFFF}\u{40000}\u{FFFFF}\u{100000}\u{10FFFF}"
  in
  List.iter
    (fun at_most ->
      check ?at_most 0 (edges ^ "!") (edges ^ "!") (Ok (edges, 40))
    )
    [ None; Some 12 ];
  let invalid = Error (1, 2, "valid UTF-8") in
  List.iter
    (fun bytes ->
      let input = "a" ^ bytes in
      check 0 input "a" invalid;
      check ~at_most:1 0 input "a" invalid
    )
    [
      "\x80";
      "\xC1\xBF";
      "\xC2!";
      "\xE0\x9F\xBF";
      "\xED\xA0\x80";
      "\xE1\x80!";
      "\xF0\x8F\xBF\xBF";
      "\xF4\x90\x80\x80";
      "\xF5\x80\x80\x80";
      "\xF0!\x80\x80";
      "\xF1\x80!\x80";
      "\xF1\x80\x80!";
    ];
  List.iter
    (fun input ->
      for frame = 2 to String.length input - 1 do
        check ~frame 0 input "a" invalid;
        check ~frame ~at_most:1 0 input "a" invalid
      done
    )
    [ "aé"; "a世"; "a😀" ]

let test_take_while_invalid_utf8 () =
  match
    Parseff.parse "a\xFF" (fun () -> Parseff.Utf8.take_while (fun _ -> true))
  with
  | Ok _ ->
      Alcotest.fail "Expected failure"
  | Error ({ kind = Expected { found = Text _; _ }; _ } as e) ->
      let pos = e.range.start in
      Alcotest.(check int) "error at invalid byte" 1 pos;
      Alcotest.(check string)
        "error message" "expected valid UTF-8, found '\\xFF'"
        (Parseff.error_message e)
  | Error _ ->
      Alcotest.fail "Unexpected error type"

let test_skip_while () =
  match
    parse_with_pos "  \t\nhello" (fun () ->
        Parseff.Utf8.skip_while Uucp.White.is_white_space;
        Parseff.literal "hello";
        "hello"
    )
  with
  | Ok (s, pos) ->
      Alcotest.(check string) "matched" "hello" s;
      Alcotest.(check int) "position" 9 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_skip_while_unicode_whitespace () =
  match
    parse_with_pos "\xC2\xA0hello" (fun () ->
        Parseff.Utf8.skip_while Uucp.White.is_white_space;
        Parseff.literal "hello";
        "hello"
    )
  with
  | Ok (s, pos) ->
      Alcotest.(check string) "matched" "hello" s;
      Alcotest.(check int) "position" 7 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_take_while_span () =
  match
    parse_with_pos "héllo world" (fun () ->
        let sp =
          Parseff.Utf8.Slice.take_while (fun u ->
              not (Uucp.White.is_white_space u)
          )
        in
        (Parseff.Slice.to_string sp, Parseff.Slice.length sp)
    )
  with
  | Ok ((s, len), pos) ->
      Alcotest.(check string) "span string" "héllo" s;
      Alcotest.(check int) "span length" 6 len;
      Alcotest.(check int) "parser position" 6 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_ascii () =
  match Parseff.parse "a" Parseff.Utf8.letter with
  | Ok u ->
      Alcotest.(check uchar_testable) "ASCII letter" (Uchar.of_int 0x61) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_accented () =
  match Parseff.parse "\xC3\xA9" Parseff.Utf8.letter with
  | Ok u ->
      Alcotest.(check uchar_testable) "accented letter" (Uchar.of_int 0xE9) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_cjk () =
  match Parseff.parse "\xE4\xB8\xAD" Parseff.Utf8.letter with
  | Ok u ->
      Alcotest.(check uchar_testable) "CJK letter" (Uchar.of_int 0x4E2D) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_cyrillic () =
  match Parseff.parse "\xD0\xB4" Parseff.Utf8.letter with
  | Ok u ->
      Alcotest.(check uchar_testable) "Cyrillic letter" (Uchar.of_int 0x434) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_letter_failure () =
  match Parseff.parse "1" Parseff.Utf8.letter with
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

let test_alphanum_letter () =
  match Parseff.parse "\xC3\xA9" Parseff.Utf8.alphanum with
  | Ok u ->
      Alcotest.(check uchar_testable) "accented letter" (Uchar.of_int 0xE9) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alphanum_digit () =
  match Parseff.parse "5" Parseff.Utf8.alphanum with
  | Ok u ->
      Alcotest.(check uchar_testable) "digit" (Uchar.of_int 0x35) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_alphanum_failure () =
  match Parseff.parse "!" Parseff.Utf8.alphanum with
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

let test_whitespace_ascii () =
  match
    Parseff.parse ~consume:`Partial "  \t\nX" (fun () ->
        Parseff.Utf8.whitespace ()
    )
  with
  | Ok s ->
      Alcotest.(check string) "whitespace" "  \t\n" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_whitespace_unicode () =
  let input = "\xC2\xA0\xE2\x80\x83 X" in
  check_all_splits input (fun mode run ->
      let check parser =
        match run parser with
        | Ok s ->
            Alcotest.(check string) mode "\xC2\xA0\xE2\x80\x83 " s
        | Error e ->
            Alcotest.failf "%s: %s" mode (Parseff.error_message e)
      in
      check (fun () -> Parseff.Utf8.whitespace ());
      check (fun () -> Parseff.Utf8.whitespace ~at_least:2 ())
  )

let test_whitespace_empty () =
  match
    Parseff.parse ~consume:`Partial "abc" (fun () -> Parseff.Utf8.whitespace ())
  with
  | Ok s ->
      Alcotest.(check string) "no whitespace" "" s
  | Error _ ->
      Alcotest.fail "Expected success"

let test_whitespace_at_least_failure () =
  match
    Parseff.parse "abc" (fun () -> Parseff.Utf8.whitespace ~at_least:1 ())
  with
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

let test_skip_whitespace () =
  let input = "\xC2\xA0 hello" in
  match
    parse_with_pos input (fun () ->
        Parseff.Utf8.skip_whitespace ();
        Parseff.literal "hello";
        "hello"
    )
  with
  | Ok (s, pos) ->
      Alcotest.(check string) "matched" "hello" s;
      Alcotest.(check int) "position" 8 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_mix_byte_and_utf8 () =
  let input = "name=こんにちは" in
  match
    parse_with_pos input (fun () ->
        let key =
          Parseff.take_while (fun c ->
              (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          )
        in
        let _ = Parseff.char '=' in
        let value = Parseff.Utf8.take_while Uucp.Alpha.is_alphabetic in
        (key, value)
    )
  with
  | Ok ((key, value), pos) ->
      Alcotest.(check string) "key" "name" key;
      Alcotest.(check string) "value" "こんにちは" value;
      Alcotest.(check int) "position" 20 pos
  | Error _ ->
      Alcotest.fail "Expected success"

let test_streaming_satisfy () =
  let chunks = ref [ "\xCE"; "\xBB" ] in
  let source =
    Parseff.Source.of_function (fun buf off len ->
        match !chunks with
        | [] ->
            0
        | chunk :: rest ->
            let n = min len (String.length chunk) in
            Bytes.blit_string chunk 0 buf off n;
            chunks := rest;
            n
    )
  in
  match
    Parseff.Source.parse source (fun () ->
        Parseff.Utf8.satisfy ~label:"any" (fun _ -> true)
    )
  with
  | Ok u ->
      Alcotest.(check uchar_testable) "matched lambda" (Uchar.of_int 0x03BB) u
  | Error _ ->
      Alcotest.fail "Expected success"

let test_streaming_take_while () =
  let data = "\xC3\xA9\xC3\xA0\xC3\xBC" in
  let pos_ref = ref 0 in
  let source =
    Parseff.Source.of_function (fun buf off _len ->
        if !pos_ref >= String.length data then
          0
        else begin
          Bytes.set buf off (String.get data !pos_ref);
          incr pos_ref;
          1
        end
    )
  in
  match
    Parseff.Source.parse source (fun () ->
        Parseff.Utf8.take_while Uucp.Alpha.is_alphabetic
    )
  with
  | Ok s ->
      Alcotest.(check string) "matched" "\xC3\xA9\xC3\xA0\xC3\xBC" s
  | Error _ ->
      Alcotest.fail "Expected success"

let () =
  let open Alcotest in
  run "Parseff.Utf8"
    [
      ( "satisfy",
        [
          test_case "ASCII" `Quick test_satisfy_ascii;
          test_case "2-byte (lambda)" `Quick test_satisfy_multibyte;
          test_case "3-byte (CJK)" `Quick test_satisfy_3byte;
          test_case "4-byte (emoji)" `Quick test_satisfy_4byte;
          test_case "failure" `Quick test_satisfy_failure;
          test_case "default label" `Quick test_satisfy_default_label;
          test_case "eof" `Quick test_satisfy_eof;
          test_case "invalid UTF-8" `Quick test_satisfy_invalid_utf8;
        ]
      );
      ( "char",
        [
          test_case "ASCII" `Quick test_char_ascii;
          test_case "multibyte" `Quick test_char_multibyte;
          test_case "failure" `Quick test_char_failure;
        ]
      );
      ( "any_char",
        [
          test_case "ASCII" `Quick test_any_char_ascii;
          test_case "multibyte" `Quick test_any_char_multibyte;
          test_case "eof" `Quick test_any_char_eof;
        ]
      );
      ( "take_while",
        [
          test_case "ASCII" `Quick test_take_while_ascii;
          test_case "Unicode" `Quick test_take_while_unicode;
          test_case "empty" `Quick test_take_while_empty;
          test_case "at_least success" `Quick test_take_while_at_least;
          test_case "at_least failure" `Quick test_take_while_at_least_failure;
          test_case "at_least failure message" `Quick
            test_take_while_at_least_failure_message;
          test_case "at_least failure without label" `Quick
            test_take_while_at_least_without_label;
          test_case "at_least counts codepoints" `Quick
            test_take_while_at_least_counts_codepoints;
          test_case "at_least codepoint count fail" `Quick
            test_take_while_at_least_codepoint_count_fail;
          test_case "at_least across every byte split" `Quick
            test_take_while_minimum_splits;
          test_case "invalid UTF-8" `Quick test_take_while_invalid_utf8;
        ]
      );
      ( "skip_while",
        [
          test_case "basic" `Quick test_skip_while;
          test_case "unicode whitespace" `Quick
            test_skip_while_unicode_whitespace;
        ]
      );
      ("Slice.take_while", [ test_case "basic" `Quick test_take_while_span ]);
      ( "letter",
        [
          test_case "ASCII" `Quick test_letter_ascii;
          test_case "accented" `Quick test_letter_accented;
          test_case "CJK" `Quick test_letter_cjk;
          test_case "Cyrillic" `Quick test_letter_cyrillic;
          test_case "failure" `Quick test_letter_failure;
        ]
      );
      ( "alphanum",
        [
          test_case "letter" `Quick test_alphanum_letter;
          test_case "digit" `Quick test_alphanum_digit;
          test_case "failure" `Quick test_alphanum_failure;
        ]
      );
      ( "whitespace",
        [
          test_case "ASCII" `Quick test_whitespace_ascii;
          test_case "Unicode" `Quick test_whitespace_unicode;
          test_case "empty" `Quick test_whitespace_empty;
          test_case "at_least failure" `Quick test_whitespace_at_least_failure;
          test_case "skip_whitespace" `Quick test_skip_whitespace;
        ]
      );
      ( "interop",
        [ test_case "mix byte and Utf8" `Quick test_mix_byte_and_utf8 ]
      );
      ( "streaming",
        [
          test_case "satisfy across chunks" `Quick test_streaming_satisfy;
          test_case "take_while byte-at-a-time" `Quick test_streaming_take_while;
        ]
      );
    ]
