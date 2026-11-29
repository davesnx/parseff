let chunked_source ~chunk_size input =
  let pos = ref 0 in
  Parseff.Source.of_function ?initial_buffer_size:Buffer_size_env.buffer_size
    (fun buf off len ->
      let n = min (min chunk_size len) (String.length input - !pos) in
      Bytes.blit_string input !pos buf off n;
      pos := !pos + n;
      n
  )

let chunk_sizes = [ 1; 2; 3; 7; 64; 4096 ]

let cut_found m =
  match String.index_from_opt m 0 ',' with
  | Some i when i + 7 <= String.length m && String.sub m i 7 = ", found" ->
      String.sub m 0 i
  | _ ->
      m
let always _ = true

let check_message expected name = function
  | Ok _ ->
      Alcotest.failf "%s: expected an error" name
  | Error e ->
      Alcotest.(check string) name expected (Parseff.error_message e)

let check_ok name testable expected = function
  | Ok v ->
      Alcotest.check testable name expected v
  | Error e ->
      Alcotest.failf "%s: %s" name (Parseff.error_message e)

let check_limit name ~limit ~range = function
  | Error { Parseff.kind = Parseff.Limit_exceeded { limit = l }; range = r; _ }
    ->
      Alcotest.(check int) (name ^ " limit") limit l;
      Alcotest.(check (pair int int)) (name ^ " range") range (r.start, r.stop)
  | Error e ->
      Alcotest.failf "%s: expected Limit_exceeded, got %s" name
        (Parseff.error_message e)
  | Ok _ ->
      Alcotest.failf "%s: expected Limit_exceeded, got Ok" name

let both name input parser k =
  k (name ^ " (string)") (Parseff.parse input parser);
  List.iter
    (fun chunk_size ->
      k
        (Printf.sprintf "%s (chunks of %d)" name chunk_size)
        (Parseff.Source.parse (chunked_source ~chunk_size input) parser)
    )
    chunk_sizes

let frame () =
  let len = Parseff.BE.any_uint24 () in
  let payload = Parseff.within len (fun () -> Parseff.take_while always) in
  let _ = Parseff.char '!' in
  payload

let test_within_frame () =
  both "frame" "\x00\x00\x05hello!" frame (fun name ->
      check_ok name Alcotest.string "hello"
  )

let test_within_end_of_input () =
  both "end of input at the frame end" "abcdef"
    (fun () ->
      let a =
        Parseff.within 3 (fun () ->
            let s = Parseff.take_while always in
            Parseff.end_of_input ();
            s
        )
      in
      (a, Parseff.take 3)
    )
    (fun name -> check_ok name Alcotest.(pair string string) ("abc", "def"))

let test_within_leftover () =
  both "bytes left" "hel-oworld"
    (fun () -> Parseff.within 5 (fun () -> Parseff.take 3))
    (check_message "expected end of frame, found '-'")

let test_within_leftover_items () =
  let is_end_of_frame name = function
    | Error
        {
          Parseff.kind =
            Expected { items = Parseff.End_of_frame, []; found = Text _; _ };
          range;
          _;
        } ->
        Alcotest.(check int) (name ^ " range start") 1 range.start
    | Error e ->
        Alcotest.failf "%s: %s" name (Parseff.error_message e)
    | Ok _ ->
        Alcotest.failf "%s: expected an error" name
  in
  both "End_of_frame item" "abcdef"
    (fun () -> Parseff.within 3 (fun () -> Parseff.take 1))
    is_end_of_frame;
  both "merged with the payload items" "aabc"
    (fun () ->
      Parseff.within 3 (fun () -> Parseff.many (fun () -> Parseff.char 'a'))
    )
    (check_message "expected 'a' or end of frame, found 'b'");
  both "end_of_input inside a frame" "aabc"
    (fun () ->
      Parseff.within 3 (fun () ->
          let _ = Parseff.many (fun () -> Parseff.char 'a') in
          Parseff.or_ Parseff.end_of_input (fun () -> ())
      )
    )
    (check_message "expected 'a' or end of frame, found 'b'")

let test_within_end_of_input_in_frame () =
  both "end_of_input in a frame" "abcdef"
    (fun () ->
      Parseff.within 3 (fun () ->
          let _ = Parseff.take 2 in
          Parseff.end_of_input ()
      )
    )
    (check_message "expected end of frame, found 'c'");
  both "in a nested frame" "abcdef"
    (fun () ->
      Parseff.within 5 (fun () ->
          Parseff.within 3 (fun () ->
              let _ = Parseff.take 2 in
              Parseff.end_of_input ()
          )
      )
    )
    (check_message "expected end of frame, found 'c'");
  both "after the frame returns" "abcdef"
    (fun () ->
      let _ = Parseff.within 3 (fun () -> Parseff.take 3) in
      let _ = Parseff.take 2 in
      Parseff.end_of_input ()
    )
    (check_message "expected end of input, found 'f'");
  both "after the frame fails" "abcdef"
    (fun () ->
      Parseff.or_
        (fun () -> Parseff.within 3 (fun () -> Parseff.fail "no"))
        (fun () -> ());
      let _ = Parseff.take 5 in
      Parseff.end_of_input ()
    )
    (check_message "expected end of input, found 'f'")

let test_within_read_past_end () =
  both "read past the frame" "hello world"
    (fun () -> Parseff.within 5 (fun () -> Parseff.take 6))
    (check_message "expected 6 bytes, found only 5 (end of input)")

let test_within_found_stops_at_end () =
  let parser () =
    Parseff.within 4 (fun () ->
        Parseff.literal "ab";
        Parseff.literal "xyz";
        "xyz"
    )
  in
  let message found = Printf.sprintf "expected \"xyz\", found '%s'" found in
  check_message (message "cd") "found text (string)"
    (Parseff.parse "abcdefgh" parser);
  List.iter
    (fun (chunk_size, found) ->
      let name = Printf.sprintf "found text (chunks of %d)" chunk_size in
      let result =
        Parseff.Source.parse (chunked_source ~chunk_size "abcdefgh") parser
      in
      match (Buffer_size_env.buffer_size, result) with
      | None, _ ->
          check_message (message found) name result
      | Some _, Error e
        when List.mem (Parseff.error_message e) [ message "c"; message "cd" ] ->
          ()
      | Some _, _ ->
          check_message (message found) name result
    )
    [ (1, "c"); (2, "cd"); (3, "c"); (7, "cd"); (64, "cd"); (4096, "cd") ]

let test_within_short_input () =
  both "short input" "abc"
    (fun () -> Parseff.within 5 (fun () -> Parseff.take_while always))
    (check_message "expected 2 bytes, found end of input")

let test_within_nested () =
  both "inner frame cut by the outer one" "abcdefgh"
    (fun () ->
      Parseff.within 4 (fun () ->
          Parseff.within 10 (fun () -> Parseff.take_while always)
      )
    )
    (check_message "expected 6 bytes, found end of input")

let test_within_negative () =
  both "negative length" "abc"
    (fun () -> Parseff.within (-1) (fun () -> ()))
    (check_message "expected non-negative length, found -1")

let test_within_backtrack () =
  both "or_ after a failed frame" "abcd"
    (fun () ->
      Parseff.or_
        (fun () ->
          Parseff.within 3 (fun () ->
              Parseff.literal "abcd";
              "abcd"
          )
        )
        (fun () ->
          Parseff.literal "abcd";
          "abcd"
        )
    )
    (fun name -> check_ok name Alcotest.string "abcd")

let test_within_take_while () =
  let letters () = Parseff.take_while (fun c -> c >= 'a' && c <= 'z') in
  both "take_while stops at the frame end" "abcdef"
    (fun () ->
      let a = Parseff.within 3 letters in
      (a, letters ())
    )
    (fun name -> check_ok name Alcotest.(pair string string) ("abc", "def"))

let test_within_utf8_boundary () =
  both "UTF-8 character across the frame end" "a\xC3\xA9"
    (fun () ->
      Parseff.within 2 (fun () ->
          let _ = Parseff.Utf8.any_char () in
          Parseff.Utf8.any_char ()
      )
    )
    (check_message "expected valid UTF-8, found '\\xC3'")

let test_within_utf8_take_while () =
  both "Utf8.take_while stops at the frame end" "\xC3\xA9\xC3\xA9"
    (fun () ->
      let a = Parseff.within 2 (fun () -> Parseff.Utf8.take_while always) in
      (a, Parseff.Utf8.take_while always)
    )
    (fun name ->
      check_ok name Alcotest.(pair string string) ("\xC3\xA9", "\xC3\xA9")
    )

let count_with_commit () =
  let n = ref 0 in
  while Parseff.peek_char () <> None do
    ignore (Parseff.any_char ());
    Parseff.commit ();
    incr n
  done;
  !n

let big_frame body =
  Parseff.or_
    (fun () ->
      let n = Parseff.within 1000 body in
      let _ = Parseff.char '!' in
      n
    )
    (fun () -> Parseff.fail "no frame")

let test_within_larger_than_window () =
  let input = String.make 1000 'x' ^ "!" in
  List.iter
    (fun chunk_size ->
      let name = Printf.sprintf "chunks of %d" chunk_size in
      check_ok name Alcotest.int 1000
        (Parseff.Source.parse ~backtrack_window:16
           (chunked_source ~chunk_size input) (fun () ->
             big_frame count_with_commit
         )
        );
      match
        Parseff.Source.parse ~backtrack_window:16
          (chunked_source ~chunk_size input) (fun () ->
            big_frame (fun () -> String.length (Parseff.take 1000))
        )
      with
      | Error { kind = Backtrack_window_exceeded _; _ } ->
          ()
      | _ ->
          Alcotest.failf "%s: take 1000 should exceed a window of 16" name
    )
    chunk_sizes

let bigstring_source ~chunk_size input =
  let pos = ref 0 in
  Parseff.Source.of_bigstring_chunks (fun () ->
      let n = min chunk_size (String.length input - !pos) in
      if n = 0 then
        None
      else begin
        let b = Bigarray.Array1.create Bigarray.char Bigarray.c_layout n in
        String.iteri (fun i c -> b.{i} <- c) (String.sub input !pos n);
        pos := !pos + n;
        Some (b, 0, n)
      end
  )

let test_within_bigstring () =
  List.iter
    (fun chunk_size ->
      check_ok
        (Printf.sprintf "chunks of %d" chunk_size)
        Alcotest.string "hello"
        (Parseff.Source.parse
           (bigstring_source ~chunk_size "\x00\x00\x05hello!")
           frame
        )
    )
    chunk_sizes

let fail_after_refill () =
  Parseff.within 5 (fun () ->
      let _ = Parseff.take 4 in
      Parseff.char 'z'
  )

let test_within_or_after_refill () =
  both "or_ tries q with the outer end" "abcdefghij"
    (fun () ->
      let s =
        Parseff.or_
          (fun () -> String.make 1 (fail_after_refill ()))
          (fun () -> Parseff.take_while always)
      in
      (s, Parseff.position ())
    )
    (fun name -> check_ok name Alcotest.(pair string int) ("abcdefghij", 10))

let test_within_capture_after_refill () =
  both "capture goes back with the outer end" "abcdefghij"
    (fun () ->
      let r = Parseff.capture fail_after_refill in
      (Result.is_error r, Parseff.take_while always)
    )
    (fun name -> check_ok name Alcotest.(pair bool string) (true, "abcdefghij"))

let test_within_capture_excerpt () =
  both "excerpt of an error caught inside the frame" "key=abcNEXT"
    (fun () ->
      let r =
        Parseff.within 7 (fun () ->
            let r =
              Parseff.capture (fun () ->
                  Parseff.literal "key=";
                  Parseff.literal "abcd";
                  "abcd"
              )
            in
            ignore (Parseff.take_while always);
            r
        )
      in
      let _ = Parseff.take_while always in
      match r with Ok _ -> "no error" | Error e -> Parseff.render_error e
    )
    (fun name -> function
      | Ok text ->
          let has_next =
            let n = String.length text in
            let rec at i =
              i + 4 <= n && (String.sub text i 4 = "NEXT" || at (i + 1))
            in
            at 0
          in
          Alcotest.(check bool)
            (name ^ ": no byte after the frame")
            false has_next
      | Error e ->
          Alcotest.failf "%s: %s" name (Parseff.error_message e)
    )

let test_within_fail_range () =
  both "fail inside the frame" "key=abcNEXT"
    (fun () ->
      Parseff.within 7 (fun () ->
          Parseff.literal "key=";
          Parseff.fail "bad value"
      )
    )
    (fun name -> function
      | Error ({ kind = Failed "bad value"; _ } as e) ->
          Alcotest.(check (pair int int))
            name (4, 4)
            (e.range.start, e.range.stop)
      | _ ->
          Alcotest.failf "%s: expected Failed" name
    )

let test_within_recover_sync_to_end () =
  let input = "abcdefXYZ" in
  let parser () =
    let v =
      Parseff.within 6 (fun () ->
          Parseff.recover
            ~sync:(fun () -> Parseff.skip_while always)
            (fun () ->
              Parseff.literal "abX";
              "abX"
            )
            (fun _ -> "hole")
      )
    in
    (v, Parseff.take_while always)
  in
  let run name result errors =
    check_ok name Alcotest.(pair string string) ("hole", "XYZ") result;
    Alcotest.(check int) (name ^ " errors") 1 (Parseff.Diagnostics.length errors)
  in
  let errors = Parseff.Diagnostics.create () in
  run "recover (string)" (Parseff.parse ~diagnostics:errors input parser) errors;
  List.iter
    (fun chunk_size ->
      let errors = Parseff.Diagnostics.create () in
      run
        (Printf.sprintf "recover (chunks of %d)" chunk_size)
        (Parseff.Source.parse ~diagnostics:errors
           (chunked_source ~chunk_size input)
           parser
        )
        errors
    )
    chunk_sizes

exception Read_failed

let raising_source ~raise_at input =
  let pos = ref 0 and raised = ref false in
  Parseff.Source.of_function (fun buf off len ->
      if !pos >= raise_at && not !raised then begin
        raised := true;
        raise Read_failed
      end;
      let n = min (min 1 len) (String.length input - !pos) in
      Bytes.blit_string input !pos buf off n;
      pos := !pos + n;
      n
  )

let test_within_read_raises () =
  let input = "abcdef!" in
  check_ok "caught inside the frame"
    Alcotest.(pair string string)
    ("cdef", "!")
    (Parseff.Source.parse (raising_source ~raise_at:3 input) (fun () ->
         let frame =
           Parseff.within 6 (fun () ->
               let _ = Parseff.take 2 in
               (try ignore (Parseff.take 2) with Read_failed -> ());
               Parseff.take_while always
           )
         in
         (frame, Parseff.take 1)
     )
    );
  let src = raising_source ~raise_at:3 input in
  ( match
      Parseff.Source.parse src (fun () ->
          Parseff.within 6 (fun () -> Parseff.take_while always)
      )
    with
  | _ ->
      Alcotest.fail "the read exception should leave Source.parse"
  | exception Read_failed ->
      ()
  );
  check_ok "the same source after the exception" Alcotest.string "abcdef!"
    (Parseff.Source.parse src (fun () -> Parseff.take_while always))

type _ Effect.t += Pause : unit Effect.t

let test_within_read_suspends () =
  let input = "\x00\x00\x05hello!" in
  let pos = ref 0 in
  let src =
    Parseff.Source.of_function (fun buf off len ->
        Effect.perform Pause;
        let n = min (min 1 len) (String.length input - !pos) in
        Bytes.blit_string input !pos buf off n;
        pos := !pos + n;
        n
    )
  in
  let other = ref 0 in
  let result =
    Effect.Deep.match_with
      (fun () -> Parseff.Source.parse src frame)
      ()
      {
        retc = Fun.id;
        exnc = raise;
        effc =
          (fun (type a) (e : a Effect.t) ->
            match e with
            | Pause ->
                Some
                  (fun (k : (a, _) Effect.Deep.continuation) ->
                    ( match Parseff.parse "\x00\x00\x02ok!" frame with
                    | Ok "ok" ->
                        incr other
                    | _ ->
                        Alcotest.fail "the parse run during the pause failed"
                    );
                    Effect.Deep.continue k ()
                  )
            | _ ->
                None
          );
      }
  in
  check_ok "suspended reads" Alcotest.string "hello" result;
  Alcotest.(check bool) "other parses ran" true (!other > 0)

let alpha c = c >= 'a' && c <= 'z'

let test_limit_and_farther_failures () =
  both "take_while after a farther failure" "aaaaa"
    (fun () ->
      ignore (Parseff.optional (fun () -> Parseff.literal "aaaaX"));
      Parseff.take_while ~at_most:2 alpha
    )
    (check_message "expected \"X\", found 'a'");
  both "take_while after a farther failure, with commit" "aaaaa"
    (fun () ->
      ignore (Parseff.optional (fun () -> Parseff.literal "aaaaX"));
      Parseff.or_
        (fun () ->
          Parseff.commit ();
          Parseff.take_while ~at_most:2 alpha
        )
        (fun () -> "other branch")
    )
    (fun name -> check_limit name ~limit:2 ~range:(0, 3));
  both "many over a farther failure" "aaaa"
    (fun () ->
      Parseff.many ~at_most:1 (fun () ->
          Parseff.or_
            (fun () ->
              Parseff.literal "aaX";
              "aaX"
            )
            (fun () ->
              Parseff.literal "a";
              "a"
            )
      )
    )
    (check_message "expected \"X\", found 'a'");
  both "many over a farther failure, with commit" "aaaa"
    (fun () ->
      Parseff.many ~at_most:1 (fun () ->
          Parseff.or_
            (fun () ->
              Parseff.literal "aaX";
              "aaX"
            )
            (fun () ->
              Parseff.literal "a";
              let a = "a" in
              Parseff.commit ();
              a
            )
      )
    )
    (fun name -> check_limit name ~limit:1 ~range:(1, 2))

let test_take_while_at_most () =
  both "at the limit" "aaaa;"
    (fun () -> Parseff.take_while ~at_most:4 (fun c -> c = 'a'))
    (fun name -> function
      | Ok _ ->
          Alcotest.failf "%s: consume `All should fail at ';'" name
      | Error e ->
          Alcotest.(check string)
            name "expected end of input, found ';'" (Parseff.error_message e)
    );
  both "over the limit" "aaaaa;"
    (fun () -> Parseff.take_while ~at_most:4 (fun c -> c = 'a'))
    (fun name r ->
      check_limit name ~limit:4 ~range:(0, 5) r;
      check_message "limit of 4 exceeded" name r
    );
  both "zero" "b"
    (fun () ->
      let s = Parseff.take_while ~at_most:0 (fun c -> c = 'a') in
      let _ = Parseff.char 'b' in
      s
    )
    (fun name -> check_ok name Alcotest.string "")

exception Leave_frame

let test_within_exception_restores_end () =
  both "an exception leaves the frame" "abcdef"
    (fun () ->
      let _ =
        try Parseff.within 2 (fun () -> raise Leave_frame)
        with Leave_frame -> ()
      in
      Parseff.take_while always
    )
    (fun name -> check_ok name Alcotest.string "abcdef")

let test_within_slices () =
  both "slices inside the frame" "abcdef"
    (fun () ->
      let a, b =
        Parseff.within 4 (fun () ->
            let a = Parseff.Slice.take 1 in
            (a, Parseff.Slice.take_while always)
        )
      in
      let _ = Parseff.take_while always in
      (Parseff.Slice.to_string a, Parseff.Slice.to_string b)
    )
    (fun name -> check_ok name Alcotest.(pair string string) ("a", "bcd"))

let test_within_advance_to_past_end () =
  let run name result =
    match result () with
    | _ ->
        Alcotest.failf "%s: advance_to past the frame end should raise" name
    | exception Invalid_argument _ ->
        ()
  in
  let parser () =
    let _, stop = Parseff.peek_with (fun () -> Parseff.take 5) in
    Parseff.within 3 (fun () -> Parseff.advance_to stop)
  in
  run "string" (fun () -> Parseff.parse "abcdef" parser);
  List.iter
    (fun chunk_size ->
      run (Printf.sprintf "chunks of %d" chunk_size) (fun () ->
          Parseff.Source.parse (chunked_source ~chunk_size "abcdef") parser
      )
    )
    chunk_sizes

let test_within_larger_than_window_unpinned () =
  let input = String.make 1000 'x' in
  List.iter
    (fun chunk_size ->
      check_ok
        (Printf.sprintf "chunks of %d" chunk_size)
        Alcotest.int 1000
        (Parseff.Source.parse ~backtrack_window:16
           (chunked_source ~chunk_size input) (fun () ->
             Parseff.within 1000 (fun () ->
                 let n = ref 0 in
                 while Parseff.peek_char () <> None do
                   let _ = Parseff.any_char () in
                   incr n
                 done;
                 !n
             )
         )
        )
    )
    chunk_sizes

(* U+3000 is a 3-byte whitespace character; the frame cuts it. *)
let test_within_cuts_utf8 () =
  List.iter
    (fun (what, payload) ->
      both what "\xE3\x80\x80!"
        (fun () -> Parseff.within 2 payload)
        (fun name -> function
          | Ok () ->
              Alcotest.failf "%s: read past the frame end" name
          | Error e ->
              Alcotest.(check (pair int string))
                name
                (0, "expected valid UTF-8")
                (e.range.start, cut_found (Parseff.error_message e))
        )
    )
    [
      ("Utf8.skip_whitespace", Parseff.Utf8.skip_whitespace);
      ( "Utf8.take_while",
        fun () -> ignore (Parseff.Utf8.take_while Parseff.Utf8.is_whitespace)
      );
    ]

(* Streaming found text can stop short, so only [parse] is checked. *)
let test_within_found_cut_char () =
  match
    Parseff.parse "\xE6\x80\x80" (fun () ->
        Parseff.within 2 (fun () -> Parseff.char 'b')
    )
  with
  | Ok _ ->
      Alcotest.fail "expected an error"
  | Error e ->
      Alcotest.(check (pair string int))
        "found text"
        ("expected 'b', found '\\xE6'", 1)
        (Parseff.error_message e, e.range.stop)

let test_within_recover_cut_char () =
  let parser () =
    Parseff.within 2 (fun () ->
        let _ =
          Parseff.recover
            ~sync:(fun () -> ())
            (fun () -> Parseff.char 'b')
            (fun _ -> '?')
        in
        let at = Parseff.position () in
        let _ = Parseff.take_while always in
        at
    )
  in
  let diagnostics = Parseff.Diagnostics.create () in
  check_ok "string" Alcotest.int 1
    (Parseff.parse ~consume:`Partial ~diagnostics "\xE6\x80\x80" parser);
  List.iter
    (fun chunk_size ->
      check_ok
        (Printf.sprintf "chunks of %d" chunk_size)
        Alcotest.int 1
        (Parseff.Source.parse ~consume:`Partial ~diagnostics
           (chunked_source ~chunk_size "\xE6\x80\x80")
           parser
        )
    )
    chunk_sizes

let test_within_keeps_outer_found_text () =
  let parser () =
    ignore (Parseff.optional (fun () -> Parseff.literal "abX"));
    Parseff.within 3 (fun () ->
        ignore (Parseff.char 'z');
        "w"
    )
  in
  let plain () =
    ignore (Parseff.optional (fun () -> Parseff.literal "abX"));
    ignore (Parseff.char 'z');
    "w"
  in
  let describe = function
    | Ok _ ->
        "ok"
    | Error (e : Parseff.error) ->
        Printf.sprintf "%s [%d,%d)" (Parseff.error_message e) e.range.start
          e.range.stop
  in
  Alcotest.(check string)
    "string"
    (describe (Parseff.parse "abcdef" plain))
    (describe (Parseff.parse "abcdef" parser));
  Alcotest.(check string)
    "stream"
    (describe
       (Parseff.Source.parse (chunked_source ~chunk_size:4096 "abcdef") plain)
    )
    (describe
       (Parseff.Source.parse (chunked_source ~chunk_size:4096 "abcdef") parser)
    )

let test_take_while_at_most_window () =
  let input = String.make 10_000 'a' in
  List.iter
    (fun chunk_size ->
      check_limit
        (Printf.sprintf "chunks of %d" chunk_size)
        ~limit:8 ~range:(0, 9)
        (Parseff.Source.parse ~backtrack_window:16
           (chunked_source ~chunk_size input) (fun () ->
             Parseff.take_while ~at_most:8 always
         )
        )
    )
    chunk_sizes

let test_take_while_at_most_not_below_window () =
  let input = String.make 100 'a' in
  let parser () = Parseff.take_while ~at_most:8 always in
  check_limit "string" ~limit:8 ~range:(0, 9) (Parseff.parse input parser);
  List.iter
    (fun chunk_size ->
      match
        Parseff.Source.parse ~backtrack_window:8
          (chunked_source ~chunk_size input)
          parser
      with
      | Error { kind = Backtrack_window_exceeded _; _ } ->
          ()
      | _ ->
          Alcotest.failf "chunks of %d: expected the window error first"
            chunk_size
    )
    chunk_sizes

let test_take_while_at_most_inside_within () =
  both "frame end before the limit" "aaaaaa"
    (fun () ->
      let a =
        Parseff.within 3 (fun () -> Parseff.take_while ~at_most:4 always)
      in
      (a, Parseff.take 3)
    )
    (fun name -> check_ok name Alcotest.(pair string string) ("aaa", "aaa"))

let test_take_while_at_most_negative () =
  Alcotest.check_raises "negative"
    (Invalid_argument
       "Parseff.take_while: at_most must be at least 0 and at least at_least"
    ) (fun () ->
      ignore
        (Parseff.parse "" (fun () -> Parseff.take_while ~at_most:(-1) always))
  )

let header () =
  let name = Parseff.take_while ~at_least:1 (fun c -> c >= 'a' && c <= 'z') in
  let _ = Parseff.char '\n' in
  name

let test_many_at_most () =
  both "at the limit" "a\nb\nc\n\n"
    (fun () ->
      let l = Parseff.many ~at_most:3 header in
      let _ = Parseff.char '\n' in
      l
    )
    (fun name -> check_ok name Alcotest.(list string) [ "a"; "b"; "c" ]);
  both "over the limit" "a\nb\nc\nd\n\n"
    (fun () ->
      let l = Parseff.many ~at_most:3 header in
      let _ = Parseff.char '\n' in
      l
    )
    (fun name -> check_limit name ~limit:3 ~range:(6, 8));
  both "at_least and at_most" "a\n\n"
    (fun () ->
      let l = Parseff.many ~at_least:2 ~at_most:3 header in
      let _ = Parseff.char '\n' in
      l
    )
    (check_message "expected at least 1 character, found '\\n'");
  Alcotest.check_raises "negative at_least"
    (Invalid_argument "Parseff.many: at_least must be at least 0") (fun () ->
      let _ =
        Parseff.parse "1" (fun () ->
            Parseff.many ~at_least:(-1) ~at_most:0 Parseff.digit
        )
      in
      ()
  );
  Alcotest.check_raises "at_most below at_least"
    (Invalid_argument
       "Parseff.many: at_most must be at least 0 and at least at_least"
    ) (fun () ->
      let _ =
        Parseff.parse "" (fun () -> Parseff.many ~at_least:2 ~at_most:1 header)
      in
      ()
  )

let test_limit_is_fatal () =
  both "or_ does not try the next branch" "aaaaa"
    (fun () ->
      Parseff.or_
        (fun () -> Parseff.take_while ~at_most:2 always)
        (fun () -> Parseff.take 5)
    )
    (check_message "limit of 2 exceeded");
  both "capture recovers" "aaaaa"
    (fun () ->
      match
        Parseff.capture (fun () -> Parseff.take_while ~at_most:2 always)
      with
      | Ok s ->
          s
      | Error _ ->
          Parseff.take 5
    )
    (fun name -> check_ok name Alcotest.string "aaaaa");
  let resumes name p =
    both
      (name ^ " in capture ~release resumes after the limit")
      "aaaaa"
      (fun () ->
        let _ = Parseff.capture ~release:true p in
        let pos = Parseff.position () in
        let _ = Parseff.take_while always in
        pos
      )
      (fun name -> check_ok name Alcotest.int 3)
  in
  resumes "take_while" (fun () -> ignore (Parseff.take_while ~at_most:2 always));
  resumes "skip_while" (fun () -> Parseff.skip_while ~at_most:2 always);
  resumes "take_until" (fun () -> ignore (Parseff.take_until ~at_most:2 ";"));
  resumes "skip_until" (fun () -> Parseff.skip_until ~at_most:2 ";");
  resumes "many" (fun () -> ignore (Parseff.many ~at_most:2 Parseff.any_char))

let test_uint24 () =
  both "BE" "\x01\x02\x03\xFF\xFF\xFF"
    (fun () ->
      let a = Parseff.BE.any_uint24 () in
      (a, Parseff.BE.any_uint24 ())
    )
    (fun name -> check_ok name Alcotest.(pair int int) (0x010203, 0xFFFFFF));
  both "LE" "\x01\x02\x03\x00\x00\x00"
    (fun () ->
      let a = Parseff.LE.any_uint24 () in
      (a, Parseff.LE.any_uint24 ())
    )
    (fun name -> check_ok name Alcotest.(pair int int) (0x030201, 0));
  both "truncated" "\x01\x02" Parseff.BE.any_uint24
    (check_message "expected 3 bytes, found only 2 (end of input)")

let describe = function
  | Ok s ->
      "ok " ^ s
  | Error (e : Parseff.error) ->
      Printf.sprintf "[%d,%d) %s" e.range.start e.range.stop
        (Parseff.error_message e)

let same_as name input ~with_frame ~without =
  Alcotest.(check string)
    (name ^ " (string)")
    (describe (Parseff.parse ~consume:`Partial input without))
    (describe (Parseff.parse ~consume:`Partial input with_frame));
  Alcotest.(check string)
    (name ^ " (stream)")
    (describe
       (Parseff.Source.parse ~consume:`Partial
          (chunked_source ~chunk_size:4096 input)
          without
       )
    )
    (describe
       (Parseff.Source.parse ~consume:`Partial
          (chunked_source ~chunk_size:4096 input)
          with_frame
       )
    )

let test_found_text_shared_with_outside () =
  let x_or_y frame () =
    Parseff.or_
      (fun () ->
        frame (fun () ->
            ignore (Parseff.take 2);
            String.make 1 (Parseff.char 'x')
        )
      )
      (fun () ->
        ignore (Parseff.take 2);
        String.make 1 (Parseff.char 'y')
      )
  in
  same_as "or_ after a frame" "abzz"
    ~with_frame:(x_or_y (Parseff.within 2))
    ~without:(x_or_y (fun p -> p ()));
  let help frame () =
    Parseff.or_
      (fun () ->
        frame (fun () ->
            Parseff.keyword "help";
            ""
        )
      )
      (fun () ->
        Parseff.keyword "help";
        ""
      )
  in
  same_as "keyword" "hello world"
    ~with_frame:(help (Parseff.within 2))
    ~without:(help (fun p -> p ()))

let is_a c = c = 'a'

let test_recovered_limit_leaves_no_trace () =
  let g lim () =
    ignore
      (Parseff.or_
         (fun () ->
           Parseff.literal "aaaX";
           "aaaX"
         )
         (fun () -> "")
      );
    ignore
      ( match
          Parseff.capture (fun () -> Parseff.take_while ?at_most:lim is_a)
        with
      | Ok s ->
          s
      | Error _ ->
          Parseff.take_while is_a
      );
    String.make 1 (Parseff.char 'c')
  in
  same_as "capture recovers from the limit" "aaab" ~with_frame:(g (Some 1))
    ~without:(g None);
  let h () =
    ignore
      (Parseff.or_
         (fun () ->
           Parseff.literal "aaaX";
           "aaaX"
         )
         (fun () -> "")
      );
    ignore (Parseff.capture (fun () -> Parseff.many ~at_most:1 Parseff.any_char));
    String.make 1 (Parseff.char 'c')
  in
  both "capture recovers from the limit" "aaab" h
    (check_message "expected \"X\", found 'b'")

let test_limit_through_look_ahead () =
  both "look_ahead with a farther failure" "aaab"
    (fun () ->
      ignore (Parseff.optional (fun () -> Parseff.literal "aaaX"));
      Parseff.look_ahead (fun () -> Parseff.take_while ~at_most:1 is_a)
    )
    (check_message "expected \"X\", found 'b'");
  both "look_ahead alone" "aaab"
    (fun () -> Parseff.look_ahead (fun () -> Parseff.take_while ~at_most:1 is_a))
    (fun name -> check_limit name ~limit:1 ~range:(0, 2))

let frame_words n =
  let input = String.concat " " (List.init n (fun _ -> "ab")) in
  let parser () =
    Parseff.within (String.length input) (fun () ->
        Parseff.many (fun () ->
            let w = Parseff.take_while ~at_least:1 alpha in
            ignore (Parseff.optional (fun () -> Parseff.char ' '));
            w
        )
    )
  in
  let before = Gc.allocated_bytes () in
  ( match Parseff.parse input parser with
  | Ok l ->
      Alcotest.(check int) "words" n (List.length l)
  | Error e ->
      Alcotest.fail (Parseff.error_message e)
  );
  Gc.allocated_bytes () -. before

let stepping_back ~stream n =
  let input = String.make n 'a' in
  let parser () =
    Parseff.within n (fun () ->
        ignore (Parseff.look_ahead (fun () -> Parseff.skip_while always));
        for i = n - 1 downto 0 do
          ignore
            (Parseff.look_ahead (fun () ->
                 Parseff.advance_to i;
                 Parseff.satisfy alpha
             )
            )
        done;
        Parseff.advance_to n
    )
  in
  let before = Gc.allocated_bytes () in
  ( match
      if stream then
        Parseff.Source.parse (chunked_source ~chunk_size:7 input) parser
      else
        Parseff.parse input parser
    with
  | Ok () ->
      ()
  | Error e ->
      Alcotest.fail (Parseff.error_message e)
  );
  Gc.allocated_bytes () -. before

let reads_in_frame ~window n =
  let input = String.make n 'a' in
  let parser () =
    Parseff.within n (fun () ->
        for _ = 1 to n do
          ignore (Parseff.satisfy alpha)
        done
    )
  in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  ( match
      Parseff.Source.parse ~backtrack_window:window
        (chunked_source ~chunk_size:1 input)
        parser
    with
  | Ok () ->
      ()
  | Error e ->
      Alcotest.fail (Parseff.error_message e)
  );
  Gc.allocated_bytes () -. before

let test_reads_in_frame_are_linear () =
  List.iter
    (fun (window, size) ->
      let small = reads_in_frame ~window size
      and large = reads_in_frame ~window (4 * size) in
      if large > 8. *. small then
        Alcotest.failf
          "a frame on reads of 1 byte with ~backtrack_window:%d allocated %.0f \
           bytes for %d bytes and %.0f for %d bytes, expected at most 8 times \
           more"
          window small size large (4 * size)
    )
    [ (4096, 1_000); (65536, 16_000) ]

let test_going_back_in_frame_is_linear () =
  List.iter
    (fun stream ->
      let small = stepping_back ~stream 4_000
      and large = stepping_back ~stream 16_000 in
      if large > 6. *. small then
        Alcotest.failf
          "%s: allocation grows faster than the input: %.0f bytes for 4000, \
           %.0f for 16000"
          ( if stream then
              "stream"
            else
              "string"
          )
          small large
    )
    [ false; true ]

let after_commit () =
  ignore (Parseff.take 40);
  Parseff.commit ();
  ignore (Parseff.take 10);
  let v =
    Parseff.or_
      (fun () ->
        ignore (Parseff.take 5);
        ignore (Parseff.satisfy alpha);
        ignore (Parseff.char '!');
        "left"
      )
      (fun () -> String.make 1 (Parseff.satisfy alpha))
  in
  Parseff.skip_while always;
  v

let test_commit_before_a_dropped_frame_start () =
  let input = String.make 100 'a' ^ "tail" in
  let parser () = Parseff.within 100 after_commit in
  check_ok "string" Alcotest.string "a"
    (Parseff.parse ~consume:`Partial input parser);
  List.iter
    (fun (window, chunk_size) ->
      let name = Printf.sprintf "window %d, reads of %d" window chunk_size in
      match
        Parseff.Source.parse ~consume:`Partial ~backtrack_window:window
          (chunked_source ~chunk_size input)
          parser
      with
      | r ->
          check_ok name Alcotest.string "a" r
      | exception exn ->
          Alcotest.failf "%s: %s" name (Printexc.to_string exn)
    )
    [ (64, 1); (64, 7); (65_536, 1); (65_536, 7) ]

let test_frame_is_linear () =
  let small = frame_words 2_000 and large = frame_words 8_000 in
  if large > 6. *. small then
    Alcotest.failf
      "allocation grows faster than the input: %.0f bytes for 2000, %.0f for \
       8000"
      small large

let limit_parser at_most () =
  Parseff.context "outer" (fun () ->
      Parseff.context "inner" (fun () -> Parseff.take_while ~at_most is_a)
  )

let check_limit_contexts name ~limit ~range = function
  | Error ({ Parseff.kind = Parseff.Limit_exceeded { limit = l }; _ } as e) ->
      Alcotest.(check (pair int (pair int int)))
        name (limit, range)
        (l, (e.range.start, e.range.stop));
      Alcotest.(check (list string))
        (name ^ " contexts") [ "outer"; "inner" ]
        (List.map (fun (c : Parseff.context) -> c.name) e.contexts)
  | Error e ->
      Alcotest.failf "%s: expected Limit_exceeded, got %s" name
        (Parseff.error_message e)
  | Ok _ ->
      Alcotest.failf "%s: expected Limit_exceeded, got Ok" name

let test_limit_with_a_parse_in_trace () =
  let inner = ref None in
  let trace = function
    | Parseff.Fail _ when !inner = None ->
        inner :=
          Some
            (Parseff.parse "bbbbbbbb" (fun () ->
                 Parseff.take_while ~at_most:3 (fun c -> c = 'b')
             )
            )
    | _ ->
        ()
  in
  check_limit_contexts "parse A" ~limit:1 ~range:(0, 2)
    (Parseff.parse ~trace "aaaa" (limit_parser 1));
  match !inner with
  | Some r ->
      check_limit "parse B" ~limit:3 ~range:(0, 4) r
  | None ->
      Alcotest.fail "the trace function did not run"

type _ Effect.t += Trace_pause : unit Effect.t

let test_limit_with_a_pause_in_trace () =
  let other = ref None in
  let trace = function
    | Parseff.Fail _ ->
        Effect.perform Trace_pause
    | _ ->
        ()
  in
  let result =
    Effect.Deep.match_with
      (fun () -> Parseff.parse ~trace "aaaa" (limit_parser 1))
      ()
      {
        retc = Fun.id;
        exnc = raise;
        effc =
          (fun (type a) (e : a Effect.t) ->
            match e with
            | Trace_pause ->
                Some
                  (fun (k : (a, _) Effect.Deep.continuation) ->
                    if !other = None then
                      other :=
                        Some
                          (Parseff.parse "bbbbbbbb" (fun () ->
                               Parseff.take_while ~at_most:3 (fun c -> c = 'b')
                           )
                          );
                    Effect.Deep.continue k ()
                  )
            | _ ->
                None
          );
      }
  in
  check_limit_contexts "parse A" ~limit:1 ~range:(0, 2) result;
  match !other with
  | Some r ->
      check_limit "parse B" ~limit:3 ~range:(0, 4) r
  | None ->
      Alcotest.fail "the pause did not run"

type _ Effect.t += Read_pause : unit Effect.t

let test_limit_with_a_pause_in_recover () =
  let input = "aaab" in
  let pos = ref 0 in
  let src =
    Parseff.Source.of_function (fun buf off len ->
        Effect.perform Read_pause;
        let n = min (min 1 len) (String.length input - !pos) in
        Bytes.blit_string input !pos buf off n;
        pos := !pos + n;
        n
    )
  in
  let errors = Parseff.Diagnostics.create () in
  let parser () =
    ignore (Parseff.optional (fun () -> Parseff.literal "aaaX"));
    Parseff.recover
      ~sync:(fun () -> Parseff.skip_while (fun _ -> true))
      (fun () -> Parseff.take_while ~at_most:1 is_a)
      (fun _ -> "hole")
  in
  let others = ref 0 in
  let result =
    Effect.Deep.match_with
      (fun () -> Parseff.Source.parse ~diagnostics:errors src parser)
      ()
      {
        retc = Fun.id;
        exnc = raise;
        effc =
          (fun (type a) (e : a Effect.t) ->
            match e with
            | Read_pause ->
                Some
                  (fun (k : (a, _) Effect.Deep.continuation) ->
                    ( match
                        Parseff.parse "bbbbbbbb" (fun () ->
                            Parseff.take_while ~at_most:3 (fun c -> c = 'b')
                        )
                      with
                    | Error _ ->
                        incr others
                    | Ok _ ->
                        Alcotest.fail "parse B should fail"
                    );
                    Effect.Deep.continue k ()
                  )
            | _ ->
                None
          );
      }
  in
  check_ok "recover" Alcotest.string "hole" result;
  Alcotest.(check bool) "parses ran during the reads" true (!others > 0);
  match Parseff.Diagnostics.to_list errors with
  | [ { value = { kind = Parseff.Limit_exceeded { limit }; _ }; _ } ] ->
      Alcotest.(check int) "recorded limit" 1 limit
  | l ->
      Alcotest.failf "expected one limit error, got %d errors" (List.length l)

let test_take_while_at_least_above_at_most () =
  Alcotest.check_raises "at_least above at_most"
    (Invalid_argument
       "Parseff.take_while: at_most must be at least 0 and at least at_least"
    ) (fun () ->
      ignore
        (Parseff.parse "aaa" (fun () ->
             Parseff.take_while ~at_least:3 ~at_most:2 is_a
         )
        )
  )

let chars k =
  List.init k (fun i () -> String.make 1 (Parseff.char (Char.chr (48 + i))))

let body k () =
  ignore (Parseff.take 2);
  Parseff.one_of (chars k)

let describe_error = function
  | Ok s ->
      "ok " ^ s
  | Error (e : Parseff.error) ->
      Printf.sprintf "[%d,%d) found %s" e.range.start e.range.stop
        ( match e.kind with
        | Expected { found = Text t; _ } ->
            "'" ^ t ^ "'"
        | Expected { found = End; _ } ->
            "end of input"
        | _ ->
            "other"
        )

let test_found_text_at_capacity () =
  List.iter
    (fun k ->
      let outside () =
        ignore (Parseff.take 2);
        String.make 1 (Parseff.char '0')
      in
      Alcotest.(check string)
        (Printf.sprintf "%d items, then an outside item" k)
        "[2,4) found 'zz'"
        (describe_error
           (Parseff.parse "abzz" (fun () ->
                Parseff.or_ (fun () -> Parseff.within 2 (body k)) outside
            )
           )
        );
      Alcotest.(check string)
        (Printf.sprintf "%d items, then a look_ahead with the same items" k)
        "[2,4) found 'zz'"
        (describe_error
           (Parseff.parse "abzz" (fun () ->
                Parseff.or_
                  (fun () -> Parseff.within 2 (body k))
                  (fun () -> Parseff.look_ahead (body k))
            )
           )
        );
      Alcotest.(check string)
        (Printf.sprintf "%d items, all in the frame" k)
        "[2,2) found end of input"
        (describe_error
           (Parseff.parse "abzz" (fun () -> Parseff.within 2 (body k)))
        )
    )
    [ 63; 64; 65; 70 ]

let () =
  Alcotest.run "Protocol"
    [
      ( "within",
        [
          Alcotest.test_case "frame" `Quick test_within_frame;
          Alcotest.test_case "end of input" `Quick test_within_end_of_input;
          Alcotest.test_case "bytes left" `Quick test_within_leftover;
          Alcotest.test_case "end of frame item" `Quick
            test_within_leftover_items;
          Alcotest.test_case "end_of_input in a frame" `Quick
            test_within_end_of_input_in_frame;
          Alcotest.test_case "read past the end" `Quick
            test_within_read_past_end;
          Alcotest.test_case "found text" `Quick test_within_found_stops_at_end;
          Alcotest.test_case "short input" `Quick test_within_short_input;
          Alcotest.test_case "nested" `Quick test_within_nested;
          Alcotest.test_case "negative" `Quick test_within_negative;
          Alcotest.test_case "backtrack" `Quick test_within_backtrack;
          Alcotest.test_case "take_while" `Quick test_within_take_while;
          Alcotest.test_case "UTF-8 boundary" `Quick test_within_utf8_boundary;
          Alcotest.test_case "Utf8.take_while" `Quick
            test_within_utf8_take_while;
          Alcotest.test_case "larger than the window" `Quick
            test_within_larger_than_window;
          Alcotest.test_case "bigstring source" `Quick test_within_bigstring;
          Alcotest.test_case "or_ after a refill" `Quick
            test_within_or_after_refill;
          Alcotest.test_case "capture after a refill" `Quick
            test_within_capture_after_refill;
          Alcotest.test_case "excerpt inside the frame" `Quick
            test_within_capture_excerpt;
          Alcotest.test_case "fail range" `Quick test_within_fail_range;
          Alcotest.test_case "recover with sync to the end" `Quick
            test_within_recover_sync_to_end;
          Alcotest.test_case "read raises" `Quick test_within_read_raises;
          Alcotest.test_case "read suspends" `Quick test_within_read_suspends;
          Alcotest.test_case "found text of a failure before the frame" `Quick
            test_within_keeps_outer_found_text;
          Alcotest.test_case "exception restores the end" `Quick
            test_within_exception_restores_end;
          Alcotest.test_case "slices" `Quick test_within_slices;
          Alcotest.test_case "advance_to past the end" `Quick
            test_within_advance_to_past_end;
          Alcotest.test_case "larger than the window, nothing pinned" `Quick
            test_within_larger_than_window_unpinned;
          Alcotest.test_case "UTF-8 character cut by the frame end" `Quick
            test_within_cuts_utf8;
          Alcotest.test_case "found text cut by the frame end" `Quick
            test_within_found_cut_char;
          Alcotest.test_case "recover skips a cut character" `Quick
            test_within_recover_cut_char;
        ]
      );
      ( "at_most",
        [
          Alcotest.test_case "take_while" `Quick test_take_while_at_most;
          Alcotest.test_case "take_while in a small window" `Quick
            test_take_while_at_most_window;
          Alcotest.test_case "take_while with at_most not below the window"
            `Quick test_take_while_at_most_not_below_window;
          Alcotest.test_case "take_while inside within" `Quick
            test_take_while_at_most_inside_within;
          Alcotest.test_case "take_while negative" `Quick
            test_take_while_at_most_negative;
          Alcotest.test_case "many" `Quick test_many_at_most;
          Alcotest.test_case "fatal" `Quick test_limit_is_fatal;
          Alcotest.test_case "limit and farther failures" `Quick
            test_limit_and_farther_failures;
        ]
      );
      ("uint24", [ Alcotest.test_case "BE and LE" `Quick test_uint24 ]);
      ( "review 2",
        [
          Alcotest.test_case "found text shared with a failure outside" `Quick
            test_found_text_shared_with_outside;
          Alcotest.test_case "a recovered limit leaves no trace" `Quick
            test_recovered_limit_leaves_no_trace;
          Alcotest.test_case "limit through look_ahead" `Quick
            test_limit_through_look_ahead;
          Alcotest.test_case "found text at 64 items and more" `Quick
            test_found_text_at_capacity;
          Alcotest.test_case "a frame is linear" `Quick test_frame_is_linear;
          Alcotest.test_case "reads in a frame are linear" `Quick
            test_reads_in_frame_are_linear;
          Alcotest.test_case "going back in a frame is linear" `Quick
            test_going_back_in_frame_is_linear;
          Alcotest.test_case "commit before a dropped frame start" `Quick
            test_commit_before_a_dropped_frame_start;
          Alcotest.test_case "take_while at_least above at_most" `Quick
            test_take_while_at_least_above_at_most;
          Alcotest.test_case "limit with a parse in the trace function" `Quick
            test_limit_with_a_parse_in_trace;
          Alcotest.test_case "limit with a pause in the trace function" `Quick
            test_limit_with_a_pause_in_trace;
          Alcotest.test_case "limit with a pause in a read of recover" `Quick
            test_limit_with_a_pause_in_recover;
        ]
      );
    ]
