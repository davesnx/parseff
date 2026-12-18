exception Boom

(* Run the predicate scan, or its [_in] version when [set] is given, so a test
   can compare the two on the same class. *)
let take_while_opt ?at_least ?at_most ?label ?set pred =
  match set with
  | None ->
      Parseff.take_while ?at_least ?at_most ?label pred
  | Some set ->
      Parseff.take_while_in ?at_least ?at_most ?label set

let iter_take_while_opt ?at_most ?set pred f =
  match set with
  | None ->
      Parseff.Iter.take_while ?at_most pred f
  | Some set ->
      Parseff.Iter.take_while_in ?at_most set f

let generated ?(chunk = 7) next =
  let pending = ref "" and at = ref 0 and ended = ref false in
  Parseff.Source.of_function ?initial_buffer_size:Buffer_size_env.buffer_size
    (fun b o len ->
      while !at = String.length !pending && not !ended do
        ( match next () with
        | Some s ->
            pending := s
        | None ->
            ended := true;
            pending := ""
        );
        at := 0
      done;
      let n = min (min chunk len) (String.length !pending - !at) in
      Bytes.blit_string !pending !at b o n;
      at := !at + n;
      n
  )

let array_source count =
  let i = ref (-1) in
  generated (fun () ->
      let k = !i in
      incr i;
      if k < 0 then
        Some "["
      else if k < count then
        Some
          ( if k = 0 then
              "1234"
            else
              ",1234"
          )
      else if k = count then
        Some "]"
      else
        None
  )

let body_source ~prefix ~len ~suffix =
  let sent = ref (-1) in
  generated ~chunk:13 (fun () ->
      let k = !sent in
      incr sent;
      if k < 0 then
        Some prefix
      else if k * 10 < len then
        Some
          (String.init
             (min 10 (len - (k * 10)))
             (fun j -> Char.chr (97 + ((k + j) mod 26)))
          )
      else if k * 10 >= len && k * 10 < len + 10 then
        Some suffix
      else
        None
  )

let expected_body len =
  String.init len (fun i -> Char.chr (97 + (((i / 10) + (i mod 10)) mod 26)))

let digits () =
  Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9') ~label:"digit"

let number () = int_of_string (digits ())

let array_of elements () =
  let _ = Parseff.char '[' in
  elements ();
  let _ = Parseff.char ']' in
  ()

let comma () = Parseff.char ','
let value elements () =
  Parseff.or_ (array_of elements) (fun () -> ignore (number ()))

let show = function
  | Ok _ ->
      "ok"
  | Error e ->
      Printf.sprintf "error %d %s" e.Parseff.range.start
        (Parseff.error_message e)

let window_exceeded = function
  | Error { Parseff.kind = Backtrack_window_exceeded _; _ } ->
      true
  | _ ->
      false

let test_iter_many_values () =
  let got = ref [] in
  let r =
    Parseff.parse "1 22 333 " (fun () ->
        Parseff.Iter.many
          (fun () ->
            let n = number () in
            let _ = Parseff.char ' ' in
            n
          )
          (fun n -> got := n :: !got)
    )
  in
  Alcotest.(check string) "result" "ok" (show r);
  Alcotest.(check (list int)) "values" [ 1; 22; 333 ] (List.rev !got)

let same_as_list ~name iter list cases =
  List.iter
    (fun input ->
      let got = ref [] in
      let r_iter =
        Parseff.parse input (fun () -> iter (fun v -> got := v :: !got))
      in
      let r_list = Parseff.parse input list in
      let expected = match r_list with Ok l -> l | Error _ -> [] in
      Alcotest.(check string)
        (name ^ " result on " ^ input)
        (show r_list) (show r_iter);
      Alcotest.(check (list string))
        (name ^ " values on " ^ input)
        (match r_list with Ok _ -> expected | Error _ -> List.rev !got)
        (List.rev !got)
    )
    cases

let test_same_as_many () =
  let element () =
    let d = Parseff.take_while (fun c -> c >= '0' && c <= '9') in
    let _ = Parseff.char ';' in
    d
  in
  let cases = [ ""; "1;"; "1;22;"; "1;2"; ";;"; "x" ] in
  List.iter
    (fun at_least ->
      same_as_list
        ~name:(Printf.sprintf "at_least %d" at_least)
        (fun f -> Parseff.Iter.many ~at_least element f)
        (fun () -> Parseff.many ~at_least element)
        cases
    )
    [ 0; 1; 2 ]

let test_same_as_sep_by () =
  let cases = [ ""; "1"; "1,22"; "1,22,"; "1,,2"; ","; "x" ] in
  List.iter
    (fun at_least ->
      same_as_list
        ~name:(Printf.sprintf "at_least %d" at_least)
        (fun f -> Parseff.Iter.sep_by ~at_least digits comma f)
        (fun () -> Parseff.sep_by ~at_least digits comma)
        cases
    )
    [ 0; 1; 2 ]

let count = 20_000

let test_array_in_small_window () =
  let n = ref 0 in
  let r =
    Parseff.Source.parse ~backtrack_window:64 (array_source count)
      (value (fun () -> Parseff.Iter.sep_by number comma (fun _ -> incr n)))
  in
  Alcotest.(check string) "result" "ok" (show r);
  Alcotest.(check int) "elements" count !n

let test_many_fails_in_small_window () =
  let r =
    Parseff.Source.parse ~backtrack_window:64 (array_source count)
      (value (fun () -> ignore (Parseff.sep_by number comma)))
  in
  Alcotest.(check bool) "window exceeded" true (window_exceeded r)

let live_words () =
  Gc.full_major ();
  (Gc.stat ()).Gc.live_words

let live_after elements =
  let at = ref 0 in
  let n = ref 0 in
  let r =
    Parseff.Source.parse ~backtrack_window:4096 (array_source elements)
      (value (fun () ->
           Parseff.Iter.sep_by number comma (fun _ ->
               incr n;
               if !n = elements then at := live_words ()
           )
       )
      )
  in
  Alcotest.(check string) "result" "ok" (show r);
  !at

let test_memory_bounded () =
  let small = live_after 1_000 and large = live_after 100_000 in
  Alcotest.(check bool)
    (Printf.sprintf "live words %d after 1000 elements, %d after 100000" small
       large
    )
    true
    (large - small < 2_000)

let in_or p () = Parseff.or_ p (fun () -> ())

let in_released_capture p () =
  ignore (Parseff.capture ~release:true (fun () -> Parseff.or_ p (fun () -> ())))

let live_with_ref wrap elements =
  let r = Parseff.Ref.create 0 in
  let at = ref 0 and n = ref 0 in
  let result =
    Parseff.Source.parse ~backtrack_window:64
      (Parseff.Source.of_seq (Seq.init elements (fun _ -> "a")))
      (wrap (fun () ->
           Parseff.Iter.many
             (fun () ->
               let c = Parseff.any_char () in
               Parseff.Ref.set r (Parseff.Ref.get r + 1);
               c
             )
             (fun _ ->
               incr n;
               if !n = elements then at := live_words ()
             )
       )
      )
  in
  Alcotest.(check string) "result" "ok" (show result);
  Alcotest.(check int) "ref" elements (Parseff.Ref.get r);
  !at

let test_memory_bounded_with_ref wrap () =
  let small = live_with_ref wrap 10_000
  and large = live_with_ref wrap 200_000 in
  Alcotest.(check bool)
    (Printf.sprintf "live words %d after 10000 elements, %d after 200000" small
       large
    )
    true
    (large - small < 2_000)

let counted r () =
  let c = Parseff.char 'a' in
  Parseff.Ref.set r (Parseff.Ref.get r + 1);
  let _ = Parseff.char ';' in
  c

let test_ref_undone_in_element () =
  let r = Parseff.Ref.create 0 in
  let got = ref 0 in
  let result =
    Parseff.parse ~consume:`Partial "a;a;ab" (fun () ->
        Parseff.or_
          (fun () -> Parseff.Iter.many (counted r) (fun _ -> incr got))
          (fun () -> ())
    )
  in
  Alcotest.(check string) "result" "ok" (show result);
  Alcotest.(check int) "values" 2 !got;
  Alcotest.(check int) "write of the failed element undone" 2 (Parseff.Ref.get r)

let test_ref_undone_by_released_capture () =
  let r = Parseff.Ref.create 0 in
  let result =
    Parseff.parse ~consume:`Partial "a;a;x" (fun () ->
        let c =
          Parseff.capture ~release:true (fun () ->
              Parseff.Iter.many (counted r) ignore;
              Parseff.Ref.set r 100;
              Parseff.char '!'
          )
        in
        (Result.is_ok c, Parseff.position ())
    )
  in
  Alcotest.(check (result (pair bool int) string))
    "rewound to after the last value"
    (Ok (false, 4))
    (Result.map_error Parseff.error_message result);
  Alcotest.(check int) "write after the last value undone" 2 (Parseff.Ref.get r)

let test_recognize_pins () =
  let got = ref 0 in
  let result =
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"" ~len:1000 ~suffix:"") (fun () ->
        ignore
          (Parseff.recognize (fun () ->
               Parseff.Iter.take 1000 (fun s ->
                   got := !got + Parseff.Slice.length s
               )
           )
          )
    )
  in
  Alcotest.(check bool) "window exceeded" true (window_exceeded result);
  Alcotest.(check bool)
    "bytes given before the error" true
    (!got > 0 && !got <= 64)

let test_with_range_does_not_pin () =
  let got = ref 0 in
  let result =
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"" ~len:1000 ~suffix:"") (fun () ->
        ignore
          (Parseff.with_range (fun () ->
               Parseff.Iter.take 1000 (fun s ->
                   got := !got + Parseff.Slice.length s
               )
           )
          )
    )
  in
  Alcotest.(check string) "result" "ok" (show result);
  Alcotest.(check int) "bytes" 1000 !got

let test_zero_width_value () =
  let got = ref [] in
  let result =
    Parseff.parse ~consume:`Partial "x" (fun () ->
        Parseff.many (fun () ->
            Parseff.Iter.sep_by
              (fun () -> Parseff.take_while (fun c -> c = '1'))
              comma
              (fun v -> got := v :: !got)
        )
    )
  in
  Alcotest.(check (result int string))
    "the outer many drops the element" (Ok 0)
    (Result.map List.length (Result.map_error Parseff.error_message result));
  Alcotest.(check (list string)) "the value was given" [ "" ] !got

let body_len = 100_000

let test_iter_take_pieces () =
  let out = Buffer.create body_len in
  let largest = ref 0 in
  let r =
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"len:" ~len:body_len ~suffix:"!") (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.literal "len:";
            Parseff.Iter.take body_len (fun piece ->
                largest := max !largest (Parseff.Slice.length piece);
                Buffer.add_string out (Parseff.Slice.to_string piece)
            );
            Parseff.char '!'
          )
          (fun () -> Parseff.char '?')
    )
  in
  Alcotest.(check string) "result" "ok" (show r);
  Alcotest.(check bool) "pieces fit the window" true (!largest <= 64);
  Alcotest.(check bool)
    "pieces joined" true
    (Buffer.contents out = expected_body body_len)

let test_take_fails_in_small_window () =
  let r =
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"len:" ~len:body_len ~suffix:"!") (fun () ->
        Parseff.literal "len:";
        ignore (Parseff.take body_len)
    )
  in
  Alcotest.(check bool) "window exceeded" true (window_exceeded r)

let test_iter_take_while_pieces () =
  let out = Buffer.create body_len in
  let r =
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"" ~len:body_len ~suffix:"0") (fun () ->
        Parseff.Iter.take_while
          (fun c -> c >= 'a' && c <= 'z')
          (fun piece -> Buffer.add_string out (Parseff.Slice.to_string piece));
        Parseff.char '0'
    )
  in
  Alcotest.(check string) "result" "ok" (show r);
  Alcotest.(check bool)
    "pieces joined" true
    (Buffer.contents out = expected_body body_len)

let test_iter_take_while_set_in_or () =
  let letters = Parseff.Charset.of_predicate (fun c -> c >= 'a' && c <= 'z') in
  let out = Buffer.create body_len in
  let largest = ref 0 in
  let r =
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"" ~len:body_len ~suffix:"0") (fun () ->
        Parseff.or_
          (fun () ->
            Parseff.Iter.take_while_in letters (fun piece ->
                largest := max !largest (Parseff.Slice.length piece);
                Buffer.add_string out (Parseff.Slice.to_string piece)
            );
            Parseff.char '0'
          )
          (fun () -> Parseff.char '?')
    )
  in
  Alcotest.(check string) "result" "ok" (show r);
  Alcotest.(check bool) "pieces fit the window" true (!largest <= 64);
  Alcotest.(check bool)
    "pieces joined" true
    (Buffer.contents out = expected_body body_len)

(* Iter.take_while ~at_most agrees with Parseff.take_while ~at_most on the
   result, the error and the bytes, whatever the chunk size, through parse,
   Source and Push. The bytes before a limit failure reach f. *)
let is_letter c = c >= 'a' && c <= 'z'
let letters = Parseff.Charset.of_predicate is_letter

let outcome = function
  | Ok pos ->
      Printf.sprintf "ok %d" pos
  | Error (e : Parseff.error) ->
      Printf.sprintf "error %d-%d %s" e.range.start e.range.stop
        (Parseff.error_message e)

let chunked input chunk =
  let at = ref 0 in
  Parseff.Source.of_function (fun b o len ->
      let n = min (min chunk len) (String.length input - !at) in
      Bytes.blit_string input !at b o n;
      at := !at + n;
      n
  )

let pushed input chunk p =
  let t = Parseff.Push.parse p in
  let rec go at =
    if at >= String.length input then
      Result.map fst (Parseff.Push.finish t)
    else
      let n = min chunk (String.length input - at) in
      match Parseff.Push.feed t (String.sub input at n) with
      | Parseff.Push.Await ->
          go (at + n)
      | Done r ->
          Result.map fst r
  in
  go 0

let test_take_while_at_most () =
  let inputs =
    [ ""; "!"; "abc"; "abc!"; "abcd"; "abcd!"; "abcde!"; "abcdefghij" ]
  in
  List.iter
    (fun input ->
      List.iter
        (fun at_most ->
          List.iter
            (fun set ->
              let tail () =
                Parseff.skip_while (fun c -> c = '!');
                Parseff.position ()
              in
              let expected_bytes = ref "" in
              let reference =
                Parseff.parse input (fun () ->
                    expected_bytes := take_while_opt ~at_most ?set is_letter;
                    tail ()
                )
              in
              let expected_bytes =
                match reference with
                | Ok _ ->
                    !expected_bytes
                | Error _ ->
                    String.sub input 0 at_most
              in
              let iter () =
                let b = Buffer.create 16 in
                let p () =
                  iter_take_while_opt ~at_most ?set is_letter (fun s ->
                      Buffer.add_string b (Parseff.Slice.to_string s)
                  );
                  tail ()
                in
                (b, p)
              in
              let check what run =
                let b, p = iter () in
                let r = run p in
                let what =
                  Printf.sprintf "%S ~at_most:%d%s %s" input at_most
                    ( if set = None then
                        ""
                      else
                        " _in"
                    )
                    what
                in
                Alcotest.(check string) what (outcome reference) (outcome r);
                Alcotest.(check string)
                  (what ^ ": bytes") expected_bytes (Buffer.contents b)
              in
              check "parse" (Parseff.parse input);
              List.iter
                (fun chunk ->
                  check
                    (Printf.sprintf "Source, chunks of %d" chunk)
                    (Parseff.Source.parse ~backtrack_window:2
                       (chunked input chunk)
                    );
                  check
                    (Printf.sprintf "Push, chunks of %d" chunk)
                    (pushed input chunk)
                )
                [ 1; 2; 3; 64 ]
            )
            [ None; Some letters ]
        )
        [ 0; 1; 3; 4; 5 ]
    )
    inputs;
  Alcotest.check_raises "negative ~at_most"
    (Invalid_argument
       "Parseff.Iter.take_while: at_most must be at least 0 and at least \
        at_least"
    ) (fun () ->
      let _ =
        Parseff.parse "a" (fun () ->
            Parseff.Iter.take_while ~at_most:(-1) is_letter ignore
        )
      in
      ()
  );
  Alcotest.check_raises "negative ~at_most, take_while_in"
    (Invalid_argument
       "Parseff.Iter.take_while_in: at_most must be at least 0 and at least \
        at_least"
    ) (fun () ->
      let _ =
        Parseff.parse "a" (fun () ->
            Parseff.Iter.take_while_in ~at_most:(-1) letters ignore
        )
      in
      ()
  )

let test_take_while_at_most_past_window () =
  let total = ref 0 in
  let run at_most =
    total := 0;
    Parseff.Source.parse ~backtrack_window:64
      (body_source ~prefix:"" ~len:body_len ~suffix:"0") (fun () ->
        Parseff.Iter.take_while_in ~at_most letters (fun s ->
            total := !total + Parseff.Slice.length s
        );
        Parseff.char '0'
    )
  in
  Alcotest.(check string) "at the limit" "ok" (show (run body_len));
  Alcotest.(check int) "bytes at the limit" body_len !total;
  ( match run (body_len - 1) with
  | Error { kind = Parseff.Limit_exceeded { limit }; range; _ } ->
      Alcotest.(check int) "limit" (body_len - 1) limit;
      Alcotest.(check (pair int int))
        "range" (0, body_len) (range.start, range.stop)
  | r ->
      Alcotest.failf "expected Limit_exceeded, got %s" (show r)
  );
  Alcotest.(check int) "bytes before the failure" (body_len - 1) !total;
  Alcotest.(check string)
    "fatal in or_" "error 0 limit of 3 exceeded"
    (show
       (Parseff.parse "abcd" (fun () ->
            Parseff.or_
              (fun () -> Parseff.Iter.take_while ~at_most:3 is_letter ignore)
              (fun () -> ignore (Parseff.take_while (fun _ -> true)))
        )
       )
    )

let pieces_of run input =
  let got = ref [] in
  let r =
    Parseff.parse ~consume:`Partial input (fun () ->
        run (fun s -> got := Parseff.Slice.to_string s :: !got)
    )
  in
  (show r, List.rev !got)

let test_iter_take_string () =
  Alcotest.(check (pair string (list string)))
    "one piece" ("ok", [ "abc" ])
    (pieces_of (Parseff.Iter.take 3) "abcd");
  Alcotest.(check (pair string (list string)))
    "zero bytes" ("ok", [])
    (pieces_of (Parseff.Iter.take 0) "abcd");
  Alcotest.(check (pair string (list string)))
    "negative"
    ("error 0 expected non-negative length, found -1", [])
    (pieces_of (Parseff.Iter.take (-1)) "abcd");
  Alcotest.(check (pair string (list string)))
    "short input"
    ("error 4 expected 2 bytes, found end of input", [ "abcd" ])
    (pieces_of (Parseff.Iter.take 6) "abcd");
  Alcotest.(check (pair string (list string)))
    "while, no match" ("ok", [])
    (pieces_of (Parseff.Iter.take_while (fun c -> c = 'x')) "abcd");
  let ab = Parseff.Charset.of_predicate (fun c -> c = 'a' || c = 'b') in
  Alcotest.(check (pair string (list string)))
    "while_in" ("ok", [ "ab" ])
    (pieces_of (Parseff.Iter.take_while_in ab) "abcd");
  Alcotest.(check (pair string (list string)))
    "while_in, to the end" ("ok", [ "abab" ])
    (pieces_of (Parseff.Iter.take_while_in ab) "abab")

let test_inside_or_seals () =
  let got = ref 0 in
  let right = ref false in
  let r =
    Parseff.parse "[1,2,x" (fun () ->
        Parseff.or_
          (fun () ->
            let _ = Parseff.char '[' in
            Parseff.Iter.sep_by number comma (fun _ -> incr got);
            ignore (Parseff.char ']')
          )
          (fun () ->
            right := true;
            Parseff.literal "[1,2,x"
          )
    )
  in
  Alcotest.(check string) "result" "error 5 expected digit, found 'x'" (show r);
  Alcotest.(check int) "values" 2 !got;
  Alcotest.(check bool) "right branch not tried" false !right

let test_inside_optional_seals () =
  let got = ref 0 in
  let r =
    Parseff.parse "1;2;x" (fun () ->
        ignore
          (Parseff.optional (fun () ->
               Parseff.Iter.many
                 (fun () ->
                   let n = number () in
                   let _ = Parseff.char ';' in
                   n
                 )
                 (fun _ -> incr got);
               ignore (Parseff.char '!')
           )
          );
        ignore (Parseff.take_while (fun _ -> true))
    )
  in
  Alcotest.(check string)
    "result" "error 4 expected digit or '!', found 'x'" (show r);
  Alcotest.(check int) "values" 2 !got

let test_emit_after_recovery () =
  let d = Parseff.Diagnostics.create () in
  let emitted = ref 0 in
  let result =
    Parseff.parse ~diagnostics:d "xa" (fun () ->
        Parseff.many (fun () ->
            Parseff.recover ~sync:ignore
              (fun () -> Parseff.fail "missing prefix")
              (fun _ -> ());
            Parseff.Iter.take 1 (fun _ -> incr emitted);
            Parseff.fail "after output"
        )
    )
  in
  Alcotest.(check string) "failure" "error 2 after output" (show result);
  Alcotest.(check int) "emitted once" 1 !emitted;
  Alcotest.(check int) "recovery retained" 1 (Parseff.Diagnostics.length d)

let raises_invalid name run =
  match run () with
  | _ ->
      Alcotest.failf "%s: no Invalid_argument" name
  | exception Invalid_argument _ ->
      ()

let elements f () = Parseff.Iter.sep_by number comma f

let test_zero_width_effects_kept () =
  let d = Parseff.Diagnostics.create () in
  let z = Parseff.Ref.create 0 in
  let result =
    Parseff.parse ~diagnostics:d "" (fun () ->
        let _ =
          Parseff.many (fun () ->
              Parseff.Ref.set z 7;
              Parseff.warn (Warning.W "w");
              Parseff.Iter.sep_by
                (fun () -> Parseff.take_while (fun c -> c = 'a'))
                comma ignore
          )
        in
        (Parseff.Ref.get z, Parseff.Diagnostics.length d)
    )
  in
  Alcotest.(check (result (pair int int) string))
    "Ref change and diagnostic before the value are kept"
    (Ok (7, 1))
    (Result.map_error Parseff.error_message result)

let message_of run =
  match run () with _ -> "no exception" | exception e -> Printexc.to_string e

let contains text needle =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length text && (String.sub text i n = needle || go (i + 1))
  in
  go 0

let test_ref_set_in_callback () =
  let x = Parseff.Ref.create 0 in
  let msg =
    message_of (fun () ->
        Parseff.parse "1,2" (fun () ->
            Parseff.Ref.set x 1;
            Parseff.Iter.sep_by digits comma (fun _ -> Parseff.Ref.set x 5)
        )
    )
  in
  Alcotest.(check bool)
    ("says the call is outside the parse: " ^ msg)
    true (contains msg "outside")

let test_ref_in_callback_unowned () =
  let x = Parseff.Ref.create 0 in
  let seen = ref [] in
  let result =
    Parseff.parse "1,2" (fun () ->
        Parseff.Iter.sep_by digits comma (fun _ ->
            seen := Parseff.Ref.get x :: !seen;
            Parseff.Ref.set x (Parseff.Ref.get x + 1)
        );
        Parseff.Ref.get x
    )
  in
  Alcotest.(check (result int string))
    "value" (Ok 2)
    (Result.map_error Parseff.error_message result);
  Alcotest.(check (list int)) "Ref.get in f" [ 1; 0 ] !seen

let test_warn_in_callback () =
  let d = Parseff.Diagnostics.create () in
  let msg =
    message_of (fun () ->
        Parseff.parse ~diagnostics:d "1" (fun () ->
            Parseff.Iter.take 1 (fun _ -> Parseff.warn (Warning.W "w"))
        )
    )
  in
  Alcotest.(check bool)
    ("names the Iter functions: " ^ msg)
    true (contains msg "Iter")

let test_recover_raises_with_collector () =
  let errs = Parseff.Diagnostics.create () in
  let got = ref 0 in
  let items () =
    Parseff.Iter.many
      (fun () ->
        let d = digits () in
        let _ = Parseff.char ';' in
        d
      )
      (fun _ -> incr got)
  in
  let in_recover () =
    Parseff.recover ~sync:ignore
      (fun () ->
        items ();
        "ok"
      )
      (fun _ -> "hole")
  in
  let in_list () =
    String.concat ","
      (Parseff.list
         ~sep:(fun () -> ignore (comma ()))
         ~close:(fun () -> false)
         ~sync:ignore
         (fun () ->
           items ();
           "ok"
         )
         (fun _ -> "hole")
      )
  in
  List.iter
    (fun (name, p) ->
      got := 0;
      Alcotest.(check (result string string))
        (name ^ " without the collector")
        (Ok "ok")
        (Result.map_error Parseff.error_message (Parseff.parse "1;2;" p));
      Alcotest.(check int) (name ^ " values") 2 !got;
      raises_invalid (name ^ " with the collector") (fun () ->
          Parseff.parse ~diagnostics:errs "1;2;" p
      )
    )
    [ ("recover", in_recover); ("list ~sep", in_list) ]

let test_barriers_raise () =
  let d = Parseff.Diagnostics.create () in
  let ignore_value _ = () in
  List.iter
    (fun (name, wrap) ->
      raises_invalid name (fun () ->
          Parseff.parse ~diagnostics:d ~consume:`Partial "1,2" (fun () ->
              wrap (elements ignore_value)
          )
      )
    )
    [
      ("look_ahead", fun p -> Parseff.look_ahead p);
      ("peek_with", fun p -> ignore (Parseff.peek_with p));
      ("capture", fun p -> ignore (Parseff.capture p));
      ("recover", fun p -> Parseff.recover ~sync:ignore p ignore);
      ( "Iter.take in look_ahead",
        fun _ -> Parseff.look_ahead (fun () -> Parseff.Iter.take 1 ignore_value)
      );
      ( "Iter.take 0 in look_ahead",
        fun _ -> Parseff.look_ahead (fun () -> Parseff.Iter.take 0 ignore_value)
      );
    ]

let test_take_while_in_barrier () =
  Alcotest.check_raises "Iter.take_while_in in look_ahead"
    (Invalid_argument
       "Parseff.Iter.take_while_in: called inside look_ahead, peek_with, an \
        operator lookup of precedence, capture without ~release:true, require \
        that can recover, or recover or list without ~release:true that can \
        recover, which can rewind before a value that it gives out"
    ) (fun () ->
      let _ =
        Parseff.parse ~consume:`Partial "ab" (fun () ->
            Parseff.look_ahead (fun () ->
                Parseff.Iter.take_while_in letters (fun _ -> ())
            )
        )
      in
      ()
  )

let test_released_capture () =
  let got = ref 0 in
  let r =
    Parseff.parse ~consume:`Partial "1,2,x" (fun () ->
        let r =
          Parseff.capture ~release:true (fun () ->
              Parseff.Iter.sep_by number comma (fun _ -> incr got);
              Parseff.char ';'
          )
        in
        (Result.is_ok r, Parseff.position ())
    )
  in
  Alcotest.(check (result (pair bool int) string))
    "captured, rewound to after the last value"
    (Ok (false, 3))
    (Result.map_error Parseff.error_message r);
  Alcotest.(check int) "values" 2 !got

let test_released_recover () =
  let d = Parseff.Diagnostics.create () in
  let got = ref 0 in
  let r =
    Parseff.parse ~diagnostics:d "1,2,x" (fun () ->
        Parseff.recover ~release:true
          ~sync:(fun () -> ignore (Parseff.take_while (fun _ -> true)))
          (fun () ->
            Parseff.Iter.sep_by number comma (fun _ -> incr got);
            ignore (Parseff.char ';')
          )
          ignore
    )
  in
  Alcotest.(check string) "result" "ok" (show r);
  Alcotest.(check int) "values" 2 !got;
  Alcotest.(check int) "errors" 1 (Parseff.Diagnostics.length d)

let test_callback_raises () =
  let calls = ref 0 in
  ( match
      Parseff.Source.parse ~backtrack_window:64 (array_source 100)
        (value (fun () ->
             Parseff.Iter.sep_by number comma (fun _ ->
                 incr calls;
                 if !calls = 3 then raise Boom
             )
         )
        )
    with
  | _ ->
      Alcotest.fail "no exception"
  | exception Boom ->
      ()
  );
  Alcotest.(check int) "calls" 3 !calls;
  Alcotest.(check string)
    "a later parse works" "ok"
    (show (Parseff.parse "[1,2]" (value (elements ignore))))

let test_callback_outside_parse () =
  match
    Parseff.parse "1" (fun () ->
        Parseff.Iter.take 1 (fun _ -> ignore (Parseff.any_char ()))
    )
  with
  | _ ->
      Alcotest.fail "a parser ran inside the callback"
  | exception Invalid_argument _ ->
      Alcotest.fail "wrong exception"
  | exception _ ->
      ()

let () =
  let open Alcotest in
  run "Output in parts"
    [
      ( "repetition",
        [
          test_case "values in order" `Quick test_iter_many_values;
          test_case "same as many" `Quick test_same_as_many;
          test_case "same as sep_by" `Quick test_same_as_sep_by;
          test_case "array in a small window" `Quick test_array_in_small_window;
          test_case "sep_by fails in a small window" `Quick
            test_many_fails_in_small_window;
          test_case "memory bounded" `Quick test_memory_bounded;
          test_case "memory bounded with Ref.set in or_" `Quick
            (test_memory_bounded_with_ref in_or);
          test_case "memory bounded with Ref.set in capture ~release" `Quick
            (test_memory_bounded_with_ref in_released_capture);
          test_case "zero-width value" `Quick test_zero_width_value;
          test_case "zero-width value keeps Ref and diagnostics" `Quick
            test_zero_width_effects_kept;
        ]
      );
      ( "pieces",
        [
          test_case "Iter.take in a small window" `Quick test_iter_take_pieces;
          test_case "take fails in a small window" `Quick
            test_take_fails_in_small_window;
          test_case "Iter.take_while in a small window" `Quick
            test_iter_take_while_pieces;
          test_case "Iter.take_while_in in or_ in a small window" `Quick
            test_iter_take_while_set_in_or;
          test_case "string input" `Quick test_iter_take_string;
          test_case "Iter.take_while ~at_most" `Quick test_take_while_at_most;
          test_case "Iter.take_while ~at_most past the window" `Quick
            test_take_while_at_most_past_window;
        ]
      );
      ( "frames",
        [
          test_case "or_ is sealed" `Quick test_inside_or_seals;
          test_case "optional is sealed" `Quick test_inside_optional_seals;
          test_case "output seals a recovered repetition" `Quick
            test_emit_after_recovery;
          test_case "take_while_in in look_ahead raises" `Quick
            test_take_while_in_barrier;
          test_case "barriers raise" `Quick test_barriers_raise;
          test_case "recover raises only with its collector" `Quick
            test_recover_raises_with_collector;
          test_case "capture ~release" `Quick test_released_capture;
          test_case "Ref undone in a failed element" `Quick
            test_ref_undone_in_element;
          test_case "Ref undone by capture ~release" `Quick
            test_ref_undone_by_released_capture;
          test_case "recognize pins the input" `Quick test_recognize_pins;
          test_case "with_range does not pin" `Quick
            test_with_range_does_not_pin;
          test_case "recover ~release" `Quick test_released_recover;
        ]
      );
      ( "callback",
        [
          test_case "raises" `Quick test_callback_raises;
          test_case "runs outside the parse" `Quick test_callback_outside_parse;
          test_case "Ref.set of a parse cell in f" `Quick
            test_ref_set_in_callback;
          test_case "Ref in f on a cell the parse did not set" `Quick
            test_ref_in_callback_unowned;
          test_case "warn in f" `Quick test_warn_in_callback;
        ]
      );
    ]
