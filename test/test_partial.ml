let number () =
  let digits = Parseff.many ~at_least:1 Parseff.digit in
  let n =
    List.fold_left
      (fun acc d -> (acc * 10) + Char.code d - Char.code '0')
      0 digits
  in
  if n <= 255 then
    n
  else
    Parseff.fail (Printf.sprintf "number out of range: %d" n)

let ip_address () =
  let a = number () in
  Parseff.literal ".";
  let b = number () in
  Parseff.literal ".";
  let c = number () in
  Parseff.literal ".";
  let d = number () in
  Printf.sprintf "%d.%d.%d.%d" a b c d

let ws () = Parseff.skip_whitespace ()

let rec json () =
  Parseff.rec_ (fun () ->
      ws ();
      Parseff.one_of [ array; object_; scalar; num; str ]
  )

and scalar () =
  Parseff.one_of
    [
      (fun () ->
        Parseff.literal "null";
        "null"
      );
      (fun () ->
        Parseff.literal "true";
        "true"
      );
      (fun () ->
        Parseff.literal "false";
        "false"
      );
    ]

and num () =
  Parseff.context "number" (fun () ->
      Parseff.recognize (fun () ->
          ignore (Parseff.optional (fun () -> Parseff.char '-'));
          ignore (Parseff.many ~at_least:1 Parseff.digit)
      )
  )

and str () =
  let _ = Parseff.char '"' in
  let s = Parseff.take_while (fun c -> c <> '"') in
  let _ = Parseff.char '"' in
  "\"" ^ s ^ "\""

and items open_ close item =
  let _ = Parseff.char open_ in
  ws ();
  let l =
    Parseff.sep_by item (fun () ->
        ws ();
        Parseff.char ','
    )
  in
  ws ();
  let _ = Parseff.char close in
  l

and array () =
  Parseff.context ~delimited:true "array" (fun () ->
      "[" ^ String.concat "," (items '[' ']' json) ^ "]"
  )

and object_ () =
  Parseff.context ~delimited:true "object" (fun () ->
      let pair () =
        ws ();
        let k = str () in
        ws ();
        let _ = Parseff.char ':' in
        let v = json () in
        k ^ ":" ^ v
      in
      "{" ^ String.concat "," (items '{' '}' pair) ^ "}"
  )

let request_line () =
  let meth =
    Parseff.one_of
      [
        (fun () ->
          Parseff.literal "GET";
          "GET"
        );
        (fun () ->
          Parseff.literal "POST";
          "POST"
        );
        (fun () ->
          Parseff.literal "PUT";
          "PUT"
        );
      ]
  in
  Parseff.commit ();
  let _ = Parseff.char ' ' in
  let path = Parseff.take_while ~at_least:1 (fun c -> c <> ' ') in
  Parseff.literal " HTTP/1.1\r\n";
  meth ^ " " ^ path

let show = function
  | Ok v ->
      "ok " ^ v
  | Error e ->
      Printf.sprintf "error %d-%d %s" e.Parseff.range.start e.range.stop
        (Parseff.error_message e)

let show_rendered = function
  | Ok v ->
      "ok " ^ v
  | Error e ->
      Printf.sprintf "error %d-%d %s" e.Parseff.range.start e.range.stop
        (Parseff.render_error e)

let show_start = function
  | Ok v ->
      "ok " ^ v
  | Error e ->
      Printf.sprintf "error at %d" e.Parseff.range.start

let feed_chunks ?backtrack_window ?diagnostics ?trace parser chunks =
  let t = Parseff.Push.parse ?backtrack_window ?diagnostics ?trace parser in
  let rec go = function
    | [] ->
        Parseff.Push.finish t
    | chunk :: rest -> (
        match Parseff.Push.feed t chunk with
        | Parseff.Push.Await ->
            go rest
        | Parseff.Push.Done r ->
            r
      )
  in
  go chunks

let feed_rest ?backtrack_window parser chunks =
  let t = Parseff.Push.parse ?backtrack_window parser in
  let rec go = function
    | [] ->
        Parseff.Push.finish t
    | chunk :: rest -> (
        match Parseff.Push.feed t chunk with
        | Parseff.Push.Await ->
            go rest
        | Parseff.Push.Done r ->
            Result.map (fun (v, left) -> (v, left ^ String.concat "" rest)) r
      )
  in
  go chunks

let split sizes input =
  let rec go pos i acc =
    if pos >= String.length input then
      List.rev acc
    else
      let n = min (sizes i) (String.length input - pos) in
      go (pos + n) (i + 1) (String.sub input pos n :: acc)
  in
  go 0 0 []

let fed_value ~consume parser chunks =
  let parser () =
    let v = parser () in
    if consume = `All then Parseff.end_of_input ();
    v
  in
  Result.map fst (feed_chunks parser chunks)

let cases =
  [
    ("ip", ip_address, [ "192.168.1.1"; "1.2.3"; "1.2.3.400"; "1..2.3"; "" ]);
    ( "json",
      json,
      [
        {|{"a": [1, -2, true], "b": {"c": null}}|};
        {|[1, 2,, 3]|};
        {|{"a": [1, 2}|};
        {|[[[["deep"]]]]|};
        {|  "text"  |};
      ]
    );
    ( "request line",
      request_line,
      [
        "GET /index.html HTTP/1.1\r\n";
        "POST /a HTTP/1.0\r\n";
        "PATCH / HTTP/1.1\r\n";
        "GET  HTTP/1.1\r\n";
      ]
    );
  ]

let check_like_parse ?(cases = cases) name chunking =
  List.iter
    (fun (parser_name, parser, inputs) ->
      List.iter
        (fun input ->
          List.iter
            (fun consume ->
              let parser () =
                let v = parser () in
                v ^ "@" ^ string_of_int (Parseff.position ())
              in
              let chunks = chunking input in
              let fed = fed_value ~consume parser chunks in
              let label = Printf.sprintf "%s, %s, %S" name parser_name input in
              Alcotest.(check string)
                label
                (show_start (Parseff.parse ~consume input parser))
                (show_start fed);
              Alcotest.(check string)
                (label ^ ", rendered")
                (show_rendered
                   (Parseff.Source.parse ~consume
                      (Parseff.Source.of_seq (List.to_seq chunks))
                      parser
                   )
                )
                (show_rendered fed)
            )
            [ `All; `Partial ]
        )
        inputs
    )
    cases

let test_one_byte () = check_like_parse "one byte" (split (fun _ -> 1))
let test_one_chunk () = check_like_parse "one chunk" (fun s -> [ s ])

let test_random_chunks () =
  for seed = 1 to 50 do
    let rs = Random.State.make [| seed |] in
    check_like_parse (Printf.sprintf "seed %d" seed) (fun input ->
        split (fun _ -> Random.State.int rs 5) input
        |> List.concat_map (fun c ->
            if Random.State.int rs 4 = 0 then
              [ ""; c ]
            else
              [ c ]
        )
    )
  done

let joined f =
  let b = Buffer.create 16 in
  f (fun piece -> Buffer.add_string b (Parseff.Slice.to_string piece));
  Buffer.contents b

let digit c = c >= '0' && c <= '9'

let frame_payload () =
  let len = Parseff.any_uint8 () in
  let body =
    Parseff.within len (fun () -> Parseff.take_while (fun _ -> true))
  in
  let _ = Parseff.char ';' in
  body

let frame_iter () =
  let len = Parseff.any_uint8 () in
  let body =
    Parseff.within len (fun () -> joined (fun add -> Parseff.Iter.take len add))
  in
  let _ = Parseff.char ';' in
  body

let nested_frames () =
  let outer = Parseff.any_uint8 () in
  Parseff.within outer (fun () ->
      let parts = ref [] in
      Parseff.Iter.many
        (fun () ->
          let n = Parseff.any_uint8 () in
          Parseff.within n (fun () ->
              joined (fun add -> Parseff.Iter.take_while (fun _ -> true) add)
          )
        )
        (fun s -> parts := s :: !parts);
      String.concat "|" (List.rev !parts)
  )

let numbers () =
  let total = ref 0 in
  Parseff.Iter.sep_by
    (fun () -> Parseff.take_while ~at_least:1 ~at_most:3 digit)
    (fun () -> Parseff.char ',')
    (fun n -> total := !total + int_of_string n);
  string_of_int !total

let frame_cases =
  [
    ( "within",
      frame_payload,
      [ "\005hello;"; "\005hel"; "\003hello;"; "\000;"; "\005hello" ]
    );
    ( "within and Iter.take",
      frame_iter,
      [ "\005hello;"; "\005hel"; "\020" ^ String.make 20 'x' ^ ";" ]
    );
    ( "nested within, Iter.many, Iter.take_while",
      nested_frames,
      [
        "\009\003abc\002de\001f";
        "\010\003abc\009defghijkl";
        "\004\003abc";
        "\011\003abc\002de\001f";
      ]
    );
    ( "Iter.sep_by and take_while ~at_most",
      numbers,
      [ "1,22,333"; "1,2222,3"; "12,"; "" ]
    );
  ]

let test_frames_one_byte () =
  check_like_parse ~cases:frame_cases "one byte" (split (fun _ -> 1))

let test_frames_random_chunks () =
  for seed = 1 to 50 do
    let rs = Random.State.make [| seed |] in
    check_like_parse ~cases:frame_cases (Printf.sprintf "seed %d" seed)
      (fun input -> split (fun _ -> 1 + Random.State.int rs 6) input
    )
  done

let test_frame_larger_than_window () =
  let body = String.init 1000 (fun i -> Char.chr (97 + (i mod 26))) in
  let input = "\003\232" ^ body ^ "!" in
  let p () =
    let len = Parseff.BE.any_uint16 () in
    let b = Buffer.create 16 in
    Parseff.within len (fun () ->
        Parseff.Iter.take len (fun piece ->
            Buffer.add_string b (Parseff.Slice.to_string piece)
        )
    );
    Buffer.contents b
  in
  List.iter
    (fun size ->
      match feed_rest ~backtrack_window:64 p (split (fun _ -> size) input) with
      | Ok (v, rest) ->
          Alcotest.(check bool)
            (Printf.sprintf "body, chunks of %d" size)
            true (v = body);
          Alcotest.(check string) "leftover" "!" rest
      | Error e ->
          Alcotest.fail (Parseff.render_error e)
    )
    [ 1; 7; 64; 5000 ]

let test_leftover_after_frame () =
  let input = "\005hello;\002ab;rest" in
  List.iter
    (fun size ->
      let chunks = split (fun _ -> size) input in
      let rec go t values = function
        | [] -> (
            match Parseff.Push.finish t with
            | Ok (v, rest) ->
                List.rev ((v, rest) :: values)
            | Error e ->
                Alcotest.fail (Parseff.render_error e)
          )
        | chunk :: chunks -> (
            match Parseff.Push.feed t chunk with
            | Parseff.Push.Await ->
                go t values chunks
            | Parseff.Push.Done (Ok (v, rest)) ->
                if List.length values = 0 then
                  go
                    (Parseff.Push.parse frame_payload)
                    ((v, rest) :: values) (rest :: chunks)
                else
                  List.rev ((v, rest ^ String.concat "" chunks) :: values)
            | Parseff.Push.Done (Error e) ->
                Alcotest.fail (Parseff.render_error e)
          )
      in
      let label = Printf.sprintf "chunks of %d" size in
      match go (Parseff.Push.parse frame_payload) [] chunks with
      | [ (a, _); (b, rest) ] ->
          Alcotest.(check (list string)) label [ "hello"; "ab" ] [ a; b ];
          Alcotest.(check string) (label ^ ", leftover") "rest" rest
      | _ ->
          Alcotest.fail (label ^ ": expected two values")
    )
    [ 1; 3; 8; 9; 10; 11; 100 ]

let test_dropped_in_frame () =
  let t = Parseff.Push.parse frame_payload in
  Alcotest.(check bool)
    "waits inside the frame" true
    (Parseff.Push.feed t "\005he" = Parseff.Push.Await);
  Alcotest.(check string)
    "parse after" "ok 1.2.3.4"
    (show (Parseff.parse "1.2.3.4" ip_address));
  Alcotest.(check string)
    "Source.parse after" "ok xy"
    (show
       (Parseff.Source.parse
          (Parseff.Source.of_seq (List.to_seq [ "\002"; "x"; "y;" ]))
          frame_payload
       )
    );
  Alcotest.(check bool)
    "new feed after" true
    (feed_chunks frame_payload [ "\001"; "z;" ] = Ok ("z", ""))

let call_from_iter target =
  let raised = ref "" in
  let p self () =
    Parseff.Iter.take 2 (fun _ ->
        try ignore (Parseff.Push.feed (target self) "1.2.3.4")
        with Invalid_argument msg -> raised := msg
    );
    ""
  in
  let rec t = lazy (Parseff.Push.parse (p (fun () -> Lazy.force t))) in
  (Lazy.force t, raised)

let test_feed_from_iter () =
  let other = Parseff.Push.parse ip_address in
  let t, raised = call_from_iter (fun _ -> other) in
  Alcotest.(check bool)
    "outer done" true
    (Parseff.Push.feed t "ab" = Parseff.Push.Done (Ok ("", "")));
  Alcotest.(check string) "no error" "" !raised;
  Alcotest.(check bool)
    "other fed from the iter function" true
    (Parseff.Push.finish other = Ok ("1.2.3.4", ""));
  let t, raised = call_from_iter (fun self -> self ()) in
  Alcotest.(check bool)
    "own feed done" true
    (Parseff.Push.feed t "ab" = Parseff.Push.Done (Ok ("", "")));
  Alcotest.(check string)
    "own feed from the iter function"
    "Parseff.Push.feed: called from its own parser" !raised

let test_require_and_list () =
  let errors = Parseff.Diagnostics.create () in
  let p () =
    let _ = Parseff.char '[' in
    let items =
      Parseff.list
        ~sep:(fun () -> ignore (Parseff.char ','))
        ~close:(fun () ->
          Parseff.or_
            (fun () -> Parseff.look_ahead (fun () -> Parseff.char ']') = ']')
            (fun () -> false)
        )
        ~sync:(fun () -> Parseff.skip_while (fun c -> c <> ',' && c <> ']'))
        (fun () -> Parseff.take_while ~at_least:1 digit)
        (fun _ -> "?")
    in
    Parseff.require (fun () -> ignore (Parseff.char ']')) ignore;
    String.concat "," items
  in
  let show_diags () =
    String.concat "; "
      (List.map
         (fun (d : Parseff.error) ->
           Printf.sprintf "%d %s" d.range.start (Parseff.error_message d)
         )
         (Parseff.Diagnostics.to_list errors)
      )
  in
  List.iter
    (fun input ->
      let expected = show (Parseff.parse ~diagnostics:errors input p) in
      let expected_diags = show_diags () in
      List.iter
        (fun size ->
          let label = Printf.sprintf "%S, chunks of %d" input size in
          let fed =
            Result.map fst
              (feed_chunks ~diagnostics:errors
                 (fun () ->
                   let v = p () in
                   Parseff.end_of_input ();
                   v
                 )
                 (split (fun _ -> size) input)
              )
          in
          Alcotest.(check string) label expected (show fed);
          Alcotest.(check string)
            (label ^ ", diagnostics") expected_diags (show_diags ())
        )
        [ 1; 2; 5 ]
    )
    [ "[1,2,3]"; "[1,x,3]"; "[1,2"; "[1,,3]" ]

let two_requests =
  "GET /a HTTP/1.1\r\nPOST /bb HTTP/1.1\r\nPUT /ccc HTTP/1.1\r\n"

let test_leftover_one_chunk () =
  let t = Parseff.Push.parse request_line in
  match Parseff.Push.feed t two_requests with
  | Parseff.Push.Done (Ok (v, rest)) ->
      Alcotest.(check string) "value" "GET /a" v;
      Alcotest.(check string)
        "leftover" "POST /bb HTTP/1.1\r\nPUT /ccc HTTP/1.1\r\n" rest
  | _ ->
      Alcotest.fail "expected Done (Ok _)"

let test_leftover_across_chunks () =
  List.iter
    (fun size ->
      let chunks = split (fun _ -> size) two_requests in
      let t = Parseff.Push.parse request_line in
      let rec go fed = function
        | [] ->
            Alcotest.fail "expected Done before the end"
        | chunk :: rest -> (
            let fed = fed ^ chunk in
            match Parseff.Push.feed t chunk with
            | Parseff.Push.Await ->
                go fed rest
            | Parseff.Push.Done (Ok (v, leftover)) ->
                Alcotest.(check string) "value" "GET /a" v;
                Alcotest.(check string)
                  (Printf.sprintf "leftover, chunks of %d" size)
                  (String.sub fed 17 (String.length fed - 17))
                  leftover
            | Parseff.Push.Done (Error e) ->
                Alcotest.fail (Parseff.render_error e)
          )
      in
      go "" chunks
    )
    [ 1; 2; 5; 16; 17; 18; 40; 5000 ]

let test_leftover_large_chunk () =
  let tail = String.make 20_000 'x' ^ "end" in
  let check name ?backtrack_window chunks =
    match feed_chunks ?backtrack_window request_line chunks with
    | Ok (_, rest) ->
        Alcotest.(check int)
          (name ^ ", leftover length")
          (String.length tail) (String.length rest);
        Alcotest.(check bool) (name ^ ", leftover") true (rest = tail)
    | Error e ->
        Alcotest.fail (Parseff.render_error e)
  in
  check "one chunk" [ "GET /a HTTP/1.1\r\n" ^ tail ];
  check "after a short chunk" [ "GET /a"; " HTTP/1.1\r\n" ^ tail ];
  check "small window" ~backtrack_window:64 [ "GET /a HTTP/1.1\r\n" ^ tail ]

let test_oversized_first_feed () =
  let parser () =
    Parseff.skip_while (fun c -> c <> '!');
    Parseff.literal "?"
  in
  let rendered = function
    | Error e ->
        Parseff.render_error e
    | Ok _ ->
        Alcotest.fail "expected a mismatch at !"
  in
  List.iter
    (fun backtrack_window ->
      let width = min backtrack_window 4096 in
      List.iter
        (fun stop ->
          let input = String.make stop 'x' ^ "!名\n" ^ String.make 70_000 'y' in
          let original = Bytes.of_string input in
          let source = Parseff.Source.of_seq (List.to_seq [ input ]) in
          let expected =
            Parseff.Source.parse ~backtrack_window ~consume:`Partial source
              parser
          in
          let actual = feed_chunks ~backtrack_window parser [ input ] in
          Alcotest.(check string)
            "buffered error context" (rendered expected) (rendered actual);
          Alcotest.(check bool)
            "feed remains immutable" true
            (Bytes.equal original (Bytes.unsafe_of_string input))
        )
        [ width - 1; width; (3 * width) + 1 ]
    )
    [ 8; 1500; 4096; 65_536 ]

let test_oversized_excerpt () =
  let input = String.make 4096 'x' ^ "!" in
  let parser () =
    Parseff.skip_while (fun c -> c = 'x');
    Parseff.literal "?"
  in
  let check = function
    | Ok _ ->
        Alcotest.fail "expected a mismatch"
    | Error e ->
        Alcotest.(check string)
          "excerpt after two full reads"
          "1:4097: [error] expected \"?\", found '!'\n1 | ...x!...\n  |     ^"
          (Parseff.render_error e)
  in
  let src = Parseff.Source.of_seq (Seq.return input) in
  check
    (Parseff.Source.parse ~backtrack_window:2048 ~consume:`Partial src parser);
  check (feed_chunks ~backtrack_window:2048 parser [ input ])

let test_leftover_not_read () =
  let t = Parseff.Push.parse (fun () -> 42) in
  match Parseff.Push.feed t "abc" with
  | Parseff.Push.Done (Ok (42, "abc")) ->
      ()
  | _ ->
      Alcotest.fail "expected Done (Ok (42, \"abc\"))"

let test_leftover_at_chunk_boundary () =
  let tail = String.init 256 Char.chr in
  let input = "abc" ^ tail in
  List.iter
    (fun backtrack_window ->
      for consumed = 2 to 4 do
        let parser () =
          let _ = Parseff.take consumed in
          Parseff.look_ahead (fun () -> Parseff.take 3)
        in
        match feed_chunks ~backtrack_window parser [ "abc"; tail ] with
        | Ok (peeked, rest) ->
            Alcotest.(check string)
              "lookahead"
              (String.sub input consumed 3)
              peeked;
            Alcotest.(check string)
              "leftover"
              (String.sub input consumed (String.length input - consumed))
              rest
        | Error e ->
            Alcotest.fail (Parseff.render_error e)
      done
    )
    [ 8; 512 ]

let test_leftover_whole_input () =
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.look_ahead (fun () -> Parseff.literal "abc")
    )
  in
  ( match Parseff.Push.feed t "abc" with
  | Parseff.Push.Done (Ok ((), "abc")) ->
      ()
  | _ ->
      Alcotest.fail "feed: expected Done (Ok ((), \"abc\"))"
  );
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.look_ahead (fun () -> Parseff.take_while (fun _ -> true))
    )
  in
  ( match Parseff.Push.feed t "abc" with
  | Parseff.Push.Await ->
      ()
  | Parseff.Push.Done _ ->
      Alcotest.fail "feed: expected Await"
  );
  match Parseff.Push.finish t with
  | Ok ("abc", "abc") ->
      ()
  | _ ->
      Alcotest.fail "finish: expected Ok (\"abc\", \"abc\")"

let values_of_stream chunks =
  let start () = Parseff.Push.parse request_line in
  let rec drive t values = function
    | [] -> (
        match Parseff.Push.finish t with
        | Ok (v, rest) ->
            restart (v :: values) rest []
        | Error e ->
            (List.rev values, Some e)
      )
    | chunk :: chunks -> (
        match Parseff.Push.feed t chunk with
        | Parseff.Push.Await ->
            drive t values chunks
        | Parseff.Push.Done (Ok (v, rest)) ->
            restart (v :: values) rest chunks
        | Parseff.Push.Done (Error e) ->
            (List.rev values, Some e)
      )
  and restart values rest chunks =
    if rest = "" && chunks = [] then
      (List.rev values, None)
    else
      drive (start ()) values (rest :: chunks)
  in
  drive (start ()) [] chunks

let test_many_values () =
  List.iter
    (fun size ->
      let values, error =
        values_of_stream (split (fun _ -> size) two_requests)
      in
      Alcotest.(check (list string))
        (Printf.sprintf "values, chunks of %d" size)
        [ "GET /a"; "POST /bb"; "PUT /ccc" ]
        values;
      Alcotest.(check bool) "no error" true (error = None)
    )
    [ 1; 3; 17; 1000 ]

let test_many_values_error () =
  let values, error =
    values_of_stream (split (fun _ -> 4) (two_requests ^ "BAD / HTTP/1.1\r\n"))
  in
  Alcotest.(check (list string))
    "values"
    [ "GET /a"; "POST /bb"; "PUT /ccc" ]
    values;
  match error with
  | Some e ->
      Alcotest.(check int) "error offset" 0 e.range.start
  | None ->
      Alcotest.fail "expected an error"

let test_finish () =
  let digits () = Parseff.take_while (fun c -> c >= '0' && c <= '9') in
  let t = Parseff.Push.parse digits in
  Alcotest.(check bool)
    "await" true
    (Parseff.Push.feed t "12" = Parseff.Push.Await);
  Alcotest.(check bool)
    "await at the end of the value" true
    (Parseff.Push.feed t "34" = Parseff.Push.Await);
  Alcotest.(check bool) "finish" true (Parseff.Push.finish t = Ok ("1234", ""));
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.literal "abc";
        "abc"
    )
  in
  ignore (Parseff.Push.feed t "ab");
  Alcotest.(check string)
    "short input"
    (show
       (Parseff.Source.parse (Parseff.Source.of_string "ab") (fun () ->
            Parseff.literal "abc";
            "abc"
        )
       )
    )
    (show (Result.map fst (Parseff.Push.finish t)));
  Alcotest.(check string)
    "finish with no chunk" "ok "
    (show (Result.map fst (Parseff.Push.finish (Parseff.Push.parse digits))))

let whole parser () =
  let v = parser () in
  Parseff.end_of_input ();
  v

let test_end_of_input_waits_for_finish () =
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.literal "ab";
        "ab"
    )
  in
  Alcotest.(check bool)
    "done at the value" true
    (Parseff.Push.feed t "abc" = Parseff.Push.Done (Ok ("ab", "c")));
  let t =
    Parseff.Push.parse
      (whole (fun () ->
           Parseff.literal "ab";
           "ab"
       )
      )
  in
  Alcotest.(check bool)
    "await after the value" true
    (Parseff.Push.feed t "ab" = Parseff.Push.Await);
  match Parseff.Push.feed t "c" with
  | Parseff.Push.Done (Error e) ->
      Alcotest.(check int) "error at the extra byte" 2 e.range.start
  | _ ->
      Alcotest.fail "expected Done (Error _)"

let test_interleaved_feeds () =
  let a = Parseff.Push.parse ip_address in
  let b = Parseff.Push.parse (whole json) in
  let ip = split (fun _ -> 1) "10.0.0.1" in
  let js = split (fun _ -> 1) {|[1, {"x": 2}]|} in
  let step t = function
    | [] ->
        []
    | c :: rest ->
        Alcotest.(check bool)
          "waits" true
          (Parseff.Push.feed t c = Parseff.Push.Await);
        rest
  in
  let rec go ip js =
    if ip <> [] || js <> [] then begin
      let ip = step a ip in
      let js = step b js in
      go ip js
    end
  in
  go ip js;
  Alcotest.(check bool) "a" true (Parseff.Push.finish a = Ok ("10.0.0.1", ""));
  Alcotest.(check bool)
    "b" true
    (Parseff.Push.finish b = Ok ({|[1,{"x":2}]|}, ""))

let test_parse_between_feeds () =
  let t = Parseff.Push.parse ip_address in
  ignore (Parseff.Push.feed t "127.0");
  Alcotest.(check string)
    "parse" "ok 1.2.3.4"
    (show (Parseff.parse "1.2.3.4" ip_address));
  Alcotest.(check string)
    "Source.parse" "ok [1]"
    (show (Parseff.Source.parse (Parseff.Source.of_string "[1]") json));
  ignore (Parseff.Push.feed t ".0.1");
  Alcotest.(check bool)
    "feed" true
    (Parseff.Push.finish t = Ok ("127.0.0.1", ""))

let test_other_domain () =
  let t = Parseff.Push.parse ip_address in
  ignore (Parseff.Push.feed t "8.8");
  let r =
    Domain.join
      (Domain.spawn (fun () ->
           ignore (Parseff.Push.feed t ".4");
           let other = Parseff.Push.parse (whole json) in
           ignore (Parseff.Push.feed other "[true,");
           let other = Parseff.Push.feed other " null]" in
           (other, Parseff.Push.feed t ".4")
       )
      )
  in
  Alcotest.(check bool)
    "feed started on the domain" true
    (fst r = Parseff.Push.Await);
  Alcotest.(check bool)
    "feed moved to the domain" true
    (snd r = Parseff.Push.Await);
  Alcotest.(check bool)
    "finish on the first domain" true
    (Parseff.Push.finish t = Ok ("8.8.4.4", ""))

let test_backtrack_window () =
  let p () =
    Parseff.or_
      (fun () ->
        let _ = Parseff.take_while (fun c -> c = 'a') in
        Parseff.literal "!";
        "!"
      )
      (fun () ->
        Parseff.literal "a";
        "a"
      )
  in
  let input = String.make 20 'a' in
  List.iter
    (fun chunks ->
      match feed_chunks ~backtrack_window:8 p chunks with
      | Error { kind = Backtrack_window_exceeded { limit = 8; _ }; _ } ->
          ()
      | Error e ->
          Alcotest.fail (Parseff.render_error e)
      | Ok _ ->
          Alcotest.fail "expected Backtrack_window_exceeded"
    )
    [ [ input ]; split (fun _ -> 3) input ]

exception Boom

type _ Effect.t += Map_byte : char -> char Effect.t

let test_outer_effect () =
  let byte () = Effect.perform (Map_byte (Parseff.any_char ())) in
  let t =
    Parseff.Push.parse (fun () ->
        let first = byte () in
        (first, byte ())
    )
  in
  let feed (map : char -> char) chunk =
    match Parseff.Push.feed t chunk with
    | step ->
        step
    | effect Map_byte c, k ->
        Effect.Deep.continue k (map c)
  in
  Alcotest.(check bool)
    "first handler" true
    (feed Char.uppercase_ascii "a" = Parseff.Push.Await);
  Alcotest.(check bool)
    "resumed under the second handler" true
    (feed Char.lowercase_ascii "B!" = Parseff.Push.Done (Ok (('A', 'b'), "!")))

let test_exception () =
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.literal "ab";
        raise Boom
    )
  in
  Alcotest.(check bool)
    "await" true
    (Parseff.Push.feed t "a" = Parseff.Push.Await);
  Alcotest.check_raises "raised from feed" Boom (fun () ->
      ignore (Parseff.Push.feed t "b")
  );
  Alcotest.check_raises "feed after the exception"
    (Invalid_argument "Parseff.Push.feed: the parse is done") (fun () ->
      ignore (Parseff.Push.feed t "c")
  );
  Alcotest.(check string)
    "parse after the exception" "ok 1.1.1.1"
    (show (Parseff.parse "1.1.1.1" ip_address))

let[@inline never] deep_raise () = raise Boom

let backtrace_of chunks =
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.literal "ab";
        deep_raise ()
    )
  in
  let rec go = function
    | [] ->
        ignore (Parseff.Push.finish t);
        ""
    | chunk :: rest -> (
        match Parseff.Push.feed t chunk with
        | Parseff.Push.Await ->
            go rest
        | Parseff.Push.Done _ ->
            ""
        | exception Boom ->
            Printexc.get_backtrace ()
      )
  in
  go chunks

let mentions name text =
  let n = String.length name in
  let rec at i =
    i + n <= String.length text && (String.sub text i n = name || at (i + 1))
  in
  at 0

let test_exception_backtrace () =
  let recording = Printexc.backtrace_status () in
  Printexc.record_backtrace true;
  let first = backtrace_of [ "ab" ] in
  let later = backtrace_of [ "a"; "b" ] in
  Printexc.record_backtrace recording;
  Alcotest.(check bool)
    ("first chunk: " ^ first) true
    (mentions "deep_raise" first);
  Alcotest.(check bool)
    ("later chunk: " ^ later) true
    (mentions "deep_raise" later)

let test_after_done () =
  let t = Parseff.Push.parse (fun () -> Parseff.char 'a') in
  ignore (Parseff.Push.feed t "ab");
  Alcotest.check_raises "feed"
    (Invalid_argument "Parseff.Push.feed: the parse is done") (fun () ->
      ignore (Parseff.Push.feed t "c")
  );
  Alcotest.check_raises "finish"
    (Invalid_argument "Parseff.Push.finish: the parse is done") (fun () ->
      ignore (Parseff.Push.finish t)
  )

let test_from_inside_parser () =
  let other = Parseff.Push.parse ip_address in
  let raised = ref "" in
  let p () =
    let _ = Parseff.char 'x' in
    ( try ignore (Parseff.Push.feed other "1.2.3.4")
      with Invalid_argument msg -> raised := msg
    );
    Parseff.char 'y'
  in
  Alcotest.(check string)
    "parse" "ok y"
    (show (Result.map (String.make 1) (Parseff.parse "xy" p)));
  Alcotest.(check string)
    "feed from a parse" "Parseff.Push.feed: called from inside a parser" !raised;
  raised := "";
  let rec self =
    lazy
      (Parseff.Push.parse (fun () ->
           let _ = Parseff.char 'x' in
           ( try ignore (Parseff.Push.feed (Lazy.force self) "y")
             with Invalid_argument msg -> raised := msg
           );
           Parseff.char 'y'
       )
      )
  in
  let self = Lazy.force self in
  Alcotest.(check bool)
    "own feed waits" true
    (Parseff.Push.feed self "x" = Parseff.Push.Await);
  Alcotest.(check string)
    "feed from its own parser" "Parseff.Push.feed: called from its own parser"
    !raised;
  Alcotest.(check bool)
    "own feed" true
    (Parseff.Push.feed self "y" = Parseff.Push.Done (Ok ('y', "")));
  ignore (Parseff.Push.feed other "1.2.3.4");
  Alcotest.(check bool)
    "other feed" true
    (Parseff.Push.finish other = Ok ("1.2.3.4", ""))

let test_empty_chunk () =
  let ready = Parseff.Push.parse (fun () -> 42) in
  Alcotest.(check bool)
    "first empty feed runs the parser" true
    (Parseff.Push.feed ready "" = Parseff.Push.Done (Ok (42, "")));
  let t = Parseff.Push.parse ip_address in
  Alcotest.(check bool)
    "fresh" true
    (Parseff.Push.feed t "" = Parseff.Push.Await);
  ignore (Parseff.Push.feed t "1.2");
  Alcotest.(check bool)
    "waiting" true
    (Parseff.Push.feed t "" = Parseff.Push.Await);
  Alcotest.check_raises "empty feed from another parser"
    (Invalid_argument "Parseff.Push.feed: called from inside a parser")
    (fun () ->
      let _ = Parseff.parse "" (fun () -> Parseff.Push.feed t "") in
      ()
  );
  ignore (Parseff.Push.feed t ".3.4");
  Alcotest.(check bool)
    "result" true
    (Parseff.Push.finish t = Ok ("1.2.3.4", ""))

let test_dropped_feed () =
  let diagnostics = Parseff.Diagnostics.create () in
  let cell = Parseff.Ref.create 0 in
  let p () =
    Parseff.warn (Warning.W "1");
    Parseff.Ref.set cell 1;
    Parseff.literal "abc";
    "abc"
  in
  let t = Parseff.Push.parse ~diagnostics p in
  ignore (Parseff.Push.feed t "a");
  Alcotest.check_raises "diagnostics in use"
    (Invalid_argument "Parseff: these diagnostics are in use by another parse")
    (fun () -> ignore (Parseff.parse ~diagnostics "abc" p)
  );
  Alcotest.(check bool)
    "cell in use" true
    ( match Parseff.parse "abc" p with
    | _ ->
        false
    | exception Invalid_argument _ ->
        true
    );
  ignore (Parseff.Push.finish t);
  Alcotest.(check string)
    "after finish" "ok abc"
    (show (Parseff.parse ~diagnostics "abc" p))

let test_cancel_releases () =
  let diagnostics = Parseff.Diagnostics.create () in
  let cell = Parseff.Ref.create 0 in
  let p () =
    Parseff.warn (Warning.W "1");
    Parseff.Ref.set cell 1;
    Parseff.literal "abc";
    "abc"
  in
  let t = Parseff.Push.parse ~diagnostics p in
  Alcotest.(check bool)
    "waits" true
    (Parseff.Push.feed t "a" = Parseff.Push.Await);
  Parseff.Push.cancel t;
  Alcotest.(check string)
    "parse with the same diagnostics and cell" "ok abc"
    (show (Parseff.parse ~diagnostics "abc" p));
  Alcotest.(check int) "cell" 1 (Parseff.Ref.get cell);
  Alcotest.(check bool)
    "new push parse" true
    (feed_chunks ~diagnostics p [ "a"; "bc" ] = Ok ("abc", ""))

let test_cancel_during_lookahead () =
  let diagnostics = Parseff.Diagnostics.create () in
  let parser () =
    Parseff.look_ahead (fun () ->
        Parseff.warn (Warning.W "speculative");
        Parseff.literal "abc"
    )
  in
  let t = Parseff.Push.parse ~diagnostics parser in
  Alcotest.(check bool)
    "suspended in lookahead" true
    (Parseff.Push.feed t "a" = Parseff.Push.Await);
  Alcotest.check_raises "cannot clear a suspended collector"
    (Invalid_argument
       "Parseff.Diagnostics.clear: a parse is using these diagnostics"
    ) (fun () -> Parseff.Diagnostics.clear diagnostics
  );
  Parseff.Push.cancel t;
  Alcotest.(check int)
    "warning rolled back" 0
    (Parseff.Diagnostics.length diagnostics);
  let recover () =
    Parseff.require (fun () -> Parseff.char ']') (fun _ -> ']')
  in
  Alcotest.(check bool)
    "recovery enabled on reuse" true
    (Parseff.parse ~diagnostics "" recover = Ok ']');
  Alcotest.(check int) "one error" 1 (Parseff.Diagnostics.length diagnostics);
  Parseff.Diagnostics.clear diagnostics;
  Alcotest.(check int)
    "count after clear" 0
    (Parseff.Diagnostics.length diagnostics)

let test_cancel_runs_no_parser_code () =
  let events = ref [] in
  let trace e =
    events :=
      ( match e with
      | Parseff.Enter { name; _ } ->
          "enter " ^ name
      | Parseff.Return { name; _ } ->
          "return " ^ name
      | Parseff.Fail { name; _ } ->
          "fail " ^ name
      | _ ->
          "other"
      )
      :: !events
  in
  let after = ref 0 in
  let finally = ref 0 in
  let p () =
    Parseff.context "outer" (fun () ->
        Fun.protect
          ~finally:(fun () -> incr finally)
          (fun () ->
            let s =
              Parseff.or_
                (fun () -> Parseff.context "inner" (fun () -> Parseff.take 3))
                (fun () ->
                  incr after;
                  "other"
                )
            in
            incr after;
            s
          )
    )
  in
  let t = Parseff.Push.parse ~trace p in
  Alcotest.(check bool)
    "waits" true
    (Parseff.Push.feed t "a" = Parseff.Push.Await);
  Parseff.Push.cancel t;
  Alcotest.(check (list string))
    "trace events"
    [ "enter outer"; "enter inner" ]
    (List.rev !events);
  Alcotest.(check int) "parser code after the wait" 0 !after;
  Alcotest.(check int) "finally" 1 !finally

let test_cancel_handler_sees_end () =
  let seen = ref "" in
  let p () =
    match Parseff.take 3 with
    | s ->
        s
    | exception _ ->
        seen :=
          Option.value ~default:"end of input"
            (Parseff.optional (fun () -> Parseff.take 3));
        "caught"
  in
  let t = Parseff.Push.parse p in
  ignore (Parseff.Push.feed t "a");
  Parseff.Push.cancel t;
  Alcotest.(check string) "handler" "end of input" !seen;
  Alcotest.check_raises "finish"
    (Invalid_argument "Parseff.Push.finish: the parse is done") (fun () ->
      ignore (Parseff.Push.finish t)
  )

let test_cancel_ends () =
  let check_done name t =
    Alcotest.check_raises (name ^ ", feed")
      (Invalid_argument "Parseff.Push.feed: the parse is done") (fun () ->
        ignore (Parseff.Push.feed t "1")
    );
    Alcotest.check_raises (name ^ ", finish")
      (Invalid_argument "Parseff.Push.finish: the parse is done") (fun () ->
        ignore (Parseff.Push.finish t)
    );
    Parseff.Push.cancel t
  in
  let fresh = Parseff.Push.parse ip_address in
  Parseff.Push.cancel fresh;
  check_done "fresh" fresh;
  let waiting = Parseff.Push.parse ip_address in
  ignore (Parseff.Push.feed waiting "1.2");
  Parseff.Push.cancel waiting;
  check_done "waiting" waiting;
  let finished = Parseff.Push.parse ip_address in
  ignore (Parseff.Push.feed finished "1.2.3.4");
  ignore (Parseff.Push.finish finished);
  Parseff.Push.cancel finished;
  check_done "finished" finished

let test_cancel_from_parser () =
  let other = Parseff.Push.parse ip_address in
  ignore (Parseff.Push.feed other "1.2");
  let raised = ref "" in
  let p () =
    (try Parseff.Push.cancel other with Invalid_argument msg -> raised := msg);
    Parseff.char 'y'
  in
  ignore (Parseff.parse "y" p);
  Alcotest.(check string)
    "from a parse" "Parseff.Push.cancel: called from inside a parser" !raised;
  raised := "";
  let fresh = Parseff.Push.parse ip_address in
  ignore
    (Parseff.parse "y" (fun () ->
         ( try Parseff.Push.cancel fresh
           with Invalid_argument msg -> raised := msg
         );
         Parseff.char 'y'
     )
    );
  Alcotest.(check string)
    "fresh, from a parse" "Parseff.Push.cancel: called from inside a parser"
    !raised;
  ignore (Parseff.Push.feed fresh "1.2");
  raised := "";
  let rec self =
    lazy
      (Parseff.Push.parse (fun () ->
           ( try Parseff.Push.cancel (Lazy.force self)
             with Invalid_argument msg -> raised := msg
           );
           Parseff.char 'y'
       )
      )
  in
  let self = Lazy.force self in
  Alcotest.(check bool)
    "own parse" true
    (Parseff.Push.feed self "y" = Parseff.Push.Done (Ok ('y', "")));
  Alcotest.(check string)
    "from its own parser" "Parseff.Push.cancel: called from its own parser"
    !raised;
  ignore (Parseff.Push.feed other ".3.4");
  Alcotest.(check bool)
    "other still runs" true
    (Parseff.Push.finish other = Ok ("1.2.3.4", ""))

let test_cancel_interleaved () =
  let a = Parseff.Push.parse ip_address in
  let b = Parseff.Push.parse ip_address in
  ignore (Parseff.Push.feed a "1.2");
  ignore (Parseff.Push.feed b "5.6");
  Parseff.Push.cancel a;
  ignore (Parseff.Push.feed b ".7.8");
  Alcotest.(check bool)
    "other parse" true
    (Parseff.Push.finish b = Ok ("5.6.7.8", ""))

let[@inline never] start_dropped finalised =
  let marker = ref 0 in
  Gc.finalise_last (fun () -> finalised := true) marker;
  let t =
    Parseff.Push.parse (fun () ->
        Parseff.literal "abc";
        let s = "abc" in
        incr marker;
        s
    )
  in
  ignore (Parseff.Push.feed t "a")

let test_dropped_feed_collected () =
  let finalised = ref false in
  start_dropped finalised;
  Gc.full_major ();
  Gc.full_major ();
  Alcotest.(check bool) "collected" true !finalised

let test_options () =
  let diagnostics = Parseff.Diagnostics.create () in
  let events = ref 0 in
  let p () =
    Parseff.context "x" (fun () ->
        Parseff.warn (Warning.W "7");
        Parseff.rec_ (fun () ->
            Parseff.rec_ (fun () ->
                Parseff.literal "ab";
                "ab"
            )
        )
    )
  in
  let r =
    feed_chunks ~diagnostics ~trace:(fun _ -> incr events) p [ "a"; "b" ]
  in
  Alcotest.(check bool) "result" true (r = Ok ("ab", ""));
  Alcotest.(check int) "trace events" 2 !events;
  Alcotest.(check int) "diagnostics" 1 (Parseff.Diagnostics.length diagnostics);
  let t = Parseff.Push.parse ~max_depth:1 p in
  match Parseff.Push.feed t "a" with
  | Parseff.Push.Done (Error { kind = Depth_limit_exceeded { limit = 1 }; _ })
    ->
      ()
  | _ ->
      Alcotest.fail "expected Depth_limit_exceeded"

let () =
  Alcotest.run "Push.parse"
    [
      ( "like parse",
        [
          Alcotest.test_case "one byte at a time" `Quick test_one_byte;
          Alcotest.test_case "one chunk" `Quick test_one_chunk;
          Alcotest.test_case "random chunk sizes" `Quick test_random_chunks;
          Alcotest.test_case "frames and iter, one byte" `Quick
            test_frames_one_byte;
          Alcotest.test_case "frames and iter, random chunks" `Quick
            test_frames_random_chunks;
          Alcotest.test_case "require and list" `Quick test_require_and_list;
        ]
      );
      ( "leftover",
        [
          Alcotest.test_case "two values in one chunk" `Quick
            test_leftover_one_chunk;
          Alcotest.test_case "across chunks" `Quick test_leftover_across_chunks;
          Alcotest.test_case "large chunk" `Quick test_leftover_large_chunk;
          Alcotest.test_case "oversized first feed" `Quick
            test_oversized_first_feed;
          Alcotest.test_case "oversized excerpt" `Quick test_oversized_excerpt;
          Alcotest.test_case "frame larger than the window" `Quick
            test_frame_larger_than_window;
          Alcotest.test_case "leftover after a frame" `Quick
            test_leftover_after_frame;
          Alcotest.test_case "chunk the parser did not read" `Quick
            test_leftover_not_read;
          Alcotest.test_case "lookahead around a chunk boundary" `Quick
            test_leftover_at_chunk_boundary;
          Alcotest.test_case "chunk the parser only peeked at" `Quick
            test_leftover_whole_input;
          Alcotest.test_case "many values by restart" `Quick test_many_values;
          Alcotest.test_case "many values, then an error" `Quick
            test_many_values_error;
        ]
      );
      ( "end of input",
        [
          Alcotest.test_case "finish" `Quick test_finish;
          Alcotest.test_case "end_of_input waits for finish" `Quick
            test_end_of_input_waits_for_finish;
        ]
      );
      ( "state",
        [
          Alcotest.test_case "two feeds in turn" `Quick test_interleaved_feeds;
          Alcotest.test_case "parse between feeds" `Quick
            test_parse_between_feeds;
          Alcotest.test_case "another domain" `Quick test_other_domain;
          Alcotest.test_case "dropped feed holds diagnostics and cells" `Quick
            test_dropped_feed;
          Alcotest.test_case "dropped feed is collected" `Quick
            test_dropped_feed_collected;
        ]
      );
      ( "cancel",
        [
          Alcotest.test_case "releases diagnostics and cells" `Quick
            test_cancel_releases;
          Alcotest.test_case "during lookahead" `Quick
            test_cancel_during_lookahead;
          Alcotest.test_case "runs no parser code" `Quick
            test_cancel_runs_no_parser_code;
          Alcotest.test_case "handler that catches it" `Quick
            test_cancel_handler_sees_end;
          Alcotest.test_case "ends the parse" `Quick test_cancel_ends;
          Alcotest.test_case "from a parser" `Quick test_cancel_from_parser;
          Alcotest.test_case "another parse waits" `Quick
            test_cancel_interleaved;
        ]
      );
      ( "results and misuse",
        [
          Alcotest.test_case "backtrack window" `Quick test_backtrack_window;
          Alcotest.test_case "outer effect across feeds" `Quick
            test_outer_effect;
          Alcotest.test_case "exception" `Quick test_exception;
          Alcotest.test_case "exception backtrace" `Quick
            test_exception_backtrace;
          Alcotest.test_case "after Done" `Quick test_after_done;
          Alcotest.test_case "from inside a parser" `Quick
            test_from_inside_parser;
          Alcotest.test_case "empty chunk" `Quick test_empty_chunk;
          Alcotest.test_case "dropped inside a frame" `Quick
            test_dropped_in_frame;
          Alcotest.test_case "feed from an iter function" `Quick
            test_feed_from_iter;
          Alcotest.test_case "options" `Quick test_options;
        ]
      );
    ]
