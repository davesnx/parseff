let iterations = 100_000
let warmup_iterations = 1_000

let run_n n f =
  for _ = 1 to n do
    ignore (Sys.opaque_identity (f ()))
  done

let words_per_call f =
  run_n warmup_iterations f;
  Gc.full_major ();
  let before = Gc.minor_words () in
  run_n iterations f;
  let after = Gc.minor_words () in
  (after -. before) /. Float.of_int iterations

let measure_in_parse f =
  match Parseff.parse ~consume:`Partial "" (fun () -> words_per_call f) with
  | Ok words ->
      words
  | Error error ->
      Alcotest.fail (Parseff.render_error error)

let check_words name maximum f =
  let actual = measure_in_parse f in
  if actual > maximum then
    Alcotest.failf
      "%s allocated %.6f minor words per call, expected at most %.0f" name
      actual maximum

let check_failed_parse name maximum input parser =
  let actual =
    words_per_call (fun () -> Parseff.parse ~consume:`Partial input parser)
  in
  if actual > maximum then
    Alcotest.failf
      "%s allocated %.6f minor words per call, expected at most %.0f" name
      actual maximum

let failed_error input parser =
  match Parseff.parse ~consume:`Partial input parser with
  | Ok _ ->
      Alcotest.fail "expected a failed parse"
  | Error error ->
      error

let test_failed_parses () =
  check_failed_parse "char mismatch" 400. "y" (fun () -> Parseff.char 'x');
  check_failed_parse "unexpected end" 400. "" (fun () -> Parseff.char 'x');
  check_failed_parse "one_of alternatives" 640. "z" (fun () ->
      Parseff.one_of
        [
          (fun () -> Parseff.char 'x');
          (fun () -> Parseff.char 'y');
          (fun () -> Parseff.char 'w');
        ]
  )

let request_line () =
  ignore (Parseff.take_while ~at_least:1 (fun c -> c <> ' '));
  ignore (Parseff.char ' ');
  ignore (Parseff.take_while ~at_least:1 (fun c -> c <> ' '));
  ignore (Parseff.char ' ');
  Parseff.literal "HTTP/";
  Parseff.digit ()

let test_dropped_failures () =
  check_failed_parse "request line cut after 21 bytes" 120.
    "GET /index.html HTTP/" request_line;
  let literal = String.make 1024 'x' in
  check_failed_parse "literal mismatch at first byte" 120. "y" (fun () ->
      Parseff.literal literal
  );
  let line = String.make 39 'a' ^ "\n" in
  let input =
    String.concat "" (List.init 50 (fun _ -> line))
    ^ "#"
    ^ String.concat "" (List.init 50 (fun _ -> line))
  in
  check_failed_parse "failure after 2000 bytes of 4001" 120. input (fun () ->
      Parseff.skip_while (fun c -> c = 'a' || c = '\n');
      Parseff.end_of_input ()
  )

let test_render_error () =
  let error =
    failed_error "z" (fun () ->
        Parseff.one_of
          [ (fun () -> Parseff.char 'x'); (fun () -> Parseff.char 'y') ]
    )
  in
  let actual = words_per_call (fun () -> Parseff.render_error error) in
  if actual > 390. then
    Alcotest.failf
      "render_error allocated %.6f minor words per call, expected at most 390"
      actual

let test_stopping_failures () =
  check_words "many" 0. (fun () -> Parseff.many (fun () -> Parseff.char 'x'));
  check_words "sep_by" 0. (fun () ->
      Parseff.sep_by (fun () -> Parseff.char 'x') (fun () -> Parseff.char ',')
  );
  check_words "end_by" 5. (fun () ->
      Parseff.end_by (fun () -> Parseff.char 'x') (fun () -> Parseff.char ',')
  );
  check_words "many ~at_most" 0. (fun () ->
      Parseff.many ~at_most:3 (fun () -> Parseff.char 'x')
  );
  check_words "sep_by ~at_most" 7. (fun () ->
      Parseff.sep_by ~at_most:3
        (fun () -> Parseff.char 'x')
        (fun () -> Parseff.char ',')
  );
  check_words "end_by ~at_most" 7. (fun () ->
      Parseff.end_by ~at_most:3
        (fun () -> Parseff.char 'x')
        (fun () -> Parseff.char ',')
  );
  check_words "optional" 4. (fun () ->
      Parseff.optional (fun () -> Parseff.char 'x')
  );
  check_words "or_" 0. (fun () ->
      Parseff.or_ (fun () -> Parseff.char 'x') (fun () -> 'y')
  );
  check_words "optional expected_token" 4. (fun () ->
      Parseff.optional (fun () -> Parseff.expected_token ~upto:3 "token")
  );
  check_words "or_ expected_token" 0. (fun () ->
      Parseff.or_
        (fun () -> Parseff.expected_token ~upto:3 "token")
        (fun () -> 'y')
  );
  check_words "or_ expected_token ~help, again at one position" 0. (fun () ->
      Parseff.or_
        (fun () -> Parseff.expected_token ~help:"help" ~upto:3 "token")
        (fun () -> 'y')
  );
  check_words "or_ expected_token ~proposals, again at one position" 0.
    (fun () ->
      Parseff.or_
        (fun () ->
          Parseff.expected_token
            ~proposals:
              [ { target = { start = 0; stop = 0 }; replacement = "x" } ]
            ~upto:3 "token"
        )
        (fun () -> 'y')
  )

let test_count () =
  check_words "count" 52. (fun () -> Parseff.count 16 Parseff.position)

let test_fresh_parse () =
  let actual = words_per_call (fun () -> Parseff.parse "" Parseff.position) in
  if actual > 20. then
    Alcotest.failf "fresh parse allocated %.6f minor words, expected at most 20"
      actual

let test_choice_depth () =
  let rec nest depth p =
    if depth = 0 then
      p
    else
      nest (depth - 1) (fun () -> Parseff.or_ p Parseff.position)
  in
  let check depth limit =
    let parser = nest depth Parseff.position in
    let words = words_per_call (fun () -> Parseff.parse "" parser) in
    if words > limit then
      Alcotest.failf
        "choice depth %d allocated %.1f words, expected at most %.0f" depth
        words limit
  in
  check 4 29.;
  check 8 46.

let test_context_reuse () =
  let parser () =
    for _ = 1 to 8 do
      let _ = Parseff.context "field" Parseff.position in
      let _ = Parseff.context ~delimited:true "value" Parseff.position in
      ()
    done
  in
  let actual = words_per_call (fun () -> Parseff.parse "" parser) in
  if actual > 33. then
    Alcotest.failf
      "sibling contexts allocated %.6f minor words, expected at most 33" actual

let test_literal_success () =
  List.iter
    (fun text ->
      let input =
        String.concat ""
          (List.init (warmup_iterations + iterations) (fun _ -> text))
      in
      match
        Parseff.parse ~consume:`Partial input (fun () ->
            words_per_call (fun () -> Parseff.literal text)
        )
      with
      | Ok actual ->
          if actual > 0. then
            Alcotest.failf
              "literal %S allocated %.6f minor words per call, expected 0" text
              actual
      | Error error ->
          Alcotest.fail (Parseff.render_error error)
    )
    [ "\r\n"; "let"; "HTTP/"; "Content-Length" ]

let test_skip_until_success () =
  List.iter
    (fun term ->
      let text = " a * b *" ^ term in
      let input =
        String.concat ""
          (List.init (warmup_iterations + iterations) (fun _ -> text))
      in
      match
        Parseff.parse ~consume:`Partial input (fun () ->
            words_per_call (fun () ->
                Parseff.skip_until term;
                Parseff.literal term
            )
        )
      with
      | Ok actual ->
          if actual > 0. then
            Alcotest.failf
              "skip_until %S allocated %.6f minor words per call, expected 0"
              term actual
      | Error error ->
          Alcotest.fail (Parseff.render_error error)
    )
    [ "*/"; String.make 31 'a' ^ "b" ]

let test_scan_success () =
  let check name maximum text parser =
    let input =
      String.concat ""
        (List.init (warmup_iterations + iterations) (fun _ -> text))
    in
    match
      Parseff.parse ~consume:`Partial input (fun () ->
          words_per_call (fun () ->
              let v = parser () in
              let _ = Parseff.char ' ' in
              v
          )
      )
    with
    | Ok actual ->
        if actual > maximum then
          Alcotest.failf
            "%s allocated %.6f minor words per call, expected at most %.0f" name
            actual maximum
    | Error error ->
        Alcotest.fail (Parseff.render_error error)
  in
  let word c = c <> ' ' in
  let uword u = Uchar.to_int u <> 0x20 in
  let set = Parseff.Charset.of_predicate word in
  check "skip_while" 0. "abc " (fun () -> Parseff.skip_while word);
  let skip_word () = Parseff.skip_while word in
  let slice_word () = Parseff.Slice.take_while word in
  check "within on string input" 0. "abc " (fun () -> Parseff.within 3 skip_word);
  check "Slice.take_while inside within" 4. "abc " (fun () ->
      Parseff.within 3 slice_word
  );
  check "skip_while_in" 0. "abc " (fun () -> Parseff.skip_while_in set);
  let with_tabs =
    Parseff.Charset.of_predicate (fun c -> c = '\t' || (c > ' ' && c <> '\127'))
  in
  check "skip_while_in repeated tabs" 0.
    ("x" ^ String.make 96 '\t' ^ " ")
    (fun () -> Parseff.skip_while_in with_tabs);
  check "skip_while ~at_least" 0. "abc " (fun () ->
      Parseff.skip_while ~at_least:2 word
  );
  check "skip_while_in ~at_least" 0. "abc " (fun () ->
      Parseff.skip_while_in ~at_least:2 set
  );
  check "Slice.take_while" 4. "abc " (fun () -> Parseff.Slice.take_while word);
  check "Slice.take_while ~at_least" 4. "abc " (fun () ->
      Parseff.Slice.take_while ~at_least:2 word
  );
  check "Utf8.skip_while" 0. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.skip_while uword
  );
  check "Utf8.Slice.take_while" 4. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.Slice.take_while uword
  );
  check "Utf8.skip_while ~at_least" 0. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.skip_while ~at_least:2 uword
  );
  check "Utf8.Slice.take_while ~at_least" 4. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.Slice.take_while ~at_least:2 uword
  );
  check "take_while" 2. "abc " (fun () -> Parseff.take_while word);
  let ignore_piece (_ : Parseff.Slice.t) = () in
  check "Iter.take_while" 8. "abc " (fun () ->
      Parseff.Iter.take_while word ignore_piece
  );
  check "Iter.take_while_in" 8. "abc " (fun () ->
      Parseff.Iter.take_while_in set ignore_piece
  );
  check "take_while ~at_most" 2. "abc " (fun () ->
      Parseff.take_while ~at_most:8 word
  );
  check "skip_while ~at_most" 0. "abc " (fun () ->
      Parseff.skip_while ~at_most:8 word
  );
  check "skip_while_in ~at_most" 0. "abc " (fun () ->
      Parseff.skip_while_in ~at_most:8 set
  );
  check "take_while_in" 2. "abc " (fun () -> Parseff.take_while_in set);
  check "take_while_in bounded" 2. "abc " (fun () ->
      Parseff.take_while_in ~at_least:1 ~at_most:8 set
  );
  check "Slice.take_while_in bounded" 4. "abc " (fun () ->
      Parseff.Slice.take_while_in ~at_least:1 ~at_most:8 set
  );
  check "Slice.take_while ~at_most" 4. "abc " (fun () ->
      Parseff.Slice.take_while ~at_most:8 word
  );
  check "Utf8.take_while" 2. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.take_while uword
  );
  check "Utf8.take_while ~at_most" 2. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.take_while ~at_most:8 uword
  );
  check "Utf8.skip_while ~at_most" 0. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.skip_while ~at_most:8 uword
  );
  check "Utf8.Slice.take_while ~at_most" 4. "a\xc3\xa9 " (fun () ->
      Parseff.Utf8.Slice.take_while ~at_most:8 uword
  );
  let a () = Parseff.char 'a' in
  let comma () = Parseff.char ',' in
  check "many" 18. "aaa " (fun () -> Parseff.many a);
  check "many ~at_most" 20. "aaa " (fun () -> Parseff.many ~at_most:8 a);
  check "sep_by" 18. "a,a,a " (fun () -> Parseff.sep_by a comma);
  check "sep_by ~at_most" 25. "a,a,a " (fun () ->
      Parseff.sep_by ~at_most:8 a comma
  );
  check "end_by" 23. "a,a,a, " (fun () -> Parseff.end_by a comma);
  check "end_by ~at_most" 25. "a,a,a, " (fun () ->
      Parseff.end_by ~at_most:8 a comma
  );
  check "Utf8.skip_while ~at_least, swallowed" 4. "a\xc3\xa9 " (fun () ->
      let _ =
        Parseff.optional (fun () -> Parseff.Utf8.skip_while ~at_least:9 uword)
      in
      Parseff.Utf8.skip_while uword
  )

let reads = 100_000

let one_byte_source () =
  let sent = ref 0 in
  Parseff.Source.of_function (fun buf off _ ->
      if !sent = reads then
        0
      else begin
        Bytes.set buf off 'a';
        incr sent;
        1
      end
  )

let one_byte_chunks () =
  let sent = ref 0 in
  Parseff.Source.of_chunks (fun () ->
      if !sent = reads then
        None
      else begin
        incr sent;
        Some "a"
      end
  )

let skip_source source =
  Parseff.Source.parse ~consume:`Partial (source ()) (fun () ->
      Parseff.skip_while (fun _ -> true);
      Parseff.position ()
  )

let check_source_reads source =
  let _ = skip_source source in
  Gc.full_major ();
  let before = Gc.minor_words () in
  let result = skip_source source in
  let actual = (Gc.minor_words () -. before) /. Float.of_int reads in
  ( match result with
  | Ok consumed ->
      Alcotest.(check int) "consumed bytes" reads consumed
  | Error error ->
      Alcotest.fail (Parseff.render_error error)
  );
  if actual > 3. then
    Alcotest.failf
      "Source.parse allocated %.6f minor words per read, expected at most 3"
      actual

let test_source_reads () =
  check_source_reads one_byte_source;
  check_source_reads one_byte_chunks

let test_indexed_refills () =
  let reads = 4096 in
  let chunk = Some (String.make 64 'a') in
  let remaining = ref reads in
  let source =
    Parseff.Source.of_chunks (fun () ->
        if !remaining = 0 then
          None
        else begin
          decr remaining;
          chunk
        end
    )
  in
  let parser () =
    let _ = Parseff.location () in
    let before = Gc.allocated_bytes () in
    Parseff.skip_while (fun _ -> true);
    let bytes = Gc.allocated_bytes () -. before in
    ((Parseff.location ()).byte_col, bytes /. Float.of_int reads)
  in
  match Parseff.Source.parse source parser with
  | Ok (column, bytes) ->
      Alcotest.(check int) "column" ((64 * reads) + 1) column;
      if bytes > 80. then
        Alcotest.failf "indexed 64-byte refills allocated %.1f bytes per read"
          bytes
  | Error error ->
      Alcotest.fail (Parseff.render_error error)

let test_source_eof () =
  let chunk = String.make 8192 'x' in
  let src = Parseff.Source.of_seq (List.to_seq [ chunk; chunk ]) in
  let result =
    Parseff.Source.parse src (fun () ->
        let _ = Parseff.take (2 * String.length chunk) in
        let before = Gc.allocated_bytes () in
        Parseff.end_of_input ();
        Gc.allocated_bytes () -. before
    )
  in
  match result with
  | Ok bytes ->
      if bytes > 1024. then
        Alcotest.failf "end_of_input allocated %.0f bytes" bytes
  | Error error ->
      Alcotest.fail (Parseff.render_error error)

let test_utf8_in_frame () =
  let check ?at_most sample =
    let text = String.concat "" (List.init 256 (fun _ -> sample)) in
    let scan () =
      let before = Gc.minor_words () in
      Parseff.Utf8.skip_while ?at_most (fun _ -> true);
      Gc.minor_words () -. before
    in
    let parser () =
      let words = Parseff.within (String.length text) scan in
      Parseff.literal "end";
      words
    in
    match Parseff.parse (text ^ "end") parser with
    | Ok words ->
        if words > 4. then
          Alcotest.failf
            "UTF-8 scan of %s inside a frame allocated %.0f minor words" sample
            words
    | Error error ->
        Alcotest.fail (Parseff.render_error error)
  in
  check "😀";
  check "aé世😀";
  check ~at_most:1024 "aé世😀"

let head =
  "GET /api/v1/items?page=2&limit=50 HTTP/1.1\r\n\
   Host: api.example.com\r\n\
   User-Agent: Mozilla/5.0 (X11; Linux x86_64; rv:120.0) Gecko/20100101\r\n\
   Accept: application/json, text/plain, */*\r\n\
   Accept-Language: en-US,en;q=0.5\r\n\
   Accept-Encoding: gzip, deflate, br\r\n\
   Connection: keep-alive\r\n\
   Cookie: session=0123456789abcdef0123456789abcdef; theme=dark\r\n\
   Cache-Control: no-cache\r\n\
   X-Request-Id: 7f3c2a10-4b5e-4c1d-9a8b-0e6f5d4c3b2a\r\n\
   Referer: https://www.example.com/items\r\n\
   \r\n"

let rec head_lines count =
  let line = Parseff.take_while (fun c -> c <> '\r') in
  Parseff.literal "\r\n";
  if line = "" then
    count
  else
    head_lines (count + 1)

let parse_head source =
  match
    Parseff.Source.parse ~consume:`Partial source (fun () -> head_lines 0)
  with
  | Ok 11 ->
      ()
  | Ok n ->
      Alcotest.failf "parsed %d lines, expected 11" n
  | Error error ->
      Alcotest.fail (Parseff.render_error error)

let words_per_head parse =
  for _ = 1 to warmup_iterations do
    parse ()
  done;
  Gc.full_major ();
  let heads = 10_000 in
  let before = Gc.minor_words () in
  for _ = 1 to heads do
    parse ()
  done;
  (Gc.minor_words () -. before) /. Float.of_int heads

let head_function ?initial_buffer_size () =
  let pos = ref 0 in
  Parseff.Source.of_function ?initial_buffer_size (fun buf off len ->
      let n = min len (String.length head - !pos) in
      Bytes.blit_string head !pos buf off n;
      pos := !pos + n;
      n
  )

let test_source_choice () =
  let chunk = Seq.return "GET " in
  let get () = Parseff.literal "GET " in
  let post () = Parseff.literal "POST " in
  let method_ () = Parseff.or_ get post in
  let nested () = Parseff.or_ method_ (fun () -> Parseff.literal "PUT ") in
  let check name source parser limit =
    let words =
      words_per_head (fun () ->
          let src = source () in
          match Parseff.Source.parse ~consume:`Partial src parser with
          | Ok () ->
              ()
          | Error e ->
              Alcotest.fail (Parseff.render_error e)
      )
    in
    if words > limit then
      Alcotest.failf "%s allocated %.1f minor words, expected at most %.0f" name
        words limit
  in
  let seq () = Parseff.Source.of_seq chunk in
  check "string literal" (fun () -> Parseff.Source.of_string "GET ") get 32.;
  check "literal" seq get 57.;
  check "choice" seq method_ 70.;
  check "nested choice" seq nested 70.

let test_one_chunk_head () =
  let fn = words_per_head (fun () -> parse_head (head_function ())) in
  let seq =
    words_per_head (fun () ->
        parse_head (Parseff.Source.of_seq (Seq.return head))
    )
  in
  if seq > 250. || seq > fn /. 2. then
    Alcotest.failf
      "of_seq with the %d-byte head as one chunk allocated %.1f minor words \
       per parse, of_function %.1f; expected at most 250 and at most half"
      (String.length head) seq fn

let test_split_head () =
  let first = String.sub head 0 200 in
  let rest = String.sub head 200 (String.length head - 200) in
  let chunks = List.to_seq [ first; rest ] in
  let words =
    words_per_head (fun () -> parse_head (Parseff.Source.of_seq chunks))
  in
  if words > 205. then
    Alcotest.failf "two-read head allocated %.1f minor words" words

let test_bigstring_inputs () =
  let slice input =
    let len = String.length input in
    let buf = Bigarray.(Array1.create char c_layout len) in
    String.iteri (Bigarray.Array1.set buf) input;
    Some (buf, 0, len)
  in
  let chunk = slice head in
  let words =
    words_per_head (fun () ->
        parse_head (Parseff.Source.of_bigstring_chunks (fun () -> chunk))
    )
  in
  let budget =
    100.
    +. (Float.of_int (String.length head * 16) /. Float.of_int Sys.word_size)
  in
  if words > budget then
    Alcotest.failf "bigstring head: %.1f minor words, expected at most %.1f"
      words budget;
  let chunk = slice (String.make 4096 'x') in
  let remaining = ref 256 in
  let src =
    Parseff.Source.of_bigstring_chunks (fun () ->
        if !remaining = 0 then
          None
        else begin
          decr remaining;
          chunk
        end
    )
  in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let result =
    Parseff.Source.parse src (fun () ->
        Parseff.skip_while (fun c -> c = 'x');
        Parseff.position ()
    )
  in
  let bytes = Gc.allocated_bytes () -. before in
  Alcotest.(check (result int reject)) "consumed" (Ok (1 lsl 20)) result;
  if bytes > 131072. then
    Alcotest.failf "1 MiB of bigstring slices allocated %.0f bytes" bytes

let feed_head chunks =
  let t = Parseff.Push.parse (fun () -> head_lines 0) in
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
  match go chunks with
  | Ok (11, "") ->
      ()
  | Ok (n, rest) ->
      Alcotest.failf "parsed %d lines with leftover %S, expected 11 and none" n
        rest
  | Error error ->
      Alcotest.fail (Parseff.render_error error)

let test_partial_head () =
  let check name maximum chunks =
    let actual = words_per_head (fun () -> feed_head chunks) in
    if actual > maximum then
      Alcotest.failf
        "Push.parse with the %d-byte head %s allocated %.1f minor words per \
         parse, expected at most %.0f"
        (String.length head) name actual maximum
  in
  let chunk_size = 64 in
  let chunks =
    List.init
      ((String.length head + chunk_size - 1) / chunk_size)
      (fun i ->
        let off = i * chunk_size in
        String.sub head off (min chunk_size (String.length head - off))
      )
  in
  check "in one chunk" 160. [ head ];
  check "in 64-byte chunks" 400. chunks

let test_push_unconsumed_chunk () =
  let chunk = String.make 262_144 'x' in
  let check name parser =
    let t = Parseff.Push.parse parser in
    let before = Gc.allocated_bytes () in
    let result = Parseff.Push.feed t chunk in
    let bytes = Gc.allocated_bytes () -. before in
    match result with
    | Done (Ok ((), rest)) when rest = chunk ->
        if bytes > 4096. then
          Alcotest.failf "%s allocated %.0f bytes for an unconsumed chunk" name
            bytes
    | _ ->
        Alcotest.failf "%s did not return the whole chunk" name
  in
  check "no read" (fun () -> ());
  check "lookahead" (fun () ->
      Parseff.look_ahead (fun () -> Parseff.literal "xx")
  )

let test_push_waits () =
  let parser () =
    Parseff.skip_while (fun c -> c = 'x');
    Parseff.any_char ()
  in
  let run chunk n =
    let t = Parseff.Push.parse parser in
    for _ = 1 to n do
      match Parseff.Push.feed t chunk with
      | Await ->
          ()
      | Done _ ->
          Alcotest.fail "expected Await before the terminator"
    done;
    match Parseff.Push.feed t "a" with
    | Done (Ok ('a', "")) ->
        ()
    | _ ->
        Alcotest.fail "expected the next byte"
  in
  let check chunk limit =
    let cost n = words_per_head (fun () -> run chunk n) in
    let per_wait = (cost 96 -. cost 32) /. 64. in
    if per_wait > limit then
      Alcotest.failf
        "Push.feed %S allocated %.2f minor words per wait, expected at most \
         %.0f"
        chunk per_wait limit
  in
  check "" 0.;
  check "x" 6.

let pipelined = 100

let chunks_each_heads chunk =
  let count = ref 0 in
  let on_value lines =
    if lines <> 11 then Alcotest.failf "parsed %d lines, expected 11" lines;
    incr count;
    `Continue
  in
  let push, _ = Parseff.Push.parse_each ~on_value (fun () -> head_lines 0) in
  ( match push (Some chunk) with
  | Parseff.Push.Await ->
      ()
  | _ ->
      Alcotest.fail "expected Await after the chunk"
  );
  ( match push None with
  | Parseff.Push.Ended ->
      ()
  | _ ->
      Alcotest.fail "expected Ended"
  );
  if !count <> pipelined then
    Alcotest.failf "parsed %d heads, expected %d" !count pipelined

let test_chunks_each_heads () =
  let chunk = String.concat "" (List.init pipelined (fun _ -> head)) in
  let partial = words_per_head (fun () -> feed_head [ head ]) in
  let runs = 200 in
  for _ = 1 to 10 do
    chunks_each_heads chunk
  done;
  Gc.full_major ();
  let before = Gc.minor_words () in
  for _ = 1 to runs do
    chunks_each_heads chunk
  done;
  let each = (Gc.minor_words () -. before) /. Float.of_int (runs * pipelined) in
  if partial <= 80. then
    Alcotest.failf
      "Push.parse allocated %.1f minor words per head, so the bound of 80 does \
       not show the cost of a fiber per head"
      partial;
  if each > 80. then
    Alcotest.failf
      "Push.parse_each with %d pipelined %d-byte heads in one chunk allocated \
       %.1f minor words per head, Push.parse %.1f; expected at most 80"
      pipelined (String.length head) each partial

let test_head_in_large_chunk () =
  let chunk = head ^ String.make 1_000_000 'x' in
  let parse () = parse_head (Parseff.Source.of_seq (Seq.return chunk)) in
  for _ = 1 to 100 do
    parse ()
  done;
  let parses = 1_000 in
  let before = Gc.allocated_bytes () in
  for _ = 1 to parses do
    parse ()
  done;
  let actual = (Gc.allocated_bytes () -. before) /. Float.of_int parses in
  if actual > 6_500. then
    Alcotest.failf
      "the head in a %d-byte chunk allocated %.0f bytes per parse, expected at \
       most 6500"
      (String.length chunk) actual

let first_read_source data first =
  let sent = ref 0 in
  Parseff.Source.of_function (fun buf off len ->
      let want =
        if !sent = 0 then
          first
        else
          len
      in
      let n = min (min want len) (String.length data - !sent) in
      Bytes.blit_string data !sent buf off n;
      sent := !sent + n;
      n
  )

let direct_major_words () =
  let _, promoted, major = Gc.counters () in
  major -. promoted

let direct_major_words_per_call f =
  run_n warmup_iterations f;
  Gc.full_major ();
  let before = direct_major_words () in
  run_n iterations f;
  (direct_major_words () -. before) /. Float.of_int iterations

let check_first_read first =
  let data = head ^ String.make (4 * first) 'x' in
  let actual =
    direct_major_words_per_call (fun () ->
        parse_head (first_read_source data first)
    )
  in
  if actual > 50. then
    Alcotest.failf
      "a first read of %d bytes allocated %.1f words on the major heap per \
       parse, expected at most 50"
      first actual

let test_short_message () =
  check_first_read 1100;
  check_first_read 1500

let test_small_buffer_size () =
  let default = words_per_call (fun () -> parse_head (head_function ())) in
  let small =
    words_per_call (fun () ->
        parse_head (head_function ~initial_buffer_size:512 ())
    )
  in
  if small > default -. 150. then
    Alcotest.failf
      "a request head allocated %.1f minor words per parse with \
       ~initial_buffer_size:512 and %.1f with the default, expected at least \
       150 fewer"
      small default

let word_and_space () =
  ignore (Parseff.take_while ~at_least:1 (fun c -> c >= 'a' && c <= 'z'));
  ignore (Parseff.char ' ')

let words_allocated ~window ~record size =
  let input = String.concat "" (List.init (size / 5) (fun _ -> "abcd ")) in
  let parser () =
    if record = 0 then
      ignore (Parseff.many word_and_space)
    else
      for _ = 1 to size / record do
        match
          Parseff.capture (fun () ->
              for _ = 1 to record / 5 do
                word_and_space ()
              done
          )
        with
        | Ok () ->
            ()
        | Error error ->
            Alcotest.fail (Parseff.render_error error)
      done
  in
  let sent = ref 0 in
  let source =
    Parseff.Source.of_function (fun buf off len ->
        if !sent = String.length input || len = 0 then
          0
        else begin
          Bytes.set buf off input.[!sent];
          incr sent;
          1
        end
    )
  in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  ( match
      Parseff.Source.parse ~backtrack_window:window source (fun () ->
          parser ();
          Parseff.end_of_input ()
      )
    with
  | Ok () ->
      ()
  | Error error ->
      Alcotest.fail (Parseff.render_error error)
  );
  (Gc.allocated_bytes () -. before) /. Float.of_int (Sys.word_size / 8)

let test_one_byte_reads () =
  let growth ~window ~record size =
    let small = words_allocated ~window ~record size in
    let large = words_allocated ~window ~record (4 * size) in
    if large > 8. *. small then
      Alcotest.failf
        "words on reads of 1 byte with ~backtrack_window:%d and records of %d \
         bytes allocated %.0f words for %d bytes and %.0f for %d bytes, \
         expected at most 8 times more"
        window record small size large (4 * size)
  in
  growth ~window:64 ~record:0 4_000;
  growth ~window:64 ~record:40 4_000;
  growth ~window:65536 ~record:0 16_000;
  growth ~window:65536 ~record:16_000 16_000;
  let size = 200_000 in
  List.iter
    (fun (small_record, large_record) ->
      let small = words_allocated ~window:64 ~record:small_record size in
      let large = words_allocated ~window:65536 ~record:large_record size in
      if large > 1.5 *. small then
        Alcotest.failf
          "words on %d bytes read 1 byte at a time allocated %.0f words with \
           ~backtrack_window:64 and records of %d bytes, and %.0f words with \
           ~backtrack_window:65536 and records of %d bytes, expected at most \
           1.5 times more"
          size small small_record large large_record
    )
    [ (0, 0); (40, 40_000) ]

let head_and_body = head ^ String.make 4000 'x'

let full_source ?initial_buffer_size () =
  let pos = ref 0 in
  Parseff.Source.of_function ?initial_buffer_size (fun buf off len ->
      let n = min len (String.length head_and_body - !pos) in
      Bytes.blit_string head_and_body !pos buf off n;
      pos := !pos + n;
      n
  )

let test_full_first_read () =
  let check name initial_buffer_size =
    let actual =
      direct_major_words_per_call (fun () ->
          parse_head (full_source ?initial_buffer_size ())
      )
    in
    if actual > 50. then
      Alcotest.failf
        "a request head after a full first read allocated %.1f words directly \
         on the major heap per parse with %s, expected at most 50"
        actual name
  in
  check "~initial_buffer_size:512" (Some 512);
  check "the default size" None

let digit () = Char.code (Parseff.any_char ()) - Char.code '0'

let token c build () =
  ignore (Parseff.char c);
  build

let add = Parseff.infix_left (token '+' ( + ))
let mul = Parseff.infix_left (token '*' ( * ))

let table = Parseff.[ [ add; infix_left (token '-' ( - )) ]; [ mul ] ]

let token_table =
  Parseff.
    [
      [
        infix_left ~token:"+" (fun () -> ( + ));
        infix_left ~token:"-" (fun () -> ( - ));
      ];
      [ infix_left ~token:"*" (fun () -> ( * )) ];
    ]

let operator () =
  match Parseff.peek_char () with
  | Some '+' ->
      Some (1, add)
  | Some '*' ->
      Some (2, mul)
  | _ ->
      None

let parse_words input parser =
  words_per_call (fun () -> Parseff.parse ~consume:`Partial input parser)

let test_operators () =
  let operand = parse_words "1" digit in
  List.iter
    (fun (name, maximum, input, parser) ->
      let actual = parse_words input parser -. operand in
      if actual > maximum then
        Alcotest.failf
          "%s on %S allocated %.6f minor words more than its operand, expected \
           at most %.0f"
          name input actual maximum
    )
    [
      ("expression", 46., "1", fun () -> Parseff.expression ~operand:digit table);
      ( "expression",
        60.,
        "1+2+3",
        fun () -> Parseff.expression ~operand:digit table
      );
      ( "expression",
        67.,
        "1+2*3+4",
        fun () -> Parseff.expression ~operand:digit table
      );
      ( "expression with ~token",
        46.,
        "1",
        fun () -> Parseff.expression ~operand:digit token_table
      );
      ( "expression with ~token",
        66.,
        "1+2+3",
        fun () -> Parseff.expression ~operand:digit token_table
      );
      ("precedence", 13., "1", fun () -> Parseff.precedence ~operator digit);
      ("precedence", 39., "1+2+3", fun () -> Parseff.precedence ~operator digit);
      ( "precedence",
        49.,
        "1+2*3+4",
        fun () -> Parseff.precedence ~operator digit
      );
    ]

let short_lines = 80_000

let line_input =
  String.concat ""
    (List.init short_lines (fun i -> Printf.sprintf "line %07d\n" i))

let check_bytes_per_line ?backtrack_window name src =
  let line () =
    Parseff.skip_while (fun c -> c <> '\n');
    ignore (Parseff.char '\n')
  in
  let before = Gc.allocated_bytes () in
  let lines = ref 0 in
  while Parseff.Source.offset src < String.length line_input do
    match Parseff.Source.parse ?backtrack_window ~consume:`Partial src line with
    | Ok () ->
        incr lines
    | Error e ->
        Alcotest.fail (Parseff.render_error e)
  done;
  let per_line = (Gc.allocated_bytes () -. before) /. Float.of_int !lines in
  Alcotest.(check int) (name ^ " lines") short_lines !lines;
  if per_line > 1024. then
    Alcotest.failf
      "%s allocated %.0f bytes per Source.parse of a 13-byte line, expected at \
       most 1024"
      name per_line

let test_parse_loop_of_string () =
  check_bytes_per_line "of_string" (Parseff.Source.of_string line_input)

let test_parse_loop_large_window () =
  check_bytes_per_line ~backtrack_window:(1 lsl 21) "one chunk"
    (Parseff.Source.of_seq (Seq.return line_input))

(* Slices at an odd offset, of each length class: below 4, below 8, 8, and
   more than 8 bytes. *)
let test_slice_keys () =
  List.iter
    (fun n ->
      let key = String.init n (fun i -> Char.chr (97 + i)) in
      let slice =
        match
          Parseff.parse ("#" ^ key) (fun () ->
              let _ = Parseff.char '#' in
              Parseff.Slice.take n
          )
        with
        | Ok slice ->
            slice
        | Error error ->
            Alcotest.fail (Parseff.render_error error)
      in
      let other = Parseff.Slice.of_string key in
      let check name f =
        let actual = words_per_call f in
        if actual > 0. then
          Alcotest.failf "%s on %d bytes allocated %.6f minor words per call"
            name n actual
      in
      check "Slice.hash" (fun () -> Parseff.Slice.hash slice);
      check "Slice.equal" (fun () -> Parseff.Slice.equal slice other)
    )
    [ 0; 3; 7; 8; 17 ]

let test_charset_setup () =
  let check name pred =
    let before = Gc.minor_words () in
    let _ = Sys.opaque_identity (Parseff.Charset.of_predicate pred) in
    let words = Gc.minor_words () -. before in
    if words > 160. then
      Alcotest.failf "%s allocated %.0f minor words, expected at most 160" name
        words
  in
  check "digits" (fun c -> c >= '0' && c <= '9');
  check "field bytes" (fun c -> c = '\t' || (c >= ' ' && c <> '\127'))

let test_peek_ahead () =
  let check name f =
    match
      Parseff.parse ~consume:`Partial "a=b" (fun () -> words_per_call f)
    with
    | Ok actual ->
        if actual > 0. then
          Alcotest.failf "%s allocated %.6f minor words per call, expected none"
            name actual
    | Error error ->
        Alcotest.fail (Parseff.render_error error)
  in
  check "peek_char ()" (fun () -> Parseff.peek_char ());
  check "peek_char ~ahead:1 ()" (fun () -> Parseff.peek_char ~ahead:1 ())

let () =
  Alcotest.run "Allocations"
    [
      ( "failure paths",
        [
          Alcotest.test_case "stopping failures" `Quick test_stopping_failures;
          Alcotest.test_case "count" `Quick test_count;
          Alcotest.test_case "failed parses" `Quick test_failed_parses;
          Alcotest.test_case "dropped failed parses" `Quick
            test_dropped_failures;
          Alcotest.test_case "render_error" `Quick test_render_error;
        ]
      );
      ( "success paths",
        [
          Alcotest.test_case "fresh parse" `Quick test_fresh_parse;
          Alcotest.test_case "nested choices" `Quick test_choice_depth;
          Alcotest.test_case "sibling contexts" `Quick test_context_reuse;
          Alcotest.test_case "literal" `Quick test_literal_success;
          Alcotest.test_case "skip_until" `Quick test_skip_until_success;
          Alcotest.test_case "scans" `Quick test_scan_success;
          Alcotest.test_case "Charset.of_predicate" `Quick test_charset_setup;
          Alcotest.test_case "UTF-8 inside a frame" `Quick test_utf8_in_frame;
          Alcotest.test_case "Slice.hash and Slice.equal" `Quick test_slice_keys;
          Alcotest.test_case "peek_char ~ahead" `Quick test_peek_ahead;
        ]
      );
      ( "operators",
        [ Alcotest.test_case "expression and precedence" `Quick test_operators ]
      );
      ( "source reads",
        [
          Alcotest.test_case "one byte per read" `Quick test_source_reads;
          Alcotest.test_case "indexed refills" `Quick test_indexed_refills;
          Alcotest.test_case "end of input" `Quick test_source_eof;
          Alcotest.test_case "source choice" `Quick test_source_choice;
          Alcotest.test_case "head as one chunk" `Quick test_one_chunk_head;
          Alcotest.test_case "head in two chunks" `Quick test_split_head;
          Alcotest.test_case "bigstring inputs" `Quick test_bigstring_inputs;
          Alcotest.test_case "head with Push.parse" `Quick test_partial_head;
          Alcotest.test_case "unconsumed push chunk" `Quick
            test_push_unconsumed_chunk;
          Alcotest.test_case "Push.feed waits" `Quick test_push_waits;
          Alcotest.test_case "pipelined heads with Push.parse_each" `Quick
            test_chunks_each_heads;
          Alcotest.test_case "head in a large chunk" `Quick
            test_head_in_large_chunk;
          Alcotest.test_case "short message" `Quick test_short_message;
          Alcotest.test_case "small initial_buffer_size" `Quick
            test_small_buffer_size;
          Alcotest.test_case "full first read" `Quick test_full_first_read;
          Alcotest.test_case "words on reads of 1 byte" `Quick
            test_one_byte_reads;
          Alcotest.test_case "Source.parse loop on of_string" `Quick
            test_parse_loop_of_string;
          Alcotest.test_case "Source.parse loop with a large window" `Quick
            test_parse_loop_large_window;
        ]
      );
    ]
