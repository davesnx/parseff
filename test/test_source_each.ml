let bytes_src ?(chunk = 1) data =
  let p = ref 0 in
  Parseff.Source.of_function ?initial_buffer_size:Buffer_size_env.buffer_size
    (fun b o len ->
      let n = min (min chunk len) (String.length data - !p) in
      Bytes.blit_string data !p b o n;
      p := !p + n;
      n
  )

let digits () =
  Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9') ~label:"digit"

let line () =
  let v = digits () in
  ignore (Parseff.char '\n');
  v

let show = function
  | Ok v ->
      "ok " ^ v
  | Error e ->
      Printf.sprintf "error %d %s" e.Parseff.range.start
        (Parseff.error_message e)

let collect seq = List.map show (List.of_seq seq)

let test_values_one_byte_chunks () =
  Alcotest.(check (list string))
    "values"
    [ "ok 1"; "ok 22"; "ok 333" ]
    (collect (Parseff.Source.parse_each (bytes_src "1\n22\n333\n") line))

let test_empty_source () =
  Alcotest.(check (list string))
    "no values" []
    (collect (Parseff.Source.parse_each (bytes_src "") line))

let test_ref_ownership_per_value () =
  let cell = Parseff.Ref.create "" in
  let parser () =
    let v = line () in
    Parseff.Ref.set cell v;
    Alcotest.check_raises "inner parse"
      (Invalid_argument "Parseff.Ref.set: another running parse uses this cell")
      (fun () ->
        let _ = Parseff.parse "" (fun () -> Parseff.Ref.set cell "nested") in
        ()
    );
    Parseff.Ref.get cell
  in
  let values =
    Parseff.Source.parse_each (bytes_src ~chunk:8 "1\n2\n3\n") parser
  in
  let read result =
    Parseff.Ref.set cell "between";
    show result
  in
  Alcotest.(check (list string))
    "values" [ "ok 1"; "ok 2"; "ok 3" ]
    (List.of_seq (Seq.map read values))

let lookahead_words ?(fail_on = "") () =
  let current = ref None in
  let started = ref false in
  let read_word () =
    Parseff.skip_whitespace ();
    match Parseff.take_while (fun c -> c >= 'a' && c <= 'z') with
    | "" ->
        None
    | w ->
        Some w
  in
  let element () =
    if not !started then begin
      started := true;
      current := read_word ()
    end;
    match !current with
    | None ->
        Parseff.fail "no word"
    | Some w when w = fail_on ->
        Parseff.fail "bad word"
    | Some w ->
        current := read_word ();
        w
  in
  let pending () = Option.is_some !current in
  (element, pending)

let test_pending_returns_held_value () =
  let element, pending = lookahead_words () in
  Alcotest.(check (list string))
    "the last word is returned"
    [ "ok one"; "ok two"; "ok three" ]
    (collect
       (Parseff.Source.parse_each ~pending (bytes_src "one two three") element)
    )

let test_without_pending_held_value_is_lost () =
  let element, _ = lookahead_words () in
  Alcotest.(check (list string))
    "the sequence ends when no input remains" [ "ok one"; "ok two" ]
    (collect (Parseff.Source.parse_each (bytes_src "one two three") element))

let test_pending_only_asked_at_end () =
  let element, pending = lookahead_words () in
  let asked = ref [] in
  let source = bytes_src "one two three" in
  let pending () =
    let p = pending () in
    asked := p :: !asked;
    p
  in
  ignore (collect (Parseff.Source.parse_each ~pending source element));
  Alcotest.(check (list bool)) "asked twice" [ false; true ] !asked

let test_pending_error_ends () =
  let element, pending = lookahead_words ~fail_on:"three" () in
  Alcotest.(check (list string))
    "an error on the held value ends the sequence"
    [ "ok one"; "ok two"; "error 13 bad word" ]
    (collect
       (Parseff.Source.parse_each ~pending (bytes_src "one two three") element)
    )

let test_pending_empty_source () =
  let calls = ref 0 in
  let pending () =
    incr calls;
    !calls = 1
  in
  Alcotest.(check (list string))
    "one run on empty input" [ "ok held" ]
    (collect
       (Parseff.Source.parse_each ~pending (bytes_src "") (fun () -> "held"))
    )

let test_pending_never_drained () =
  Alcotest.(check (list string))
    "the second zero-width held value is an error"
    [ "ok held"; "error 0 the parser consumed no input" ]
    (collect
       (Seq.take 1000
          (Parseff.Source.parse_each
             ~pending:(fun () -> true)
             (bytes_src "")
             (fun () -> "held")
          )
       )
    )

let test_error_of_each_value () =
  let parser () =
    let v = digits () in
    ignore (Parseff.optional (fun () -> Parseff.char ' '));
    v
  in
  Alcotest.(check (list string))
    "own error"
    [ "ok 12"; "error 2 expected digit, found 'x'" ]
    (collect (Parseff.Source.parse_each (bytes_src "12x") parser))

let test_doc_example () =
  let record () =
    let id = Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9') in
    let _ = Parseff.char '\n' in
    int_of_string id
  in
  let ids source =
    Parseff.Source.parse_each source record
    |> Seq.filter_map Result.to_option
    |> List.of_seq
  in
  let text = "1\n22\n333\n" in
  Alcotest.(check (list int))
    "of_string" [ 1; 22; 333 ]
    (ids (Parseff.Source.of_string text));
  Alcotest.(check (list int))
    "one-byte chunks" [ 1; 22; 333 ]
    (ids (bytes_src text))

let raises_invalid name f =
  match f () with
  | _ ->
      Alcotest.failf "%s: no exception" name
  | exception Invalid_argument _ ->
      ()

let test_force_twice () =
  let seq = Parseff.Source.parse_each (bytes_src "1\n2\n") line in
  match seq () with
  | Seq.Cons (Ok "1", rest) -> (
      raises_invalid "head again" seq;
      match rest () with
      | Seq.Cons (Ok "2", rest) ->
          Alcotest.(check (list string)) "end" [] (collect rest);
          raises_invalid "end again" rest
      | _ ->
          Alcotest.fail "second value"
    )
  | _ ->
      Alcotest.fail "first value"

let test_no_progress () =
  let parser () = Option.value ~default:"-" (Parseff.optional digits) in
  Alcotest.(check (list string))
    "stops with an error"
    [ "ok 12"; "error 2 the parser consumed no input" ]
    (collect (Seq.take 3 (Parseff.Source.parse_each (bytes_src "12x") parser)))

let error_input = "1\n22\nx3\n4\n"

let test_error_location () =
  let show_loc = function
    | Ok v ->
        "ok " ^ v
    | Error e ->
        let l = Option.get e.Parseff.location in
        Printf.sprintf "error %d %d:%d %s" l.offset l.line l.byte_col
          (Parseff.error_message e)
  in
  Alcotest.(check (list string))
    "absolute"
    [ "ok 1"; "ok 22"; "error 5 3:1 expected digit, found 'x'" ]
    (List.map show_loc
       (List.of_seq (Parseff.Source.parse_each (bytes_src error_input) line))
    )

let test_render_error () =
  let single_parse_error =
    match
      Parseff.Source.parse (bytes_src error_input) (fun () ->
          ignore (line ());
          ignore (line ());
          line ()
      )
    with
    | Error e ->
        e
    | Ok _ ->
        Alcotest.fail "one Source.parse call succeeded"
  in
  match
    List.of_seq (Parseff.Source.parse_each (bytes_src error_input) line)
  with
  | [ Ok _; Ok _; Error e ] ->
      Alcotest.(check string)
        "with source"
        (Parseff.render_error ~source:error_input single_parse_error)
        (Parseff.render_error ~source:error_input e);
      Alcotest.(check string)
        "kept excerpt"
        (Parseff.render_error single_parse_error)
        (Parseff.render_error e)
  | _ ->
      Alcotest.fail "unexpected elements"

let test_location_after_compaction () =
  let input =
    String.concat "" (List.init 1000 (fun i -> Printf.sprintf "%d\n" i)) ^ "x\n"
  in
  match
    List.of_seq
      (Seq.drop 1000
         (Parseff.Source.parse_each ~backtrack_window:16
            (bytes_src ~chunk:7 input) line
         )
      )
  with
  | [ Error e ] ->
      let l = Option.get e.Parseff.location in
      Alcotest.(check (list int))
        "offset line col"
        [ String.length input - 2; 1001; 1 ]
        [ l.offset; l.line; l.byte_col ];
      Alcotest.(check string)
        "excerpt"
        "1001:1: [error] expected digit, found 'x'\n\
         1000 | 999\n\
         1001 | x\n\
        \     | ^"
        (Parseff.render_error e)
  | _ ->
      Alcotest.fail "expected one error after 1000 values"

let token_value () =
  let v =
    Parseff.recognize (fun () ->
        ignore (Parseff.satisfy (fun c -> c >= 'a' && c <= 'z'));
        ignore (Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9'))
    )
  in
  ignore (Parseff.char ';');
  v

let test_read_ahead_kept () =
  let input = "a1;b22;c333;d4;" in
  List.iter
    (fun (window, chunk) ->
      Alcotest.(check (list string))
        (Printf.sprintf "window %d chunk %d" window chunk)
        [ "ok a1"; "ok b22"; "ok c333"; "ok d4" ]
        (collect
           (Parseff.Source.parse_each ~backtrack_window:window
              (bytes_src ~chunk input) token_value
           )
        )
    )
    [
      (5, 1);
      (5, 2);
      (5, 3);
      (6, 1);
      (16, 1);
      (16, 3);
      (16, 4096);
      (65536, 1);
      (65536, 4096);
    ];
  Alcotest.(check (list string))
    "window 4"
    [ "ok a1"; "ok b22"; "error 8 backtrack window of 4 bytes exceeded" ]
    (collect
       (Parseff.Source.parse_each ~backtrack_window:4 (bytes_src ~chunk:1 input)
          token_value
       )
    );
  Alcotest.(check (list string))
    "of_string"
    [ "ok a1"; "ok b22"; "ok c333"; "ok d4" ]
    (collect
       (Parseff.Source.parse_each (Parseff.Source.of_string input) token_value)
    )

let test_diagnostics_per_value () =
  let diags = Parseff.Diagnostics.create () in
  let parser () =
    let v = digits () in
    if String.length v > 1 then Parseff.warn (Warning.W v);
    ignore
      (Parseff.or_
         (fun () ->
           Parseff.warn (Warning.W "dropped");
           Parseff.char ';'
         )
         (fun () -> Parseff.char '\n')
      );
    v
  in
  let seen () =
    let entries = Parseff.Diagnostics.to_list diags in
    Alcotest.(check int)
      "diagnostic count after rewind" (List.length entries)
      (Parseff.Diagnostics.length diags);
    List.map
      (fun (d : Parseff.error) ->
        Printf.sprintf "%d:%s" d.range.start (Warning.text d)
      )
      entries
  in
  let rec walk acc seq =
    match seq () with
    | Seq.Nil ->
        List.rev (("end", seen ()) :: acc)
    | Seq.Cons (r, rest) ->
        walk ((show r, seen ()) :: acc) rest
  in
  Alcotest.(check (list (pair string (list string))))
    "emptied at each force"
    [
      ("ok 1", []);
      ("ok 22", [ "4:22" ]);
      ("ok 333", [ "8:333" ]);
      ("error 11 expected '\\n' or ';', found 'x'", [ "11:55" ]);
      ("end", []);
    ]
    (walk []
       (Parseff.Source.parse_each ~diagnostics:diags
          (bytes_src "1\n22\n333\n55x")
          parser
       )
    )

let test_trace_across_values () =
  let events = ref [] in
  let trace (e : Parseff.trace_event) =
    let s =
      match e with
      | Parseff.Enter { name; pos; _ } ->
          Printf.sprintf "enter %s %d" name pos
      | Parseff.Return { name; start; stop; _ } ->
          Printf.sprintf "exit %s %d %d" name start stop
      | Parseff.Fail { name; start; pos; _ } ->
          Printf.sprintf "fail %s %d %d" name start pos
      | Parseff.Captured { start; error } ->
          Printf.sprintf "captured %d %s" start (Parseff.error_message error)
      | _ ->
          "other event"
    in
    events := s :: !events
  in
  let parser () = Parseff.context "value" line in
  Alcotest.(check (list string))
    "values"
    [ "ok 1"; "ok 22"; "ok 333" ]
    (collect
       (Parseff.Source.parse_each ~trace (bytes_src "1\n22\n333\n") parser)
    );
  Alcotest.(check (list string))
    "events"
    [
      "enter value 0";
      "exit value 0 2";
      "enter value 2";
      "exit value 2 5";
      "enter value 5";
      "exit value 5 9";
    ]
    (List.rev !events)

let repeated_chunks ~count block =
  let sent = ref 0 in
  Parseff.Source.of_chunks (fun () ->
      if !sent >= count then
        None
      else begin
        incr sent;
        Some block
      end
  )

let test_paused_chunk_lifetime () =
  let chunk = Weak.create 1 in
  let read = ref 0 in
  let src =
    Parseff.Source.of_chunks (fun () ->
        incr read;
        match !read with
        | 1 ->
            let s = String.make 100_000 'x' in
            Weak.set chunk 0 (Some s);
            Some s
        | 2 ->
            Some "end"
        | _ ->
            None
    )
  in
  let rest =
    match Parseff.Source.parse_each src Parseff.any_char () with
    | Seq.Cons (Ok 'x', rest) ->
        rest
    | _ ->
        Alcotest.fail "expected the first byte"
  in
  let drain () =
    Parseff.skip_while (fun c -> c = 'x');
    Parseff.literal "end"
  in
  ( match Parseff.Source.parse src drain with
  | Ok () ->
      ()
  | Error e ->
      Alcotest.fail (Parseff.render_error e)
  );
  Gc.full_major ();
  Alcotest.(check bool) "released oversized chunk" false (Weak.check chunk 0);
  Alcotest.(check bool) "drained" true (Seq.is_empty rest)

let one_chunk weak make =
  let sent = ref false in
  fun () ->
    if !sent then
      None
    else begin
      sent := true;
      let buffer, chunk = make () in
      Weak.set weak 0 (Some buffer);
      Some chunk
    end

let test_exhausted_chunk () =
  let chunk = Weak.create 1 in
  let src =
    Parseff.Source.of_chunks
      (one_chunk chunk (fun () ->
           let s = String.make 32_768 'x' ^ "!" in
           (s, s)
       )
      )
  in
  let skip () = Parseff.skip_while (fun c -> c = 'x') in
  let result = Parseff.Source.parse ~consume:`Partial src skip in
  Alcotest.(check bool) "parsed prefix" true (Result.is_ok result);
  Gc.full_major ();
  Alcotest.(check bool) "released chunk" false (Weak.check chunk 0);
  Alcotest.(check int) "offset" 32_768 (Parseff.Source.offset src);
  Alcotest.(check bool)
    "unread suffix" true
    (Parseff.Source.parse src Parseff.any_char = Ok '!')

let test_exhausted_slice () =
  let slice = Weak.create 1 in
  let src =
    Parseff.Source.of_bigstring_chunks
      (one_chunk slice (fun () ->
           let open Bigarray in
           let b = Array1.create char c_layout 65_536 in
           Array1.set b 7 'x';
           Array1.set b 8 '!';
           (b, (b, 7, 2))
       )
      )
  in
  Alcotest.(check bool)
    "first byte" true
    (Parseff.Source.parse ~consume:`Partial src Parseff.any_char = Ok 'x');
  Gc.full_major ();
  Alcotest.(check bool) "released slice" false (Weak.check slice 0);
  Alcotest.(check bool)
    "unread suffix" true
    (Parseff.Source.parse src Parseff.any_char = Ok '!')

let check_sequence_release parser consume =
  let chunk = Weak.create 1 in
  let src =
    Parseff.Source.of_chunks
      (one_chunk chunk (fun () ->
           let s = String.make 32_768 'x' in
           (s, s)
       )
      )
  in
  let seq = Parseff.Source.parse_each src parser in
  consume seq;
  Gc.full_major ();
  Alcotest.(check bool) "released final input" false (Weak.check chunk 0);
  raises_invalid "still single-use" seq

let test_finished_sequence () =
  check_sequence_release
    (fun () -> Parseff.skip_while (fun c -> c = 'x'))
    (fun seq -> Alcotest.(check int) "one value" 1 (Seq.length seq))

let test_raised_sequence () =
  check_sequence_release
    (fun () ->
      Parseff.skip_while (fun c -> c = 'x');
      raise Exit
    )
    (fun seq ->
      Alcotest.check_raises "parser exception" Exit (fun () ->
          let _ = seq () in
          ()
      )
    )

let live_words () =
  Gc.full_major ();
  (Gc.stat ()).Gc.live_words

let test_memory_bounded () =
  let per_chunk = 100 in
  let block =
    String.concat "" (List.init per_chunk (fun i -> Printf.sprintf "%d\n" i))
  in
  let total = 2000 * per_chunk in
  let early = ref 0 and late = ref 0 in
  let count =
    Seq.fold_left
      (fun n r ->
        ( match r with
        | Ok _ ->
            ()
        | Error e ->
            Alcotest.fail (Parseff.error_message e)
        );
        let n = n + 1 in
        if n = 1000 then early := live_words ();
        if n = total then late := live_words ();
        n
      )
      0
      (Parseff.Source.parse_each ~backtrack_window:4096
         (repeated_chunks ~count:2000 block)
         line
      )
  in
  Alcotest.(check int) "values" total count;
  Alcotest.(check bool)
    (Printf.sprintf "live words %d at value 1000, %d at value %d" !early !late
       total
    )
    true
    (!late - !early < 10_000)

type _ Effect.t += Yield : unit Effect.t

let queue : (unit -> unit) Queue.t = Queue.create ()

let spawn f =
  Queue.add
    (fun () ->
      Effect.Deep.match_with f ()
        {
          retc = (fun () -> ());
          exnc = raise;
          effc =
            (fun (type a) (e : a Effect.t) ->
              match e with
              | Yield ->
                  Some
                    (fun (k : (a, _) Effect.Deep.continuation) ->
                      Queue.add (fun () -> Effect.Deep.continue k ()) queue
                    )
              | _ ->
                  None
            );
        }
    )
    queue

let run () =
  while not (Queue.is_empty queue) do
    (Queue.pop queue) ()
  done

let yielding_src data =
  let p = ref 0 in
  Parseff.Source.of_function ?initial_buffer_size:Buffer_size_env.buffer_size
    (fun b o len ->
      Effect.perform Yield;
      let n = min (min 1 len) (String.length data - !p) in
      Bytes.blit_string data !p b o n;
      p := !p + n;
      n
  )

let test_interleaved () =
  let a = ref [] and b = ref [] in
  let go r data =
    spawn (fun () ->
        Seq.iter
          (fun v -> r := show v :: !r)
          (Parseff.Source.parse_each (yielding_src data) line)
    )
  in
  go a "1\n22\n333\n";
  go b "4444\n5\nx";
  run ();
  Alcotest.(check (list string))
    "first"
    [ "ok 1"; "ok 22"; "ok 333" ]
    (List.rev !a);
  Alcotest.(check (list string))
    "second"
    [ "ok 4444"; "ok 5"; "error 7 expected digit, found 'x'" ]
    (List.rev !b);
  match Parseff.position () with
  | _ ->
      Alcotest.fail "state leaked after the sequences"
  | exception _ ->
      ()

let test_consumer_yields () =
  let log = ref [] in
  let go name data =
    spawn (fun () ->
        Seq.iter
          (fun v ->
            log := (name ^ " " ^ show v) :: !log;
            Effect.perform Yield
          )
          (Parseff.Source.parse_each (bytes_src data) line)
    )
  in
  go "a" "1\n22\n";
  go "b" "333\n4444\n";
  run ();
  Alcotest.(check (list string))
    "values in turn"
    [ "a ok 1"; "b ok 333"; "a ok 22"; "b ok 4444" ]
    (List.rev !log)

let test_backtrack_window_message () =
  Alcotest.check_raises "Source.parse_each"
    (Invalid_argument
       "Parseff.Source.parse_each: backtrack_window must be at least 2"
    ) (fun () ->
      let (_ : (string, Parseff.error) result Seq.t) =
        Parseff.Source.parse_each ~backtrack_window:1 (bytes_src "") line
      in
      ()
  );
  Alcotest.check_raises "Source.parse"
    (Invalid_argument
       "Parseff.Source.parse: backtrack_window must be at least 2"
    ) (fun () ->
      ignore (Parseff.Source.parse ~backtrack_window:1 (bytes_src "") line)
  )

exception Boom

let test_oversized_chunk () =
  let digits = String.init 6_000 (fun i -> Char.chr (48 + (i mod 10))) in
  let chunk = "1\n2\n" ^ digits ^ "\n" ^ digits ^ "\n" in
  let original = Bytes.of_string chunk in
  let src = Parseff.Source.of_seq (List.to_seq [ chunk; "3\n" ]) in
  let next = Parseff.Source.parse_each ~backtrack_window:8192 src line in
  let rest =
    match next () with
    | Seq.Cons (Ok "1", rest) ->
        rest
    | _ ->
        Alcotest.fail "expected the first line"
  in
  Alcotest.check_raises "between elements" Boom (fun () ->
      let _ =
        Parseff.Source.parse src (fun () ->
            Parseff.literal "2\n";
            raise Boom
        )
      in
      ()
  );
  Alcotest.(check int) "resume offset" 4 (Parseff.Source.offset src);
  Alcotest.(check (list string))
    "across refills"
    [ "ok " ^ digits; "ok " ^ digits; "ok 3" ]
    (collect rest);
  Alcotest.(check bytes)
    "immutable chunk" original
    (Bytes.unsafe_of_string chunk)

let test_source_guard () =
  let src = bytes_src ~chunk:8 "1\n2\n" in
  let next = Parseff.Source.parse_each src line in
  let busy name run =
    Alcotest.check_raises name
      (Invalid_argument
         ("Parseff.Source." ^ name ^ ": the source is in use by another parse")
      )
      run
  in
  let parser () =
    let _ = line () in
    busy "parse" (fun () ->
        let _ = Parseff.Source.parse src line in
        ()
    );
    busy "parse_each" (fun () ->
        let _ = next () in
        ()
    );
    raise Boom
  in
  let failing = Parseff.Source.parse_each src parser in
  Alcotest.check_raises "parser exception" Boom (fun () ->
      let _ = failing () in
      ()
  );
  Alcotest.(check (list string)) "remaining values" [ "ok 2" ] (collect next)

let test_reacquire_window () =
  let src = bytes_src "abcdef" in
  let element () =
    match Parseff.peek_char () with
    | Some 'd' ->
        Parseff.take 3
    | _ ->
        Parseff.take 1
  in
  let next = Parseff.Source.parse_each ~backtrack_window:2 src element in
  let read expected next =
    match next () with
    | Seq.Cons (Ok value, rest) ->
        Alcotest.(check string) "value" expected value;
        rest
    | _ ->
        Alcotest.fail "expected a value"
  in
  let next = read "a" next in
  let next = read "b" next in
  Alcotest.(check string)
    "separate parse" "ok c"
    (show
       (Parseff.Source.parse ~backtrack_window:4 ~consume:`Partial src element)
    );
  match next () with
  | Seq.Cons (Error { kind = Backtrack_window_exceeded { limit = 2; _ }; _ }, _)
    ->
      ()
  | _ ->
      Alcotest.fail "sequence did not restore its window"

let check_stopped seq =
  Alcotest.check_raises "first force" Boom (fun () -> ignore (seq ()));
  Alcotest.check_raises "second force"
    (Invalid_argument
       "Parseff.Source.parse_each: the sequence stopped after an exception"
    ) (fun () -> ignore (seq ())
  );
  ( match Parseff.position () with
  | _ ->
      Alcotest.fail "parse state left installed"
  | exception e ->
      Alcotest.(check bool)
        "outside a parse" true
        (String.starts_with
           ~prefix:"Parseff: parser called outside of a parse context."
           (Printexc.to_string e)
        )
  );
  Alcotest.(check string)
    "later parse" "ok 12"
    (show (Parseff.parse "12" digits))

let test_parser_raises () =
  check_stopped
    (Parseff.Source.parse_each (bytes_src "1\n") (fun () -> raise Boom))

let test_read_raises () =
  check_stopped
    (Parseff.Source.parse_each
       (Parseff.Source.of_function (fun _ _ _ -> raise Boom))
       line
    )

let () =
  let open Alcotest in
  run "Source sequence"
    [
      ( "values",
        [
          test_case "one-byte chunks" `Quick test_values_one_byte_chunks;
          test_case "empty source" `Quick test_empty_source;
          test_case "newline after each value" `Quick test_doc_example;
          test_case "node forced twice" `Quick test_force_twice;
          test_case "no progress" `Quick test_no_progress;
        ]
      );
      ( "pending",
        [
          test_case "held value returned" `Quick test_pending_returns_held_value;
          test_case "lost without pending" `Quick
            test_without_pending_held_value_is_lost;
          test_case "asked only at the end" `Quick
            test_pending_only_asked_at_end;
          test_case "error ends" `Quick test_pending_error_ends;
          test_case "empty source" `Quick test_pending_empty_source;
          test_case "never drained" `Quick test_pending_never_drained;
        ]
      );
      ( "errors",
        [
          test_case "backtrack_window message" `Quick
            test_backtrack_window_message;
          test_case "parser raises" `Quick test_parser_raises;
          test_case "read raises" `Quick test_read_raises;
          test_case "absolute location" `Quick test_error_location;
          test_case "render_error" `Quick test_render_error;
          test_case "error of each value" `Quick test_error_of_each_value;
          test_case "location after compaction" `Quick
            test_location_after_compaction;
        ]
      );
      ( "diagnostics",
        [ test_case "per value" `Quick test_diagnostics_per_value ]
      );
      ("trace", [ test_case "across values" `Quick test_trace_across_values ]);
      ( "concurrency",
        [
          test_case "source released after exception" `Quick test_source_guard;
          test_case "window on each node" `Quick test_reacquire_window;
          test_case "ref ownership per value" `Quick
            test_ref_ownership_per_value;
          test_case "two interleaved sequences" `Quick test_interleaved;
          test_case "consumer yields between values" `Quick test_consumer_yields;
        ]
      );
      ( "buffer",
        [
          test_case "read-ahead kept" `Quick test_read_ahead_kept;
          test_case "oversized chunk" `Quick test_oversized_chunk;
          test_case "paused chunk lifetime" `Quick test_paused_chunk_lifetime;
          test_case "exhausted chunk" `Quick test_exhausted_chunk;
          test_case "exhausted slice" `Quick test_exhausted_slice;
          test_case "finished sequence" `Quick test_finished_sequence;
          test_case "sequence after exception" `Quick test_raised_sequence;
          test_case "memory bounded" `Quick test_memory_bounded;
        ]
      );
    ]
