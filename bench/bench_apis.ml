let check_ok name = function
  | Ok v ->
      v
  | Error e ->
      failwith (Printf.sprintf "%s failed: %s" name (Parseff.render_error e))

let check_eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %d, got %d" name expected actual)

(* --- Inputs --- *)

let integers_input =
  "0 42 -17 123456 987654321 -42000 7 99 1024 -999999 314159 271828 161803 -1 \
   88888 54321 65535 1000000 -2048 77"

let numbers_int_input =
  "1,2,3,4,5,6,7,8,9,10,100,250,4096,-42,0,999,12345,-7,88,512"

let numbers_dec_input =
  "3.14159 -0.0025 6.02e23 1.5 -123.456 0.0 99.99 1e-9 -0.5 42.125 2.71828 \
   1.61803 0.123456789 -9.81 300.0 1024.5 0.0001 -42.0 7.5e3 12.34"

let hex_input =
  "0 ff 1a2b deadbeef 7fffffff cafe 1234567890abcdef 42 f00d b16b00b5 100 abcd \
   9876 5432 10ff ee00 7777 8080 ffff a1b2c3d4"

let caseless_input =
  "Content-Type: text/html\r\n\
   Content-Length: 1024\r\n\
   Cache-Control: no-cache\r\n\
   Transfer-Encoding: chunked\r\n\
   Accept-Encoding: gzip\r\n"

let until_short_lines =
  let b = Buffer.create 512 in
  for i = 1 to 20 do
    Printf.bprintf b "line-%02d: some payload text here\n" i
  done;
  Buffer.contents b

let until_block_comments =
  let b = Buffer.create 1024 in
  for i = 1 to 10 do
    Printf.bprintf b
      "/* comment %02d with * stars * and several words of body text here */" i
  done;
  Buffer.contents b

let until_long_comment =
  "/*" ^ String.make 4000 'a' ^ " * not end yet " ^ String.make 4000 'b' ^ "*/"

let is_field_char c = c = '\t' || (c >= ' ' && c <> '\127')
let field_charset = Parseff.Charset.of_predicate is_field_char

let field_lines =
  let b = Buffer.create 1024 in
  for i = 1 to 16 do
    Printf.bprintf b
      "header-value-%02d: Mozilla/5.0 (X11; Linux x86_64) text/html; q=0.9\r\n"
      i
  done;
  Buffer.contents b

let is_ident_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let keywords_input =
  "let return while match function begin end local if then else for in do done \
   let return while match function"

let idents_input =
  "foo_bar baz123 alpha_beta_gamma x y_1 counter_value parse_token read_buffer \
   next_item current_pos line_index backtrack_window error_kind source_chunk \
   push_stream slice_len take_until skip_nested fold_left last_name"

let reserved_word = function
  | "let" | "in" | "if" | "then" | "else" | "while" | "for" | "return" ->
      true
  | _ ->
      false

let lookahead_input =
  "a b c d e f g h i j k l m n o p q r s t a b c d e f g h i j"

let csv_50 =
  String.concat "," (List.init 50 (fun i -> Printf.sprintf "item_%03d" i))

let recovery_clean_input =
  "{ x = 1; y = 2; z = 3; a = 4; b = 5; c = 6; d = 7; e = 8; f = 9; g = 10; h \
   = 11; i = 12; j = 13; k = 14; l = 15; m = 16; n = 17; o = 18; p = 19; q = \
   20; }"

let recovery_broken_input =
  "{ x = 1; y = ?; z = 3; a = 4; b = !; c = 6; d = 7; e = @;\
  \ f = 9; g = 10; h = 11; i = #; j = 13; k = 14; l = $; m = 16; n = 17; o = \
   %; p = 19; q = 20; }"

let list_sep_clean_input =
  "(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20)"

let list_sep_broken_input =
  "(1, foo(a, [b, c]), 3, 4, bar(1, 2), 6, 7, ?, 9, 10, 11, 12, bad(x), 14, \
   15, 16, 17, 18, 19, 20)"

let nested_skip_input =
  "alpha(1, [2, {3, 4}], (5 + 6)) + beta(\"a, b, (c)\", [x, y, z]) + gamma,rest"

let ndjson_lines =
  let b = Buffer.create 4096 in
  for i = 1 to 100 do
    Printf.bprintf b "item_%04d=%d\n" i (i * 17)
  done;
  Buffer.contents b

let ndjson_chunks =
  let len = String.length ndjson_lines in
  let size = 256 in
  List.init
    ((len + size - 1) / size)
    (fun i ->
      let off = i * size in
      String.sub ndjson_lines off (min size (len - off))
    )

let ndjson_bigstring =
  let len = String.length ndjson_lines in
  let ba = Bigarray.Array1.create Bigarray.char Bigarray.c_layout len in
  for i = 0 to len - 1 do
    Bigarray.Array1.unsafe_set ba i (String.unsafe_get ndjson_lines i)
  done;
  ba

(* --- Section 1: Primitives & Convenience --- *)

let bench_integer () =
  let sum =
    check_ok "integer"
      (Parseff.parse integers_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             acc := !acc + Parseff.integer ();
             Parseff.skip_whitespace ()
           done;
           !acc
       )
      )
  in
  ignore sum

let bench_number_int () =
  let sum =
    check_ok "number (ints)"
      (Parseff.parse numbers_int_input (fun () ->
           let acc = ref (Parseff.number ()) in
           for _ = 1 to 19 do
             let _ = Parseff.char ',' in
             acc := !acc +. Parseff.number ()
           done;
           !acc
       )
      )
  in
  ignore sum

let bench_number_dec () =
  let sum =
    check_ok "number (decimals)"
      (Parseff.parse numbers_dec_input (fun () ->
           let acc = ref 0. in
           for _ = 1 to 20 do
             acc := !acc +. Parseff.number ();
             Parseff.skip_whitespace ()
           done;
           !acc
       )
      )
  in
  ignore sum

let bench_hex_integer () =
  let sum =
    check_ok "hex_integer"
      (Parseff.parse hex_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             acc := !acc + Parseff.hex_integer ();
             Parseff.skip_whitespace ()
           done;
           !acc
       )
      )
  in
  ignore sum

let bench_literal_caseless () =
  check_ok "literal ~case_sensitive:false"
    (Parseff.parse caseless_input (fun () ->
         Parseff.literal ~case_sensitive:false "content-type: ";
         Parseff.skip_until "\r\n";
         Parseff.literal "\r\n";
         Parseff.literal ~case_sensitive:false "content-length: ";
         Parseff.skip_until "\r\n";
         Parseff.literal "\r\n";
         Parseff.literal ~case_sensitive:false "cache-control: ";
         Parseff.skip_until "\r\n";
         Parseff.literal "\r\n";
         Parseff.literal ~case_sensitive:false "transfer-encoding: ";
         Parseff.skip_until "\r\n";
         Parseff.literal "\r\n";
         Parseff.literal ~case_sensitive:false "accept-encoding: ";
         Parseff.skip_until "\r\n";
         Parseff.literal "\r\n"
     )
    )

let bench_take_until_1 () =
  let n =
    check_ok "take_until 1-byte"
      (Parseff.parse until_short_lines (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             let s = Parseff.take_until "\n" in
             let _ = Parseff.char '\n' in
             acc := !acc + String.length s
           done;
           !acc
       )
      )
  in
  ignore n

let bench_take_until_2 () =
  let n =
    check_ok "take_until 2-byte"
      (Parseff.parse until_block_comments (fun () ->
           let acc = ref 0 in
           for _ = 1 to 10 do
             Parseff.literal "/*";
             let s = Parseff.take_until "*/" in
             Parseff.literal "*/";
             acc := !acc + String.length s
           done;
           !acc
       )
      )
  in
  ignore n

let bench_skip_until_long () =
  check_ok "skip_until 8KB"
    (Parseff.parse until_long_comment (fun () ->
         Parseff.literal "/*";
         Parseff.skip_until "*/";
         Parseff.literal "*/"
     )
    )

let bench_take_while_at_most_pred () =
  let n =
    check_ok "take_while ~at_most (pred)"
      (Parseff.parse field_lines (fun () ->
           let acc = ref 0 in
           for _ = 1 to 16 do
             let s = Parseff.take_while ~at_most:8190 is_field_char in
             Parseff.literal "\r\n";
             acc := !acc + String.length s
           done;
           !acc
       )
      )
  in
  ignore n

let bench_take_while_at_most_set () =
  let n =
    check_ok "take_while ~at_most ~set"
      (Parseff.parse field_lines (fun () ->
           let acc = ref 0 in
           for _ = 1 to 16 do
             let s =
               Parseff.take_while ~at_most:8190 ~set:field_charset is_field_char
             in
             Parseff.literal "\r\n";
             acc := !acc + String.length s
           done;
           !acc
       )
      )
  in
  ignore n

let bench_keyword () =
  check_ok "keyword"
    (Parseff.parse keywords_input (fun () ->
         let kws =
           [|
             "let";
             "return";
             "while";
             "match";
             "function";
             "begin";
             "end";
             "local";
             "if";
             "then";
             "else";
             "for";
             "in";
             "do";
             "done";
             "let";
             "return";
             "while";
             "match";
             "function";
           |]
         in
         for i = 0 to Array.length kws - 1 do
           Parseff.keyword (Array.unsafe_get kws i);
           Parseff.skip_whitespace ()
         done
     )
    )

let bench_identifier () =
  let n =
    check_ok "identifier"
      (Parseff.parse idents_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             let s = Parseff.identifier is_ident_start Parseff.is_ident_char in
             Parseff.skip_whitespace ();
             acc := !acc + String.length s
           done;
           !acc
       )
      )
  in
  ignore n

let bench_identifier_reserved () =
  let n =
    check_ok "identifier ~reserved"
      (Parseff.parse idents_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             let s =
               Parseff.identifier ~reserved:reserved_word is_ident_start
                 Parseff.is_ident_char
             in
             Parseff.skip_whitespace ();
             acc := !acc + String.length s
           done;
           !acc
       )
      )
  in
  ignore n

let bench_with_range_recognize () =
  let n =
    check_ok "with_range + recognize"
      (Parseff.parse idents_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             let s, r =
               Parseff.with_range (fun () ->
                   Parseff.recognize (fun () ->
                       Parseff.skip_while Parseff.is_ident_char
                   )
               )
             in
             Parseff.skip_whitespace ();
             acc := !acc + String.length s + (r.stop - r.start)
           done;
           !acc
       )
      )
  in
  ignore n

(* --- Section 2: Lookahead, Iterators & Streaming --- *)

let bench_peek_with_skip_to () =
  let n =
    check_ok "peek_with + skip_to"
      (Parseff.parse lookahead_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 30 do
             let c, stop =
               Parseff.peek_with (fun () ->
                   let c = Parseff.any_char () in
                   Parseff.skip_whitespace ();
                   c
               )
             in
             Parseff.skip_to stop;
             acc := !acc + Char.code c
           done;
           !acc
       )
      )
  in
  ignore n

let bench_not_followed_by () =
  let n =
    check_ok "not_followed_by"
      (Parseff.parse lookahead_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 30 do
             let c = Parseff.any_char () in
             Parseff.not_followed_by (fun () -> Parseff.char '=');
             Parseff.skip_whitespace ();
             acc := !acc + Char.code c
           done;
           !acc
       )
      )
  in
  ignore n

let is_not_comma c = c <> ','
let not_comma_set = Parseff.Charset.of_predicate is_not_comma

let bench_many_iter () =
  let count = ref 0 in
  check_ok "many_iter"
    (Parseff.parse idents_input (fun () ->
         Parseff.many_iter
           (fun () ->
             let s = Parseff.take_while ~at_least:1 Parseff.is_ident_char in
             Parseff.skip_whitespace ();
             s
           )
           (fun s -> count := !count + String.length s)
     )
    );
  ignore !count

let bench_sep_by_iter () =
  let count = ref 0 in
  check_ok "sep_by_iter"
    (Parseff.parse csv_50 (fun () ->
         Parseff.sep_by_iter
           (fun () ->
             Parseff.take_while ~at_least:1 ~set:not_comma_set is_not_comma
           )
           (fun () -> Parseff.char ',')
           (fun s -> count := !count + String.length s)
     )
    );
  ignore !count

let bench_take_while_iter_set () =
  let count = ref 0 in
  check_ok "take_while_iter ~set"
    (Parseff.parse field_lines (fun () ->
         for _ = 1 to 16 do
           Parseff.take_while_iter ~set:field_charset is_field_char (fun sl ->
               count := !count + Parseff.Slice.length sl
           );
           Parseff.literal "\r\n"
         done
     )
    );
  ignore !count

let bench_within () =
  let count = ref 0 in
  check_ok "within (20 frames)"
    (Parseff.parse until_short_lines (fun () ->
         for _ = 1 to 20 do
           let s = Parseff.within 31 (fun () -> Parseff.take 31) in
           let _ = Parseff.char '\n' in
           count := !count + String.length s
         done
     )
    );
  ignore !count

let ndjson_record () =
  let key = Parseff.take_while ~at_least:1 Parseff.is_ident_char in
  let _ = Parseff.char '=' in
  let v = Parseff.integer () in
  let _ = Parseff.char '\n' in
  (key, v)

let bench_source_parse_each () =
  let rest = ref ndjson_chunks in
  let src =
    Parseff.Source.of_chunks (fun () ->
        match !rest with
        | [] ->
            None
        | c :: tl ->
            rest := tl;
            Some c
    )
  in
  let count = ref 0 in
  Seq.iter
    (function
      | Ok (_, v) ->
          count := !count + v
      | Error e ->
          failwith (Parseff.render_error e)
      )
    (Parseff.Source.parse_each src ndjson_record);
  check_eq "Source.parse_each" 85850 !count

let bench_source_bigstring_chunks () =
  let total = Bigarray.Array1.dim ndjson_bigstring in
  let pos = ref 0 in
  let src =
    Parseff.Source.of_bigstring_chunks (fun () ->
        if !pos >= total then
          None
        else
          let n = min 256 (total - !pos) in
          let off = !pos in
          pos := off + n;
          Some (ndjson_bigstring, off, n)
    )
  in
  let count = ref 0 in
  Seq.iter
    (function
      | Ok (_, v) ->
          count := !count + v
      | Error e ->
          failwith (Parseff.render_error e)
      )
    (Parseff.Source.parse_each src ndjson_record);
  check_eq "Source.of_bigstring_chunks" 85850 !count

let bench_push_parse_each () =
  let count = ref 0 in
  let push =
    Parseff.Push.parse_each
      ~on_value:(fun (_, v) ->
        count := !count + v;
        `Continue
      )
      ndjson_record
  in
  let rec go = function
    | [] -> (
        match push None with
        | Parseff.Push.Ended ->
            ()
        | Parseff.Push.Error_of e ->
            failwith (Parseff.render_error e)
        | _ ->
            failwith "Push.parse_each: unexpected step at EOF"
      )
    | chunk :: tl -> (
        match push (Some chunk) with
        | Parseff.Push.Need_input ->
            go tl
        | Parseff.Push.Error_of e ->
            failwith (Parseff.render_error e)
        | _ ->
            failwith "Push.parse_each: unexpected step"
      )
  in
  go ndjson_chunks;
  check_eq "Push.parse_each" 85850 !count

let ref_cell = Parseff.Ref.create 0

let bench_ref_backtrack () =
  Parseff.Ref.set ref_cell 0;
  let n =
    check_ok "Ref (backtracking)"
      (Parseff.parse lookahead_input (fun () ->
           for _ = 1 to 30 do
             let _ =
               Parseff.or_
                 (fun () ->
                   Parseff.Ref.set ref_cell (Parseff.Ref.get ref_cell + 1);
                   let _ = Parseff.char '!' in
                   ()
                 )
                 (fun () ->
                   let _ = Parseff.any_char () in
                   Parseff.skip_whitespace ();
                   Parseff.Ref.set ref_cell (Parseff.Ref.get ref_cell + 1)
                 )
             in
             ()
           done;
           Parseff.Ref.get ref_cell
       )
      )
  in
  check_eq "Ref" 30 n

(* --- Section 3: Error Recovery & Diagnostics --- *)

let assign_stmt () =
  let name = Parseff.identifier is_ident_start Parseff.is_ident_char in
  Parseff.skip_whitespace ();
  let _ = Parseff.char '=' in
  Parseff.skip_whitespace ();
  let v = Parseff.integer () in
  Parseff.skip_whitespace ();
  let _ = Parseff.char ';' in
  Parseff.skip_whitespace ();
  (name, v)

let skip_stmt () =
  Parseff.skip_while (fun c -> c <> ';' && c <> '}');
  let _ = Parseff.optional (fun () -> Parseff.char ';') in
  Parseff.skip_whitespace ()

let block_with_list () =
  let _ = Parseff.char '{' in
  Parseff.skip_whitespace ();
  let xs =
    Parseff.list
      ~close:(fun () -> Parseff.peek_char () = Some '}')
      ~sync:skip_stmt assign_stmt
      (fun _ -> ("?", 0))
  in
  let _ = Parseff.require (fun () -> Parseff.char '}') (fun _ -> '}') in
  xs

let bench_list_clean () =
  let d = Parseff.Diagnostics.create () in
  let xs =
    check_ok "list (clean, ~diagnostics)"
      (Parseff.parse ~diagnostics:d recovery_clean_input block_with_list)
  in
  check_eq "list clean" 20 (List.length xs);
  check_eq "list clean diags" 0 (Parseff.Diagnostics.length d)

let bench_list_broken () =
  let d = Parseff.Diagnostics.create () in
  let xs =
    check_ok "list (recovering)"
      (Parseff.parse ~diagnostics:d recovery_broken_input block_with_list)
  in
  check_eq "list broken" 20 (List.length xs);
  check_eq "list broken diags" 6 (Parseff.Diagnostics.length d)

let sep_list_parser () =
  let _ = Parseff.char '(' in
  Parseff.skip_whitespace ();
  let xs =
    Parseff.list
      ~sep:(fun () ->
        let _ = Parseff.char ',' in
        Parseff.skip_whitespace ()
      )
      ~close:(fun () -> Parseff.peek_char () = Some ')')
      ~sync:(fun () ->
        Parseff.skip_nested
          [ ('(', ')'); ('[', ']'); ('{', '}') ]
          (fun c -> c = ',')
      )
      (fun () ->
        let v = Parseff.integer () in
        Parseff.skip_whitespace ();
        v
      )
      (fun _ -> 0)
  in
  let _ = Parseff.require (fun () -> Parseff.char ')') (fun _ -> ')') in
  xs

let bench_list_sep_clean () =
  let d = Parseff.Diagnostics.create () in
  let xs =
    check_ok "list ~sep (clean)"
      (Parseff.parse ~diagnostics:d list_sep_clean_input sep_list_parser)
  in
  check_eq "list ~sep clean" 20 (List.length xs);
  check_eq "list ~sep clean diags" 0 (Parseff.Diagnostics.length d)

let bench_list_sep_broken () =
  let d = Parseff.Diagnostics.create () in
  let xs =
    check_ok "list ~sep (recovering)"
      (Parseff.parse ~diagnostics:d list_sep_broken_input sep_list_parser)
  in
  check_eq "list ~sep broken" 20 (List.length xs);
  check_eq "list ~sep broken diags" 4 (Parseff.Diagnostics.length d)

let bench_recover_clean () =
  let d = Parseff.Diagnostics.create () in
  let n =
    check_ok "recover (clean)"
      (Parseff.parse ~diagnostics:d integers_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             let v =
               Parseff.recover
                 ~sync:(fun () -> Parseff.skip_while (fun c -> c <> ' '))
                 Parseff.integer
                 (fun _ -> 0)
             in
             Parseff.skip_whitespace ();
             acc := !acc + v
           done;
           !acc
       )
      )
  in
  ignore n;
  check_eq "recover clean diags" 0 (Parseff.Diagnostics.length d)

let bench_require_clean () =
  let d = Parseff.Diagnostics.create () in
  let n =
    check_ok "require (clean)"
      (Parseff.parse numbers_int_input
         (fun () ->
           let acc = ref (Parseff.integer ()) in
           for _ = 1 to 19 do
             let _ =
               Parseff.require (fun () -> Parseff.char ',') (fun _ -> ',')
             in
             acc := !acc + Parseff.integer ()
           done;
           !acc
         )
         ~diagnostics:d
      )
  in
  ignore n;
  check_eq "require clean diags" 0 (Parseff.Diagnostics.length d)

let bench_capture_clean () =
  let n =
    check_ok "capture (clean)"
      (Parseff.parse integers_input (fun () ->
           let acc = ref 0 in
           for _ = 1 to 20 do
             let v =
               match Parseff.capture Parseff.integer with
               | Ok v ->
                   v
               | Error _ ->
                   0
             in
             Parseff.skip_whitespace ();
             acc := !acc + v
           done;
           !acc
       )
      )
  in
  ignore n

let string_atom () =
  let _ = Parseff.char '"' in
  Parseff.skip_while (fun c -> c <> '"');
  let _ = Parseff.char '"' in
  ()

let bench_skip_nested () =
  check_ok "skip_nested"
    (Parseff.parse nested_skip_input (fun () ->
         Parseff.skip_nested ~atom:string_atom
           [ ('(', ')'); ('[', ']'); ('{', '}') ]
           (fun c -> c = ',');
         Parseff.literal ",rest"
     )
    )

let bench_skip_nested_no_atom () =
  check_ok "skip_nested (no atom)"
    (Parseff.parse nested_skip_input (fun () ->
         Parseff.skip_nested
           [ ('(', ')'); ('[', ']'); ('{', '}') ]
           (fun c -> c = ',');
         Parseff.literal ",rest"
     )
    )

type Parseff.custom_error += Bench_warn

let bench_warn_no_diag () =
  check_ok "warn (no ~diagnostics)"
    (Parseff.parse integers_input (fun () ->
         for _ = 1 to 20 do
           let _ = Parseff.integer () in
           Parseff.warn Bench_warn;
           Parseff.skip_whitespace ()
         done
     )
    )

let bench_warn_with_diag () =
  let d = Parseff.Diagnostics.create () in
  check_ok "warn (with ~diagnostics)"
    (Parseff.parse ~diagnostics:d integers_input (fun () ->
         for _ = 1 to 20 do
           let _ = Parseff.integer () in
           Parseff.warn Bench_warn;
           Parseff.skip_whitespace ()
         done
     )
    );
  check_eq "warn diags" 20 (Parseff.Diagnostics.length d)

(* --- Runner --- *)

let words_per_parse run =
  for _ = 1 to 500 do
    run ()
  done;
  let n = 10_000 in
  let before = Gc.minor_words () in
  for _ = 1 to n do
    run ()
  done;
  (Gc.minor_words () -. before) /. float_of_int n

let run_section title benches =
  Bench_style.print_section title;
  Printf.printf "%-32s %12s\n" "Case" "Minor w/op";
  List.iter
    (fun c ->
      Printf.printf "%-32s %12.1f\n" (Bench_case.name c)
        (words_per_parse (fun () -> Bench_case.run c))
    )
    benches;
  print_newline ();
  let section =
    Bench_report.print_gc_quick ~title:"Throughput & GC (single batch)" benches
  in
  { section with title }

let primitive_cases =
  [
    Bench_case.make ~name:"integer (20x)" ~iterations:200_000L bench_integer;
    Bench_case.make ~name:"number ints (20x)" ~iterations:200_000L
      bench_number_int;
    Bench_case.make ~name:"number decimals (20x)" ~iterations:200_000L
      bench_number_dec;
    Bench_case.make ~name:"hex_integer (20x)" ~iterations:200_000L
      bench_hex_integer;
    Bench_case.make ~name:"literal caseless (5x)" ~iterations:200_000L
      bench_literal_caseless;
    Bench_case.make ~name:"take_until 1-byte (20x)" ~iterations:200_000L
      bench_take_until_1;
    Bench_case.make ~name:"take_until 2-byte (10x)" ~iterations:200_000L
      bench_take_until_2;
    Bench_case.make ~name:"skip_until 8KB (2-byte)" ~iterations:50_000L
      bench_skip_until_long;
    Bench_case.make ~name:"take_while ~at_most pred" ~iterations:100_000L
      bench_take_while_at_most_pred;
    Bench_case.make ~name:"take_while ~at_most ~set" ~iterations:100_000L
      bench_take_while_at_most_set;
    Bench_case.make ~name:"keyword (20x)" ~iterations:200_000L bench_keyword;
    Bench_case.make ~name:"identifier (20x)" ~iterations:200_000L
      bench_identifier;
    Bench_case.make ~name:"identifier ~reserved (20x)" ~iterations:200_000L
      bench_identifier_reserved;
    Bench_case.make ~name:"with_range + recognize (20x)" ~iterations:200_000L
      bench_with_range_recognize;
  ]

let combinator_cases =
  [
    Bench_case.make ~name:"peek_with + skip_to (30x)" ~iterations:200_000L
      bench_peek_with_skip_to;
    Bench_case.make ~name:"not_followed_by (30x)" ~iterations:200_000L
      bench_not_followed_by;
    Bench_case.make ~name:"many_iter (20 items)" ~iterations:200_000L
      bench_many_iter;
    Bench_case.make ~name:"sep_by_iter (50 items)" ~iterations:100_000L
      bench_sep_by_iter;
    Bench_case.make ~name:"take_while_iter ~set (16x)" ~iterations:100_000L
      bench_take_while_iter_set;
    Bench_case.make ~name:"within (20 frames)" ~iterations:200_000L bench_within;
    Bench_case.make ~name:"Source.parse_each (100 rec)" ~iterations:20_000L
      bench_source_parse_each;
    Bench_case.make ~name:"Source.of_bigstring (100 rec)" ~iterations:20_000L
      bench_source_bigstring_chunks;
    Bench_case.make ~name:"Push.parse_each (100 rec)" ~iterations:20_000L
      bench_push_parse_each;
    Bench_case.make ~name:"Ref backtrack (30x)" ~iterations:200_000L
      bench_ref_backtrack;
  ]

let recovery_cases =
  [
    Bench_case.make ~name:"capture clean (20x)" ~iterations:200_000L
      bench_capture_clean;
    Bench_case.make ~name:"recover clean (20x)" ~iterations:200_000L
      bench_recover_clean;
    Bench_case.make ~name:"require clean (19x)" ~iterations:200_000L
      bench_require_clean;
    Bench_case.make ~name:"list clean (20 stmts)" ~iterations:100_000L
      bench_list_clean;
    Bench_case.make ~name:"list broken (6/20 errs)" ~iterations:20_000L
      bench_list_broken;
    Bench_case.make ~name:"list ~sep clean (20 items)" ~iterations:100_000L
      bench_list_sep_clean;
    Bench_case.make ~name:"list ~sep broken (4/20 errs)" ~iterations:20_000L
      bench_list_sep_broken;
    Bench_case.make ~name:"skip_nested (with atom)" ~iterations:200_000L
      bench_skip_nested;
    Bench_case.make ~name:"skip_nested (no atom)" ~iterations:500_000L
      bench_skip_nested_no_atom;
    Bench_case.make ~name:"warn no ~diagnostics (20x)" ~iterations:200_000L
      bench_warn_no_diag;
    Bench_case.make ~name:"warn with ~diagnostics (20x)" ~iterations:20_000L
      bench_warn_with_diag;
  ]

let all_cases = primitive_cases @ combinator_cases @ recovery_cases

let () =
  match Sys.argv with
  | [| _; name |] -> (
      match List.find_opt (fun c -> Bench_case.name c = name) all_cases with
      | Some c ->
          Bench_case.run_iterations c
      | None ->
          invalid_arg ("bench_apis: unknown case " ^ name)
    )
  | _ ->
      for _ = 1 to 200 do
        List.iter Bench_case.run all_cases
      done;
      Bench_style.print_banner "Newer APIs Performance Benchmark";
      let s1 = run_section "Primitives & Convenience" primitive_cases in
      let s2 =
        run_section "Lookahead, Iterators & Streaming" combinator_cases
      in
      let s3 = run_section "Error Recovery & Diagnostics" recovery_cases in
      Bench_report.write_gc_quick_artifacts ~artifact_name:"bench_apis"
        ~bench_name:"Newer APIs Performance Benchmark" [ s1; s2; s3 ]
