let chunked_source ~chunk_size input =
  let pos = ref 0 in
  Parseff.Source.of_function (fun buf off len ->
      let n = min (min chunk_size len) (String.length input - !pos) in
      Bytes.blit_string input !pos buf off n;
      pos := !pos + n;
      n
  )

let show_result show = function
  | Ok v ->
      "Ok " ^ show v
  | Error (e : Parseff.error) ->
      let kind = match e.kind with Expected _ -> "Expected" | _ -> "Other" in
      Printf.sprintf "Error@%d %s %s" e.range.start kind
        (Parseff.error_message e)

let check ?(chunk_sizes = [ 1; 2; 3 ]) show input parser expected =
  Alcotest.(check string)
    (input ^ " parse") expected
    (show_result show (Parseff.parse input parser));
  List.iter
    (fun chunk_size ->
      Alcotest.(check string)
        (Printf.sprintf "%s chunk %d" input chunk_size)
        expected
        (show_result show
           (Parseff.Source.parse (chunked_source ~chunk_size input) parser)
        )
    )
    chunk_sizes

let integer_rest () =
  let n = Parseff.integer () in
  let rest = Parseff.take_while (fun _ -> true) in
  (n, rest)

let show_integer_rest (n, rest) = Printf.sprintf "%d %S" n rest

let test_integer_values () =
  check string_of_int "0" Parseff.integer "Ok 0";
  check string_of_int "42" Parseff.integer "Ok 42";
  check string_of_int "-17" Parseff.integer "Ok -17";
  check string_of_int "007" Parseff.integer "Ok 7";
  check string_of_int "-0" Parseff.integer "Ok 0";
  check show_integer_rest "12ab" integer_rest {|Ok 12 "ab"|};
  check show_integer_rest "3.5" integer_rest {|Ok 3 ".5"|};
  check show_integer_rest "1_000" integer_rest {|Ok 1 "_000"|}

let test_integer_failures () =
  check string_of_int "x" Parseff.integer
    "Error@0 Expected expected integer, found 'x'";
  check string_of_int "" Parseff.integer
    "Error@0 Expected expected integer, found end of input";
  check string_of_int "+1" Parseff.integer
    "Error@0 Expected expected integer, found '+'";
  check string_of_int "-x" Parseff.integer
    "Error@1 Expected expected digit, found 'x'";
  check string_of_int "-" Parseff.integer
    "Error@1 Expected expected digit, found end of input"

let max_text = string_of_int max_int
let min_text = string_of_int min_int

let bump s =
  let b = Bytes.of_string s in
  let last = Bytes.length b - 1 in
  Bytes.set b last (Char.chr (Char.code (Bytes.get b last) + 1));
  Bytes.to_string b

let test_integer_range () =
  check string_of_int max_text Parseff.integer ("Ok " ^ max_text);
  check string_of_int min_text Parseff.integer ("Ok " ^ min_text);
  check string_of_int (bump max_text) Parseff.integer
    ("Error@0 Expected expected integer in int range, found '" ^ bump max_text
   ^ "'"
    );
  check string_of_int (bump min_text) Parseff.integer
    "Error@0 Expected expected integer in int range, found '-'";
  check string_of_int (max_text ^ "0") Parseff.integer
    ("Error@0 Expected expected integer in int range, found '" ^ max_text ^ "0'");
  check ~chunk_sizes:[] string_of_int
    ("1" ^ String.make 40 '0')
    Parseff.integer
    "Error@0 Expected expected integer in int range, found \
     '10000000000000000000000000000000'..."

let is_digit c = c >= '0' && c <= '9'

let int_or_text () =
  Parseff.or_
    (fun () -> string_of_int (Parseff.integer ()))
    (fun () -> "text " ^ Parseff.take_while ~at_least:1 is_digit)

let int_or_null () =
  Parseff.or_
    (fun () -> Some (Parseff.integer ()))
    (fun () ->
      Parseff.literal "null";
      None
    )

let show_option = function None -> "None" | Some n -> string_of_int n
let show_list l = String.concat ";" (List.map string_of_int l)

let test_integer_composition () =
  check Fun.id (bump max_text) int_or_text ("Ok text " ^ bump max_text);
  check Fun.id "12" int_or_text "Ok 12";
  check show_option "x" int_or_null
    {|Error@0 Expected expected integer or "null", found 'x'|};
  check show_list "1,-2,30"
    (fun () -> Parseff.sep_by Parseff.integer (fun () -> Parseff.char ','))
    "Ok 1;-2;30";
  check show_list "1,2,"
    (fun () -> Parseff.sep_by Parseff.integer (fun () -> Parseff.char ','))
    "Error@4 Expected expected integer, found end of input";
  check
    (fun (a, b) -> Printf.sprintf "%d %d" a b)
    "42"
    (fun () ->
      let a = Parseff.look_ahead Parseff.integer in
      (a, Parseff.integer ())
    )
    "Ok 42 42"

let hex_rest () =
  let n = Parseff.hex_integer () in
  let rest = Parseff.take_while (fun _ -> true) in
  (n, rest)

let test_hex_integer () =
  check string_of_int "0" Parseff.hex_integer "Ok 0";
  check string_of_int "ff" Parseff.hex_integer "Ok 255";
  if Sys.int_size = 63 then
    check string_of_int "DeadBeef" Parseff.hex_integer "Ok 3735928559";
  check string_of_int "00A" Parseff.hex_integer "Ok 10";
  check string_of_int
    (Printf.sprintf "%X" max_int)
    Parseff.hex_integer ("Ok " ^ max_text);
  check show_integer_rest "1fg" hex_rest {|Ok 31 "g"|};
  check show_integer_rest "0x1f" hex_rest {|Ok 0 "x1f"|};
  check string_of_int "g" Parseff.hex_integer
    "Error@0 Expected expected hexadecimal integer, found 'g'";
  check string_of_int "-1" Parseff.hex_integer
    "Error@0 Expected expected hexadecimal integer, found '-'";
  check string_of_int "" Parseff.hex_integer
    "Error@0 Expected expected hexadecimal integer, found end of input";
  check string_of_int
    (Printf.sprintf "%X" min_int)
    Parseff.hex_integer
    (Printf.sprintf
       "Error@0 Expected expected hexadecimal integer in int range, found '%X'"
       min_int
    );
  check string_of_int "00000000000000001" Parseff.hex_integer "Ok 1"

let test_hex_boundaries () =
  for i = 0 to 255 do
    let c = Char.chr i in
    let expected =
      match c with
      | '0' .. '9' | 'A' .. 'F' | 'a' .. 'f' ->
          (int_of_string ("0x1" ^ String.make 1 c), ";")
      | _ ->
          (1, String.make 1 c ^ ";")
    in
    check show_integer_rest
      ("1" ^ String.make 1 c ^ ";")
      hex_rest
      ("Ok " ^ show_integer_rest expected)
  done;
  let bounded () =
    Parseff.literal "ab:";
    let n = Parseff.within 2 Parseff.hex_integer in
    let rest = Parseff.take_while (fun _ -> true) in
    (n, rest)
  in
  check ~chunk_sizes:[ 1; 2; 3; 4; 5; 6 ] show_integer_rest "ab:fFA" bounded
    {|Ok 255 "A"|}

(* The C library of Windows prints three exponent digits ([1e-005]); keep two,
   as glibc and the BSDs do. *)
let show_float x =
  let s = Printf.sprintf "%.17g" x in
  match String.index_opt s 'e' with
  | None ->
      s
  | Some i ->
      let mantissa = String.sub s 0 (i + 2) in
      let exponent =
        int_of_string (String.sub s (i + 2) (String.length s - i - 2))
      in
      Printf.sprintf "%s%02d" mantissa exponent

let number_rest () =
  let x = Parseff.number () in
  let rest = Parseff.take_while (fun _ -> true) in
  (x, rest)

let show_number_rest (x, rest) = Printf.sprintf "%s %S" (show_float x) rest

let test_number_values () =
  check show_float "0" Parseff.number "Ok 0";
  check show_float "42" Parseff.number "Ok 42";
  check show_float "-0" Parseff.number "Ok -0";
  check show_float "3.25" Parseff.number "Ok 3.25";
  check show_float "-0.5" Parseff.number "Ok -0.5";
  check show_float "0.1" Parseff.number "Ok 0.10000000000000001";
  check show_float "1e3" Parseff.number "Ok 1000";
  check show_float "2.5E-3" Parseff.number "Ok 0.0025000000000000001";
  check show_float "1e+2" Parseff.number "Ok 100";
  check show_float "123456.789e-3" Parseff.number "Ok 123.456789";
  check show_float "1e+5" Parseff.number "Ok 100000";
  check show_float "1e-5" Parseff.number "Ok 1.0000000000000001e-05";
  check show_float "1e308" Parseff.number "Ok 1e+308";
  check show_float "1e-400" Parseff.number "Ok 0";
  check show_float "007" Parseff.number "Ok 7";
  check show_number_rest "1.5x" number_rest {|Ok 1.5 "x"|};
  check show_number_rest "1_0" number_rest {|Ok 1 "_0"|};
  check show_number_rest "2,3" number_rest {|Ok 2 ",3"|}

let test_number_prefix () =
  check show_number_rest "2em" number_rest {|Ok 2 "em"|};
  check show_number_rest "1." number_rest {|Ok 1 "."|};
  check show_number_rest "1.x" number_rest {|Ok 1 ".x"|};
  check show_number_rest "1..2" number_rest {|Ok 1 "..2"|};
  check show_number_rest "1.e5" number_rest {|Ok 1 ".e5"|};
  check show_number_rest "1e" number_rest {|Ok 1 "e"|};
  check show_number_rest "1e+" number_rest {|Ok 1 "e+"|};
  check show_number_rest "1e-x" number_rest {|Ok 1 "e-x"|};
  check show_number_rest "1ex" number_rest {|Ok 1 "ex"|};
  check show_number_rest "1.5e" number_rest {|Ok 1.5 "e"|};
  check show_number_rest "1.5E+" number_rest {|Ok 1.5 "E+"|};
  check show_number_rest "-0" number_rest {|Ok -0 ""|};
  check show_integer_rest "-0" integer_rest {|Ok 0 ""|}

let test_number_range () =
  check show_float "1e400" Parseff.number
    "Error@0 Expected expected number in float range, found '1e400'";
  check show_float "-1e400" Parseff.number
    "Error@0 Expected expected number in float range, found '-'";
  check show_number_rest "[1e400]"
    (fun () ->
      let _ = Parseff.char '[' in
      number_rest ()
    )
    "Error@1 Expected expected number in float range, found '1e400'";
  check show_float "9007199254740993" Parseff.number "Ok 9007199254740992"

let chunks_source chunks =
  let rest = ref chunks in
  Parseff.Source.of_chunks (fun () ->
      match !rest with
      | [] ->
          None
      | c :: tl ->
          rest := tl;
          Some c
  )

let feed_chunks parser chunks =
  let t = Parseff.Push.parse parser in
  let rec go = function
    | [] ->
        Parseff.Push.finish t
    | chunk :: rest -> (
        match Parseff.Push.feed t chunk with
        | Parseff.Push.Await ->
            go rest
        | Done r ->
            Result.map
              (fun (value, leftover) ->
                (value, String.concat "" (leftover :: rest))
              )
              r
      )
  in
  go chunks

let test_number_bits () =
  let number () =
    let x = Parseff.number () in
    (x, Parseff.position ())
  in
  let with_rest () =
    let value = number () in
    (value, Parseff.take_while (fun _ -> true))
  in
  let show ((x, pos), rest) =
    Printf.sprintf "%016Lx@%d %S" (Int64.bits_of_float x) pos rest
  in
  let check_splits input expected =
    let check name result =
      Alcotest.(check string)
        (input ^ " " ^ name)
        expected (show_result show result)
    in
    check "parse" (Parseff.parse input with_rest);
    let len = String.length input in
    for i = 1 to len do
      let chunks =
        if i = len then
          [ input ]
        else
          [ String.sub input 0 i; String.sub input i (len - i) ]
      in
      check
        (Printf.sprintf "source %d" i)
        (Parseff.Source.parse (chunks_source chunks) with_rest);
      check (Printf.sprintf "push %d" i) (feed_chunks number chunks)
    done
  in
  let check token rest =
    let value = (float_of_string token, String.length token) in
    check_splits (token ^ rest) ("Ok " ^ show (value, rest))
  in
  let signed token =
    check token "";
    check ("-" ^ token) ""
  in
  for i = 0 to 9 do
    let digit = string_of_int i in
    check digit ",";
    check ("-" ^ digit) ","
  done;
  let digits = "98765432109876543210" in
  for len = 1 to String.length digits do
    let token = String.sub digits 0 len in
    signed token;
    for i = 1 to len - 1 do
      signed (String.sub token 0 i ^ "." ^ String.sub token i (len - i))
    done
  done;
  for delta = -2 to 3 do
    signed Int64.(to_string (add 9007199254740992L (of_int delta)))
  done;
  List.iter signed
    [
      "0";
      "0.00";
      "0.00000000000001";
      "99999999999999.9";
      "999999999999999.9";
      "00000000000000000000042";
      "0.1";
      "0e-22";
      "0.000E+25";
      "1e22";
      "1e23";
      "1e-22";
      "1e-23";
      "6.02e23";
      "6.02e+24";
      "6.02e+25";
      "7.14e-20";
      "7.14e-21";
      "999999999999999e-22";
      "9999999999999999e-22";
      "0.00000000000001e36";
      "00042.0E-02";
      "2e+00000000000000000000000000000000000000000000000000000000000001";
      "2.5E-3";
      "12e+5";
      "9007199254740991.5";
      "1.00000000000000011102230246251565404236316680908203125";
      "5e-324";
      "1e-400";
      "1.7976931348623157e308";
    ];
  check "-0" ".x";
  check "42" "e+";
  check "9007199254740993" "E-x";
  check "-0.042E+02" "em";
  check "6.02e23" ",";
  check "1.25" ",";
  check_splits "1e400"
    "Error@0 Expected expected number in float range, found '1e400'";
  check_splits "-1e400"
    "Error@0 Expected expected number in float range, found '-'"

let test_number_split () =
  List.iter
    (fun (chunks, expected) ->
      let name = String.concat "|" chunks in
      Alcotest.(check string)
        (name ^ " source") expected
        (show_result show_number_rest
           (Parseff.Source.parse (chunks_source chunks) number_rest)
        );
      Alcotest.(check string)
        (name ^ " feed") expected
        (show_result show_number_rest (feed_chunks Parseff.number chunks))
    )
    [
      ([ "1."; "5" ], {|Ok 1.5 ""|});
      ([ "1."; "x" ], {|Ok 1 ".x"|});
      ([ "1." ], {|Ok 1 "."|});
      ([ "1e"; "+5" ], {|Ok 100000 ""|});
      ([ "1e"; "+"; "5" ], {|Ok 100000 ""|});
      ([ "1e+"; "x" ], {|Ok 1 "e+x"|});
      ([ "1e"; "+" ], {|Ok 1 "e+"|});
      ( [ "1"; "e"; "4"; "00" ],
        "Error@0 Expected expected number in float range, found '1e400'"
      );
    ]

let test_number_failures () =
  check show_float "x" Parseff.number
    "Error@0 Expected expected number, found 'x'";
  check show_float "" Parseff.number
    "Error@0 Expected expected number, found end of input";
  check show_float ".5" Parseff.number
    "Error@0 Expected expected number, found '.'";
  check show_float "+1" Parseff.number
    "Error@0 Expected expected number, found '+'";
  check ~chunk_sizes:[] show_float "inf" Parseff.number
    "Error@0 Expected expected number, found 'inf'";
  check show_float "-" Parseff.number
    "Error@1 Expected expected digit, found end of input";
  check show_float "-x" Parseff.number
    "Error@1 Expected expected digit, found 'x'";
  check show_float "1." Parseff.number
    "Error@1 Expected expected end of input, found '.'"

let float_or_null () =
  Parseff.or_
    (fun () -> Some (Parseff.number ()))
    (fun () ->
      Parseff.literal "null";
      None
    )

let test_number_composition () =
  check
    (function None -> "None" | Some x -> show_float x)
    "x" float_or_null {|Error@0 Expected expected number or "null", found 'x'|};
  check
    (fun l -> String.concat ";" (List.map show_float l))
    "1.5,-2e1,3"
    (fun () -> Parseff.sep_by Parseff.number (fun () -> Parseff.char ','))
    "Ok 1.5;-20;3"

let test_prefixed_hex () =
  check string_of_int "0xff"
    (fun () ->
      Parseff.literal "0x";
      Parseff.hex_integer ()
    )
    "Ok 255";
  check ~chunk_sizes:[]
    (fun (x, y) -> Printf.sprintf "%d %d" x y)
    "99999999999999999999,0"
    (fun () ->
      let x = Parseff.integer () in
      let _ = Parseff.char ',' in
      (x, Parseff.integer ())
    )
    "Error@0 Expected expected integer in int range, found \
     '99999999999999999999'"

let words_per_call f =
  let iterations = 100_000 in
  for _ = 1 to 1_000 do
    ignore (Sys.opaque_identity (f ()))
  done;
  Gc.full_major ();
  let before = Gc.minor_words () in
  for _ = 1 to iterations do
    ignore (Sys.opaque_identity (f ()))
  done;
  (Gc.minor_words () -. before) /. Float.of_int iterations

let words_in_parse input f =
  match
    Parseff.parse ~consume:`Partial input (fun () ->
        let baseline =
          words_per_call (fun () ->
              Parseff.look_ahead (fun () -> Char.code (Parseff.any_char ()))
          )
        in
        words_per_call (fun () -> Parseff.look_ahead f) -. baseline
    )
  with
  | Ok words ->
      words
  | Error e ->
      Alcotest.fail (Parseff.render_error e)

let test_no_allocation () =
  List.iter
    (fun (name, input, parser) ->
      let words = words_in_parse input parser in
      if words > 0. then
        Alcotest.failf "%s allocated %.3f minor words per call" name words
    )
    [
      ("integer", min_text, Parseff.integer);
      ("hex_integer", Printf.sprintf "%x" max_int, Parseff.hex_integer);
    ]

let test_number_allocation () =
  List.iter
    (fun input ->
      let words = words_in_parse input Parseff.number in
      if words > 0. then
        Alcotest.failf "%s allocated %.3f minor words per call" input words
    )
    [ "7,"; "-0," ];
  if Sys.word_size = 64 then
    List.iter
      (fun input ->
        let words = words_in_parse input Parseff.number in
        if words > 2. then
          Alcotest.failf
            "%s allocated %.3f minor words, expected only the float" input words
      )
      [ "6.02e23,"; "-999999999999999e-22,"; "1.25E+02," ]

let windowed ~window input parser =
  match
    Parseff.Source.parse ~backtrack_window:window
      (chunked_source ~chunk_size:3 input)
      parser
  with
  | Ok v ->
      "Ok " ^ v
  | Error ({ kind = Backtrack_window_exceeded _; _ } as e) ->
      Printf.sprintf "Window@%d" e.range.start
  | Error e ->
      Printf.sprintf "Error@%d %s" e.range.start (Parseff.error_message e)

let spaced p () =
  Parseff.many (fun () ->
      let v = p () in
      let _ = Parseff.char ' ' in
      v
  )

let ints p () = String.concat ";" (List.map string_of_int (spaced p ()))
let floats () =
  String.concat ";" (List.map show_float (spaced Parseff.number ()))
let digits () = Parseff.take_while is_digit

let after_prefix p () =
  Parseff.literal "ab";
  p ()

let top p show () =
  Parseff.skip_while (fun c -> c >= 'a' && c <= 'h');
  show (p ())

let test_window_values () =
  let cases =
    [
      (2, "1 2 3 ", ints Parseff.integer, "Ok 1;2;3");
      (4, "12 -3 456 7 ", ints Parseff.integer, "Ok 12;-3;456;7");
      (8, "1234567 -123456 0 ", ints Parseff.integer, "Ok 1234567;-123456;0");
      (4, "ff a 1F0 ", ints Parseff.hex_integer, "Ok 255;10;496");
      (8, "DeadBee 0 ", ints Parseff.hex_integer, "Ok 233495534;0");
      (4, "1.5 -2 3e1 ", floats, "Ok 1.5;-2;30");
      (8, "-1.5e-3 0.25 ", floats, "Ok -0.0015;0.25");
      (2, "abcdef7", top Parseff.integer string_of_int, "Ok 7");
      (4, "abcdef-12", top Parseff.integer string_of_int, "Ok -12");
      (4, "abcdefFF", top Parseff.hex_integer string_of_int, "Ok 255");
      (2, "abcdef5", top Parseff.number show_float, "Ok 5");
      (4, "abcdef1.5", top Parseff.number show_float, "Ok 1.5");
      (8, "abcdefgh-1.25e2", top Parseff.number show_float, "Ok -125");
    ]
  in
  List.iter
    (fun (window, input, parser, expected) ->
      Alcotest.(check string)
        (Printf.sprintf "%S window %d" input window)
        expected
        (windowed ~window input parser)
    )
    cases

let test_window_exceeded () =
  let cases =
    [
      (4, "ab1234567", digits, "Window@2");
      ( 4,
        "ab1234567",
        (fun () -> string_of_int (Parseff.integer ())),
        "Window@2"
      );
      ( 4,
        "ab-123456",
        (fun () -> string_of_int (Parseff.integer ())),
        "Window@2"
      );
      ( 4,
        "abfffffff",
        (fun () -> string_of_int (Parseff.hex_integer ())),
        "Window@2"
      );
      (4, "ab1.23456", (fun () -> show_float (Parseff.number ())), "Window@2");
      ( 8,
        "ab1e+12345678",
        (fun () -> show_float (Parseff.number ())),
        "Window@2"
      );
      (4, "ab123 ", ints Parseff.integer, "Ok 123");
      (4, "ab1234 ", ints Parseff.integer, "Window@2");
      (8, "ab-123456 ", ints Parseff.integer, "Ok -123456");
      (8, "ab-1234567 ", ints Parseff.integer, "Window@2");
      (8, "abfffffff ", ints Parseff.hex_integer, "Ok 268435455");
      (8, "abffffffff ", ints Parseff.hex_integer, "Window@2");
      (8, "ab1.234e5 ", floats, "Ok 123400");
      (8, "ab1.2345e6 ", floats, "Window@2");
    ]
  in
  List.iter
    (fun (window, input, parser, expected) ->
      Alcotest.(check string)
        (Printf.sprintf "%S window %d" input window)
        expected
        (windowed ~window input (after_prefix parser))
    )
    cases

let () =
  Alcotest.run "Numbers"
    [
      ( "integer",
        [
          Alcotest.test_case "values" `Quick test_integer_values;
          Alcotest.test_case "failures" `Quick test_integer_failures;
          Alcotest.test_case "range" `Quick test_integer_range;
          Alcotest.test_case "composition" `Quick test_integer_composition;
        ]
      );
      ( "hex_integer",
        [
          Alcotest.test_case "values" `Quick test_hex_integer;
          Alcotest.test_case "byte and frame boundaries" `Quick
            test_hex_boundaries;
          Alcotest.test_case "prefix and pairs" `Quick test_prefixed_hex;
        ]
      );
      ( "number",
        [
          Alcotest.test_case "values" `Quick test_number_values;
          Alcotest.test_case "failures" `Quick test_number_failures;
          Alcotest.test_case "longest prefix" `Quick test_number_prefix;
          Alcotest.test_case "float range" `Quick test_number_range;
          Alcotest.test_case "float bits across splits" `Quick test_number_bits;
          Alcotest.test_case "split input" `Quick test_number_split;
          Alcotest.test_case "composition" `Quick test_number_composition;
        ]
      );
      ( "backtrack window",
        [
          Alcotest.test_case "values" `Quick test_window_values;
          Alcotest.test_case "exceeded" `Quick test_window_exceeded;
        ]
      );
      ( "allocation",
        [
          Alcotest.test_case "integer and hex_integer" `Quick test_no_allocation;
          Alcotest.test_case "number" `Quick test_number_allocation;
        ]
      );
    ]
