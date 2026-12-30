let fail name = failwith ("ar_bench: wrong result in " ^ name)

let ok name = function Ok v -> v | Error _ -> fail name

let is_digit c = c >= '0' && c <= '9'
let is_num c = is_digit c || c = '-' || c = '.'
let is_alpha c = c >= 'a' && c <= 'z'

let json_number () =
  float_of_string (Parseff.take_while ~at_least:1 ~label:"number" is_num)

let json_comma () =
  Parseff.skip_whitespace ();
  ignore (Parseff.char ',');
  Parseff.skip_whitespace ()

let json_generic () =
  Parseff.skip_whitespace ();
  ignore (Parseff.char '[');
  Parseff.skip_whitespace ();
  let xs = Parseff.sep_by json_number json_comma () in
  Parseff.skip_whitespace ();
  ignore (Parseff.char ']');
  Parseff.end_of_input ();
  List.length xs

let ref_json_loop () =
  Parseff.skip_whitespace ();
  ignore (Parseff.char '[');
  Parseff.skip_whitespace ();
  let rec rest acc =
    Parseff.skip_whitespace ();
    match Parseff.peek_char () with
    | Some ',' ->
        ignore (Parseff.char ',');
        Parseff.skip_whitespace ();
        rest (json_number () :: acc)
    | _ ->
        List.rev acc
  in
  let xs =
    match Parseff.peek_char () with
    | Some c when is_num c ->
        rest [ json_number () ]
    | _ ->
        []
  in
  Parseff.skip_whitespace ();
  ignore (Parseff.char ']');
  Parseff.end_of_input ();
  List.length xs

let json_optimized () =
  Parseff.skip_while_then_char Parseff.is_whitespace '[';
  let spans = Parseff.sep_by_take_span Parseff.is_whitespace ',' is_num in
  let xs =
    List.map (fun s -> float_of_string (Parseff.span_to_string s)) spans
  in
  Parseff.skip_while_then_char Parseff.is_whitespace ']';
  Parseff.end_of_input ();
  List.length xs

let csv_generic () =
  let xs =
    Parseff.sep_by
      (fun () -> Parseff.take_while (fun c -> c <> ','))
      (fun () -> ignore (Parseff.char ','))
      ()
  in
  Parseff.end_of_input ();
  List.length xs

let csv_fused () =
  let spans =
    Parseff.sep_by_take_span (fun _ -> false) ',' (fun c -> c <> ',')
  in
  let xs = List.map Parseff.span_to_string spans in
  Parseff.end_of_input ();
  List.length xs

let csv_field () = Parseff.take_while (fun c -> c <> ',' && c <> '\n')

let csv_lines () =
  let line () =
    let fs =
      Parseff.sep_by csv_field (fun () -> ignore (Parseff.char ',')) ()
    in
    ignore (Parseff.char '\n');
    List.length fs
  in
  let ls = Parseff.many line () in
  Parseff.end_of_input ();
  List.length ls

let ref_csv_loop () =
  let rec fields acc =
    let f = csv_field () in
    match Parseff.peek_char () with
    | Some ',' ->
        ignore (Parseff.char ',');
        fields (f :: acc)
    | _ ->
        List.rev (f :: acc)
  in
  let rec lines acc =
    match Parseff.peek_char () with
    | None ->
        List.rev acc
    | Some _ ->
        let fs = fields [] in
        ignore (Parseff.char '\n');
        lines (List.length fs :: acc)
  in
  let ls = lines [] in
  Parseff.end_of_input ();
  List.length ls

let ref_csv_line_loop () =
  let rec fields acc =
    let f = Parseff.take_while (fun c -> c <> ',') in
    match Parseff.peek_char () with
    | Some ',' ->
        ignore (Parseff.char ',');
        fields (f :: acc)
    | _ ->
        List.rev (f :: acc)
  in
  let xs = fields [] in
  Parseff.end_of_input ();
  List.length xs

let arith () =
  let number () =
    int_of_string (Parseff.take_while ~at_least:1 ~label:"digit" is_digit)
  in
  let mul_op () =
    Parseff.or_
      (fun () ->
        ignore (Parseff.char '*');
        ( * )
      )
      (fun () ->
        ignore (Parseff.char '/');
        ( / )
      )
      ()
  in
  let add_op () =
    Parseff.or_
      (fun () ->
        ignore (Parseff.char '+');
        ( + )
      )
      (fun () ->
        ignore (Parseff.char '-');
        ( - )
      )
      ()
  in
  let term () = Parseff.fold_left number mul_op () in
  let r = Parseff.fold_left term add_op () in
  Parseff.end_of_input ();
  r

let tlv () =
  for _ = 1 to 10 do
    ignore (Parseff.any_uint8 ());
    let len = Parseff.BE.any_uint16 () in
    ignore (Parseff.take len)
  done;
  10

let utf8_mixed () = String.length (Parseff.Utf8.take_while (fun _ -> true))

let word_re = Re.compile (Re.rep1 (Re.alt [ Re.alpha; Re.digit ]))

let regex_words () =
  let w () =
    let s = Parseff.match_regex word_re in
    Parseff.skip_whitespace ();
    s
  in
  let ws = Parseff.many w () in
  Parseff.end_of_input ();
  List.length ws

let keywords = [ "let"; "fun"; "if"; "match"; "type"; "end" ]
let kw_alts = List.map (fun k () -> ignore (Parseff.consume k)) keywords

let kw_word () =
  Parseff.one_of kw_alts ();
  Parseff.skip_whitespace ()

let kw_backtrack () =
  let ws = Parseff.many kw_word () in
  Parseff.end_of_input ();
  List.length ws

let label_alts =
  List.mapi
    (fun i c () ->
      ignore
        (Parseff.satisfy (fun x -> x = c) ~label:("label" ^ string_of_int i))
    )
    [ 'a'; 'b'; 'c'; 'd'; 'e'; 'f' ]

let kw_label_backtrack () =
  let ws = Parseff.many (fun () -> Parseff.one_of label_alts ()) () in
  Parseff.end_of_input ();
  List.length ws

let value_alts =
  let null () = ignore (Parseff.consume "null") in
  let true_ () = ignore (Parseff.consume "true") in
  let number () =
    ignore (Parseff.take_while ~at_least:1 ~label:"number" is_digit)
  in
  [ null; true_; number ]

let json_value_backtrack () =
  let value () =
    Parseff.expect "value" (fun () -> Parseff.one_of value_alts ())
  in
  ignore (Parseff.char '[');
  let xs = Parseff.sep_by value json_comma () in
  ignore (Parseff.char ']');
  Parseff.end_of_input ();
  List.length xs

let json_ctx_backtrack () =
  let ws = Parseff.skip_whitespace in
  let null () = ignore (Parseff.consume "null") in
  let true_ () = ignore (Parseff.consume "true") in
  let number () =
    ignore (Parseff.take_while ~at_least:1 ~label:"number" is_digit)
  in
  let string_ () =
    ignore (Parseff.char '"');
    ignore (Parseff.take_while (fun c -> c <> '"'));
    ignore (Parseff.char '"')
  in
  let rec value () =
    Parseff.rec_ (fun () ->
        Parseff.expect "value" (fun () ->
            Parseff.one_of [ null; true_; array; object_; string_; number ] ()
        )
    )
  and array () =
    Parseff.context "array" (fun () ->
        ignore (Parseff.char '[');
        ws ();
        ignore (Parseff.sep_by value json_comma ());
        ws ();
        ignore (Parseff.char ']')
    )
  and object_ () =
    Parseff.context "object" (fun () ->
        ignore (Parseff.char '{');
        ws ();
        ignore (Parseff.sep_by member json_comma ());
        ws ();
        ignore (Parseff.char '}')
    )
  and member () =
    string_ ();
    ws ();
    ignore (Parseff.char ':');
    ws ();
    value ()
  in
  value ();
  Parseff.end_of_input ();
  1

let be_int32_stream () =
  let n = ref 0 in
  while Parseff.peek_char () <> None do
    ignore (Parseff.BE.any_int32 ());
    incr n
  done;
  !n

let many_digits () =
  let item () =
    let s = Parseff.take_while ~at_least:1 ~label:"digit" is_digit in
    Parseff.skip_whitespace ();
    int_of_string s
  in
  let xs = Parseff.many item () in
  Parseff.end_of_input ();
  List.fold_left ( + ) 0 xs

let char_alts =
  List.mapi
    (fun i c () ->
      ignore (Parseff.char c);
      i
    )
    [ 'a'; 'b'; 'c'; 'd'; 'e'; 'f' ]

let one_of_char () =
  let xs = Parseff.many (fun () -> Parseff.one_of char_alts ()) () in
  Parseff.end_of_input ();
  List.fold_left ( + ) 0 xs

let or_pair () =
  let item () =
    Parseff.or_
      (fun () ->
        ignore (Parseff.char 'x');
        1
      )
      (fun () ->
        ignore (Parseff.char 'y');
        2
      )
      ()
  in
  let xs = Parseff.many item () in
  Parseff.end_of_input ();
  List.fold_left ( + ) 0 xs

let optional_signed () =
  let item () =
    let neg = Parseff.optional (fun () -> Parseff.char '-') () in
    let n =
      int_of_string (Parseff.take_while ~at_least:1 ~label:"digit" is_digit)
    in
    Parseff.skip_whitespace ();
    match neg with Some _ -> -n | None -> n
  in
  let xs = Parseff.many item () in
  Parseff.end_of_input ();
  List.fold_left ( + ) 0 xs

let end_by_words () =
  let xs =
    Parseff.end_by
      (fun () -> Parseff.take_while ~at_least:1 ~label:"word" is_alpha)
      (fun () -> ignore (Parseff.char ';'))
      ()
  in
  Parseff.end_of_input ();
  List.fold_left (fun acc s -> acc + String.length s) 0 xs

let json_numbers n =
  "[" ^ String.concat ", " (List.init n (fun i -> string_of_int (i * 7))) ^ "]"

let csv_rows n =
  String.concat ""
    (List.init n (fun i ->
         Printf.sprintf "field%d,hello,world,%d,foo,bar,baz,qux,quux,end\n" i
           (i * 3)
     )
    )

let digits_input n =
  String.concat " " (List.init n (fun i -> string_of_int (i * 7)))

let digits_sum n = List.fold_left ( + ) 0 (List.init n (fun i -> i * 7))
let char_cycle n = String.init n (fun i -> Char.chr (Char.code 'a' + (i mod 6)))
let char_cycle_sum n = List.fold_left ( + ) 0 (List.init n (fun i -> i mod 6))
let xy_input n =
  String.init n (fun i ->
      if i mod 2 = 0 then
        'x'
      else
        'y'
  )
let xy_sum n = List.fold_left ( + ) 0 (List.init n (fun i -> 1 + (i mod 2)))
let signed i =
  if i mod 2 = 0 then
    -(i * 7)
  else
    i * 7

let signed_input n =
  String.concat " " (List.init n (fun i -> string_of_int (signed i)))

let signed_sum n = List.fold_left ( + ) 0 (List.init n signed)
let words n = List.init n (fun i -> String.make (1 + (i mod 7)) 'w')
let end_by_input n = String.concat "" (List.map (fun w -> w ^ ";") (words n))

let end_by_sum n =
  List.fold_left (fun acc w -> acc + String.length w) 0 (words n)

let chunked s chunk =
  let p = ref 0 in
  Parseff.Source.of_function (fun b o len ->
      let n = min (min chunk len) (String.length s - !p) in
      Bytes.blit_string s !p b o n;
      p := !p + n;
      n
  )

let mem name input parser expected () =
  if ok name (Parseff.parse input parser) <> expected then fail name

let stream ?backtrack_window name input chunk parser expected () =
  if
    ok name (Parseff.parse_source ?backtrack_window (chunked input chunk) parser)
    <> expected
  then
    fail name

let failing name input parser () =
  match Parseff.parse input parser with Error _ -> () | Ok _ -> fail name

let failing_stream name input chunk parser () =
  match Parseff.parse_source (chunked input chunk) parser with
  | Error _ ->
      ()
  | Ok _ ->
      fail name

type case = { name : string; iters : int; make : unit -> int * (unit -> unit) }

let small = 2000
let large = 3

let case ?(throughput = false) name iters input run =
  {
    name;
    iters;
    make =
      (fun () ->
        let s = input () in
        ( ( if throughput then
              String.length s
            else
              0
          ),
          run s
        )
      );
  }

let mem_case ?throughput name iters input parser expected =
  case ?throughput name iters input (fun s -> mem name s parser expected)

let cases =
  let json_small () = "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]" in
  let csv_small () = "hello,world,foo,bar,baz,qux,quux,corge,grault,garply" in
  let mixed = "abc\xC3\xA9\xE4\xB8\x96xyz" in
  let json_large () = json_numbers 20_000 in
  let csv_large () = csv_rows 20_000 in
  [
    mem_case "json_generic_small" small json_small json_generic 10;
    mem_case "json_optimized_small" small json_small json_optimized 10;
    mem_case "csv_generic_small" small csv_small csv_generic 10;
    mem_case "csv_fused_small" small csv_small csv_fused 10;
    mem_case "arith_small" small (fun () -> "1+2*3+4") arith 11;
    mem_case "tlv_10x" small
      (fun () ->
        String.concat "" (List.init 10 (fun _ -> "\x01\x00\x04\xDE\xAD\xBE\xEF"))
      )
      tlv 10;
    mem_case "utf8_mixed" small
      (fun () -> mixed)
      utf8_mixed (String.length mixed);
    mem_case ~throughput:true "json_generic_large" large json_large json_generic
      20_000;
    mem_case ~throughput:true "csv_lines_large" large csv_large csv_lines 20_000;
    mem_case ~throughput:true "arith_large" large
      (fun () ->
        String.concat "+"
          (List.init 20_000 (fun i -> Printf.sprintf "%d*3" (i mod 97)))
      )
      arith
      (List.fold_left ( + ) 0 (List.init 20_000 (fun i -> i mod 97 * 3)));
    case ~throughput:true "stream_csv_lines_4k" large csv_large (fun s ->
        stream "scsv" s 4096 csv_lines 20_000
    );
    case ~throughput:true "stream_regex_words_4k" large
      (fun () ->
        String.concat " "
          (List.init 100_000 (fun i -> Printf.sprintf "w%dabc" (i mod 1000)))
      )
      (fun s -> stream "srx" s 4096 regex_words 100_000);
    case ~throughput:true "stream_be_int32_4k" large
      (fun () -> String.init 400_000 (fun i -> Char.chr (i land 255)))
      (fun s -> stream "sbe" s 4096 be_int32_stream 100_000);
    case ~throughput:true "stream_json_64k" large json_large (fun s ->
        stream "sjs" s 65536 json_generic 20_000
    );
    mem_case "kw_backtrack_small" small
      (fun () -> String.concat " " (List.init 100 (fun _ -> "end")))
      kw_backtrack 100;
    mem_case "kw_backtrack_label" small
      (fun () -> String.make 100 'f')
      kw_label_backtrack 100;
    mem_case "json_value_backtrack" small
      (fun () ->
        "["
        ^ String.concat ", "
            (List.init 1_000 (fun i ->
                 match i mod 3 with
                 | 0 ->
                     "true"
                 | 1 ->
                     "null"
                 | _ ->
                     string_of_int (i * 7)
             )
            )
        ^ "]"
      )
      json_value_backtrack 1_000;
    mem_case "json_ctx_backtrack" small
      (fun () ->
        "["
        ^ String.concat ", "
            (List.init 100 (fun i ->
                 Printf.sprintf
                   "{\"a\": [true, null, %d], \"b\": {\"c\": [%d, %d]}, \"d\": \
                    \"x\"}"
                   i (i * 2) (i * 3)
             )
            )
        ^ "]"
      )
      json_ctx_backtrack 1;
    case "err_json_unclosed_1k" small
      (fun () ->
        "[" ^ String.concat ", " (List.init 200 (fun i -> string_of_int (i * 7)))
      )
      (fun s -> failing "eju" s json_generic);
    case "err_keyword_miss" small
      (fun () -> String.concat " " (List.init 250 (fun _ -> "end")) ^ " nope")
      (fun s -> failing "ekm" s kw_backtrack);
    case "err_stream_unclosed_4k" small
      (fun () ->
        "["
        ^ String.concat ", " (List.init 1_500 (fun i -> string_of_int (i * 7)))
      )
      (fun s -> failing_stream "esu" s 4096 json_generic);
    case ~throughput:true "stream_backtrack_64k" large
      (fun () -> String.concat " " (List.init 16_000 (fun _ -> "end")))
      (fun s -> stream ~backtrack_window:8192 "sbt" s 4096 kw_backtrack 16_000);
    mem_case "many_digits_small" small
      (fun () -> digits_input 10)
      many_digits (digits_sum 10);
    mem_case ~throughput:true "many_digits_large" large
      (fun () -> digits_input 20_000)
      many_digits (digits_sum 20_000);
    mem_case "one_of_char_small" small
      (fun () -> char_cycle 12)
      one_of_char (char_cycle_sum 12);
    mem_case ~throughput:true "one_of_char_large" large
      (fun () -> char_cycle 60_000)
      one_of_char (char_cycle_sum 60_000);
    mem_case ~throughput:true "or_pair_large" large
      (fun () -> xy_input 60_000)
      or_pair (xy_sum 60_000);
    mem_case "optional_small" small
      (fun () -> signed_input 10)
      optional_signed (signed_sum 10);
    mem_case ~throughput:true "optional_large" large
      (fun () -> signed_input 20_000)
      optional_signed (signed_sum 20_000);
    mem_case ~throughput:true "end_by_large" large
      (fun () -> end_by_input 20_000)
      end_by_words (end_by_sum 20_000);
    mem_case "ref_json_loop_small" small json_small ref_json_loop 10;
    mem_case ~throughput:true "ref_json_loop_large" large json_large
      ref_json_loop 20_000;
    mem_case "ref_csv_loop_small" small csv_small ref_csv_line_loop 10;
    mem_case ~throughput:true "ref_csv_loop_large" large csv_large ref_csv_loop
      20_000;
  ]

let is_ref c = String.length c.name >= 4 && String.sub c.name 0 4 = "ref_"

let budget =
  match Sys.getenv_opt "AR_BUDGET" with
  | Some s ->
      float_of_string s
  | None ->
      0.25

let measure bytes run =
  let t0 = Unix.gettimeofday () in
  let n = ref 0 in
  let t = ref t0 in
  while !t -. t0 < budget do
    run ();
    incr n;
    t := Unix.gettimeofday ()
  done;
  let per_sec = float !n /. (!t -. t0) in
  if bytes > 0 then
    per_sec *. float bytes /. 1e6
  else
    per_sec

let median l =
  let a = Array.of_list l in
  Array.sort compare a;
  a.(Array.length a / 2)

let[@inline never] fixed_iterations run iters =
  for _ = 1 to iters do
    run ()
  done

let env_int name default =
  match Sys.getenv_opt name with Some s -> int_of_string s | None -> default

let prepare c =
  let bytes, run = c.make () in
  run ();
  (bytes, run)

let calibrate run seconds =
  let t0 = Unix.gettimeofday () in
  let n = ref 0 in
  while Unix.gettimeofday () -. t0 < seconds do
    run ();
    incr n
  done;
  Printf.printf "calibrated=%d\n" !n

let run_fixed c =
  let _, run = prepare c in
  match Sys.getenv_opt "AR_CALIBRATE" with
  | Some s ->
      calibrate run (float_of_string s)
  | None ->
      let iters = env_int "AR_ITERS" c.iters * env_int "AR_SCALE" 1 in
      let w0 = Gc.minor_words () in
      fixed_iterations run iters;
      let w1 = Gc.minor_words () in
      Printf.printf "iters=%d\nminor_words=%.1f\n" iters
        ((w1 -. w0) /. float (max iters 1))

let () =
  match Sys.getenv_opt "AR_CASE" with
  | Some "list" ->
      List.iter (fun c -> print_endline c.name) cases
  | Some "check" ->
      List.iter (fun c -> ignore (prepare c)) cases
  | Some name -> (
      match List.find_opt (fun c -> c.name = name) cases with
      | None ->
          failwith ("ar_bench: unknown case " ^ name)
      | Some c ->
          run_fixed c
    )
  | None ->
      let rounds = env_int "AR_ROUNDS" 3 in
      let prepared = List.map (fun c -> (c, prepare c)) cases in
      let samples = Array.make (List.length cases) [] in
      for _ = 1 to rounds do
        List.iteri
          (fun i (_, (bytes, run)) ->
            samples.(i) <- measure bytes run :: samples.(i)
          )
          prepared
      done;
      let meds = Array.map median samples in
      List.iteri
        (fun i c -> Printf.printf "METRIC %s=%.4f\n" c.name meds.(i))
        cases;
      let logsum, n =
        List.fold_left
          (fun (s, n) (i, c) ->
            if is_ref c then
              (s, n)
            else
              (s +. log meds.(i), n + 1)
          )
          (0., 0)
          (List.mapi (fun i c -> (i, c)) cases)
      in
      Printf.printf "METRIC geomean=%.6f\n" (exp (logsum /. float n))
