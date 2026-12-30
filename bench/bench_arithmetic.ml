open Benchmark

let arith_input = "1+2*3+4"

module Angstrom_Arith = struct
  open Angstrom

  let is_digit c = c >= '0' && c <= '9'
  let number = take_while1 (fun c -> is_digit c) >>| int_of_string

  let chainl1 p op =
    let rec go acc =
      op >>= (fun f -> p >>= fun x -> go (f acc x)) <|> return acc
    in
    p >>= fun init -> go init

  let mul_op = char '*' *> return ( * ) <|> char '/' *> return ( / )
  let add_op = char '+' *> return ( + ) <|> char '-' *> return ( - )
  let term = chainl1 number mul_op
  let expr = chainl1 term add_op
  let parse input = parse_string ~consume:All expr input |> Result.to_option
end

module Angstrom_Arith_Optimized = struct
  open Angstrom

  let is_digit c = c >= '0' && c <= '9'

  let number =
    Unsafe.take_while1 is_digit (fun bs ~off ~len ->
        let rec go acc i =
          if i >= off + len then
            acc
          else
            let d = Char.code (Bigstringaf.unsafe_get bs i) - Char.code '0' in
            go ((acc * 10) + d) (i + 1)
        in
        go 0 off
    )

  let term =
    number >>= fun init ->
    let rec loop acc =
      peek_char >>= function
      | Some '*' ->
          advance 1 *> number >>= fun n -> loop (acc * n)
      | Some '/' ->
          advance 1 *> number >>= fun n -> loop (acc / n)
      | _ ->
          return acc
    in
    loop init

  let expr =
    term >>= fun init ->
    let rec loop acc =
      peek_char >>= function
      | Some '+' ->
          advance 1 *> term >>= fun t -> loop (acc + t)
      | Some '-' ->
          advance 1 *> term >>= fun t -> loop (acc - t)
      | _ ->
          return acc
    in
    loop init

  let parse input = parse_string ~consume:All expr input |> Result.to_option
end

module MParser_Arith = struct
  open MParser

  let decimal : (int, unit) t =
    many1_satisfy (function '0' .. '9' -> true | _ -> false) |>> int_of_string

  let mul_op : (int -> int -> int, unit) t =
    char '*' >>$ ( * ) <|> (char '/' >>$ ( / ))

  let add_op : (int -> int -> int, unit) t =
    char '+' >>$ ( + ) <|> (char '-' >>$ ( - ))

  let term : (int, unit) t = chain_left1 decimal mul_op
  let expr : (int, unit) t = chain_left1 term add_op

  let parse input =
    match parse_string (expr << eof) input () with
    | MParser.Success result ->
        Some result
    | MParser.Failed _ ->
        None
end

module Parseff_Arith_Generic = struct
  let number () =
    let s =
      Parseff.take_while ~at_least:1 ~label:"digit" (fun c ->
          c >= '0' && c <= '9'
      )
    in
    int_of_string s

  let mul_op () =
    Parseff.or_
      (fun () ->
        let _ = Parseff.char '*' in
        ( * )
      )
      (fun () ->
        let _ = Parseff.char '/' in
        ( / )
      )

  let add_op () =
    Parseff.or_
      (fun () ->
        let _ = Parseff.char '+' in
        ( + )
      )
      (fun () ->
        let _ = Parseff.char '-' in
        ( - )
      )

  let term () = Parseff.fold_left number mul_op

  let expr () =
    let result = Parseff.fold_left term add_op in
    result

  let parse input =
    match Parseff.parse input expr with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

module Parseff_Arith_Table = struct
  open Parseff_Arith_Generic

  let table = Parseff.[ [ infix_left add_op ]; [ infix_left mul_op ] ]
  let expr () = Parseff.expression ~operand:number table

  let parse input =
    match Parseff.parse input expr with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

module Parseff_Arith_Table_Split = struct
  open Parseff_Arith_Generic

  let op c f () =
    let _ = Parseff.char c in
    f

  let table =
    Parseff.
      [
        [ infix_left (op '+' ( + )); infix_left (op '-' ( - )) ];
        [ infix_left (op '*' ( * )); infix_left (op '/' ( / )) ];
      ]

  let expr () = Parseff.expression ~operand:number table

  let parse input =
    match Parseff.parse input expr with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

module Parseff_Arith_Precedence = struct
  open Parseff_Arith_Generic

  let read f () =
    let _ = Parseff.any_char () in
    f

  let add = Parseff.infix_left (read ( + ))
  let sub = Parseff.infix_left (read ( - ))
  let mul = Parseff.infix_left (read ( * ))
  let div = Parseff.infix_left (read ( / ))

  let operator () =
    match Parseff.peek_char () with
    | Some '+' ->
        Some (1, add)
    | Some '-' ->
        Some (1, sub)
    | Some '*' ->
        Some (2, mul)
    | Some '/' ->
        Some (2, div)
    | _ ->
        None

  let expr () = Parseff.precedence ~operator number

  let parse input =
    match Parseff.parse input expr with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

module Parseff_Arith_Fused = struct
  let[@inline always] is_digit c = c >= '0' && c <= '9'

  let[@inline] int_of_span s =
    let len = Parseff.Slice.length s in
    let rec go acc i =
      if i >= len then
        acc
      else
        let d = Char.code (Parseff.Slice.get s i) - Char.code '0' in
        go ((acc * 10) + d) (i + 1)
    in
    go 0 0

  let number () =
    let span = Parseff.Slice.take_while is_digit in
    if Parseff.Slice.length span = 0 then
      Parseff.fail "expected digit"
    else
      int_of_span span

  let expr () =
    let first = number () in
    let rec collect_ops nums ops =
      match Parseff.peek_char () with
      | Some (('+' | '-' | '*' | '/') as op_char) ->
          let _ = Parseff.any_char () in
          let num = number () in
          collect_ops (num :: nums) (op_char :: ops)
      | _ ->
          (nums, ops)
    in
    let nums_rev, ops_rev = collect_ops [] [] in
    let nums = List.rev nums_rev in
    let ops = List.rev ops_rev in
    let rec pass1 acc nums ops =
      match (nums, ops) with
      | n :: rest_nums, '*' :: rest_ops ->
          pass1 (acc * n) rest_nums rest_ops
      | n :: rest_nums, '/' :: rest_ops ->
          pass1 (acc / n) rest_nums rest_ops
      | _, ('+' | '-') :: _ ->
          (acc, nums, ops)
      | [], [] ->
          (acc, [], [])
      | _ ->
          (acc, nums, ops)
    in
    let rec pass2 result nums ops =
      match (nums, ops) with
      | [], [] ->
          result
      | n :: rest_nums, '+' :: rest_ops ->
          let term, rest_nums', rest_ops' = pass1 n rest_nums rest_ops in
          pass2 (result + term) rest_nums' rest_ops'
      | n :: rest_nums, '-' :: rest_ops ->
          let term, rest_nums', rest_ops' = pass1 n rest_nums rest_ops in
          pass2 (result - term) rest_nums' rest_ops'
      | _ ->
          result
    in
    let first_term, rest_nums, rest_ops = pass1 first nums ops in
    let result = pass2 first_term rest_nums rest_ops in
    result

  let parse input =
    match Parseff.parse input expr with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

let () =
  let benches =
    [
      Bench_case.make ~name:"Parseff (fused)" ~iterations:5000000L (fun () ->
          ignore (Parseff_Arith_Fused.parse arith_input)
      );
      Bench_case.make ~name:"Parseff (generic)" ~iterations:5000000L (fun () ->
          ignore (Parseff_Arith_Generic.parse arith_input)
      );
      Bench_case.make ~name:"Parseff (table)" ~iterations:5000000L (fun () ->
          ignore (Parseff_Arith_Table.parse arith_input)
      );
      Bench_case.make ~name:"Parseff (table, 4 ops)" ~iterations:5000000L
        (fun () -> ignore (Parseff_Arith_Table_Split.parse arith_input)
      );
      Bench_case.make ~name:"Parseff (precedence)" ~iterations:5000000L
        (fun () -> ignore (Parseff_Arith_Precedence.parse arith_input)
      );
      Bench_case.make ~name:"Angstrom" ~iterations:5000000L (fun () ->
          ignore (Angstrom_Arith.parse arith_input)
      );
      Bench_case.make ~name:"Angstrom (opt)" ~iterations:5000000L (fun () ->
          ignore (Angstrom_Arith_Optimized.parse arith_input)
      );
      Bench_case.make ~name:"MParser" ~iterations:5000000L (fun () ->
          ignore (MParser_Arith.parse arith_input)
      );
    ]
  in
  for _ = 1 to 1000 do
    List.iter Bench_case.run benches
  done;

  Bench_style.print_banner
    "Arithmetic Benchmark: Parseff vs Angstrom vs MParser";
  Bench_style.print_label_value "Input" arith_input;
  print_newline ();

  let results =
    latencyN ~repeat:3 5000000L (List.map Bench_case.to_benchmark benches)
  in

  print_newline ();
  tabulate results;
  Printf.printf "\n";
  let section =
    Bench_report.print_gc_quick ~title:"GC Quick Stats (single batch)" benches
  in
  Bench_report.write_gc_quick_artifacts ~artifact_name:"bench_arithmetic"
    ~bench_name:"Arithmetic Benchmark: Parseff vs Angstrom vs MParser"
    [ { section with title = "Main benchmark cases" } ];

  print_newline ();
  Bench_style.print_notice "Note" "Higher throughput (N/s) is better."
