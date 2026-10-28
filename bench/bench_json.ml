open Benchmark

let json_input = {|[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]|}

let[@inline always] is_digit_or_sign = function
  | '0' .. '9' | '-' | '.' ->
      true
  | _ ->
      false

module Parseff_JSON = struct
  let json_array_generic () =
    Parseff.skip_whitespace ();
    let _ = Parseff.char '[' in
    Parseff.skip_whitespace ();
    let number () =
      let s = Parseff.take_while ~at_least:1 ~label:"number" is_digit_or_sign in
      float_of_string s
    in
    let comma () =
      Parseff.skip_whitespace ();
      let _ = Parseff.char ',' in
      Parseff.skip_whitespace ()
    in
    let elements = Parseff.sep_by number comma () in
    Parseff.skip_whitespace ();
    let _ = Parseff.char ']' in
    Parseff.end_of_input ();
    elements

  let parse input =
    match Parseff.parse input json_array_generic with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

module Parseff_JSON_Optimized = struct
  let[@inline always] float_of_span (s : Parseff.span) =
    float_of_string (Parseff.span_to_string s)

  let[@inline always] is_num c = (c >= '0' && c <= '9') || c = '-' || c = '.'

  let json_array () =
    Parseff.skip_while_then_char Parseff.is_whitespace '[';
    let spans = Parseff.sep_by_take_span Parseff.is_whitespace ',' is_num in
    let elements = List.map float_of_span spans in
    Parseff.skip_while_then_char Parseff.is_whitespace ']';
    Parseff.end_of_input ();
    elements

  let parse input =
    match Parseff.parse input json_array with
    | Ok result ->
        Some result
    | Error _ ->
        None
end

let run_section title input iterations benches =
  Bench_style.print_banner title;
  Bench_style.print_label_value "Input" input;
  print_newline ();
  let results =
    latencyN ~repeat:3 iterations (List.map Bench_case.to_benchmark benches)
  in
  print_newline ();
  tabulate results;
  Printf.printf "\n";
  let section =
    Bench_report.print_gc_quick ~title:"GC Quick Stats (single batch)" benches
  in
  { section with title }

let () =
  let benches =
    [
      Bench_case.make ~name:"Parseff (optimized)" ~iterations:1000000L
        (fun () -> ignore (Parseff_JSON_Optimized.parse json_input)
      );
      Bench_case.make ~name:"Parseff (generic)" ~iterations:1000000L (fun () ->
          ignore (Parseff_JSON.parse json_input)
      );
    ]
  in
  for _ = 1 to 1000 do
    List.iter Bench_case.run benches
  done;

  let section =
    run_section "JSON Benchmark: Parseff" json_input 1000000L benches
  in
  Bench_report.write_gc_quick_artifacts ~artifact_name:"bench_json"
    ~bench_name:"JSON Benchmark: Parseff" [ section ];

  Bench_style.print_notice "Note" "Higher throughput (N/s) is better."
