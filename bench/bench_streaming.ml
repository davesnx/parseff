let env_int name default =
  match Sys.getenv_opt name with
  | None ->
      default
  | Some value ->
      int_of_string value

let env_int64 name default =
  match Sys.getenv_opt name with
  | None ->
      default
  | Some value ->
      Int64.of_string value

let record = "field1,field2,field3,field4\n"
let record_len = String.length record
let repetitions = env_int "PARSEFF_STREAM_LINES" 100_000

let total_bytes = record_len * repetitions

let source_of_repeated_record ~chunk_size ~repetitions record =
  let record_len = String.length record in
  let record_index = ref 0 in
  let record_offset = ref 0 in
  Parseff.Source.of_chunks (fun () ->
      if !record_index >= repetitions then
        None
      else
        let remaining_bytes =
          ((repetitions - !record_index) * record_len) - !record_offset
        in
        let target = min chunk_size remaining_bytes in
        let buf = Bytes.create target in
        let rec fill pos =
          if pos >= target then
            ()
          else
            let available = record_len - !record_offset in
            let n = min (target - pos) available in
            Bytes.blit_string record !record_offset buf pos n;
            record_offset := !record_offset + n;
            if !record_offset = record_len then begin
              record_offset := 0;
              incr record_index
            end;
            fill (pos + n)
        in
        fill 0;
        Some (Bytes.unsafe_to_string buf)
  )

let parse_repeated_record ~repetitions record () =
  for _ = 1 to repetitions do
    Parseff.literal record
  done;
  repetitions

let run_streaming_case chunk_size () =
  let source = source_of_repeated_record ~chunk_size ~repetitions record in
  match
    Parseff.Source.parse source (parse_repeated_record ~repetitions record)
  with
  | Ok parsed when parsed = repetitions ->
      ()
  | Ok parsed ->
      failwith
        (Printf.sprintf "expected %d streamed records, got %d" repetitions
           parsed
        )
  | Error _ ->
      failwith "streaming retention benchmark failed"

let mib bytes = float_of_int bytes /. (1024. *. 1024.)

let retention () =
  let chunk_size = env_int "PARSEFF_STREAM_CHUNK" 65_536 in
  let runs = env_int64 "PARSEFF_STREAM_RUNS" 1L in
  let warmup = env_int "PARSEFF_STREAM_WARMUP" 0 in
  let case =
    Bench_case.make ~warmup ~name:"Parseff streaming consume" ~iterations:runs
      (run_streaming_case chunk_size)
  in
  Bench_style.print_banner "Streaming Retention Benchmark";
  Bench_style.print_label_value "Record" (Printf.sprintf "%S" record);
  Bench_style.print_label_value "Records per run" (string_of_int repetitions);
  Bench_style.print_label_value "Chunk size"
    (Printf.sprintf "%d bytes" chunk_size);
  Bench_style.print_label_value "Approx input per run"
    (Printf.sprintf "%.2f MiB" (mib total_bytes));
  Bench_style.print_label_value "Measured runs" (Int64.to_string runs);
  print_newline ();
  let section =
    Bench_report.print_gc_full ~title:"GC Full Stats + Linux RSS" [ case ]
  in
  Bench_report.write_gc_full_artifacts ~artifact_name:"bench_streaming"
    ~bench_name:"Streaming Retention Benchmark"
    [ { section with title = "Streaming retention case" } ];
  Bench_style.print_notice "Tip"
    "rerun with PARSEFF_STREAM_CHUNK=4096 or PARSEFF_STREAM_CHUNK=64 to stress \
     refill and buffer growth more aggressively."

let parser_cases name input parser iterations =
  let size = env_int "PARSEFF_STREAM_CHUNK" 4096 in
  if size <= 0 then invalid_arg "PARSEFF_STREAM_CHUNK must be positive";
  let len = String.length input in
  let chunks =
    List.init
      ((len + size - 1) / size)
      (fun i ->
        let off = i * size in
        String.sub input off (min size (len - off))
      )
    |> List.to_seq
  in
  let case runner run =
    let name = Printf.sprintf "%s (%d B), %s" name len runner in
    ( match run () with
    | Ok () ->
        ()
    | Error e ->
        failwith (name ^ ": " ^ Parseff.render_error e)
    );
    Bench_case.make ~name ~warmup:(env_int "PARSEFF_STREAM_WARMUP" 100)
      ~iterations:(env_int64 "PARSEFF_STREAM_RUNS" iterations) (fun () ->
        let _ = Sys.opaque_identity (run ()) in
        ()
    )
  in
  [
    case "parse" (fun () -> Parseff.parse input parser);
    case (Printf.sprintf "pull %d B" size) (fun () ->
        Parseff.Source.parse (Parseff.Source.of_seq chunks) parser
    );
  ]

let literals () =
  let bytes_per_case = 64 * 1024 * 1024 in
  let cases =
    List.concat_map
      (fun len ->
        let lit = String.make len 'a' in
        let iterations = Int64.of_int (min 1_000_000 (bytes_per_case / len)) in
        parser_cases "literal" (String.make len 'a')
          (fun () -> Parseff.literal lit)
          iterations
      )
      [ 3; 8; 9; 28; 1024; 32768 ]
  in
  let section = Bench_report.print_gc_quick ~title:"Literal matches" cases in
  Bench_report.write_gc_quick_artifacts ~artifact_name:"bench_literals"
    ~bench_name:"Literal matches" [ section ]

let delimiters () =
  let cases length =
    let run name prefix term =
      let input = String.make length prefix ^ term in
      parser_cases name input
        (fun () ->
          Parseff.skip_until term;
          Parseff.literal term
        )
        (Int64.of_int (8_388_608 / length))
    in
    let half = length / 512 in
    let edge = String.make ((2 * half) - 1) 'a' ^ "b" in
    let middle = String.make half 'a' ^ "b" ^ String.make (half - 1) 'a' in
    run "newline" 'a' "\n" @ run "CRLF" 'a' "\r\n" @ run "rare" 'x' edge
    @ run "overlap" 'a' edge @ run "middle" 'a' middle
  in
  let title = "Delimiter search" in
  let section =
    Bench_report.print_gc_quick ~title
      (List.concat_map cases [ 8192; 16384; 32768 ])
  in
  Bench_report.write_gc_quick_artifacts ~artifact_name:"bench_delimiters"
    ~bench_name:title [ section ]

let () =
  match Sys.getenv_opt "PARSEFF_STREAM_CASE" with
  | None ->
      retention ()
  | Some "literal" ->
      literals ()
  | Some "delimiter" ->
      delimiters ()
  | Some name ->
      invalid_arg ("Unknown PARSEFF_STREAM_CASE: " ^ name)
