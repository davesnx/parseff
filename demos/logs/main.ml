[@@@alert "-unstable"]

type level = Debug | Info | Warn | Error

type record = {
  ts : string;
  level : level;
  service : string;
  latency_ms : int;
  msg_len : int;
}

let is_digit c = c >= '0' && c <= '9'
let is_service c = (c >= 'a' && c <= 'z') || c = '-'

let level () =
  Parseff.one_of
    [
      (fun () -> Parseff.literal "DEBUG"; Debug);
      (fun () -> Parseff.literal "INFO"; Info);
      (fun () -> Parseff.literal "WARN"; Warn);
      (fun () -> Parseff.literal "ERROR"; Error);
    ]

let record () =
  let ts = Parseff.take 20 in
  let _ = Parseff.char ' ' in
  let level = level () in
  let _ = Parseff.char ' ' in
  let service = Parseff.take_while ~at_least:1 ~label:"service" is_service in
  Parseff.literal " latency=";
  let latency_ms = Parseff.integer () in
  Parseff.literal "ms ";
  let msg_len = String.length (Parseff.take_until "\n") in
  let _ = Parseff.char '\n' in
  { ts; level; service; latency_ms; msg_len }

let counts = Array.make 4 0
let total_latency = ref 0
let bytes = ref 0

let add r =
  let i = match r.level with Debug -> 0 | Info -> 1 | Warn -> 2 | Error -> 3 in
  counts.(i) <- counts.(i) + 1;
  total_latency := !total_latency + r.latency_ms;
  bytes := !bytes + r.msg_len + String.length r.ts + String.length r.service

let generate path n =
  let oc = open_out_bin path in
  let levels = [| "DEBUG"; "INFO"; "WARN"; "ERROR" |] in
  let services = [| "api"; "auth-svc"; "billing"; "search-index" |] in
  for i = 0 to n - 1 do
    Printf.fprintf oc
      "2026-11-22T10:%02d:%02dZ %s %s latency=%dms request %d finished with \
       some text to make the line longer\n"
      (i / 60 mod 60) (i mod 60)
      levels.(i mod 4)
      services.(i * 7 mod 4)
      (i mod 997) i
  done;
  close_out oc

let mode_each path =
  let ic = open_in_bin path in
  let src = Parseff.Source.of_channel ~buf_size:65536 ic in
  let n = ref 0 in
  Seq.iter
    (function
      | Ok r -> incr n; add r
      | Error e ->
          prerr_endline (Parseff.render_error ~name:path e);
          exit 1)
    (Parseff.Source.parse_each src record);
  close_in ic;
  !n

let mode_iter path =
  let ic = open_in_bin path in
  let src = Parseff.Source.of_channel ~buf_size:65536 ic in
  let n = ref 0 in
  let r =
    Parseff.Source.parse src (fun () ->
        Parseff.many_iter record (fun r -> incr n; add r))
  in
  close_in ic;
  (match r with
  | Ok () -> ()
  | Error e ->
      prerr_endline (Parseff.render_error ~name:path e);
      exit 1);
  !n

let mode_many path =
  let ic = open_in_bin path in
  let src = Parseff.Source.of_channel ~buf_size:65536 ic in
  let r = Parseff.Source.parse src (fun () -> Parseff.many record) in
  close_in ic;
  match r with
  | Ok rs -> List.iter add rs; List.length rs
  | Error e ->
      prerr_endline (Parseff.render_error ~name:path e);
      exit 1

let () =
  match Sys.argv with
  | [| _; "gen"; path; n |] -> generate path (int_of_string n)
  | [| _; mode; path; expected |] ->
      let t0 = Unix.gettimeofday () in
      let n =
        match mode with
        | "each" -> mode_each path
        | "iter" -> mode_iter path
        | "many" -> mode_many path
        | _ -> failwith "mode"
      in
      let dt = Unix.gettimeofday () -. t0 in
      let size = (Unix.stat path).st_size in
      assert (n = int_of_string expected);
      assert (Array.fold_left ( + ) 0 counts = n);
      let top_heap_mb =
        float ((Gc.quick_stat ()).top_heap_words * (Sys.word_size / 8)) /. 1e6
      in
      Printf.printf
        "%s: %d records, %.1f MB in %.2fs (%.0f MB/s), top heap %.1f MB, levels %d/%d/%d/%d\n"
        mode n (float size /. 1e6) dt (float size /. 1e6 /. dt) top_heap_mb
        counts.(0) counts.(1) counts.(2) counts.(3)
  | _ -> prerr_endline "usage: main (gen PATH N | each|iter|many PATH N)"
