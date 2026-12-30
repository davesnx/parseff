let input =
  let b = Buffer.create (1 lsl 20) in
  for i = 0 to 60_000 do Buffer.add_string b (Printf.sprintf "station%d;%d.%d\n" (i mod 97) (i mod 50) (i mod 10)) done;
  Buffer.contents b
let p () =
  let n = ref 0 in
  for _ = 0 to 60_000 do
    let _ = Parseff.take_while (fun c -> c <> ';') in
    let _ = Parseff.char ';' in
    let _ = Parseff.take_while (fun c -> c <> '\n') in
    let _ = Parseff.char '\n' in
    incr n
  done; !n
let work reps = for _ = 1 to reps do ignore (Parseff.parse input p) done
let () =
  let d = int_of_string Sys.argv.(1) and reps = 20 in
  let t = Unix.gettimeofday () and c = Unix.times () in
  let ds = List.init (d-1) (fun _ -> Domain.spawn (fun () -> work reps)) in
  work reps; List.iter Domain.join ds;
  let c' = Unix.times () in
  Printf.printf "domains=%d wall=%.3fs cpu=%.2fs cpu/domain=%.3fs\n" d (Unix.gettimeofday () -. t) (c'.tms_utime -. c.tms_utime) ((c'.tms_utime -. c.tms_utime) /. float d)
