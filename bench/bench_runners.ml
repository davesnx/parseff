open Parseff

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

let record = "field1,field2,field3,field4\n"
let repeat n s = String.concat "" (List.init n (fun _ -> s))
let get = function Ok v -> v | Error e -> failwith (render_error e)
let request = get (parse head Http.request_head)

let measure name runner input chunk values iterations expected run =
  if run () <> expected then failwith (name ^ "/" ^ runner ^ ": wrong result");
  let batch n =
    for _ = 1 to n do
      let _ = Sys.opaque_identity (run ()) in
      ()
    done
  in
  let count = float_of_int (values * iterations) in
  let sample _ =
    let minor, promoted, major = Gc.counters () in
    let start = Sys.time () in
    batch iterations;
    let elapsed = Sys.time () -. start in
    let minor', promoted', major' = Gc.counters () in
    let words = (minor' -. minor) /. count in
    let direct = (major' -. major -. (promoted' -. promoted)) /. count in
    ( elapsed *. 1e9 /. count,
      (words +. direct) *. float_of_int (Sys.word_size / 8),
      words
    )
  in
  Gc.full_major ();
  batch (max 1 (iterations / 5));
  let samples = Array.init 5 sample in
  let sorted f =
    let a = Array.map f samples in
    Array.sort Float.compare a;
    a
  in
  let ns = sorted (fun (t, _, _) -> t) in
  let allocated = sorted (fun (_, a, _) -> a) in
  let minor = sorted (fun (_, _, m) -> m) in
  let bytes = String.length input in
  let mb_s = float_of_int bytes *. 1000. /. (ns.(2) *. float_of_int values) in
  Printf.printf "%s,%s,%d,%d,%d,%d,5,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f\n%!" name
    runner bytes chunk values iterations ns.(2) ns.(0) ns.(4) allocated.(2)
    minor.(2) mb_s

let split input size =
  let len = String.length input in
  Array.init
    ((len + size - 1) / size)
    (fun i ->
      let off = i * size in
      String.sub input off (min size (len - off))
    )

let reader chunks =
  let i = ref 0 in
  fun () ->
    if !i = Array.length chunks then
      None
    else begin
      let chunk = chunks.(!i) in
      incr i;
      Some chunk
    end

let pull chunks = Source.of_chunks (reader chunks)

let push chunks parser =
  let t = Push.parse parser in
  let rec feed i =
    if i = Array.length chunks then
      get (Push.finish t)
    else
      match Push.feed t chunks.(i) with
      | Await ->
          feed (i + 1)
      | Done result ->
          if i + 1 <> Array.length chunks then failwith "unfed chunks";
          get result
  in
  feed 0

let push_each chunks parser visit =
  let count = ref 0 in
  let on_value v =
    visit v;
    incr count;
    `Continue
  in
  let feed, _ = Push.parse_each ~on_value parser in
  let next = reader chunks in
  let rec loop () =
    match feed (next ()) with
    | Await ->
        loop ()
    | Ended ->
        !count
    | Error e ->
        failwith (render_error e)
    | Stopped _ ->
        failwith "unexpected stop"
  in
  loop ()

let http () =
  let len = String.length head in
  if len <> 454 || List.length request.headers <> 10 then
    failwith "HTTP fixture";
  let bench runner size n = measure "http" runner head size 1 n in
  let source make =
    let parse src =
      get (Source.parse ~consume:`Partial src Http.request_head)
    in
    let src = make () in
    if parse src <> request || Source.offset src <> len then
      failwith "partial HTTP parse";
    fun () -> parse (make ())
  in
  bench "parse" len 5000 request (fun () ->
      get (parse ~consume:`Partial head Http.request_head)
  );
  bench "of_string" len 5000 request (source (fun () -> Source.of_string head));
  let buf = Bigstringaf.of_string ~off:0 ~len head in
  let bigstring size slices =
    bench "of_bigstring_chunks" size 5000 request
      (source (fun () -> Source.of_bigstring_chunks (reader slices)))
  in
  bigstring len [| (buf, 0, len) |];
  List.iter
    (fun size -> bigstring size [| (buf, 0, size); (buf, size, len - size) |])
    [ len / 2; len - 1 ];
  bench "of_function" 4096 5000 request
    (source (fun () ->
         let pos = ref 0 in
         Source.of_function ~initial_buffer_size:4096 (fun buf off n ->
             let n = min n (len - !pos) in
             Bytes.blit_string head !pos buf off n;
             pos := !pos + n;
             n
         )
     )
    );
  List.iter
    (fun size ->
      let chunks = split head size in
      let n =
        if size = 1 then
          300
        else
          5000
      in
      bench "pull" size n request (source (fun () -> pull chunks));
      bench "push" size n (request, "") (fun () -> push chunks Http.request_head)
    )
    [ 1; 64; len ]

let operators () =
  let levels =
    [
      [ "||" ];
      [ "&&" ];
      [ "|" ];
      [ "^" ];
      [ "&" ];
      [ "=="; "!=" ];
      [ "<="; ">="; "<"; ">" ];
      [ "<<"; ">>" ];
      [ "+"; "-" ];
      [ "*"; "/"; "%" ];
    ]
  in
  let after () a b = ((a * 31) + b) land 0xffff in
  let longhand token =
    infix_left (fun () ->
        literal token;
        after ()
    )
  in
  let count = 1024 in
  let input = repeat count "1+" ^ "1" in
  let expected = List.fold_left (after ()) 1 (List.init count (fun _ -> 1)) in
  List.iter
    (fun (name, operator) ->
      let table = List.map (List.map operator) levels in
      measure name "parse" input (String.length input) count 100 expected
        (fun () ->
          get (parse input (fun () -> expression ~operand:integer table))
      )
    )
    [
      ("operators_longhand", longhand);
      ("operators_token", fun token -> infix_left ~token after);
    ]

let full parser () =
  let v = parser () in
  end_of_input ();
  v

let records () =
  let count = 4096 in
  let input = repeat count record in
  let len = String.length input in
  let one () = literal record in
  let loop () =
    for _ = 1 to count do
      one ()
    done;
    position () / String.length record
  in
  let iter () =
    let n = ref 0 in
    Iter.many one (fun () -> incr n);
    !n
  in
  let controls = [ ("loop", loop); ("iter", iter) ] in
  List.iter
    (fun (name, parser) ->
      measure name "parse" input len count 50 count (fun () ->
          get (parse input parser)
      )
    )
    controls;
  List.iter
    (fun size ->
      let chunks = split input size in
      let n =
        if size = 1 then
          1
        else
          30
      in
      let bench name runner = measure name runner input size count n in
      List.iter
        (fun (name, parser) ->
          bench name "pull" count (fun () ->
              get (Source.parse (pull chunks) parser)
          );
          let parser = full parser in
          bench name "push" (count, "") (fun () -> push chunks parser)
        )
        controls;
      bench "each" "pull" count (fun () ->
          Source.parse_each (pull chunks) one
          |> Seq.fold_left
               (fun n result ->
                 get result;
                 n + 1
               )
               0
      );
      bench "each" "push" count (fun () -> push_each chunks one Fun.id)
    )
    [ 1; 64; 4096; len ]

type custom_error += Bad_line

let diagnostics count =
  let input =
    String.concat "" (List.init count (Printf.sprintf "name%04d = 1\n"))
  in
  let collected = Diagnostics.create () in
  let line () =
    warn Bad_line;
    skip_while (fun c -> c <> '\n');
    literal "\n"
  in
  get
    (parse ~diagnostics:collected input (fun () ->
         for _ = 1 to count do
           line ()
         done
     )
    );
  let errors = Diagnostics.to_list collected in
  if List.length errors <> count then failwith "diagnostics";
  measure
    (Printf.sprintf "render_%d" count)
    "source" input (String.length input) count
    (max 1 (10000 / count))
    ()
    (fun () ->
      List.iter
        (fun e ->
          let _ = Sys.opaque_identity (render_error ~source:input e) in
          ()
        )
        errors
    )

let bulk name input =
  let len = String.length input in
  let take () =
    let n = ref 0 in
    Iter.take len (fun piece -> n := !n + Slice.length piece);
    !n
  in
  let all = full take in
  let size = 4096 in
  let buf = Bigstringaf.of_string ~off:0 ~len input in
  let slices =
    Array.init
      ((len + size - 1) / size)
      (fun i ->
        let off = i * size in
        (buf, off, min size (len - off))
      )
  in
  measure name "of_bigstring_chunks" input size 1 20 len (fun () ->
      get (Source.parse (Source.of_bigstring_chunks (reader slices)) take)
  );
  List.iter
    (fun size ->
      let chunks = split input size in
      let iterations = match size with 1 -> 1 | 64 -> 4 | _ -> 20 in
      let bench runner = measure name runner input size 1 iterations in
      bench "pull" len (fun () -> get (Source.parse (pull chunks) take));
      bench "push" (len, "") (fun () -> push chunks all)
    )
    [ 1; 64; 4096; 65536; len ]

let keywords count =
  let names = List.init count (Printf.sprintf "kw%04d") in
  let parsers = List.map (fun name () -> keyword name) names in
  let input = String.concat " " names ^ " " in
  let words = 400 / count in
  let input = repeat words input in
  let values = words * count in
  let parser () =
    for _ = 1 to values do
      one_of parsers;
      skip_whitespace ()
    done
  in
  measure
    (Printf.sprintf "keywords_%d" count)
    "parse" input (String.length input) values
    (max 1 (2000 / count))
    ()
    (fun () -> get (parse input parser))

let pipeline count =
  let input = repeat count head in
  let len = String.length input in
  let chunks = [| input |] in
  let rec leftovers check n rest =
    if rest = "" then
      n
    else
      let value, suffix =
        match Push.feed (Push.parse Http.request_head) rest with
        | Done result ->
            get result
        | Await ->
            failwith "incomplete pipeline head"
      in
      if check then begin
        let off = (n + 1) * String.length head in
        if value <> request || suffix <> String.sub input off (len - off) then
          failwith "pipeline leftover"
      end;
      leftovers check (n + 1) suffix
  in
  let check v = if v <> request then failwith "pipeline request" in
  if
    leftovers true 0 input <> count
    || push_each chunks Http.request_head check <> count
  then
    failwith "pipeline count";
  let bench runner n = measure "pipeline" runner input len count n count in
  bench "leftovers"
    (max 1 (32768 / (count * count)))
    (fun () -> leftovers false 0 input);
  bench "each" (4096 / count) (fun () ->
      push_each chunks Http.request_head (fun _ -> ())
  )

let () =
  let after_domain = ref false in
  Arg.parse
    [
      ( "--after-domain",
        Arg.Set after_domain,
        "Measure one worker after a second domain has parsed and exited"
      );
    ]
    (fun arg -> raise (Arg.Bad ("unexpected argument: " ^ arg)))
    "bench_runners [--after-domain]";
  if !after_domain then begin
    let other = Domain.spawn (fun () -> get (parse head Http.request_head)) in
    if Domain.join other <> request then
      failwith "HTTP request on second domain"
  end;
  print_endline
    "case,runner,input_bytes,chunk_bytes,values_per_iteration,iterations,samples,median_ns_per_value,min_ns_per_value,max_ns_per_value,allocated_bytes_per_value,minor_words_per_value,MB_per_s";
  http ();
  operators ();
  records ();
  List.iter keywords [ 20; 60; 100; 200; 400 ];
  List.iter pipeline [ 8; 128; 512 ];
  List.iter diagnostics [ 1; 100; 1000 ];
  bulk "bulk" (repeat 32768 record);
  bulk "ascii_lines" (repeat 32768 (String.make 31 'a' ^ "\n"));
  bulk "ascii_long" (String.make (1 lsl 20) 'a');
  bulk "mixed_lines" (repeat 32768 (repeat 3 "abcé世" ^ "abé世\n"));
  bulk "mixed_long" (repeat 131072 "abcé世")
