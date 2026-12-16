open Benchmark

let request_head =
  "GET /api/v1/users/12345/profile?fields=name,email&lang=en HTTP/1.1\r\n\
   Host: www.example.com\r\n\
   User-Agent: Mozilla/5.0 (X11; Linux x86_64; rv:128.0) Gecko/20100101 \
   Firefox/128.0\r\n\
   Accept: text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8\r\n\
   Accept-Language: en-US,en;q=0.5\r\n\
   Accept-Encoding: gzip, deflate, br\r\n\
   Connection: keep-alive\r\n\
   Cookie: session=abcdef0123456789; theme=dark\r\n\
   Cache-Control: max-age=0\r\n\
   \r\n"

let large_head =
  let b = Buffer.create 2900 in
  Buffer.add_string b "GET /index.html HTTP/1.1\r\nHost: www.example.com\r\n";
  let i = ref 0 in
  while Buffer.length b < 2820 do
    incr i;
    Buffer.add_string b
      (Printf.sprintf "X-Bench-%02d: value-%02d-abcdefghij\r\n" !i !i)
  done;
  Buffer.add_string b "\r\n";
  Buffer.contents b

let cookie = "session=" ^ String.make 2500 'a'
let cookie_head =
  "GET / HTTP/1.1\r\nHost: example.com\r\nCookie: " ^ cookie ^ "\r\n\r\n"
let chunk_line = "0001a2b;name=\"a \\\"q\\\"\";x=1\r\n"
let small_chunk_line = "1\r\n"

let halves s =
  let n = String.length s / 2 in
  [ String.sub s 0 n; String.sub s n (String.length s - n) ]

module Parseff_http = struct
  let parse input =
    match Parseff.parse ~consume:`Partial input Http.request_head with
    | Ok head ->
        Some head
    | Error _ ->
        None

  let parse_chunks chunks =
    let rest = ref chunks in
    let next () =
      match !rest with
      | [] ->
          None
      | c :: t ->
          rest := t;
          Some c
    in
    match
      Parseff.Source.parse ~consume:`Partial
        (Parseff.Source.of_chunks next)
        Http.request_head
    with
    | Ok head ->
        Some head
    | Error _ ->
        None

  let chunk_size input =
    match Parseff.parse ~consume:`Partial input Http.chunk_line with
    | Ok n ->
        Some n
    | Error _ ->
        None
end

module Angstrom_http = struct
  open Angstrom

  let at_most n p =
    p >>= fun s ->
    if String.length s > n then
      fail "limit exceeded"
    else
      return s

  let crlf = string "\r\n"
  let digit = satisfy Http.is_digit >>| fun c -> Char.code c - 48

  let version =
    string "HTTP/"
    *> lift2 (fun major minor -> (major, minor)) digit (char '.' *> digit)

  let field =
    lift2
      (fun name value -> (name, Http.trim_ows value))
      (at_most Http.max_name (take_while1 Http.is_tchar)
      <* char ':' <* skip_while Http.is_ows
      )
      (at_most Http.max_value (take_while Http.is_field_char) <* crlf)

  let headers =
    many field <* crlf >>= fun fields ->
    if List.length fields > Http.max_headers then
      fail "limit exceeded"
    else
      return fields

  let request_head =
    lift4
      (fun meth target version headers ->
        { Http.meth; target; version; headers }
      )
      (take_while1 Http.is_tchar <* char ' ')
      (at_most Http.max_target (take_while1 Http.is_target_char) <* char ' ')
      (version <* crlf) headers

  let parse input =
    parse_string ~consume:Prefix request_head input |> Result.to_option
end

let () =
  match (Parseff_http.parse request_head, Angstrom_http.parse request_head) with
  | Some a, Some b when a = b && List.length a.headers = 8 ->
      ()
  | _ ->
      failwith "the two parsers do not agree on the request head"

let request_halves = halves request_head
let large_halves = halves large_head
let cookie_halves = halves cookie_head

let () =
  let one = Parseff_http.parse large_head in
  let with_cookie = Parseff_http.parse cookie_head in
  if
    one = None
    || Parseff_http.parse_chunks large_halves <> one
    || Option.map
         (fun (h : Http.request) -> List.assoc "Cookie" h.headers)
         with_cookie
       <> Some cookie
    || Parseff_http.parse_chunks cookie_halves <> with_cookie
    || Parseff_http.parse_chunks request_halves
       <> Parseff_http.parse request_head
    || Parseff_http.chunk_size chunk_line <> Some 0x1a2b
    || Parseff_http.chunk_size small_chunk_line <> Some 1
  then
    failwith "the streaming and string parses do not agree"

let iterations = 1_000_000L

let cases =
  [
    Bench_case.make ~name:"Parseff" ~iterations (fun () ->
        ignore (Parseff_http.parse request_head)
    );
    Bench_case.make ~name:"Angstrom" ~iterations (fun () ->
        ignore (Angstrom_http.parse request_head)
    );
  ]

let large_iterations = 200_000L

let head_cases =
  [
    Bench_case.make ~name:"Parseff 2 reads" ~iterations (fun () ->
        ignore (Parseff_http.parse_chunks request_halves)
    );
    Bench_case.make ~name:"Parseff large" ~iterations:large_iterations
      (fun () -> ignore (Parseff_http.parse large_head)
    );
    Bench_case.make ~name:"Parseff large 2 reads" ~iterations:large_iterations
      (fun () -> ignore (Parseff_http.parse_chunks large_halves)
    );
    Bench_case.make ~name:"Parseff cookie" ~iterations (fun () ->
        let _ = Parseff_http.parse cookie_head in
        ()
    );
    Bench_case.make ~name:"Parseff cookie 2 reads" ~iterations (fun () ->
        let _ = Parseff_http.parse_chunks cookie_halves in
        ()
    );
    Bench_case.make ~name:"Parseff small chunk line" ~iterations:4_000_000L
      (fun () ->
        let _ = Parseff_http.chunk_size small_chunk_line in
        ()
    );
    Bench_case.make ~name:"Parseff chunk line" ~iterations:2_000_000L (fun () ->
        ignore (Parseff_http.chunk_size chunk_line)
    );
  ]

let run_only name =
  match
    List.find_opt (fun c -> Bench_case.name c = name) (cases @ head_cases)
  with
  | Some case ->
      Bench_case.run_iterations case
  | None ->
      invalid_arg ("bench_http: no case named " ^ name)

let () =
  match Sys.argv with
  | [| _; name |] ->
      run_only name
  | _ ->
      for _ = 1 to 1000 do
        List.iter Bench_case.run (cases @ head_cases)
      done;
      Bench_style.print_banner "HTTP/1.1 Request Head: Parseff vs Angstrom";
      Bench_style.print_label_value "Input"
        (Printf.sprintf "%d bytes, 8 headers" (String.length request_head));
      print_newline ();
      let results =
        latencyN ~repeat:3 iterations (List.map Bench_case.to_benchmark cases)
      in
      print_newline ();
      tabulate results;
      print_newline ();
      Bench_style.print_label_value "Heads"
        (Printf.sprintf
           "%d bytes in 2 reads; %d bytes, %d headers, and a %d-byte cookie \
            value in separate heads in 1 and 2 reads; chunk-size lines with \
            and without extensions"
           (String.length request_head)
           (String.length large_head)
           ( match Parseff_http.parse large_head with
           | Some h ->
               List.length h.headers
           | None ->
               0
           )
           (String.length cookie)
        );
      print_newline ();
      let head_results =
        List.concat_map
          (fun case ->
            latencyN ~repeat:3
              (Bench_case.iterations case)
              [ Bench_case.to_benchmark case ]
          )
          head_cases
      in
      print_newline ();
      tabulate head_results;
      print_newline ();
      let section =
        Bench_report.print_gc_quick ~title:"GC Quick Stats (single batch)" cases
      in
      Bench_report.write_gc_quick_artifacts ~artifact_name:"bench_http"
        ~bench_name:"HTTP/1.1 Request Head: Parseff vs Angstrom"
        [
          { section with title = "HTTP/1.1 Request Head: Parseff vs Angstrom" };
        ];
      Bench_style.print_notice "Note"
        "Run bench_http.exe with a case name, for example bench_http.exe \
         Parseff or bench_http.exe \"Parseff large 2 reads\", to run one case \
         alone, for example under perf stat."
