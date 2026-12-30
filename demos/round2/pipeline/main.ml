open Parseff

type request = {
  meth : string;
  target : string;
  headers : (string * string) list;
  body : string;
}

let is_tchar = function
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_'
  | '`' | '|' | '~' | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' ->
      true
  | _ -> false

let crlf () = literal "\r\n"
let is_value c = c = '\t' || (c >= ' ' && c <> '\127')

let header () =
  let name = take_while ~at_least:1 ~label:"header name" is_tchar in
  let _ = char ':' in
  skip_while (fun c -> c = ' ' || c = '\t');
  let value = take_while is_value in
  crlf ();
  (String.lowercase_ascii name, String.trim value)

let content_length headers =
  match List.assoc_opt "content-length" headers with
  | None -> 0
  | Some v -> (
      match int_of_string_opt v with
      | Some n when n >= 0 -> n
      | _ -> fail "invalid Content-Length")

let request () =
  let meth = take_while ~at_least:1 ~label:"method" is_tchar in
  let _ = char ' ' in
  let target = take_while ~at_least:1 ~label:"request target" (fun c -> c > ' ' && c <> '\127') in
  let _ = char ' ' in
  literal "HTTP/1.1";
  crlf ();
  let headers = many ~at_most:100 header in
  crlf ();
  let body = take (content_length headers) in
  { meth; target; headers; body }

let req ?(headers = []) ?(body = "") meth target =
  let headers =
    if body = "" then headers
    else headers @ [ ("Content-Length", string_of_int (String.length body)) ]
  in
  Printf.sprintf "%s %s HTTP/1.1\r\n%s\r\n%s" meth target
    (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers))
    body

let wire =
  String.concat ""
    [
      req "GET" "/a" ~headers:[ ("Host", "x") ];
      req "POST" "/b" ~headers:[ ("Host", "x") ] ~body:"{\"k\":1}";
      "PUT /c HTTP/1.1\r\nHost x\r\n\r\n";
      req "POST" "/d" ~body:"line1\r\n\r\nline3";
      req "GET" "/e";
    ]

let chunked n s =
  let pos = ref 0 in
  Source.of_chunks (fun () ->
      if !pos >= String.length s then None
      else begin
        let k = min n (String.length s - !pos) in
        let c = String.sub s !pos k in
        pos := !pos + k;
        Some c
      end)

let at_eof src =
  match Source.parse ~consume:`Partial src peek_char with
  | Ok None -> true
  | _ -> false

let resync src =
  Source.parse ~consume:`Partial src (fun () ->
      skip_until "\r\n\r\n";
      literal "\r\n\r\n";
      position ())

let serve chunk =
  let src = chunked chunk wire in
  let base = ref 0 in
  let log = ref [] in
  let rec loop () =
    if at_eof src then ()
    else
      match Source.parse ~consume:`Partial src (fun () ->
          let r = request () in
          (r, position ())) with
      | Ok (r, used) ->
          base := !base + used;
          log := Printf.sprintf "%s %s body=%S" r.meth r.target r.body :: !log;
          loop ()
      | Error e ->
          log :=
            Printf.sprintf "error at wire offset %d: %s" (!base + e.range.start)
              (error_message e)
            :: !log;
          if chunk = 4096 then print_endline (render_error ~name:"wire" e);
          base := !base + e.range.start;
          (match resync src with
          | Ok skipped -> base := !base + skipped
          | Error e -> failwith (error_message e));
          loop ()
  in
  loop ();
  if !base <> String.length wire then
    Printf.printf "chunk %d: offsets sum to %d, wire is %d bytes\n" chunk !base
      (String.length wire);
  List.rev !log

let of_string_trap () =
  let src = Source.of_string wire in
  let targets =
    List.init 3 (fun _ ->
        match Source.parse ~consume:`Partial src request with
        | Ok r -> r.target
        | Error _ -> "error")
  in
  Printf.printf "Source.of_string, 3 parses: %s\n" (String.concat " " targets)

let () =
  of_string_trap ();
  let reference = serve 4096 in
  List.iter print_endline reference;
  let bad_at = String.length (req "GET" "/a" ~headers:[ ("Host", "x") ])
    + String.length (req "POST" "/b" ~headers:[ ("Host", "x") ] ~body:"{\"k\":1}")
  in
  Printf.printf "bad request starts at wire offset %d\n" bad_at;
  assert (List.nth reference 2 = Printf.sprintf "error at wire offset %d: expected ':', found ' '" (bad_at + 21));
  assert (List.nth reference 4 = "GET /e body=\"\"");
  List.iter
    (fun n ->
      let got = serve n in
      if got <> reference then begin
        Printf.printf "chunk %d differs:\n" n;
        List.iter print_endline got;
        exit 1
      end)
    [ 1; 2; 7; 64 ];
  assert (List.length reference = 5);
  print_endline "pipeline: ok in chunk sizes 1, 2, 7, 64, 4096"
