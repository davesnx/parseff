type request = {
  meth : string;
  target : string;
  version : string;
  headers : (string * string) list;
}

let is_tchar = function
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_'
  | '`' | '|' | '~' | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' ->
      true
  | _ -> false

let is_ows c = c = ' ' || c = '\t'
let is_value c = c = '\t' || (c >= ' ' && c <> '\127')
let crlf () = Parseff.literal "\r\n"

let header () =
  let name = Parseff.take_while ~at_least:1 ~label:"header name" is_tchar in
  let _ = Parseff.char ':' in
  Parseff.skip_while is_ows;
  let value = Parseff.take_while ~at_most:8190 is_value in
  crlf ();
  (name, String.trim value)

let request_head () =
  let meth = Parseff.take_while ~at_least:1 ~label:"method" is_tchar in
  let _ = Parseff.char ' ' in
  let target =
    Parseff.take_while ~at_least:1 ~label:"request target" (fun c ->
        c > ' ' && c <> '\127')
  in
  let _ = Parseff.char ' ' in
  Parseff.literal "HTTP/";
  let version = Parseff.recognize (fun () ->
      let _ = Parseff.digit () in
      let _ = Parseff.char '.' in
      Parseff.digit ()) in
  crlf ();
  let headers =
    Parseff.context "header section" (fun () ->
        let hs = Parseff.many ~at_most:100 header in
        crlf ();
        hs)
  in
  { meth; target; version; headers }

let chunks_of n s =
  List.init ((String.length s + n - 1) / n) (fun i ->
      String.sub s (i * n) (min n (String.length s - (i * n))))

let body_after_head n input =
  let pending = ref (chunks_of n input) in
  let src =
    Parseff.Source.of_chunks (fun () ->
        match !pending with
        | [] -> None
        | c :: rest ->
            pending := rest;
            Some c)
  in
  let _ = Parseff.Source.parse ~consume:`Partial src request_head in
  Parseff.Source.parse src (fun () -> Parseff.take_while (fun _ -> true))

let via_source n input =
  let pending = ref (chunks_of n input) in
  let src =
    Parseff.Source.of_chunks (fun () ->
        match !pending with
        | [] -> None
        | c :: rest ->
            pending := rest;
            Some c)
  in
  Parseff.Source.parse ~consume:`Partial src request_head

let via_push n input =
  let rec go t = function
    | [] -> Parseff.Push.finish t
    | c :: rest -> (
        match Parseff.Push.feed t c with
        | Parseff.Push.Await -> go t rest
        | Parseff.Push.Done r ->
            Result.map (fun (v, left) -> (v, left ^ String.concat "" rest)) r)
  in
  go (Parseff.Push.parse request_head) (chunks_of n input)

let good =
  "GET /index.html?q=1 HTTP/1.1\r\n\
   Host: example.com\r\n\
   User-Agent: demo/1.0\r\n\
   Accept: */*  \r\n\
   \r\n\
   BODY"

let bad = "GET / HTTP/1.1\r\nHost: example.com\r\nBad Header: x\r\n\r\n"

let () =
  let expected =
    {
      meth = "GET";
      target = "/index.html?q=1";
      version = "1.1";
      headers =
        [ ("Host", "example.com"); ("User-Agent", "demo/1.0"); ("Accept", "*/*") ];
    }
  in
  List.iter
    (fun n ->
      (match via_source n good with
      | Ok r -> assert (r = expected)
      | Error e -> failwith (Parseff.render_error ~name:"source" e));
      match via_push n good with
      | Ok (r, leftover) ->
          assert (r = expected);
          assert (leftover = "BODY")
      | Error e -> failwith (Parseff.render_error ~name:"push" e))
    [ 1; 3; 7; 64 ];
  (match via_source 5 good with
  | Ok r -> Printf.printf "%s %s HTTP/%s, %d headers\n" r.meth r.target r.version (List.length r.headers)
  | Error _ -> ());
  List.iter
    (fun n ->
      match body_after_head n good with
      | Ok b -> Printf.printf "Source body after head, chunk %d: %S\n" n b
      | Error e -> print_endline (Parseff.render_error e))
    [ 1; 7; 64 ];
  print_endline "good head: ok in chunk sizes 1, 3, 7, 64 (Source and Push)";
  let bad_offset = 16 + 19 + 3 in
  List.iter
    (fun n ->
      let report label = function
        | Ok _ -> Printf.printf "%s n=%d: UNEXPECTED Ok\n" label n
        | Error (e : Parseff.error) ->
            assert (e.range.start = bad_offset);
            Printf.printf "%s n=%d: range=%d-%d\n%s\n" label n
              e.range.start e.range.stop
              (Parseff.render_error ~name:label e)
      in
      report "source" (via_source n bad);
      report "push" (Result.map fst (via_push n bad)))
    [ 3; 64 ];
  match Parseff.parse ~consume:`Partial bad request_head with
  | Ok _ -> print_endline "string: UNEXPECTED Ok"
  | Error e ->
      Printf.printf "string: range=%d-%d\n%s\n" e.range.start e.range.stop
        (Parseff.render_error ~name:"string" e)
