open Parseff

let chunks n s =
  let i = ref 0 in
  Source.of_chunks (fun () ->
      if !i >= String.length s then None
      else begin
        let k = min n (String.length s - !i) in
        let c = String.sub s !i k in
        i := !i + k;
        Some c
      end)

let line () =
  let start = position () in
  ignore (take_while ~at_least:1 ~label:"name" (fun c -> c >= 'a' && c <= 'z'));
  skip_while (fun c -> c = ' ');
  ignore (consume ":=");
  skip_while (fun c -> c <> '\n');
  fail ~from:start ~upto:(start + 4) "this name is reserved"

let () =
  let input = "x := 1\nelse := some long value here\n" in
  List.iter
    (fun (label, source) ->
      let r =
        parse_source ~consume:`Partial source (fun () ->
            ignore (consume "x := 1\n");
            line ())
      in
      match r with
      | Ok () -> ()
      | Error e ->
          Printf.printf "%s: location %s\n%s\n\n" label
            (match e.location with Some l -> Printf.sprintf "%d:%d" l.line l.col | None -> "None")
            (render_error ~name:"input" e))
    [ ("one read", Source.of_string input); ("3-byte reads", chunks 3 input) ]
