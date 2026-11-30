(* Checks of [Tokens] that the expression grammar does not reach: a
   rewind over more tokens than the glue keeps, and the backtrack window.

   [stream_probe.exe SCENARIO CHUNK INPUT] parses [INPUT] in chunks of [CHUNK]
   bytes with [Source.parse], and prints the result and how many times the
   glue started the lexer. *)

open Parseff

let starts = ref 0

let glue () =
  Tokens.create ~show:Lexer.show ~eof:Lexer.Eof (fun start ->
      incr starts;
      Lexer.at start
  )

let number t =
  Tokens.select t "a number" (function
    | Lexer.Number n ->
        Some (Printf.sprintf "%g" n)
    | _ ->
        None
  )

let name t =
  Tokens.select t "a name" (function Lexer.Ident s -> Some s | _ -> None)

let rec numbers t acc =
  match optional (fun () -> number t) with
  | Some n ->
      numbers t (n :: acc)
  | None ->
      List.rev acc

(* [let NAME = NUMBER* in NAME], else [let NAME = NUMBER*]. The first branch
   reads every number before it fails, so the second starts over at [let],
   which the glue no longer holds. *)
let rewind t () =
  or_
    (fun () ->
      Tokens.eat t Lexer.Let;
      let x = name t in
      Tokens.eat t Lexer.Equal;
      let ns = numbers t [] in
      Tokens.eat t Lexer.In;
      let y = name t in
      Printf.sprintf "%s = [%s] in %s" x (String.concat " " ns) y
    )
    (fun () ->
      Tokens.eat t Lexer.Let;
      let x = name t in
      Tokens.eat t Lexer.Equal;
      let ns = numbers t [] in
      Tokens.eat t Lexer.Eof;
      Printf.sprintf "%s = [%s]" x (String.concat " " ns)
    )

(* The same, with [commit] after [let]: the second branch is never tried, and
   the input before the position can be dropped. *)
let committed t () =
  or_
    (fun () ->
      Tokens.eat t Lexer.Let;
      commit ();
      let x = name t in
      Tokens.eat t Lexer.Equal;
      let ns = numbers t [] in
      Tokens.eat t Lexer.In;
      let y = name t in
      Printf.sprintf "%s = [%s] in %s" x (String.concat " " ns) y
    )
    (fun () -> "second branch")

(* Numbers to the end. *)
let flat t () =
  let ns = numbers t [] in
  Tokens.eat t Lexer.Eof;
  String.concat " " ns

let chunks n input =
  let len = String.length input in
  List.init
    ((len + n - 1) / n)
    (fun i -> String.sub input (i * n) (min n (len - (i * n))))

let () =
  match Sys.argv with
  | [| _; scenario; chunk; input |] ->
      let p, backtrack_window =
        match scenario with
        | "rewind" ->
            (rewind, None)
        | "committed" ->
            (committed, None)
        | "window" ->
            (flat, Some 8)
        | _ ->
            prerr_endline "unknown scenario";
            exit 2
      in
      let source =
        Source.of_seq (List.to_seq (chunks (max 1 (int_of_string chunk)) input))
      in
      ( match Source.parse ?backtrack_window source (p (glue ())) with
      | Ok s ->
          print_endline s
      | Error e ->
          print_endline (render_error e)
      );
      Printf.printf "lexer starts: %d\n" !starts
  | _ ->
      prerr_endline "usage: stream_probe.exe SCENARIO CHUNK INPUT";
      exit 2
