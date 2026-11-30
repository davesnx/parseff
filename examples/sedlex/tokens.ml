(* Glue between a lexer and parseff. The lexer runs on demand and reads its
   bytes through parseff ([Lexer.at]), so the same glue works under [parse],
   [Source.parse] and [Push]. The parser position stays a byte offset: between
   tokens it is the start of the next token.

   - The input the lexer needs is the input the parser holds, so
     [~backtrack_window] bounds both. The window must hold the whitespace and
     comments before the next token, the token, and the character that ends
     it, counted from the end of the token before.
   - The glue keeps the last [size] tokens, which is enough for the usual
     [peek] then [advance]. After a rewind to an older token, it lexes again
     from there. So the lexer must be able to start at any token start: no
     modes, nesting counters or other state carried from token to token.
   - Nothing has to be dropped after [commit] or [cut]: the glue never holds
     more than [size] tokens, and parseff drops the input. *)

open Parseff

type 'tok token = { value : 'tok; start : int; stop : int }

let size = 4

type 'tok t = {
  lexer_at : int -> unit -> 'tok token;
  show : 'tok -> string;
  (* Ring of recent tokens. Token [i] was lexed from [froms.(i)], the end of
     the token before it, so the positions [froms.(i)] to [tokens.(i).start]
     all lead to it. *)
  froms : int array;
  tokens : 'tok token array;
  mutable next_slot : int;
  (* The lexer in use, and the position its next token is lexed from. *)
  mutable live : unit -> 'tok token;
  mutable live_at : int;
}

(* [lexer_at start] returns a lexer that reads from the absolute position
   [start], one token per call. After the input, it must return [eof] with
   [start = stop =] the end of the input. *)
let create ~show ~eof lexer_at =
  {
    lexer_at;
    show;
    froms = Array.make size (-1);
    tokens = Array.make size { value = eof; start = -1; stop = -1 };
    next_slot = 0;
    live = (fun () -> assert false);
    live_at = -1;
  }

let rec find t pos i =
  if i = size then
    raise_notrace Not_found
  else
    let tok = t.tokens.(i) in
    if t.froms.(i) <= pos && pos <= tok.start then
      tok
    else
      find t pos (i + 1)

(* The token lexed from [pos]. *)
let token_from t pos =
  match find t pos 0 with
  | tok ->
      tok
  | exception Not_found ->
      if t.live_at <> pos then t.live <- t.lexer_at pos;
      let tok = t.live () in
      t.live_at <- tok.stop;
      t.froms.(t.next_slot) <- pos;
      t.tokens.(t.next_slot) <- tok;
      t.next_slot <- (t.next_slot + 1) mod size;
      tok

let peek t =
  let tok = token_from t (position ()) in
  advance_to tok.start;
  tok

(* Moves past the token before lexing the next one, so the bytes from the
   position to what the lexer reads are only the whitespace and the next
   token: that is what [~backtrack_window] has to hold. A combinator that
   starts after this starts where the next token check fails. *)
let advance t =
  let tok = peek t in
  advance_to tok.stop;
  advance_to (token_from t tok.stop).start

let unexpected tok label = expected_token ~upto:tok.stop label

let eat t value =
  let tok = peek t in
  if tok.value = value then
    advance t
  else
    unexpected tok (t.show value)

let select t label f =
  let tok = peek t in
  match f tok.value with
  | Some v ->
      advance t;
      v
  | None ->
      unexpected tok label
