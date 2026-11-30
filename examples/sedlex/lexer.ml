(* sedlex turns the input into tokens. Each token keeps its byte range in the
   input, so the parser can report errors against the original text. *)

type token =
  | Let
  | In
  | Equal
  | Plus
  | Minus
  | Star
  | Slash
  | Lparen
  | Rparen
  | Number of float
  | Ident of string
  | Invalid
  | Eof

type t = token Tokens.token

(* How an error names a token that the parser expected. *)
let show = function
  | Let ->
      "'let'"
  | In ->
      "'in'"
  | Equal ->
      "'='"
  | Plus ->
      "'+'"
  | Minus ->
      "'-'"
  | Star ->
      "'*'"
  | Slash ->
      "'/'"
  | Lparen ->
      "'('"
  | Rparen ->
      "')'"
  | Number _ ->
      "a number"
  | Ident _ ->
      "a name"
  | Invalid ->
      "invalid input"
  | Eof ->
      "end of input"

let digit = [%sedlex.regexp? '0' .. '9']
let number = [%sedlex.regexp? Plus digit, Opt ('.', Plus digit)]
let ident = [%sedlex.regexp? ('_' | xid_start), Star xid_continue]

let rec next buf =
  match%sedlex buf with
  | Plus white_space ->
      next buf
  | '#', Star (Compl '\n') ->
      next buf
  | "let" ->
      Let
  | "in" ->
      In
  | '=' ->
      Equal
  | '+' ->
      Plus
  | '-' ->
      Minus
  | '*' ->
      Star
  | '/' ->
      Slash
  | '(' ->
      Lparen
  | ')' ->
      Rparen
  | number ->
      Number (float_of_string (Sedlexing.Utf8.lexeme buf))
  | ident ->
      Ident (Sedlexing.Utf8.lexeme buf)
  | eof ->
      Eof
  | any ->
      Invalid
  | _ ->
      assert false

(* A lexer that reads the input through parseff: [peek_char ~ahead] reads the
   parser's buffer, pulls more input from a [Source], or suspends a [Push]
   parse until the next chunk. So it works under [parse], [Source.parse] and
   [Push] alike, and keeps no input of its own.

   [at start] lexes from the absolute position [start], which must be a token
   start or the position before the whitespace in front of one, and returns
   one token per call. Each refill hands sedlex one character, so the lexer
   never reads more than the token it is matching and the character that ends
   it. sedlex raises on invalid UTF-8, so the refill stops at bytes that do not
   decode, and they become one [Invalid] token. *)

type decoded = Char of Uchar.t * int | Bad | End

(* The character at the absolute position [off], which must not be before the
   parser's position. [scratch] holds its bytes while they are decoded. *)
let decode_at scratch off =
  let ahead = off - Parseff.position () in
  match Parseff.peek_char ~ahead () with
  | None ->
      End
  | Some c when Char.code c < 0x80 ->
      Char (Uchar.of_char c, 1)
  | Some c ->
      let n =
        match c with
        | '\xc2' .. '\xdf' ->
            2
        | '\xe0' .. '\xef' ->
            3
        | '\xf0' .. '\xf4' ->
            4
        | _ ->
            1
      in
      Bytes.set scratch 0 c;
      let rec fill i =
        if i = n then
          true
        else
          (* Stops at the first byte that cannot continue the character, so
             a bad lead byte reads no further than the byte after it. *)
            match Parseff.peek_char ~ahead:(ahead + i) () with
          | Some ('\x80' .. '\xbf' as c) ->
              Bytes.set scratch i c;
              fill (i + 1)
          | Some _ | None ->
              false
      in
      if n > 1 && fill 1 then
        let d = Bytes.get_utf_8_uchar scratch 0 in
        if Uchar.utf_decode_is_valid d then
          Char (Uchar.utf_decode_uchar d, n)
        else
          Bad
      else
        Bad

let at start =
  (* Per lexer, since a [Push] parse can suspend in the middle of a
     character while another parse runs. *)
  let scratch = Bytes.create 4 in
  let base = ref start in
  let off = ref start in
  let bad = ref false in
  let refill buf pos _len =
    match decode_at scratch !off with
    | Char (u, n) ->
        buf.(pos) <- u;
        off := !off + n;
        1
    | Bad ->
        bad := true;
        0
    | End ->
        0
  in
  let create () =
    Sedlexing.create ~bytes_per_char:Uchar.utf_8_byte_length refill
  in
  let lexbuf = ref (create ()) in
  fun () ->
    match next !lexbuf with
    | Eof when !bad ->
        (* The bytes that do not decode, up to the next character that does
           or the end of the input, become one token, and a new sedlex buffer
           starts after them. *)
        let rec stop i =
          match decode_at scratch i with Bad -> stop (i + 1) | _ -> i
        in
        let tok =
          { Tokens.value = Invalid; start = !off; stop = stop (!off + 1) }
        in
        bad := false;
        base := tok.stop;
        off := tok.stop;
        lexbuf := create ();
        tok
    | Eof ->
        { Tokens.value = Eof; start = !off; stop = !off }
    | value ->
        let s, e = Sedlexing.bytes_loc !lexbuf in
        { Tokens.value; start = !base + s; stop = !base + e }
