open Ast

let errors = Parseff.Diagnostics.create ()

type Parseff.custom_error += Reported of Parseff.error

type opener = { kind : string; at : range; indent : int }
type closer = Chunk | End_only | If_branch | Until

(* The word that ended a block, already read, or the end of the input. *)
type term = T_eof | T_end | T_else | T_elseif | T_until
type ending = { term : term; term_at : range; term_indent : int }

let unclosed_hints : (string * range * range) list Parseff.Ref.t =
  Parseff.Ref.create []
let else_ifs : (range * range) list Parseff.Ref.t = Parseff.Ref.create []
let loc = Lexer.loc
let pos = Parseff.position
let peek = Parseff.peek_char
let is_eof () = match peek () with None -> true | Some _ -> false
let next_is char = match peek () with Some next -> next = char | None -> false
let is_kw kw = function Lexer.Kw other -> other == kw | _ -> false

let caused_by_lexical ?word ~region (error : Parseff.error) =
  let blamed (lexical : Lexer.lexical) =
    match word with
    | Some `End ->
        lexical.ends
    | Some `Until ->
        lexical.untils
    | None ->
        true
  in
  let in_region start = start >= region && start <= error.range.stop in
  let blames_error start lexical = in_region start && blamed lexical in
  let some_lexical_error_blamed () =
    Hashtbl.fold
      (fun start lexical found -> found || blames_error start lexical)
      Lexer.lexical_errors false
  in
  (not (Lexer.is_lexical error)) && some_lexical_error_blamed ()

let report ?word ?region (error : Parseff.error) =
  let consequence =
    match region with
    | Some region ->
        caused_by_lexical ?word ~region error
    | None ->
        false
  in
  if not consequence then
    Parseff.warn ~from:error.range.start ~upto:error.range.stop (Reported error)

let found (view : Lexer.view) = Lexer.found_tok view.tok

let edit start stop replacement =
  { Parseff.target = { start; stop }; replacement }
let insert p text = edit p p text

let comparison (view : Lexer.view) =
  match view.tok with
  | Lexer.Sym Lexer.Assign ->
      [ edit view.start view.stop "==" ]
  | _ ->
      []

let fail_at ?notes ?help ?proposals (view : Lexer.view) msg : 'a =
  match view.tok with
  | Lexer.Eof ->
      Lexer.error ~from:(Lexer.prev_stop ()) ?notes ?help ?proposals ~eof:true
        msg
  | _ ->
      Lexer.error ~from:view.start ~upto:view.stop ?notes ?help ?proposals msg

let error_at_view ?notes ?help ?proposals (view : Lexer.view) msg =
  match view.tok with
  | Lexer.Eof ->
      Lexer.make_error ~from:(Lexer.prev_stop ()) ?notes ?help ?proposals
        ~eof:true msg
  | _ ->
      Lexer.make_error ~from:view.start ~upto:view.stop ?notes ?help ?proposals
        msg

let soft_at ?word ?region ?notes ?help ?proposals view msg =
  report ?word ?region (error_at_view ?notes ?help ?proposals view msg)

(* [Parseff.expected_token] fails at the position and quotes the token's
   bytes, but [found] names an invalid token, shows a string by its value, and
   keeps non-ASCII characters that [expected_token] can escape. *)
let quoted_as_written (view : Lexer.view) =
  let is_ascii text = String.for_all (fun char -> Char.code char < 0x80) text in
  let bytes_match_found () =
    match view.tok with
    | Lexer.Name _ | Lexer.Kw _ | Lexer.Sym _ | Lexer.Number _ ->
        true
    | Lexer.Other text ->
        is_ascii text
    | Lexer.String _ | Lexer.Bad | Lexer.Eof ->
        false
  in
  let at_position = view.start = pos () in
  at_position && bytes_match_found ()

(* An expected item merges with the others at the token. At end of input,
   [fail_at] points after the token before, so the excerpt shows its line. *)
let expected ?notes ?help ?proposals (view : Lexer.view) label : 'a =
  if quoted_as_written view then
    Parseff.expected_token ?notes ?help ?proposals ~upto:view.stop label
  else
    fail_at ?notes ?help ?proposals view
      (Printf.sprintf "expected %s, found %s" label (found view))

let soft_expected ?region ?help ?proposals view label =
  match
    Parseff.capture (fun () -> (expected ?help ?proposals view label : unit))
  with
  | Error error ->
      report ?region error
  | Ok () ->
      assert false

let is_eof_error (error : Parseff.error) =
  match error.kind with
  | Custom (Lexer.Lua { eof = true; _ }) ->
      true
  | _ ->
      false

let span first last = { start = first.start; stop = last.stop }
let mk_expr edesc erange = { edesc; erange }
let bad_expr range = mk_expr Bad_expr range

let token_hint (view : Lexer.view) =
  match view.tok with
  | Lexer.Other "!=" ->
      Some "Lua writes \"not equal\" as '~='"
  | Lexer.Other "!" ->
      Some "Lua writes logical negation as 'not'"
  | Lexer.Sym Lexer.Amp when !Lexer.amp_end = view.start ->
      Some "Lua writes logical \"and\" as 'and'"
  | Lexer.Sym Lexer.Pipe when !Lexer.pipe_end = view.start ->
      Some "Lua writes logical \"or\" as 'or'"
  | Lexer.Sym Lexer.Assign ->
      Some "use '==' to compare values; '=' only assigns"
  | Lexer.Sym Lexer.Lbrace ->
      Some "Lua blocks do not use braces"
  | _ ->
      None

let expression_hint (view : Lexer.view) =
  match view.tok with
  | Lexer.Sym (Lexer.Assign | Lexer.Lbrace) ->
      None
  | _ ->
      token_hint view

let reserved_help word =
  Printf.sprintf "'%s' is a reserved word in Lua and cannot be used as a name"
    word

let expression_alone_help =
  "an expression alone is not a statement; only a call or an assignment is"

let then_help = "\"then\" must follow the condition of an \"if\" or \"elseif\""

let statement_help (view : Lexer.view) =
  match view.tok with
  | Lexer.Sym (Lexer.Rbrace | Lexer.Rparen | Lexer.Rbracket) ->
      Some "this bracket has no matching opening bracket"
  | Lexer.Number _
  | Lexer.String _
  | Lexer.Sym Lexer.Lbrace
  | Lexer.Kw (Lexer.Nil | Lexer.True | Lexer.False | Lexer.Not) ->
      Some expression_alone_help
  | Lexer.Kw Lexer.Then ->
      Some then_help
  | _ ->
      token_hint view

let is_terminator = function
  | Lexer.Kw (Lexer.End | Lexer.Else | Lexer.Elseif | Lexer.Until) ->
      true
  | _ ->
      false

let statement_only = function
  | Lexer.Kw
      ( Lexer.Local
      | Lexer.If
      | Lexer.While
      | Lexer.For
      | Lexer.Repeat
      | Lexer.Return
      | Lexer.Break
      | Lexer.Goto ) ->
      true
  | _ ->
      false

let starts_statement = function
  | Lexer.Name _
  | Lexer.Kw
      ( Lexer.If
      | Lexer.While
      | Lexer.Do
      | Lexer.For
      | Lexer.Repeat
      | Lexer.Function
      | Lexer.Local
      | Lexer.Return
      | Lexer.Break
      | Lexer.Goto )
  | Lexer.Sym (Lexer.Lparen | Lexer.Dcolon) ->
      true
  | _ ->
      false

(* Recovery skips one token at a time, with the depth of blocks and
   brackets. [cur] is the token at the position, read on the side. *)
type scan = {
  mutable depth : int;
  mutable bal : int;
  mutable last : int;
  mutable cur : Lexer.view;
}

let count scanner (tok : Lexer.token) stop =
  ( match tok with
  | Lexer.Kw (Lexer.Function | Lexer.If | Lexer.Do | Lexer.Repeat) ->
      scanner.depth <- scanner.depth + 1
  | Lexer.Kw (Lexer.End | Lexer.Until) ->
      scanner.depth <- max 0 (scanner.depth - 1)
  | Lexer.Sym (Lexer.Lparen | Lexer.Lbracket | Lexer.Lbrace) ->
      scanner.bal <- scanner.bal + 1
  | Lexer.Sym (Lexer.Rparen | Lexer.Rbracket | Lexer.Rbrace) ->
      scanner.bal <- max 0 (scanner.bal - 1)
  | _ ->
      ()
  );
  scanner.last <- stop

let account scanner =
  count scanner scanner.cur.tok scanner.cur.stop;
  Lexer.skip_view scanner.cur;
  scanner.cur <- Lexer.view ()

let at_eof scanner = match scanner.cur.tok with Lexer.Eof -> true | _ -> false

(* [first] is a word that the parser already read: it counts as the first
   token. *)
let scan ?scanner ?first ~skip_first stops_at =
  let scanner =
    match scanner with
    | Some scanner ->
        scanner
    | None ->
        let cur = Lexer.view () in
        { depth = 0; bal = 0; last = cur.start; cur }
  in
  ( match first with
  | Some (word : Lexer.view) ->
      count scanner word.tok word.stop
  | None ->
      ()
  );
  if skip_first && not (at_eof scanner) then account scanner;
  while (not (at_eof scanner)) && not (stops_at scanner) do
    account scanner
  done;
  scanner

let outside_blocks scanner = scanner.depth = 0
let at_top_level scanner = outside_blocks scanner && scanner.bal = 0
let on_line_after ~err scanner = scanner.cur.start > err && scanner.cur.nl

let statement_on_new_line scanner =
  statement_only scanner.cur.tok && scanner.cur.nl

let ends_block_or_statement scanner =
  is_terminator scanner.cur.tok || statement_on_new_line scanner

let hard_stop scanner =
  outside_blocks scanner && ends_block_or_statement scanner

let ends_statement scanner =
  is_terminator scanner.cur.tok || statement_only scanner.cur.tok

let starts_statement_on_new_line scanner =
  at_top_level scanner && scanner.cur.nl && starts_statement scanner.cur.tok

let statement_boundary scanner =
  (outside_blocks scanner && ends_statement scanner)
  || starts_statement_on_new_line scanner

let sync_statement ?first () =
  (scan ?first ~skip_first:(Option.is_none first) statement_boundary).last

let closing_bracket = function
  | Lexer.Sym (Lexer.Rparen | Lexer.Rbracket | Lexer.Rbrace) ->
      true
  | _ ->
      false

let ends_elem ~stops scanner =
  stops scanner.cur.tok || closing_bracket scanner.cur.tok

let top_level_line_after ~err scanner =
  at_top_level scanner && on_line_after ~err scanner

let sync_elem ?scanner ~stops ~line_stop ~err () =
  scan ?scanner ~skip_first:false (fun scanner ->
      hard_stop scanner
      || (at_top_level scanner && ends_elem ~stops scanner)
      || (line_stop && top_level_line_after ~err scanner)
  )

let reaches_kw ~kw scanner = scanner.bal = 0 && is_kw kw scanner.cur.tok

let sync_kw ?first ~kw ~err () =
  scan ?first ~skip_first:false (fun scanner ->
      reaches_kw ~kw scanner || hard_stop scanner
      || top_level_line_after ~err scanner
  )

let skip_to_kw ?first ~kw ~err () =
  let scanner = sync_kw ?first ~kw ~err () in
  if is_kw kw scanner.cur.tok then Lexer.skip_view scanner.cur

let comma = function Lexer.Sym Lexer.Comma -> true | _ -> false

let list_elem ?(line_stop = false) ?(skip_word = false) ?region
    ?(at_end = `Fail) ~stops parse bad =
  let fail_at_end = match at_end with `Fail -> true | `Report -> false in
  if fail_at_end && is_eof () then
    parse ()
  else
    let start = pos () in
    match Lexer.attempt parse with
    | Ok elem ->
        elem
    | Error error when fail_at_end && is_eof_error error ->
        parse ()
    | Error error ->
        report ~region:(Option.value region ~default:start) error;
        let err = error.range.start in
        let scanner = sync_elem ~stops ~line_stop ~err () in
        let stuck_at_start = skip_word && scanner.cur.start = start in
        let scanner =
          match scanner.cur.tok with
          | Lexer.Kw _ when stuck_at_start ->
              account scanner;
              sync_elem ~scanner ~stops ~line_stop ~err ()
          | _ ->
              scanner
        in
        bad { start; stop = max start scanner.last }

exception Truncated

let header ~region ~kw parse =
  match Lexer.attempt parse with
  | Ok parsed ->
      Some parsed
  | Error error ->
      report ~region error;
      let scanner = sync_kw ~kw ~err:error.range.start () in
      if at_eof scanner then raise Truncated;
      if is_kw kw scanner.cur.tok then Lexer.skip_view scanner.cur;
      None

let what_header = function
  | "for" ->
      "the \"for\" header"
  | kind ->
      "the \"" ^ kind ^ "\" condition"

(* Reads a name; a reserved word or another token fails. The name stops at
   [Lexer.prev_stop ()]. *)
let need_name ~what () =
  match peek () with
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let word = Lexer.word () in
      if Lexer.is_reserved word then
        Lexer.error ~from:start ~upto:(Lexer.prev_stop ())
          ~help:(reserved_help word)
          (Printf.sprintf "expected %s, found reserved word '%s'" what word)
      else
        word
  | _ ->
      expected (Lexer.view ()) what

let field_name ~what () =
  match peek () with
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let word = Lexer.word () in
      let range = { start; stop = start + String.length word } in
      if Lexer.is_reserved word then
        report
          (Lexer.make_error ~from:start ~upto:range.stop
             ~help:
               (Printf.sprintf
                  "'%s' is a reserved word in Lua; write [\"%s\"] to use it as \
                   a key"
                  word word
               )
             (Printf.sprintf "expected %s, found reserved word '%s'" what word)
          );
      (word, range)
  | _ ->
      expected (Lexer.view ()) what

let expect_view sym = expected (Lexer.view ()) (Lexer.quote (Lexer.sym_text sym))

let expect_assign () =
  match peek () with
  | Some '=' ->
      Lexer.assign_or (fun op_start ->
          Lexer.error ~from:op_start ~upto:(op_start + 2)
            "expected \"=\", found '=='"
      )
  | _ ->
      expect_view Lexer.Assign

let expect_comma () =
  match peek () with Some ',' -> Lexer.sym1 () | _ -> expect_view Lexer.Comma

let note_close opener (ending : ending) =
  if ending.term_indent < opener.indent then
    Parseff.Ref.set unclosed_hints
      ((opener.kind, opener.at, ending.term_at)
      :: Parseff.Ref.get unclosed_hints
      )

let missing_end opener =
  let inside (range : range) = range.start > opener.at.start in
  let else_if_inside (else_at, _) = inside else_at in
  let hint_inside (_, open_at, _) = inside open_at in
  let else_ifs_in_order = List.rev (Parseff.Ref.get else_ifs) in
  let else_if = List.find_opt else_if_inside else_ifs_in_order in
  let hints_in_order = List.rev (Parseff.Ref.get unclosed_hints) in
  let dedented = List.find_opt hint_inside hints_in_order in
  let base =
    {
      Parseff.at = Some opener.at;
      text = Printf.sprintf "this \"%s\" is not closed" opener.kind;
    }
  in
  let notes, help =
    match (else_if, dedented) with
    | Some (r_else, r_if), _ ->
        ( [
            base;
            {
              Parseff.at = Some (span r_else r_if);
              text = "this \"else if\" opens a new \"if\"";
            };
          ],
          Some
            "\"else if\" starts a nested \"if\" that needs its own \"end\"; \
             write \"elseif\" to continue the same \"if\""
        )
    | None, Some (kind, r_open, r_end) ->
        ( [
            base;
            {
              Parseff.at = Some r_open;
              text =
                Printf.sprintf "this \"%s\" may be missing its \"end\"" kind;
            };
          ],
          Some
            (Printf.sprintf
               "the \"end\" at %s closes the \"%s\" at %s, but it is indented \
                less than that \"%s\""
               (loc r_end.start) kind (loc r_open.start) kind
            )
        )
    | None, None ->
        ([ base ], None)
  in
  let view = Lexer.view () in
  soft_at ~word:`End ~region:opener.at.start ~notes ?help
    ~proposals:[ insert (Lexer.prev_stop ()) " end" ]
    view
    (Printf.sprintf "expected \"end\" to close the \"%s\" at %s, found %s"
       opener.kind (loc opener.at.start) (found view)
    )

let close_end opener (ending : ending) =
  match ending.term with
  | T_end ->
      note_close opener ending;
      ending.term_at.stop
  | _ ->
      missing_end opener;
      Lexer.prev_stop ()

let one_of_text = function
  | [] ->
      ""
  | [ item ] ->
      item
  | items ->
      let rev = List.rev items in
      String.concat ", " (List.rev (List.tl rev)) ^ " or " ^ List.hd rev

let line_of offset = Lexer.line_index offset

let quote_char char = Lexer.quote (String.make 1 char)

let unclosed ~(opener : range) ~what chars =
  let view = Lexer.view () in
  let caret =
    match view.tok with Lexer.Eof -> Lexer.prev_stop () | _ -> view.start
  in
  let proposals =
    List.concat_map
      (fun c ->
        let text = String.make 1 c in
        match view.tok with
        | Lexer.Eof ->
            [ insert caret text ]
        | _ ->
            [ insert caret text; edit caret view.stop text ]
      )
      chars
  in
  let what_expected = one_of_text (List.map quote_char chars) in
  let notes =
    let on_later_line = line_of caret > line_of opener.start in
    if on_later_line then
      [
        {
          Parseff.at = Some opener;
          text = Printf.sprintf "the %s starts here" what;
        };
      ]
    else
      []
  in
  expected ~notes ~proposals view
    (Printf.sprintf "%s in the %s that starts at %s" what_expected what
       (loc opener.start)
    )

let close_sym ~opener ~what closer =
  match peek () with
  | Some next when next = closer ->
      let start = pos () in
      Lexer.sym1 ();
      { start; stop = start + 1 }
  | _ ->
      unclosed ~opener ~what [ closer ]

(* A separator ([sep1] or [sep2]) gives [-1], the closer gives its stop. *)
let sep_or_close ~opener ~what sep1 sep2 closer =
  match peek () with
  | Some next when next = sep1 || next = sep2 ->
      Lexer.sym1 ();
      -1
  | Some next when next = closer ->
      let start = pos () in
      Lexer.sym1 ();
      start + 1
  | _ ->
      let seps =
        if sep1 = sep2 then
          [ sep1 ]
        else
          [ sep1; sep2 ]
      in
      unclosed ~opener ~what (seps @ [ closer ])

let unary_priority = 12

let binop_expr op left right =
  mk_expr (Binop (op, left, right)) (span left.erange right.erange)

let binop op =
  let combine = binop_expr op in
  let token () =
    Lexer.trivia ();
    Parseff.commit ();
    combine
  in
  let prio = Printer.prio_left op in
  Some
    ( prio,
      if Printer.prio_right op < prio then
        Parseff.infix_right token
      else
        Parseff.infix_left token
    )

let op_or = binop Or
let op_and = binop And
let op_lt = binop Lt
let op_gt = binop Gt
let op_le = binop Le
let op_ge = binop Ge
let op_ne = binop Ne
let op_eq = binop Eq
let op_bxor = binop Bxor
let op_shl = binop Shl
let op_shr = binop Shr
let op_concat = binop Concat
let op_add = binop Add
let op_sub = binop Sub
let op_mul = binop Mul
let op_div = binop Div
let op_idiv = binop Idiv
let op_mod = binop Mod
let op_pow = binop Pow

let marked mark op =
  let combine = binop_expr op in
  let token () =
    mark := pos ();
    Lexer.trivia ();
    Parseff.commit ();
    combine
  in
  Some (Printer.prio_left op, Parseff.infix_left token)

let op_band = marked Lexer.amp_end Band
let op_bor = marked Lexer.pipe_end Bor

(* [precedence] rewinds a lookup that returns [None], so [Lexer.binop] can read
   the whole operator, and the operator's token parser reads the trivia. *)
let operator () =
  match Lexer.binop () with
  | None ->
      None
  | Some Add ->
      op_add
  | Some Sub ->
      op_sub
  | Some Mul ->
      op_mul
  | Some Div ->
      op_div
  | Some Idiv ->
      op_idiv
  | Some Mod ->
      op_mod
  | Some Pow ->
      op_pow
  | Some Band ->
      op_band
  | Some Bor ->
      op_bor
  | Some Concat ->
      op_concat
  | Some Eq ->
      op_eq
  | Some Ne ->
      op_ne
  | Some Bxor ->
      op_bxor
  | Some Lt ->
      op_lt
  | Some Le ->
      op_le
  | Some Shl ->
      op_shl
  | Some Gt ->
      op_gt
  | Some Ge ->
      op_ge
  | Some Shr ->
      op_shr
  | Some And ->
      op_and
  | Some Or ->
      op_or

let expected_expression_view view =
  expected ?help:(expression_hint view) view "expression"

let expected_expression_word word start stop =
  Lexer.error ~from:start ~upto:stop
    (Printf.sprintf "expected expression, found %s" (Lexer.quoted word))

let label_stat start (opening : Lexer.view) =
  Lexer.skip_view opening;
  let label = need_name ~what:"a label name after '::'" () in
  let closing = Lexer.view () in
  ( match closing.tok with
  | Lexer.Sym Lexer.Dcolon ->
      Lexer.skip_view closing
  | _ ->
      expected closing (Lexer.quote "::")
  );
  { sdesc = Label label; srange = { start; stop = closing.stop } }

let peeked_word () = fst (Parseff.peek_with Lexer.word_text)
let next_word_is word = String.equal (peeked_word ()) word

let note_else_if (else_at : range) =
  let if_on_same_line () = (not (Lexer.nl ())) && next_word_is "if" in
  match peek () with
  | Some 'i' when if_on_same_line () ->
      let start = pos () in
      let if_at = { start; stop = start + 2 } in
      Parseff.Ref.set else_ifs ((else_at, if_at) :: Parseff.Ref.get else_ifs)
  | _ ->
      ()

let bad_loop_after found ~from ~upto =
  Lexer.error ~from ~upto
    (Printf.sprintf "expected '=' or \"in\" after the loop variable, found %s"
       found
    )

let expect_in () =
  match peek () with
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let word = Lexer.word () in
      if not (String.equal word "in") then
        Lexer.error ~from:start ~upto:(Lexer.prev_stop ())
          (Printf.sprintf "expected \"in\", found %s" (Lexer.quoted word))
  | _ ->
      expected (Lexer.view ()) "\"in\""

let rec qualified_parts ~name_start text (view : Lexer.view) last_error =
  match view.tok with
  | Lexer.Sym ((Lexer.Dot | Lexer.Colon) as sym) -> (
      Buffer.add_string text (Lexer.sym_text sym);
      Lexer.skip_view view;
      let part = need_name ~what:"a name" () in
      Buffer.add_string text part;
      let error =
        Lexer.make_error ~from:name_start ~upto:(Lexer.prev_stop ())
          ~help:
            "write \"function a.b()\" without \"local\" to set a field, or \
             \"local function b()\" for a local"
          (Printf.sprintf "a local function cannot have a qualified name '%s'"
             (Buffer.contents text)
          )
      in
      match peek () with
      | Some ('.' | ':') ->
          qualified_parts ~name_start text (Lexer.view ()) (Some error)
      | _ ->
          Some error
    )
  | _ ->
      last_error

let reports_qualified_name ~name_start name =
  match peek () with
  | Some ('.' | ':') -> (
      let view = Lexer.view () in
      match view.tok with
      | Lexer.Sym (Lexer.Dot | Lexer.Colon) ->
          let text = Buffer.create 32 in
          Buffer.add_string text name;
          Option.iter report (qualified_parts ~name_start text view None);
          true
      | _ ->
          false
    )
  | _ ->
      false

let named_attribute closes =
  let start = pos () in
  let name = Lexer.word () in
  let stop = start + String.length name in
  match name with
  | "const" ->
      Const
  | "close" ->
      incr closes;
      if !closes > 1 then
        report
          (Lexer.make_error ~from:start ~upto:stop
             ~help:
               "declare each <close> variable in its own \"local\" statement"
             "multiple to-be-closed variables in one local declaration"
          );
      Close
  | _ when Lexer.is_reserved name ->
      Lexer.error ~from:start ~upto:stop ~help:(reserved_help name)
        (Printf.sprintf "expected an attribute name, found reserved word '%s'"
           name
        )
  | _ ->
      Lexer.error ~from:start ~upto:stop
        ~help:"the attributes are <const> and <close>"
        (Printf.sprintf "unknown attribute '%s'" name)

let attribute closes =
  match peek () with
  | Some char when Lexer.is_alpha char ->
      named_attribute closes
  | _ ->
      ignore (need_name ~what:"an attribute name" ());
      Const

let expect_attribute_close () =
  match peek () with
  | Some '>' ->
      Lexer.gt_or (fun op_start next ->
          Lexer.error ~from:op_start ~upto:(op_start + 2)
            (Printf.sprintf "expected \"%s\", found '>%c'" ">" next)
      )
  | _ ->
      expect_view Lexer.Gt

let local_name closes () =
  let name = need_name ~what:"a variable name after \"local\"" () in
  match peek () with
  | Some '<' when Lexer.lt () ->
      let attrib = attribute closes in
      expect_attribute_close ();
      Var (name, Some attrib)
  | _ ->
      Var (name, None)

let returned_by stat =
  match stat.sdesc with
  | Return _ ->
      Some { start = stat.srange.start; stop = stat.srange.start + 6 }
  | _ ->
      None

let check_target target =
  match target.edesc with
  | Name _ | Index _ ->
      ()
  | Call _ | Method_call _ ->
      Lexer.error ~from:target.erange.start ~upto:target.erange.stop
        "cannot assign to a function call"
  | Paren _ ->
      Lexer.error ~from:target.erange.start ~upto:target.erange.stop
        ~help:"remove the parentheses around the target"
        "cannot assign to a parenthesized expression"
  | _ ->
      Lexer.error ~from:target.erange.start ~upto:target.erange.stop
        "cannot assign to this expression"

let not_a_statement_error ?help (stray : expr) msg =
  Lexer.error ~from:stray.erange.start ~upto:stray.erange.stop ?help msg

let standalone_help =
  "only a function call or an assignment can stand alone as a statement"

let compound_operator ~at =
  if pos () = at then
    let view = Lexer.view () in
    match view.tok with
    | Lexer.Sym
        ( ( Lexer.Plus
          | Lexer.Minus
          | Lexer.Star
          | Lexer.Slash
          | Lexer.Dslash
          | Lexer.Percent
          | Lexer.Caret
          | Lexer.Concat
          | Lexer.Pipe
          | Lexer.Amp
          | Lexer.Shl
          | Lexer.Shr ) as sym
        ) ->
        Some (sym, view)
    | _ ->
        None
  else
    None

let compound_error ~target stray sym (view : Lexer.view) =
  let op_start = view.start in
  let next_token_stop () = (Lexer.view ()).stop in
  Parseff.advance_to view.stop;
  match peek () with
  | Some '=' ->
      Lexer.error ~from:op_start ~upto:(next_token_stop ())
        ~help:
          (Printf.sprintf "write %s = %s %s ..." target target
             (Lexer.sym_text sym)
          )
        (Printf.sprintf "Lua has no '%s=' operator" (Lexer.sym_text sym))
  | Some '+' when sym == Lexer.Plus ->
      Lexer.error ~from:op_start ~upto:(next_token_stop ())
        ~help:(Printf.sprintf "write %s = %s + 1" target target)
        "Lua has no '++' operator"
  | _ ->
      not_a_statement_error stray ~help:standalone_help
        "this expression is not a statement"

(* [at] is the start of the token after [stray]. *)
let not_a_statement ~at stray =
  let target = match stray.edesc with Name name -> name | _ -> "x" in
  match compound_operator ~at with
  | Some (sym, view) ->
      compound_error ~target stray sym view
  | None when Lexer.comment_in_gap ~at ~from:stray.erange.stop ->
      not_a_statement_error stray
        ~help:
          (Printf.sprintf
             "'--' starts a comment in Lua; to decrement, write %s = %s - 1"
             target target
          )
        "this expression is not a statement"
  | None -> (
      match stray.edesc with
      | Name "continue" ->
          not_a_statement_error stray
            ~help:
              "Lua has no \"continue\"; write \"goto continue\" and put the \
               label \"::continue::\" at the end of the loop body"
            "\"continue\" is not a Lua statement"
      | _ ->
          not_a_statement_error stray ~help:standalone_help
            "this expression is not a statement"
    )

let rec expr () = Parseff.rec_ (fun () -> Parseff.precedence ~operator operand)

and unary_operand () =
  Parseff.rec_ (fun () ->
      Parseff.precedence ~min:(unary_priority + 1) ~operator operand
  )

(* An expression whose first word is already read. *)
and expr_from_word word start stop indent =
  let first = ref true in
  Parseff.rec_ (fun () ->
      Parseff.precedence ~operator (fun () ->
          if !first then begin
            first := false;
            operand_word word start stop indent
          end else
            operand ()
      )
  )

and operand () =
  match peek () with
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let indent = Lexer.indent_at start in
      let word = Lexer.word () in
      operand_word word start (start + String.length word) indent
  | Some ('"' | '\'' | '0' .. '9' | '-' | '[' | '.' | '#' | '~' | '{' | '(')
  | None ->
      operand_token ()
  | Some _ ->
      (* No operand starts with this byte: fail before reading the token, so
         that the expected item starts at it. *)
      expected_expression_view (Lexer.view ())

and unop op start =
  let inner = unary_operand () in
  mk_expr (Unop (op, inner)) { start; stop = inner.erange.stop }

and operand_word word start stop indent =
  match word with
  | "not" ->
      unop Not start
  | "nil" ->
      mk_expr Nil { start; stop }
  | "true" ->
      mk_expr True { start; stop }
  | "false" ->
      mk_expr False { start; stop }
  | "function" ->
      let opener = { kind = "function"; at = { start; stop }; indent } in
      let func, stop = funcbody opener in
      mk_expr (Function func) { start; stop }
  | _ when Lexer.is_reserved word ->
      expected_expression_word word start stop
  | _ ->
      suffixes (mk_expr (Name word) { start; stop })

(* A token that is not a word: the scanner reads it, then its trivia when it
   can start an operand. *)
and operand_token () =
  let start = pos () in
  let breaks = !Lexer.breaks in
  match Lexer.lex_token () with
  | Lexer.Sym Lexer.Minus ->
      Lexer.trivia ();
      unop Neg start
  | Lexer.Sym Lexer.Hash ->
      Lexer.trivia ();
      unop Len start
  | Lexer.Sym Lexer.Tilde ->
      Lexer.trivia ();
      unop Bnot start
  | Lexer.Number (value, text) ->
      let stop = Lexer.finish () in
      mk_expr (Number (value, text)) { start; stop }
  | Lexer.String str ->
      let crossed_line_break = !Lexer.breaks > breaks in
      let stop = Lexer.after_token start crossed_line_break in
      mk_expr (String str) { start; stop }
  | Lexer.Sym Lexer.Dots ->
      let stop = Lexer.finish () in
      mk_expr Vararg { start; stop }
  | Lexer.Sym Lexer.Lbrace ->
      Lexer.trivia ();
      table_after_brace start
  | Lexer.Sym Lexer.Lparen ->
      Lexer.trivia ();
      suffixes (paren start)
  | Lexer.Eof ->
      expected_expression_view (Lexer.view ())
  | tok ->
      (* Read already, as ['..']: [expected] reports it with [fail_at]. *)
      let view =
        { Lexer.tok; start; stop = pos (); nl = false; inside = false }
      in
      expected_expression_view view

and paren start =
  let open_at = { start; stop = start + 1 } in
  let inner = expr () in
  let close_at =
    close_sym ~opener:open_at ~what:"parenthesized expression" ')'
  in
  mk_expr (Paren inner) (span open_at close_at)

and primary () =
  match peek () with
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let word = Lexer.word () in
      let stop = start + String.length word in
      if Lexer.is_reserved word then
        expected_expression_word word start stop
      else
        mk_expr (Name word) { start; stop }
  | Some '(' ->
      let start = pos () in
      Lexer.sym1 ();
      paren start
  | _ ->
      expected_expression_view (Lexer.view ())

and suffixed () = suffixes (primary ())

and suffixes prefix =
  match peek () with
  | Some '.' when Lexer.dot () ->
      let name, range = field_name ~what:"a field name after '.'" () in
      let key = mk_expr (String name) range in
      suffixes (mk_expr (Index (prefix, key)) (span prefix.erange range))
  | Some '.' ->
      prefix
  | Some '[' ->
      let start = pos () in
      if Lexer.lbracket () then
        let key = expr () in
        let close_at =
          close_sym ~opener:{ start; stop = start + 1 } ~what:"index" ']'
        in
        suffixes (mk_expr (Index (prefix, key)) (span prefix.erange close_at))
      else
        string_suffix prefix
  | Some ':' when Lexer.colon () ->
      let meth = need_name ~what:"a method name after ':'" () in
      let args, stop = method_args () in
      suffixes
        (mk_expr
           (Method_call (prefix, meth, args))
           { start = prefix.erange.start; stop }
        )
  | Some ':' ->
      prefix
  | Some ('"' | '\'') ->
      string_suffix prefix
  | Some '(' ->
      let args, stop = paren_args () in
      suffixes
        (mk_expr (Call (prefix, args)) { start = prefix.erange.start; stop })
  | Some '{' ->
      let arg = table () in
      suffixes
        (mk_expr
           (Call (prefix, [ arg ]))
           { start = prefix.erange.start; stop = arg.erange.stop }
        )
  | _ ->
      prefix

(* A string argument is read on the side: an invalid one is not an argument,
   and the call ends before it. *)
and string_suffix prefix =
  let view = Lexer.view () in
  match view.tok with
  | Lexer.String text ->
      Lexer.skip_view view;
      let arg =
        mk_expr (String text) { start = view.start; stop = view.stop }
      in
      suffixes
        (mk_expr
           (Call (prefix, [ arg ]))
           { start = prefix.erange.start; stop = view.stop }
        )
  | _ ->
      prefix

and method_args () =
  let fail view =
    expected ~help:"a method call needs arguments, as in obj:name()" view
      "arguments after the method name"
  in
  match peek () with
  | Some '(' ->
      paren_args ()
  | Some '{' ->
      let arg = table () in
      ([ arg ], arg.erange.stop)
  | Some ('"' | '\'' | '[') -> (
      let view = Lexer.view () in
      match view.tok with
      | Lexer.String text ->
          Lexer.skip_view view;
          ( [ mk_expr (String text) { start = view.start; stop = view.stop } ],
            view.stop
          )
      | _ ->
          fail view
    )
  | _ ->
      fail (Lexer.view ())

and paren_args () =
  let start = pos () in
  Lexer.sym1 ();
  let opener = { start; stop = start + 1 } in
  match peek () with
  | Some ')' ->
      let close_start = pos () in
      Lexer.sym1 ();
      ([], close_start + 1)
  | _ ->
      let rec loop acc =
        let arg = list_elem ~stops:comma expr bad_expr in
        let close = sep_or_close ~opener ~what:"argument list" ',' ',' ')' in
        if close < 0 then
          loop (arg :: acc)
        else
          (List.rev (arg :: acc), close)
      in
      loop []

and table () =
  let start = pos () in
  Lexer.sym1 ();
  table_after_brace start

and table_after_brace start =
  let opener = { start; stop = start + 1 } in
  let stops = function
    | Lexer.Sym (Lexer.Comma | Lexer.Semi) ->
        true
    | _ ->
        false
  in
  let rec loop acc =
    match peek () with
    | Some '}' ->
        let close_start = pos () in
        Lexer.sym1 ();
        (List.rev acc, close_start + 1)
    | _ ->
        let entry = list_elem ~stops field (fun _ -> Bad_field) in
        let close = sep_or_close ~opener ~what:"table" ',' ';' '}' in
        if close < 0 then
          loop (entry :: acc)
        else
          (List.rev (entry :: acc), close)
  in
  let fields, stop = loop [] in
  mk_expr (Table fields) { start; stop }

and field () =
  match peek () with
  | Some '[' ->
      let start = pos () in
      if Lexer.lbracket () then begin
        let key = expr () in
        let _ = close_sym ~opener:{ start; stop = start + 1 } ~what:"key" ']' in
        expect_assign ();
        Keyed (key, expr ())
      end else
        Positional (expr ())
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let indent = Lexer.indent_at start in
      let word = Lexer.word () in
      let stop = start + String.length word in
      let usable_as_name = not (Lexer.is_reserved word) in
      if usable_as_name && next_is '=' && Lexer.assign () then
        Named (word, expr ())
      else
        Positional (expr_from_word word start stop indent)
  | _ ->
      Positional (expr ())

and funcbody opener =
  let params, vararg = param_list () in
  let body, ending = block End_only (Some opener) in
  let stop = close_end opener ending in
  ({ params; vararg; body }, stop)

and param_list () =
  if not (next_is '(') then expected (Lexer.view ()) "\"(\"";
  let start = pos () in
  Lexer.sym1 ();
  let opener = { start; stop = start + 1 } in
  let rec params acc =
    match peek () with
    | Some '.' -> (
        let view = Lexer.view () in
        match view.tok with
        | Lexer.Sym Lexer.Dots ->
            Lexer.skip_view view;
            ignore (close_sym ~opener ~what:"parameter list" ')');
            (List.rev acc, true)
        | _ ->
            param acc
      )
    | _ ->
        param acc
  and param acc =
    let entry =
      list_elem ~skip_word:true ~stops:comma
        (fun () -> Param (need_name ~what:"a parameter name" ()))
        (fun _ -> Bad_param)
    in
    let close = sep_or_close ~opener ~what:"parameter list" ',' ',' ')' in
    if close < 0 then
      params (entry :: acc)
    else
      (List.rev (entry :: acc), false)
  in
  match peek () with
  | Some ')' ->
      Lexer.sym1 ();
      ([], false)
  | _ ->
      params []

and explist () =
  let rec loop acc =
    let value = list_elem ~line_stop:true ~stops:comma expr bad_expr in
    if next_is ',' then begin
      Lexer.sym1 ();
      loop (value :: acc)
    end else
      List.rev (value :: acc)
  in
  loop []

and comma_exprs () =
  let rec loop acc =
    let value = expr () in
    if next_is ',' then begin
      Lexer.sym1 ();
      loop (value :: acc)
    end else
      List.rev (value :: acc)
  in
  loop []

and ending_of closer word =
  match (closer, word) with
  | Chunk, _ ->
      None
  | (End_only | If_branch | Until), "end" ->
      Some T_end
  | If_branch, "else" ->
      Some T_else
  | If_branch, "elseif" ->
      Some T_elseif
  | Until, "until" ->
      Some T_until
  | _ ->
      None

(* [lead] is the keyword that must start the block, as "then" after an "if"
   condition. *)
and block ?lead closer opener : block * ending =
  Parseff.rec_ (fun () ->
      let first =
        match lead with
        | Some (kw, lead_opener) ->
            expect_lead kw lead_opener
        | None ->
            None
      in
      block_loop closer opener [] None first
  )

and block_loop closer opener acc returned first =
  match first with
  | Some (word, start, stop, indent) ->
      block_word closer opener acc returned word start stop indent
  | None ->
      block_next closer opener acc returned

and block_next closer opener acc returned =
  match peek () with
  | None ->
      let at = pos () in
      ( List.rev acc,
        {
          term = T_eof;
          term_at = { start = at; stop = at };
          term_indent = Lexer.indent_at at;
        }
      )
  | Some ';' ->
      Lexer.sym1 ();
      block_next closer opener acc returned
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let indent = Lexer.indent_at start in
      let word = Lexer.word () in
      let stop = start + String.length word in
      block_word closer opener acc returned word start stop indent
  | Some _ ->
      after_return_view returned;
      let stat = statement_sym () in
      next_statement closer opener acc stat

and block_word closer opener acc returned word start stop indent =
  match ending_of closer word with
  | Some term ->
      (List.rev acc, { term; term_at = { start; stop }; term_indent = indent })
  | None ->
      after_return_word returned word start stop;
      let stat = statement_word opener word start stop indent in
      next_statement closer opener acc stat

and next_statement closer opener acc stat =
  Lexer.cut ();
  block_next closer opener (stat :: acc) (returned_by stat)

and after_return_word returned word start stop =
  match returned with
  | Some return_at when starts_statement (Lexer.keyword word) ->
      after_return return_at (Lexer.word_view word ~start ~stop)
  | _ ->
      ()

and after_return_view returned =
  match returned with
  | Some return_at ->
      let view = Lexer.view () in
      if starts_statement view.tok then after_return return_at view
  | None ->
      ()

and after_return return_at view =
  soft_at ~region:return_at.start
    ~notes:
      [
        { Parseff.at = Some return_at; text = "this \"return\" ends the block" };
      ]
    ~help:
      "remove the code after \"return\", or write \"do return end\" to return \
       early"
    view
    (Printf.sprintf
       "\"return\" must be the last statement of a block, found %s after it"
       (found view)
    )

(* Before the block's first statement, [kw] must come; a missing one is
   reported, and the word read in its place starts the block. *)
and expect_lead kw opener =
  let name = Lexer.kw_text kw in
  let missing ~from ~upto =
    report ~region:opener.at.start
      (Lexer.make_error ~from ~upto
         ~proposals:[ insert from (" " ^ name) ]
         ~help:
           (Printf.sprintf "add \"%s\" at the end of %s" name
              (what_header opener.kind)
           )
         (Printf.sprintf "missing \"%s\" after %s" name (what_header opener.kind)
         )
      )
  in
  let unexpected view =
    soft_expected ~region:opener.at.start ?help:(token_hint view) view
      ~proposals:(insert view.start (name ^ " ") :: comparison view)
      (Printf.sprintf "\"%s\" after %s" name (what_header opener.kind))
  in
  match peek () with
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let indent = Lexer.indent_at start in
      let nl = Lexer.nl () and prev = Lexer.prev_stop () in
      let word = Lexer.word () in
      let stop = start + String.length word in
      if String.equal word name then
        None
      else if nl then begin
        missing ~from:prev ~upto:stop;
        Some (word, start, stop, indent)
      end else
        let view = Lexer.word_view word ~start ~stop in
        unexpected view;
        if is_terminator view.tok then
          Some (word, start, stop, indent)
        else begin
          skip_to_kw ~first:view ~kw ~err:start ();
          None
        end
  | None ->
      missing ~from:(Lexer.prev_stop ()) ~upto:(pos ());
      None
  | Some _ ->
      let view = Lexer.view () in
      if view.nl then
        missing ~from:(Lexer.prev_stop ()) ~upto:view.stop
      else begin
        unexpected view;
        skip_to_kw ~kw ~err:view.start ()
      end;
      None

and bad_stat start =
  { sdesc = Bad_stat; srange = { start; stop = Lexer.prev_stop () } }

and recovered ?first start error =
  report ~region:start error;
  let last = sync_statement ?first () in
  { sdesc = Bad_stat; srange = { start; stop = last } }

(* A statement whose first word is already read. *)
and statement_word opener word start stop indent =
  match word with
  | "if" -> (
      try if_stat start stop indent with Truncated -> bad_stat start
    )
  | "while" -> (
      try while_stat start stop indent with Truncated -> bad_stat start
    )
  | "do" -> (
      try do_stat start stop indent with Truncated -> bad_stat start
    )
  | "for" -> (
      try for_stat start stop indent with Truncated -> bad_stat start
    )
  | "repeat" -> (
      try repeat_stat start stop indent with Truncated -> bad_stat start
    )
  | "function" -> (
      try function_stat start stop indent with Truncated -> bad_stat start
    )
  | "local" when local_function_next () -> (
      try local_function start with Truncated -> bad_stat start
    )
  | _ -> (
      let before = pos () in
      match Lexer.attempt (fun () -> simple_word opener word start stop) with
      | Ok stat ->
          stat
      | Error err ->
          let first =
            if pos () = before then
              Some (Lexer.word_view word ~start ~stop)
            else
              None
          in
          recovered ?first start err
    )

and local_function_next () =
  match peek () with Some 'f' -> next_word_is "function" | _ -> false

and simple_word opener word start stop =
  let mk sdesc stop = { sdesc; srange = { start; stop } } in
  match word with
  | "return" ->
      return_stat start stop
  | "break" ->
      mk Break stop
  | "goto" ->
      let label = need_name ~what:"a label name after \"goto\"" () in
      mk (Goto label) (Lexer.prev_stop ())
  | "local" ->
      local_names start
  | "end" | "else" | "elseif" | "until" ->
      stray word start stop opener
  | _ when Lexer.is_reserved word ->
      let help =
        match word with
        | "nil" | "true" | "false" | "not" ->
            Some expression_alone_help
        | "then" ->
            Some then_help
        | _ ->
            None
      in
      Lexer.error ~from:start ~upto:stop ?help
        (Printf.sprintf "expected a statement, found %s" (Lexer.quoted word))
  | _ ->
      expr_stat start (suffixes (mk_expr (Name word) { start; stop }))

(* A statement that starts with a token other than a word. *)
and statement_sym () =
  let before = pos () in
  match Lexer.attempt simple_sym with
  | Ok stat ->
      stat
  | Error err ->
      recovered before err

and simple_sym () =
  let start = pos () in
  match peek () with
  | Some '(' ->
      expr_stat start (suffixed ())
  | _ -> (
      let view = Lexer.view () in
      match view.tok with
      | Lexer.Sym Lexer.Dcolon ->
          label_stat start view
      | _ ->
          expected ?help:(statement_help view) ~proposals:(comparison view) view
            "a statement"
    )

and stray word start stop opener =
  let inside =
    match opener with
    | Some outer ->
        Printf.sprintf " in the body of the \"%s\" at %s" outer.kind
          (loc outer.at.start)
    | None ->
        ""
  in
  let help =
    match (opener, word) with
    | Some outer, ("else" | "elseif") when outer.kind = "if" ->
        Some
          "an \"if\" has at most one \"else\", and every \"elseif\" comes \
           before it"
    | Some outer, _ ->
        Some
          (Printf.sprintf "the \"%s\" at %s may be missing its \"end\""
             outer.kind (loc outer.at.start)
          )
    | None, "end" ->
        Some
          "there is no open block here; remove this \"end\" or check the \
           blocks above"
    | None, _ ->
        None
  in
  Lexer.error ~from:start ~upto:stop ?help
    (Printf.sprintf "unexpected \"%s\"%s" word inside)

and condition ~kw opener =
  match header ~region:opener.at.start ~kw expr with
  | Some cond ->
      (cond, Some (kw, opener))
  | None ->
      let at = Lexer.prev_stop () in
      (bad_expr { start = at; stop = at }, None)

and while_stat start stop indent =
  let opener = { kind = "while"; at = { start; stop }; indent } in
  let cond, lead = condition ~kw:Lexer.Do opener in
  let body, ending = block ?lead End_only (Some opener) in
  {
    sdesc = While (cond, body);
    srange = { start; stop = close_end opener ending };
  }

and do_stat start stop indent =
  let opener = { kind = "do"; at = { start; stop }; indent } in
  let body, ending = block End_only (Some opener) in
  { sdesc = Do body; srange = { start; stop = close_end opener ending } }

and if_stat start stop indent =
  let opener = { kind = "if"; at = { start; stop }; indent } in
  let cond, lead = condition ~kw:Lexer.Then opener in
  let body, ending = block ?lead If_branch (Some opener) in
  let rec branches acc (ending : ending) =
    match ending.term with
    | T_elseif ->
        let elseif_opener =
          { kind = "elseif"; at = ending.term_at; indent = ending.term_indent }
        in
        let cond, lead = condition ~kw:Lexer.Then elseif_opener in
        let body, ending = block ?lead If_branch (Some opener) in
        branches ((cond, body) :: acc) ending
    | T_else ->
        note_else_if ending.term_at;
        let body, ending = block End_only (Some opener) in
        (List.rev acc, Some body, ending)
    | _ ->
        (List.rev acc, None, ending)
  in
  let arms, else_body, ending = branches [ (cond, body) ] ending in
  let stop = close_end opener ending in
  { sdesc = If (arms, else_body); srange = { start; stop } }

and for_stat start stop indent =
  let opener = { kind = "for"; at = { start; stop }; indent } in
  let parsed = header ~region:start ~kw:Lexer.Do for_header in
  let lead =
    match parsed with Some _ -> Some (Lexer.Do, opener) | None -> None
  in
  let body, ending = block ?lead End_only (Some opener) in
  let stop = close_end opener ending in
  let sdesc =
    match parsed with
    | Some (`Num (var, first, limit, step)) ->
        Numeric_for (var, first, limit, step, body)
    | Some (`Gen (vars, values)) ->
        Generic_for (vars, values, body)
    | None ->
        Generic_for ([], [ bad_expr opener.at ], body)
  in
  { sdesc; srange = { start; stop } }

and for_header () =
  let var = need_name ~what:"a loop variable after \"for\"" () in
  match peek () with
  | Some '=' ->
      numeric_for_header var
  | Some ',' ->
      generic_for_header var
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let word = Lexer.word () in
      if String.equal word "in" then
        `Gen ([ var ], comma_exprs ())
      else
        bad_loop_after (Lexer.quoted word) ~from:start ~upto:(Lexer.prev_stop ())
  | _ -> (
      let view = Lexer.view () in
      match view.tok with
      | Lexer.Eof ->
          bad_loop_after (found view) ~from:view.start ~upto:view.stop
      | _ ->
          expected view "'=' or \"in\" after the loop variable"
    )

and numeric_for_header var =
  Lexer.assign_or (fun op_start ->
      bad_loop_after "'=='" ~from:op_start ~upto:(op_start + 2)
  );
  let first = expr () in
  expect_comma ();
  let limit = expr () in
  let step =
    if next_is ',' then begin
      Lexer.sym1 ();
      Some (expr ())
    end else
      None
  in
  `Num (var, first, limit, step)

and generic_for_header var =
  let rec names acc =
    if next_is ',' then begin
      Lexer.sym1 ();
      names (need_name ~what:"a loop variable after ','" () :: acc)
    end else
      List.rev acc
  in
  let vars = names [ var ] in
  expect_in ();
  `Gen (vars, comma_exprs ())

and repeat_stat start stop indent =
  let opener = { kind = "repeat"; at = { start; stop }; indent } in
  let repeat_at = opener.at in
  let body, ending = block Until (Some opener) in
  let note =
    { Parseff.at = Some repeat_at; text = "this \"repeat\" is not closed" }
  in
  match ending.term with
  | T_until ->
      let cond =
        list_elem ~line_stop:true ~region:repeat_at.start ~at_end:`Report
          ~stops:(fun _ -> false)
          expr bad_expr
      in
      {
        sdesc = Repeat (body, cond);
        srange = { start; stop = cond.erange.stop };
      }
  | T_end ->
      report
        (Lexer.make_error ~from:ending.term_at.start ~upto:ending.term_at.stop
           ~notes:[ note ]
           ~help:"a \"repeat\" loop ends with \"until\" and a condition"
           (Printf.sprintf
              "expected \"until\" to close the \"repeat\" at %s, found 'end'"
              (loc repeat_at.start)
           )
        );
      {
        sdesc = Repeat (body, bad_expr ending.term_at);
        srange = { start; stop = ending.term_at.stop };
      }
  | _ ->
      let view = Lexer.view () in
      soft_at ~word:`Until ~region:repeat_at.start ~notes:[ note ] view
        (Printf.sprintf
           "expected \"until\" to close the \"repeat\" at %s, found %s"
           (loc repeat_at.start) (found view)
        );
      let at = Lexer.prev_stop () in
      {
        sdesc = Repeat (body, bad_expr { start = at; stop = at });
        srange = { start; stop = at };
      }

and function_signature () =
  if next_is '(' then
    expected
      ~help:
        "an anonymous function is an expression: assign it, as in local f = \
         function(...) ... end"
      (Lexer.view ()) "a function name after \"function\"";
  let first = need_name ~what:"a function name after \"function\"" () in
  let rec path acc =
    if next_is '.' && Lexer.dot () then
      path (need_name ~what:"a name after '.'" () :: acc)
    else
      List.rev acc
  in
  let names = path [ first ] in
  let meth =
    if next_is ':' && Lexer.colon () then
      Some (need_name ~what:"a method name after ':'" ())
    else
      None
  in
  let params = param_list () in
  (names, meth, params)

and function_stat start stop indent =
  let opener = { kind = "function"; at = { start; stop }; indent } in
  let before = pos () in
  match Lexer.attempt function_signature with
  | Error err ->
      let first =
        if pos () = before then
          Some (Lexer.word_view "function" ~start ~stop)
        else
          None
      in
      recovered ?first start err
  | Ok (names, meth, (params, vararg)) ->
      let body, ending = block End_only (Some opener) in
      let stop = close_end opener ending in
      {
        sdesc = Function_stat (names, meth, { params; vararg; body });
        srange = { start; stop };
      }

and local_function_signature () =
  let _ = Lexer.word () in
  let name_start = pos () in
  let name = need_name ~what:"a function name after \"local function\"" () in
  let qualified = reports_qualified_name ~name_start name in
  let params = param_list () in
  (name, qualified, params)

and local_function start =
  let function_start = pos () in
  let opener =
    {
      kind = "function";
      at = { start = function_start; stop = function_start + 8 };
      indent = Lexer.indent_at function_start;
    }
  in
  match Lexer.attempt local_function_signature with
  | Error error ->
      recovered start error
  | Ok (name, qualified, (params, vararg)) ->
      let body, ending = block End_only (Some opener) in
      let stop = close_end opener ending in
      {
        sdesc =
          ( if qualified then
              Bad_stat
            else
              Local_function (name, { params; vararg; body })
          );
        srange = { start; stop };
      }

and local_names start =
  let closes = ref 0 in
  let stops = function
    | Lexer.Sym (Lexer.Comma | Lexer.Assign) ->
        true
    | _ ->
        false
  in
  let rec names acc =
    let var =
      list_elem ~line_stop:true ~skip_word:true ~stops (local_name closes)
        (fun _ -> Bad_var
      )
    in
    if next_is ',' then begin
      Lexer.sym1 ();
      names (var :: acc)
    end else
      List.rev (var :: acc)
  in
  let vars = names [] in
  let stop = Lexer.prev_stop () in
  match (peek (), vars) with
  | Some '(', [ Var (name, None) ] when misplaced_paren () ->
      soft_at
        ~help:
          (Printf.sprintf
             "to declare a local function, write \"local function %s(...)\""
             name
          )
        (Lexer.view ())
        (Printf.sprintf "unexpected '(' after \"local %s\"" name);
      let _, stop =
        funcbody
          {
            kind = "function";
            at = { start; stop };
            indent = Lexer.indent_at (pos ());
          }
      in
      { sdesc = Bad_stat; srange = { start; stop } }
  | Some '=', _ when Lexer.assign () ->
      let values = explist () in
      let stop =
        match List.rev values with last :: _ -> last.erange.stop | [] -> stop
      in
      { sdesc = Local (vars, values); srange = { start; stop } }
  | _ ->
      { sdesc = Local (vars, []); srange = { start; stop } }

and misplaced_paren () = (not (Lexer.nl ())) && not (parses_as_statement ())

and parses_as_statement () =
  let before = Parseff.Diagnostics.length errors in
  Lexer.look_ahead (fun () ->
      match
        Parseff.capture (fun () ->
            match expr_stat (pos ()) (suffixed ()) with
            | _ ->
                true
            | exception Truncated ->
                false
        )
      with
      | Ok parsed ->
          parsed && Parseff.Diagnostics.length errors = before
      | Error _ ->
          false
  )

(* The word after the values, peeked once: it must end the block or start
   the next statement. *)
and return_stat start stop =
  let next_word () =
    match peek () with
    | Some char when Lexer.is_alpha char ->
        Some (Lexer.keyword (peeked_word ()))
    | _ ->
        None
  in
  let word = next_word () in
  let values, word =
    match (peek (), word) with
    | (None | Some ';'), _ ->
        ([], word)
    | _, Some tok when is_terminator tok ->
        ([], word)
    | _ ->
        let values = explist () in
        (values, next_word ())
  in
  let stop =
    match List.rev values with last :: _ -> last.erange.stop | [] -> stop
  in
  let stop, word =
    if next_is ';' then begin
      let semi_start = pos () in
      Lexer.sym1 ();
      (semi_start + 1, next_word ())
    end else
      (stop, word)
  in
  let fail view =
    fail_at ~help:"the values of a \"return\" are separated by ','" view
      (Printf.sprintf "unexpected %s after the return statement" (found view))
  in
  ( match (peek (), word) with
  | None, _ ->
      ()
  | Some _, Some tok ->
      let ends_or_starts_statement =
        is_terminator tok || starts_statement tok
      in
      if not ends_or_starts_statement then fail (Lexer.view ())
  | Some _, None ->
      let view = Lexer.view () in
      if not (starts_statement view.tok) then fail view
  );
  { sdesc = Return values; srange = { start; stop } }

and expr_stat start head =
  let assign lhs =
    let values = explist () in
    let stop =
      match List.rev values with
      | last :: _ ->
          last.erange.stop
      | [] ->
          head.erange.stop
    in
    { sdesc = Assign (lhs, values); srange = { start; stop } }
  in
  let rec targets acc =
    if next_is ',' then begin
      Lexer.sym1 ();
      let target = suffixed () in
      check_target target;
      targets (target :: acc)
    end else
      List.rev acc
  in
  match (peek (), head.edesc) with
  | Some ',', _ ->
      check_target head;
      let lhs = targets [ head ] in
      expect_assign ();
      assign lhs
  | Some '=', (Call _ | Method_call _) ->
      (* A call cannot be assigned to; before ['=='] it is the whole
         statement. *)
      if Lexer.assign () then check_target head;
      { sdesc = Call_stat head; srange = head.erange }
  | Some '=', _ ->
      Lexer.assign_or (fun op_start -> not_a_statement ~at:op_start head);
      check_target head;
      assign [ head ]
  | _, (Call _ | Method_call _) ->
      { sdesc = Call_stat head; srange = head.erange }
  | _ ->
      not_a_statement ~at:(pos ()) head

let one returned =
  Parseff.Ref.set unclosed_hints [];
  Parseff.Ref.set else_ifs [];
  match peek () with
  | None ->
      None
  | Some ';' ->
      Lexer.sym1 ();
      None
  | Some char when Lexer.is_alpha char ->
      let start = pos () in
      let indent = Lexer.indent_at start in
      let word = Lexer.word () in
      let stop = start + String.length word in
      after_return_word !returned word start stop;
      let stat = statement_word None word start stop indent in
      returned := returned_by stat;
      Some stat
  | Some _ ->
      after_return_view !returned;
      let stat = statement_sym () in
      returned := returned_by stat;
      Some stat

(* The parser of each statement of a new chunk, for [Source.parse_each]. The
   first call also reads the start of the chunk. *)
let chunk () =
  Parseff.Diagnostics.clear errors;
  let started = ref false and returned = ref None in
  fun () ->
    if not !started then begin
      Lexer.begin_chunk ();
      started := true
    end;
    Lexer.trim_lines_at (pos ());
    one returned

let error_in source (range : range) fail =
  match
    Parseff.parse ~consume:`Partial source (fun () ->
        Parseff.advance_to range.start;
        (fail () : unit)
    )
  with
  | Error error ->
      error
  | Ok () ->
      assert false

let error_at source (range : range) ?notes ?help msg =
  error_in source range (fun () ->
      Lexer.error ~from:range.start ~upto:range.stop ?notes ?help msg
  )

let expected_at source (range : range) ?notes ?help label =
  error_in source range (fun () ->
      Parseff.expected_token ?notes ?help ~upto:range.stop label
  )
