---
title: Error Recovery
description: Report every error in the input, not only the first
---

# Guide: Error recovery

Report every error in the input, not only the first.

A parse stops at the first error. This guide uses `Parseff.capture` and `Parseff.recover` to report every error, and to build a tree with holes where the broken parts were.

## A statement list

The input is a list of statements such as `let x = 1;`. `Parseff.cut` after `let` says that the statement is decided:

```ocaml
type stmt = Let of string * int | Hole

let ws () = Parseff.skip_whitespace ()

let ident () =
  Parseff.take_while ~at_least:1 ~label:"identifier" (fun c ->
      c >= 'a' && c <= 'z')

let integer () =
  int_of_string
    (Parseff.take_while ~at_least:1 ~label:"integer" (fun c ->
         c >= '0' && c <= '9'))

let statement () =
  Parseff.context "statement" (fun () ->
      let _ = Parseff.consume "let" in
      Parseff.cut ();
      ws ();
      let name = ident () in
      ws ();
      let _ = Parseff.char '=' in
      ws ();
      let value = integer () in
      ws ();
      let _ = Parseff.char ';' in
      Let (name, value))

let program body () =
  let stmts =
    Parseff.many
      (fun () ->
        ws ();
        body ())
      ()
  in
  ws ();
  stmts

let input = "let x = 1; let y = ; let z = 3; let = 4;"
```

Without recovery, the parse reports only the first of the two broken statements:

```ocaml
# match Parseff.parse input (program statement) with
  | Ok _ -> ()
  | Error e -> print_endline (Parseff.render_error ~source:input e);;
1:20: [error] expected integer, found ';'
1 | let x = 1; let y = ; let z = 3; let = 4;
  |                    ^
  * while parsing statement, from 1:12
- : unit = ()
```

## `capture`

```ocaml
val capture : (unit -> 'a) -> ('a, error) result
```

`Parseff.capture` runs a parser and returns its failure as a value. On a failure, the position goes back to where `capture` started. Unlike `Parseff.or_`, `capture` also catches the failure of a statement that `cut` decided:

```ocaml
# Parseff.parse "let y = ;" (fun () ->
    Parseff.or_ statement (fun () -> Hole) ())
  |> Result.map_error Parseff.error_message;;
- : (stmt, string) result = Error "expected integer, found ';'"
# Parseff.parse ~consume:`Partial "let y = ;" (fun () ->
    match Parseff.capture statement with
    | Ok _ -> "ok"
    | Error e ->
        Printf.sprintf "%s, back at %d" (Parseff.error_message e)
          (Parseff.position ()));;
- : (string, Parseff.error) result =
Ok "expected integer, found ';', back at 0"
```

## `recover`

```ocaml
val recover :
  error Diagnostics.t ->
  sync:(unit -> unit) ->
  (unit -> 'a) ->
  (error -> 'a) ->
  'a
```

`recover errors ~sync parser hole` runs `parser` with `capture`. On a failure `e`, it records `e` in `errors`, calls `sync ()` to skip to where parsing can continue, and returns `hole e`. Pass the same collector to the runner with `~diagnostics`:

```ocaml
let skip_statement () =
  Parseff.skip_while (fun c -> c <> ';');
  ignore (Parseff.optional (fun () -> Parseff.char ';') ())

let statements errors =
  program (fun () ->
      Parseff.recover errors ~sync:skip_statement statement (fun _ -> Hole))

let show = function
  | Let (name, value) -> Printf.sprintf "%s = %d" name value
  | Hole -> "<hole>"

let run parser input =
  let errors = Parseff.Diagnostics.create () in
  (match Parseff.parse ~diagnostics:errors input (parser errors) with
  | Ok stmts -> print_endline (String.concat "; " (List.map show stmts))
  | Error e -> print_endline (Parseff.render_error ~source:input e));
  List.iter
    (fun { Parseff.Diagnostics.value = e; _ } ->
      print_endline (Parseff.render_error ~source:input e))
    (Parseff.Diagnostics.to_list errors)
```

The parse now succeeds, with a hole for each broken statement and both errors:

```ocaml
# run statements input;;
x = 1; <hole>; z = 3; <hole>
1:20: [error] expected integer, found ';'
1 | let x = 1; let y = ; let z = 3; let = 4;
  |                    ^
  * while parsing statement, from 1:12
1:37: [error] expected identifier, found '='
1 | let x = 1; let y = ; let z = 3; let = 4;
  |                                     ^
  * while parsing statement, from 1:33
- : unit = ()
```

## Choosing a sync point

`sync` decides where parsing continues. A good sync point is a token that ends the broken construct. For a statement it is the `;`, and `skip_statement` consumes it.

In a list, the `,` or `]` after an element belongs to the list, so the skip must stop before it. Use `Parseff.sep_by_recover` here, not `recover`: a hole can be empty, as in `[1, , 3]`, and `recover` always consumes input. `Parseff.skip_nested` skips up to the next `,` or to the `]` that closes the list, and counts the brackets of nested lists. A failing first element gives a hole, so check for `]` first.

```ocaml
let array errors () =
  Parseff.context ~delimited:true "array" (fun () ->
      let _ = Parseff.char '[' in
      ws ();
      let xs =
        if Parseff.peek_char () = Some ']' then []
        else
          Parseff.sep_by_recover errors
            ~sync:(Parseff.skip_nested [ ('[', ']') ] (fun c -> c = ','))
            (fun () -> Some (integer ()))
            (fun () ->
              ws ();
              let _ = Parseff.char ',' in
              ws ())
            (fun _ -> None)
            ()
      in
      ws ();
      let _ = Parseff.char ']' in
      xs)

let run_array input =
  let errors = Parseff.Diagnostics.create () in
  (match Parseff.parse ~diagnostics:errors input (array errors) with
  | Ok xs ->
      print_endline
        (String.concat "; "
           (List.map (function Some n -> string_of_int n | None -> "<hole>") xs))
  | Error e -> print_endline (Parseff.render_error ~source:input e));
  List.iter
    (fun { Parseff.Diagnostics.value = e; _ } ->
      print_endline (Parseff.render_error ~source:input e))
    (Parseff.Diagnostics.to_list errors)
```

```ocaml
# run_array "[1, ?, 3, @]";;
1; <hole>; 3; <hole>
1:5: [error] expected integer, found '?'
1 | [1, ?, 3, @]
  |     ^
  * while parsing array, from 1:1
1:11: [error] expected integer, found '@'
1 | [1, ?, 3, @]
  |           ^
  * while parsing array, from 1:1
- : unit = ()
# run_array "[1, , 3]";;
1; <hole>; 3
1:5: [error] expected integer, found ','
1 | [1, , 3]
  |     ^
  * while parsing array, from 1:1
- : unit = ()
# run_array "[]";;
- : unit = ()
# run_array "[1,]";;
1; <hole>
1:4: [error] expected integer, found ']'
1 | [1,]
  |    ^
  * while parsing array, from 1:1
- : unit = ()
# run_array "[1, ";;
1:5: [error] expected integer, found end of input
1 | [1,
  |     ^
  * while parsing array, from 1:1
- : unit = ()
```

## A list with a closing token

Inside `Parseff.many`, `recover` would read the `}` of a block as a broken statement and skip it, as [Limits](./#limits) explains. Use `Parseff.list` with `~close`. Where `close` is true, `list` runs the statement without recovery, as `many` does, and stops when it fails, so the `}` goes to `Parseff.require`. Make `sync` stop before that token too:

```ocaml
let skip_in_block () =
  Parseff.skip_while (fun c -> c <> ';' && c <> '}');
  ignore (Parseff.optional (fun () -> Parseff.char ';') ());
  ws ()

let block errors () =
  let _ = Parseff.char '{' in
  ws ();
  let stmts =
    Parseff.list errors
      ~close:(fun () -> Parseff.peek_char () = Some '}')
      ~sync:skip_in_block
      (fun () ->
        let s = statement () in
        ws ();
        s)
      (fun _ -> Hole)
      ()
  in
  Parseff.require errors (fun () -> ignore (Parseff.char '}')) ignore;
  stmts
```

A valid block gives the same result as without recovery:

```ocaml
# run block "{ let x = 1; }";;
x = 1
- : unit = ()
# run block "{ let x = ; let y = 2; }";;
<hole>; y = 2
1:11: [error] expected integer, found ';'
1 | { let x = ; let y = 2; }
  |           ^
  * while parsing statement, from 1:3
- : unit = ()
# run block "{ let x = 1 }";;
<hole>
1:13: [error] expected ';', found '}'
1 | { let x = 1 }
  |             ^
  * while parsing statement, from 1:3
- : unit = ()
# run block "{ }";;
- : unit = ()
```

## Limits

**A recovery does not take the place of an alternative.** When `recover`, `sep_by_recover`, `require` or `list` is about to record an error while another branch of an `or_` or `one_of`, the `None` of `optional`, the `~otherwise` of a fold, or another prefix operator or the plain operand of an `expression` operand can still run, the outermost such construct first runs again without recovery. If that run succeeds, the parse goes on with it and records nothing. Otherwise the construct runs once more, and the recovery happens there. Here the second branch reads `"ac"`, so `recover` does not record an error:

```ocaml
# let errors = Parseff.Diagnostics.create () in
  let pair a b () =
    let _ = Parseff.char a in
    let _ = Parseff.char b in
    Printf.sprintf "%c%c" a b
  in
  let r =
    Parseff.parse ~diagnostics:errors "ac"
      (Parseff.or_
         (fun () ->
           Parseff.recover errors ~sync:(fun () -> ()) (pair 'a' 'b')
             (fun _ -> "hole"))
         (pair 'a' 'c'))
  in
  (r, Parseff.Diagnostics.length errors);;
- : (string, Parseff.error) result * int = (Ok "ac", 0)
```

A `commit` or `cut` before the recovery decides the construct, as without the collector, and so does a `cut` in a `context` around the recovery, unless a `capture`, `look_ahead`, `peek_with` or a loop step that no `commit` or `cut` decided lies between the recovery and that context: that frame catches the failure first, so the context does not fail and the construct stays open. So does an earlier recovery in the same branch, which can be one that a loop body or a `capture` undid later (a case of the loop limit below). Thus `optional (fun () -> recover ...)` never recovers. To keep the errors of a branch, recover after the token that selects it, then `commit`. When the run without recovery reaches past the construct with a `commit` or `cut`, or gives out a value of a `*_iter` function, the construct does not run once more: it fails as without the collector.

A parser call inside `d` open choices around one error runs at most `2d + 1` times, or `3d + 1 + l` times when the branch fails after its recovery and runs again without it, where `l` is the number of loops around the recovery that run their step again. A `context` that runs again for a loop, as below, counts as one more such construct. With `d` choices, `c` contexts and `l` loops around one error, a call runs at most `3(d + c) + l + 2` times: a construct can run again from the moment it starts, so the outermost one always runs again first, and inside its run with recovery each inner one runs again at most once. For example, `c` nested contexts with a loop each give `2(d + c) + 1` runs, or `3d + 1 + l + 2c` when the branch fails after its recovery. The whole parse does at most quadratic work. While a construct runs without recovery, `parse_source` keeps its input from the start of the construct, so recovery can need a larger `~backtrack_window`. With the collector, `parse_source` also keeps the input of each `context` from its start until the context ends. A `commit` that commits a choice outside the context, or a value given out by a `*_iter` function, lets it go; a `cut`, or a commit that stays inside the context, does not. A long context can thus fail with `Backtrack_window_exceeded` where the parse without the collector succeeds. With `~trace`, a branch that runs again gives its events again. Do not wrap a recovery function in `try ... with _`: the decision travels as an exception, as a failure does.

**The end of a loop is not an alternative.** `many` stops where its element fails, and whether the input after the loop parses is not known there. Inside `many`, `recover` can recover at the token after the loop and skip it. Use `list` with `~close`.

With the collector, any `context` that holds such a loop is a limit to this, with or without `cut`. Here a loop is the loop of `many`, `sep_by`, `end_by`, `many_iter`, `sep_by_iter`, the steps of `fold_left`, and the operator loop of `precedence` and `expression`; `list` and `fold_right` do not count. Such a context is one more construct that can run again: when a recovery function is about to record an error inside such a loop inside a context, the outermost construct that can run again, a choice or such a context, runs first, from its start without recovery. A context in which a recovery happened does not run again, also when a loop body or a `capture` undid that recovery, as for a choice. A `context` with `cut` that fails inside it during that run seals only what is inside the context. If that run succeeds and reads past the start of the failing iteration of the innermost loop around the recovery, the parse goes on with it and records nothing: the context parsed as without the collector. Otherwise the context runs once more with recovery, and the loop limit holds: for example when the context ends where the loop stops. `cut` still decides what is outside: when the context called it, or a `context` with `cut` inside it failed, and the context fails, the choices and loops outside are sealed, as without the collector. The context does not run once more when the run without recovery reached past it with a `commit`, or gave out a value of a `*_iter` function; then it fails as without the collector, and seals in the same two cases. As a consequence, an error after a context that parses without recovery is not recovered inside it: when the run without recovery reads past the loop, for example with an optional token after it, and the error comes after the context, the parse fails there with no error recorded. Here the `}` stays with the block, without `cut`:

```ocaml
# let errors = Parseff.Diagnostics.create () in
  let statement () =
    let n =
      Parseff.take_while ~at_least:1 ~label:"name" (fun c ->
          c >= 'a' && c <= 'z')
    in
    let _ = Parseff.char ';' in
    n
  in
  let block () =
    Parseff.context "block" (fun () ->
        let _ = Parseff.char '{' in
        let l =
          Parseff.many
            (fun () ->
              Parseff.recover errors ~sync:(fun () -> ()) statement
                (fun _ -> "hole"))
            ()
        in
        let _ = Parseff.char '}' in
        l)
  in
  let r = Parseff.parse ~diagnostics:errors "{a;b;}" block in
  (r, Parseff.Diagnostics.length errors);;
- : (string list, Parseff.error) result * int = (Ok ["a"; "b"], 0)
```

The same holds for a step of a fold after the first element, a recovery function in an operator parser, `capture`, which returns `Error e` where the parse without the collector fails, and an operand after an infix operator: the other operators are not tried first. With `+` and `++` on one level, `"1++"` reads as `1 + hole` with the collector; make each operator token take the longest match.

**A branch that recovers and then fails runs again without recovery.** When a branch of `or_`, `one_of` or `optional`, a step of a repetition or a fold, or an operand of `precedence` or `expression` recovers and then fails, the construct removes the errors recorded in it, runs it again without recovery, and goes on as without the collector: the next alternative runs, or the repetition ends. Inside `look_ahead` and `peek_with`, the recovery functions do not recover.

**`cut` and `commit` reach past a recovery.** A `cut` or `commit` inside `recover`, `sep_by_recover` or `require` seals the enclosing frames as it does without the collector. Thus a parse with the collector that returns `Ok v` and records no error returns `Ok v` without it.

**`recover` always consumes input.** Here `sync` does nothing, and `recover` skips the `;` where the second statement failed. To continue without consuming input, use `capture`.

```ocaml
# let errors = Parseff.Diagnostics.create () in
  Parseff.parse ~diagnostics:errors "let x = 1; let y = ; let z = 3;"
    (program (fun () ->
         Parseff.recover errors ~sync:(fun () -> ()) statement (fun _ -> Hole)))
  |> Result.map (List.map show);;
- : (string list, Parseff.error) result = Ok ["x = 1"; "<hole>"; "z = 3"]
```

**A failure at the end of the input is not recovered.** The parse fails as it would without `recover`, with one error. Recorded, the failure would give a second error where the enclosing construct expects more input. A failure is at the end when its error range starts there too, so a `fail ~from` an earlier position is recovered. `sep_by_recover` and `list` follow the same rule: the element fails as in `sep_by` and `many`, so the list ends before it. `capture` returns such a failure as any other:

```ocaml
# let errors = Parseff.Diagnostics.create () in
  let sum () =
    let a = integer () in
    ws ();
    let _ = Parseff.char '+' in
    ws ();
    a + Parseff.recover errors ~sync:(fun () -> ()) integer (fun _ -> 0)
  in
  let r = Parseff.parse ~diagnostics:errors "1 +" sum in
  (Result.map_error Parseff.error_message r, Parseff.Diagnostics.length errors);;
- : (int, string) result * int =
(Error "expected integer, found end of input", 0)
```

**`recover` keeps only the error of the parser.** The errors that the parser recorded before it failed are removed, such as an `unfinished string` that then makes the statement fail. To keep them, pass `~record:(fun e inner -> ...)`: it replaces the recording of `e`, and `inner` holds the removed errors. `sep_by_recover` takes the same `~record`.

**A recovered error keeps the contexts around `recover`.** Inside a `context ~delimited:true`, `Parseff.render_error` shows the whole enclosing construct for each recovered error. Pass `~outer:false` to keep only the contexts that the parser opened.

**Without the collector, `recover` does not recover.** When the runner did not get the collector, `recover` and `sep_by_recover` call the parser directly, and `warn` records nothing when the runner got no collector. The parse stops at the first error, as without recovery, so one parser can check an input or report all of its errors:

```ocaml
# Parseff.parse input (statements (Parseff.Diagnostics.create ()))
  |> Result.map_error Parseff.error_message;;
- : (stmt list, string) result = Error "expected integer, found ';'"
```

**A trace shows each recovered failure.** With `~trace`, each failure that `capture`, `recover` or `sep_by_recover` catches gives a `Captured` event, and `Parseff.print_trace` prints it as a `captured` line:

```ocaml
# let errors = Parseff.Diagnostics.create () in
  Parseff.parse ~diagnostics:errors
    ~trace:(Parseff.print_trace Format.std_formatter)
    "let y = ;" (statements errors)
  |> Result.is_ok;;
statement @0
statement failed @8 (from @0)
captured @0: expected integer, found ';'
statement @9
statement failed @9 (from @9)
- : bool = true
```

**In streaming, `capture` keeps its input.** A construct longer than `~backtrack_window` fails with `Backtrack_window_exceeded`.
