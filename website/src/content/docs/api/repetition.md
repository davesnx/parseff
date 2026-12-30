---
title: Repetition and separation
description: Looping constructs for parsing repeated and separated patterns
---

<!-- This file is generated from doc/repetition.mld. Do not edit directly. -->


# Repetition and separation

These combinators handle patterns that repeat: lists, separated values, delimited blocks, and operator chains.


## Basic repetition


### `many`

`Parseff.many` applies a parser zero or more times. Returns a list of results. Always succeeds (returns `[]` if the parser fails immediately).

```ocaml
val many : (unit -> 'a) -> unit -> 'a list
```
```ocaml
let digits () = Parseff.many Parseff.digit ()
(* "123"  -> [1; 2; 3]  *)
(* ""     -> []         *)
(* "abc"  -> []         *)
```

### `many ~at_least:1`

`Parseff.many` with `~at_least:1` requires at least one match. Fails if the parser doesn't succeed at least once.

```ocaml
val many : ?at_least:int -> (unit -> 'a) -> unit -> 'a list
```
```ocaml
let digits1 () = Parseff.many ~at_least:1 Parseff.digit ()
(* "123" -> [1; 2; 3]  *)
(* ""    -> Error      *)
(* "abc" -> Error      *)
```

### `count`

`Parseff.count` applies a parser exactly `n` times. Fails if the parser doesn't match `n` times.

```ocaml
val count : int -> (unit -> 'a) -> unit -> 'a list
```
```ocaml
let three_digits () = Parseff.count 3 Parseff.digit ()
(* "123"  -> [1; 2; 3]  *)
(* "12"   -> Error      *)
```
Useful for fixed-width formats:

```ocaml
let hex_digit () =
  Parseff.satisfy
    (fun c ->
      (c >= '0' && c <= '9')
      || (c >= 'a' && c <= 'f')
      || (c >= 'A' && c <= 'F'))
    ~label:"hex digit"

(* Parse #RRGGBB color *)
let hex_color () =
  let _ = Parseff.char '#' in
  let r = Parseff.count 2 hex_digit () in
  let g = Parseff.count 2 hex_digit () in
  let b = Parseff.count 2 hex_digit () in
  (r, g, b)
(* "#ff00aa" -> (['f';'f'], ['0';'0'], ['a';'a']) *)
```

### Errors at the end of a loop

A loop ends when its parser fails. That failure is recorded, so it can become the error of the whole parse when something later fails at the same position or earlier. For `"12x"`, `many digit` stops at `'x'`, and a following `end_of_input` fails at the same offset: the error is `expected digit or end of input` at offset 2\. A loop that stopped on a half-matched element reports the half-match: `sep_by (fun () -> consume "ab") (fun () -> char ',')` followed by `end_of_input` on `"ab,ab,ax"` reports `expected "b"` at offset 7, not `expected end of input` at offset 5\.


## Separated lists


### `sep_by`

`Parseff.sep_by` parses zero or more elements separated by a separator. The separator's return value is discarded. Always succeeds.

```ocaml
val sep_by : (unit -> 'a) -> (unit -> 'b) -> unit -> 'a list
```
```ocaml
let csv_line () =
  Parseff.sep_by
    (fun () -> Parseff.take_while (fun c -> c <> ',' && c <> '\n'))
    (fun () -> Parseff.char ',')
    ()
(* "a,b,c" -> ["a"; "b"; "c"] *)
(* ""      -> [""]             *)
```

### `sep_by ~at_least:1`

`Parseff.sep_by` with `~at_least:1` requires at least one element.

```ocaml
val sep_by : ?at_least:int -> (unit -> 'a) -> (unit -> 'b) -> unit -> 'a list
```
```ocaml
let csv_line1 () =
  Parseff.sep_by ~at_least:1
    (fun () ->
      Parseff.take_while ~at_least:1
        (fun c -> c <> ',' && c <> '\n')
        ~label:"value")
    (fun () -> Parseff.char ',')
    ()
(* "a,b,c" -> ["a"; "b"; "c"] *)
(* "a"     -> ["a"]           *)
(* ""      -> Error            *)
```

### `sep_by_recover`

`Parseff.sep_by_recover` parses one or more elements separated by a separator, and puts a placeholder in the list for each element that fails. The last argument makes the placeholder: it gets the error and the diagnostics that the failed element recorded, records the errors to keep, and skips the broken element. `~until` ends the list at a closing token, so the list can be empty or end with a separator.

```ocaml
val sep_by_recover : ?until:(unit -> bool) -> 'd Diagnostics.t -> (unit -> 'a) -> (unit -> 'b) -> (error -> 'd Diagnostics.entry list -> 'a) -> unit -> 'a list
```
```ocaml
let digits errors () =
  let _ = Parseff.char '[' in
  let xs =
    Parseff.sep_by_recover errors
      ~until:(fun () -> Parseff.peek_char () = Some ']')
      (fun () -> Some (Parseff.digit ()))
      (fun () -> Parseff.char ',')
      (fun e _ ->
        Parseff.warn ~pos:e.range.start errors e;
        Parseff.skip_while (fun c -> c <> ',' && c <> ']');
        None)
      ()
  in
  let _ = Parseff.char ']' in
  xs
(* "[1,2,3]" -> [Some 1; Some 2; Some 3]               *)
(* "[1,?,3]" -> [Some 1; None; Some 3], with one error *)
(* "[1,2,]"  -> [Some 1; Some 2]                       *)
(* "[]"      -> []                                     *)
```

## Delimiters and terminators


### `between`

`Parseff.between` parses an opening delimiter, then the body, then a closing delimiter. Returns the body's value.

```ocaml
val between : (unit -> 'a) -> (unit -> 'b) -> (unit -> 'c) -> unit -> 'c
```
```ocaml
let parens p =
  Parseff.between
    (fun () -> Parseff.char '(')
    (fun () -> Parseff.char ')')
    p

let parenthesized_digit () =
  parens
    (fun () ->
      Parseff.skip_whitespace ();
      let n = Parseff.digit () in
      Parseff.skip_whitespace ();
      n)
    ()
(* "(42)"   -> 42 *)
(* "( 42 )" -> Error (only parses one digit) *)
```
Works well for bracketed structures:

```ocaml
let braces p =
  Parseff.between
    (fun () -> Parseff.char '{')
    (fun () -> Parseff.char '}')
    p

let brackets p =
  Parseff.between
    (fun () -> Parseff.char '[')
    (fun () -> Parseff.char ']')
    p
```

### `end_by`

`Parseff.end_by` parses zero or more elements, each followed by a separator. Unlike `Parseff.sep_by`, the separator comes **after** each element (including the last).

```ocaml
val end_by : (unit -> 'a) -> (unit -> 'b) -> unit -> 'a list
```
```ocaml
(* Parse semicolon-terminated statements *)
let statements () =
  Parseff.end_by
    (fun () ->
      Parseff.take_while ~at_least:1
        (fun c -> c <> ';' && c <> '\n')
        ~label:"statement")
    (fun () -> Parseff.char ';')
    ()
(* "a;b;c;" -> ["a"; "b"; "c"] *)
(* ""       -> []               *)
```

### `end_by ~at_least:1`

`Parseff.end_by` with `~at_least:1` requires at least one element.

```ocaml
val end_by : ?at_least:int -> (unit -> 'a) -> (unit -> 'b) -> unit -> 'a list
```

## Operator chains

These combinators parse sequences of values joined by operators, handling associativity. They're the standard tool for expression parsing with operator precedence.


### `fold_left`

`Parseff.fold_left` parses one or more values separated by an operator, combining them **left-associatively**. The operator parser returns a function that combines two values. If no elements match, use `~otherwise` to provide a fallback value.

```ocaml
val fold_left : (unit -> 'a) -> (unit -> 'a -> 'a -> 'a) -> ?otherwise:'a -> unit -> 'a
```
```ocaml
(* Parse "1-2-3" as ((1-2)-3) = -4 *)
let subtraction () =
  Parseff.fold_left
    (fun () -> Parseff.digit ())
    (fun () ->
      let _ = Parseff.char '-' in
      fun a b -> a - b)
    ()
(* "1-2-3" -> -4  (left-associative: (1-2)-3) *)
```
With `~otherwise`, returns the fallback if zero elements match:

```ocaml
let maybe_subtract () =
  Parseff.fold_left
    (fun () -> Parseff.digit ())
    (fun () ->
      let _ = Parseff.char '-' in
      fun a b -> a - b)
    ~otherwise:0
    ()
(* "1-2" -> -1 *)
(* ""    -> 0  *)
```

### `fold_right`

`Parseff.fold_right` is like `Parseff.fold_left` but combines **right-associatively**. Use `~otherwise` to provide a fallback value when no elements match. The loop stops after an operator and element that together consume no input, and that pair is not applied.

```ocaml
val fold_right : (unit -> 'a) -> (unit -> 'a -> 'a -> 'a) -> ?otherwise:'a -> unit -> 'a
```
```ocaml
(* Parse "2^3^2" as 2^(3^2) = 512 *)
let power () =
  Parseff.fold_right
    (fun () -> Parseff.digit ())
    (fun () ->
      let _ = Parseff.char '^' in
      fun a b -> int_of_float (float_of_int a ** float_of_int b))
    ()
(* "2^3^2" -> 512  (right-associative: 2^(3^2)) *)
```

### `expression`

`Parseff.expression` parses a whole expression from one operator table, in place of one `fold_left` or `fold_right` for each precedence level. The guide "Expressions with precedence" shows a complete parser.

As in `fold_left`, the loop stops after an infix operator and its right operand that together consume no input, and that operator is not applied. This also applies to `infix_right`.

```ocaml
val expression : operand:(unit -> 'a) -> 'a operator list list -> unit -> 'a
```

## Complete example: JSON array

```ocaml
let integer () =
  let sign = Parseff.optional (fun () -> Parseff.char '-') () in
  let digits =
    Parseff.take_while ~at_least:1 (fun c -> c >= '0' && c <= '9') ~label:"digit"
  in
  let n = int_of_string digits in
  match sign with Some _ -> -n | None -> n

let json_array () =
  let _ = Parseff.char '[' in
  Parseff.skip_whitespace ();
  let values =
    Parseff.sep_by
      (fun () ->
        Parseff.skip_whitespace ();
        let n = integer () in
        Parseff.skip_whitespace ();
        n)
      (fun () -> Parseff.char ',')
      ()
  in
  Parseff.skip_whitespace ();
  let _ = Parseff.char ']' in
  values

let () =
  match Parseff.parse "[1, -2, 3]" json_array with
  | Ok nums ->
      Printf.printf "Sum: %d\n" (List.fold_left ( + ) 0 nums)
  | Error e -> prerr_endline (Parseff.render_error ~name:"array" e)
```