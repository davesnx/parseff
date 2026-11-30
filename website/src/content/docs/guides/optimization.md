---
title: Making parsers fast
description: Techniques for writing high-performance parsers with Parseff
---

# Guide: Making parsers fast

Practical techniques for high-throughput, low-allocation parsers in Parseff.

## Skip instead of allocate

Use [`Parseff.skip_whitespace`](./Parseff.md#val-skip_whitespace) and [`Parseff.skip_while`](./Parseff.md#val-skip_while) whenever you discard the matched bytes:

```ocaml
(* allocates and discards a string *)
let _ = Parseff.whitespace () in
parse_value ()

(* zero allocation *)
Parseff.skip_whitespace ();
parse_value ()
```

## Precompute byte sets with `Charset`

[`Parseff.take_while_in`](./Parseff.md#val-take_while_in), [`Parseff.skip_while_in`](./Parseff.md#val-skip_while_in), [`Parseff.Slice.take_while_in`](./Parseff-Slice.md#val-take_while_in), and [`Parseff.Iter.take_while_in`](./Parseff-Iter.md#val-take_while_in) scan with a precomputed [`Parseff.Charset`](./Parseff-Charset.md), a 256-byte table lookup instead of a predicate call per byte. It pays off on long runs. Build the set once outside the parser:

```ocaml
let is_ident c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_'

let ident_set = Parseff.Charset.of_predicate is_ident

let ident () = Parseff.take_while_in ~at_least:1 ~label:"identifier" ident_set
```

## Use zero-copy slices and fused scanners

[`Parseff.Slice`](./Parseff-Slice.md) borrows the input buffer without allocating substrings under [`Parseff.parse`](./Parseff.md#val-parse), and [`Parseff.sep_by_take`](./Parseff.md#val-sep_by_take) / [`Parseff.Slice.sep_by_take`](./Parseff-Slice.md#val-sep_by_take) scan an entire separated list in one loop instead of entering combinator frames per element:

```
Operation                        Replaces
sep_by_take ~ws ~sep pred        sep_by (take_while ~at_least:1 pred) (skip_while ws; char sep; skip_while ws)
Slice.sep_by_take ~ws ~sep pred  Same, returning Slice.t list instead of string list
```

Elements must be non-empty: on a trailing or doubled separator, `sep_by_take` stops before that separator and its leading whitespace.

```ocaml
let is_digit c = c >= '0' && c <= '9'

let int_of_slice slice =
  let rec loop i acc =
    if i >= Parseff.Slice.length slice then acc
    else
      let c = Parseff.Slice.get slice i in
      loop (i + 1) ((acc * 10) + (Char.code c - Char.code '0'))
  in
  loop 0 0

let parse_ints () =
  Parseff.Slice.sep_by_take ~ws:Parseff.is_whitespace ~sep:',' is_digit
  |> List.map int_of_slice
```

See the [Zero-copy API](./zero-copy.md) reference for details.

## Dispatch with `peek_char` instead of `or_` in tight loops

Each [`Parseff.or_`](./Parseff.md#val-or_) installs a backtracking frame. Inside hot loops, dispatch on [`Parseff.peek_char`](./Parseff.md#val-peek_char) or read a token once and match on it:

```ocaml
let keyword () =
  let w =
    Parseff.take_while ~at_least:1 ~label:"keyword" (fun c ->
        c >= 'a' && c <= 'z')
  in
  match w with
  | "class" | "function" | "let" -> w
  | _ -> Parseff.fail "expected keyword"
```

Reserve `or_` and `one_of` for branches with genuinely distinct structure or outside inner loops. For expression grammars with many operator precedence levels, [`Parseff.precedence`](./Parseff.md#val-precedence) dispatches with a single lookup per operand instead of scanning a table.
