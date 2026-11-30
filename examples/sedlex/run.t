sedlex lexes the input and parseff parses the tokens. Errors from both point
at the original text.

  $ ./main.exe "1 + 2 * 3"
  (+ 1 (* 2 3)) = 7

  $ ./main.exe "-(1 - 4) / 2  # trailing comment"
  (/ (- (- 1 4)) 2) = 1.5

sedlex matches Unicode identifiers, and parseff underlines them by terminal
cells:

  $ ./main.exe "let 半径 = 2 in let π = 3.14159 in π * 半径 * 半径"
  (let 半径 2 (let π 3.14159 (* (* π 半径) 半径))) = 12.5664

  $ ./main.exe "let 半径 = 2 in 半径 * 直径"
  1:20: [error] unbound variable 直径
  1 | let 半径 = 2 in 半径 * 直径
    |                        ^^^^
    * while parsing let binding, from 1:1

  $ ./main.exe "let x = 1 in x + y"
  1:18: [error] unbound variable y
  1 | let x = 1 in x + y
    |                  ^
    * while parsing let binding, from 1:1

  $ ./main.exe "let x = in 3"
  1:9: [error] expected an expression, found 'in'
  1 | let x = in 3
    |         ^^
    * while parsing let binding, from 1:1

  $ ./main.exe "let a = 1 in let b = (a"
  1:24: [error] expected ')' or an operator, found end of input
  1 | let a = 1 in let b = (a
    |                        ^
    * while parsing parenthesized expression, from 1:22
    * while parsing let binding, from 1:14
    * while parsing let binding, from 1:1

  $ ./main.exe "1 + 2 3"
  1:7: [error] expected an operator or end of input, found '3'
  1 | 1 + 2 3
    |       ^

Input that no sedlex rule matches, including invalid UTF-8, becomes an Invalid
token, which the parser reports like any other unexpected token:

  $ ./main.exe "let λ = 1 in λ @ 2"
  1:16: [error] expected an operator or end of input, found '@'
  1 | let λ = 1 in λ @ 2
    |                ^
    * while parsing let binding, from 1:1

  $ ./main.exe "$(printf '1 + \342\202')"
  1:5: [error] expected an expression, found '\xE2\x82'
  1 | 1 + \xE2\x82
    |     ^^^^^^^^

The Invalid token holds only the bytes that do not decode:

  $ ./main.exe "$(printf '1 + \377 2')"
  1:5: [error] expected an expression, found '\xFF'
  1 | 1 + \xFF 2
    |     ^^^^

  $ ./main.exe "$(printf '1 +\n  (2 *\n   3')"
  3:5: [error] expected ')' or an operator, found end of input
  2 |     (2 *
    | ╭───╯
  3 | │    3
    | ╰─────^
    * while parsing parenthesized expression, from 2:3

Errors quote tokens as they appear in the input:

  $ ./main.exe "1 1234567"
  1:3: [error] expected an operator or end of input, found '1234567'
  1 | 1 1234567
    |   ^^^^^^^

  $ ./main.exe "1 → 2"
  1:3: [error] expected an operator or end of input, found '→'
  1 | 1 → 2
    |   ^

  $ ./main.exe "$(printf '1 \001')"
  1:3: [error] expected an operator or end of input, found '\x01'
  1 | 1 \x01
    |   ^^^^

Without exactly one argument, main.exe prints its usage:

  $ ./main.exe
  usage: main.exe [--window W] [--source N | --push N] (EXPRESSION | --file PATH)
  [2]

  $ ./main.exe --source 0 "1 + 2"
  usage: main.exe [--window W] [--source N | --push N] (EXPRESSION | --file PATH)
  [2]

The lexer reads the input through parseff, so the same parser runs on
streamed input. [--source N] pulls chunks of N bytes, [--push N] pushes them.
Errors are the same; the excerpt shows only the input the stream still holds:

  $ ./main.exe --source 1 "let a = 1 in let b = (a"
  1:24: [error] expected ')' or an operator, found end of input
  1 | ...(a
    |      ^
    * while parsing parenthesized expression, from 1:22
    * while parsing let binding, from byte 13
    * while parsing let binding, from byte 0

  $ ./main.exe --push 2 "let 半径 = 2 in let π = 3.14159 in π * 半径 * 半径"
  (let 半径 2 (let π 3.14159 (* (* π 半径) 半径))) = 12.5664

  $ ./main.exe --source 3 "$(printf '1 + \342\202')"
  1:5: [error] expected an expression, found '\xE2\x82'
  1 | ... + \xE2\x82
    |       ^^^^^^^^

A byte that cannot continue a character ends the Invalid token, so the lexer
reads no further than the window a valid token needs:

  $ ./main.exe --window 3 --push 1 "$(printf '1 +\360ABC')"
  1:4: [error] expected an expression, found '\xF0'
  1 | ... +\xF0A...
    |      ^^^^

Every case above gives the same message streamed:

  $ for input in "1 + 2 * 3" "-(1 - 4) / 2  # trailing comment" \
  >   "let 半径 = 2 in 半径 * 直径" "let x = 1 in x + y" "let x = in 3" \
  >   "let a = 1 in let b = (a" "1 + 2 3" "let λ = 1 in λ @ 2" \
  >   "$(printf '1 + \342\202')" "$(printf '1 + \377 2')" \
  >   "$(printf '1 +\n  (2 *\n   3')" "1 1234567" "1 → 2" "$(printf '1 \001')"; do
  >   for mode in "--source 1" "--push 1" "--source 5"; do
  >     [ "$(./main.exe $mode "$input" | head -1)" = "$(./main.exe "$input" | head -1)" ] \
  >       || echo "differs: $mode $input"
  >   done
  > done
