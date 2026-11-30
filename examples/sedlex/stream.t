The streaming glue lexes on demand through parseff and keeps four tokens. A
rewind to a token it no longer holds starts the lexer again there:

  $ ./stream_probe.exe rewind 1 "let a = 1 2 3 4 5 6"
  a = [1 2 3 4 5 6]
  lexer starts: 2

  $ ./stream_probe.exe rewind 1 "let a = 1 2 3 4 5 6 in b"
  a = [1 2 3 4 5 6] in b
  lexer starts: 1

With [commit] after [let], the second branch is not tried:

  $ ./stream_probe.exe committed 1 "let a = 1 2 3 4 5 6"
  1:20: [error] expected 'in' or a number, found end of input
  1 | ... 5 6
    |        ^
  lexer starts: 1

The backtrack window must hold the whitespace and comments after a token, the
next token, and the character that ends it. Here it is 8 bytes:

  $ ./stream_probe.exe window 1 "1 22222 3"
  1 22222 3
  lexer starts: 1

  $ ./stream_probe.exe window 1 "1 2   # long comment
  > 3"
  1:4: [error] backtrack window of 8 bytes exceeded
  1 | ... 2   # lo...
    |      ^
    * help: call commit or cut earlier, or raise ~backtrack_window
  lexer starts: 1
