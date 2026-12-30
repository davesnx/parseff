open Parseff

let recovering d ~sync ~hole p () = recover d ~sync p (fun _ -> hole)

let errors d =
  List.map
    (fun { Diagnostics.value = e; _ } -> (e.range.start, error_message e))
    (Diagnostics.to_list d)

let renders ~input d =
  List.map
    (fun { Diagnostics.value = e; _ } ->
      render_error ~name:"input" ~source:input e
    )
    (Diagnostics.to_list d)

let show_error = function
  | Ok _ ->
      "Ok"
  | Error e ->
      Printf.sprintf "Error at %d: %s" e.range.start (error_message e)

let errs = Alcotest.(list (pair int string))

type elt = Int of int | Str of string | Hole

let pp_elt = function
  | Int n ->
      string_of_int n
  | Str s ->
      Printf.sprintf "%S" s
  | Hole ->
      "<hole>"

let show_list pp = function
  | Ok xs ->
      "Ok [" ^ String.concat "; " (List.map pp xs) ^ "]"
  | Error e ->
      show_error (Error e)

let is_digit c = c >= '0' && c <= '9'
let ws () = skip_whitespace ()
let integer () = int_of_string (take_while ~at_least:1 ~label:"integer" is_digit)
let int_elem () = Int (integer ())

let comma () =
  ws ();
  ignore (char ',');
  ws ()

let array elem () =
  context ~delimited:true "array" (fun () ->
      ignore (char '[');
      ws ();
      let xs =
        if peek_char () = Some ']' then
          []
        else
          sep_by elem comma ()
      in
      ws ();
      ignore (char ']');
      xs
  )

let skip_elem () = skip_while (fun c -> c <> ',' && c <> ']')

let test_grammar1 () =
  let input = "[1, ?, 3, @]" in
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d input
      (array (recovering d ~sync:skip_elem ~hole:Hole int_elem))
  in
  Alcotest.(check string)
    "value" "Ok [1; <hole>; 3; <hole>]" (show_list pp_elt r);
  Alcotest.check errs "errors"
    [ (4, "expected integer, found '?'"); (10, "expected integer, found '@'") ]
    (errors d);
  Alcotest.(check (list string))
    "rendered"
    [
      "input:1:5: [error] expected integer, found '?'\n\
       1 | [1, ?, 3, @]\n\
      \  |     ^\n\
      \  * while parsing array, from 1:1";
      "input:1:11: [error] expected integer, found '@'\n\
       1 | [1, ?, 3, @]\n\
      \  |           ^\n\
      \  * while parsing array, from 1:1";
    ]
    (renders ~input d)

let capture_elem d () =
  match capture int_elem with
  | Ok v ->
      v
  | Error e ->
      warn ~pos:e.range.start d e;
      skip_elem ();
      Hole

let entries d =
  List.map
    (fun { Diagnostics.pos; value = e } -> (pos, error_message e))
    (Diagnostics.to_list d)

let test_empty_element () =
  let case input value errors =
    let d = Diagnostics.create () in
    let r = parse ~diagnostics:d input (array (capture_elem d)) in
    Alcotest.(check string) (input ^ ": value") value (show_list pp_elt r);
    Alcotest.check errs (input ^ ": entries") errors (entries d)
  in
  case "[]" "Ok []" [];
  case "[1, , 3]" "Ok [1; <hole>; 3]" [ (4, "expected integer, found ','") ];
  case "[1, ]" "Ok [1; <hole>]" [ (4, "expected integer, found ']'") ];
  case "[1, ?, 3, @]" "Ok [1; <hole>; 3; <hole>]"
    [ (4, "expected integer, found '?'"); (10, "expected integer, found '@'") ]

let test_recover_skips_delimiter () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "[1, , 3]"
      (array (recovering d ~sync:skip_elem ~hole:Hole int_elem))
  in
  Alcotest.(check string)
    "value" "Error at 6: expected ',' or ']', found '3'" (show_list pp_elt r);
  Alcotest.check errs "entries"
    [ (4, "expected integer, found ','") ]
    (entries d)

let test_recover_range_after_input () =
  let input = String.init 50 (fun i -> Char.chr (Char.code 'a' + (i mod 26))) in
  let body d ahead () =
    ignore (take 2);
    recover d
      ~sync:(fun () -> ())
      (fun () ->
        let p = position () in
        fail ~from:(p + ahead) ~upto:(p + ahead + 1) "ahead"
      )
      (fun _ -> ());
    let p = position () in
    skip_while (fun _ -> true);
    (p, position ())
  in
  let show = function
    | Ok (p, stop) ->
        Printf.sprintf "pos=%d end=%d" p stop
    | Error e ->
        "Error " ^ error_message e
  in
  List.iter
    (fun (ahead, expected) ->
      let d = Diagnostics.create () in
      Alcotest.(check string)
        (Printf.sprintf "memory, ahead %d" ahead)
        expected
        (show (parse ~diagnostics:d input (body d ahead)));
      let d = Diagnostics.create () in
      let source =
        Source.of_seq (Seq.map (String.make 1) (String.to_seq input))
      in
      Alcotest.(check string)
        (Printf.sprintf "stream, ahead %d" ahead)
        expected
        (show
           (parse_source ~backtrack_window:16 ~diagnostics:d source
              (body d ahead)
           )
        )
    )
    [
      (0, "pos=3 end=50");
      (1, "pos=4 end=50");
      (20, "pos=23 end=50");
      (47, "pos=50 end=50");
      (48, "pos=50 end=50");
      (100, "pos=50 end=50");
      (100000, "pos=50 end=50");
    ]

type stmt = Let of string * int | SHole

let pp_stmt = function
  | Let (n, v) ->
      Printf.sprintf "Let(%s,%d)" n v
  | SHole ->
      "<hole>"

let ident () =
  take_while ~at_least:1 ~label:"identifier" (fun c -> c >= 'a' && c <= 'z')

let stmt () =
  context "statement" (fun () ->
      ignore (consume "let");
      cut ();
      ws ();
      let name = ident () in
      ws ();
      ignore (char '=');
      ws ();
      let v = integer () in
      ws ();
      ignore (char ';');
      Let (name, v)
  )

let skip_stmt () =
  skip_while (fun c -> c <> ';');
  ignore (char ';')

let program body () =
  let xs =
    many
      (fun () ->
        ws ();
        body ()
      )
      ()
  in
  ws ();
  xs

let grammar2_input = "let x = 1; let y = ; let z = 3; let = 4;"

let grammar2_renders =
  [
    "input:1:20: [error] expected integer, found ';'\n\
     1 | let x = 1; let y = ; let z = 3; let = 4;\n\
    \  |                    ^\n\
    \  * while parsing statement, from 1:12";
    "input:1:37: [error] expected identifier, found '='\n\
     1 | let x = 1; let y = ; let z = 3; let = 4;\n\
    \  |                                     ^\n\
    \  * while parsing statement, from 1:33";
  ]

let grammar2_errors =
  [
    (19, "expected integer, found ';'"); (36, "expected identifier, found '='");
  ]

let test_grammar2 () =
  let input = grammar2_input in
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d input
      (program (recovering d ~sync:skip_stmt ~hole:SHole stmt))
  in
  Alcotest.(check string)
    "value" "Ok [Let(x,1); <hole>; Let(z,3); <hole>]" (show_list pp_stmt r);
  Alcotest.check errs "errors" grammar2_errors (errors d);
  Alcotest.(check (list string)) "rendered" grammar2_renders (renders ~input d)

let test_grammar2_streaming () =
  let input = grammar2_input in
  let chunks =
    List.to_seq
      (List.init (String.length input) (fun i -> String.make 1 input.[i]))
  in
  let d = Diagnostics.create () in
  let r =
    parse_source ~diagnostics:d (Source.of_seq chunks)
      (program (recovering d ~sync:skip_stmt ~hole:SHole stmt))
  in
  Alcotest.(check string)
    "value" "Ok [Let(x,1); <hole>; Let(z,3); <hole>]" (show_list pp_stmt r);
  Alcotest.check errs "errors" grammar2_errors (errors d);
  Alcotest.(check (list string)) "rendered" grammar2_renders (renders ~input d)

let any_elem () =
  or_ int_elem
    (fun () ->
      ignore (char '"');
      let s = take_while (fun c -> c <> '"') in
      ignore (char '"');
      Str s
    )
    ()

let test_stale_failure () =
  let run input =
    let d = Diagnostics.create () in
    let r =
      parse ~diagnostics:d input
        (array (recovering d ~sync:skip_elem ~hole:Hole any_elem))
    in
    (show_list pp_elt r, errors d)
  in
  let case input value errors =
    Alcotest.(check (pair string errs)) input (value, errors) (run input)
  in
  case "[1, 2, 3] x" "Error at 9: expected end of input, found ' '" [];
  case "[\"ab, 2, 3]" "Error at 11: expected '\"', found end of input" [];
  case "[\"ab, 2, 3] x" "Error at 13: expected '\"', found end of input" [];
  case "[\"ab, 2, 3" "Error at 10: expected '\"', found end of input" [];
  case "[?, 2, 3 x" "Error at 9: expected ',' or ']', found 'x'"
    [ (1, "expected integer or '\"', found '?'") ]

let same_error input p =
  let direct = parse ~consume:`Partial input p in
  let captured =
    parse ~consume:`Partial input (fun () ->
        match capture p with Ok _ -> None | Error e -> Some e
    )
  in
  match (direct, captured) with
  | Error expected, Ok (Some e) ->
      Alcotest.(check bool) (input ^ ": same error value") true (expected = e);
      Alcotest.(check string)
        (input ^ ": same rendering")
        (render_error expected) (render_error e)
  | _ ->
      Alcotest.fail (input ^ ": expected a failure in both runs")

type custom_error += Too_big of int

let test_error_value () =
  same_error "abx" (fun () ->
      or_ (fun () -> consume "abc") (fun () -> consume "abd") ()
  );
  same_error "[1, x]" (array int_elem);
  same_error grammar2_input (program stmt);
  same_error "300" (fun () ->
      let start = position () in
      let n = integer () in
      if n > 255 then
        fail ~from:start ~notes:[ { at = None; text = "0 to 255" } ] "too big"
      else
        n
  );
  let custom =
    parse "[1, 300]" (fun () ->
        match
          capture
            (array (fun () ->
                 let n = integer () in
                 if n > 255 then
                   error (Too_big n)
                 else
                   n
             )
            )
        with
        | Ok _ ->
            None
        | Error e ->
            ignore (take_while (fun _ -> true));
            Some e
    )
  in
  match custom with
  | Ok
      (Some
         { kind = Custom (Too_big 300); range = { start = 7; _ }; contexts; _ }
        ) ->
      Alcotest.(check (list string))
        "custom contexts" [ "array" ]
        (List.map (fun (c : context) -> c.name) contexts)
  | _ ->
      Alcotest.fail "expected a captured Too_big 300 at 7"

let test_success () =
  let r =
    parse "abc" (fun () ->
        let v = capture (fun () -> consume "ab") in
        let p = position () in
        ignore (char 'c');
        (v, p)
    )
  in
  match r with
  | Ok (Ok "ab", 2) ->
      ()
  | _ ->
      Alcotest.fail "expected Ok \"ab\" at position 2"

let test_success_keeps_failures () =
  let digits () = many (fun () -> satisfy ~label:"digit" is_digit) () in
  let direct () =
    ignore (digits ());
    char ','
  in
  let wrapped () =
    ignore (capture digits);
    char ','
  in
  Alcotest.(check string)
    "same as direct call"
    (show_error (parse "12x" direct))
    (show_error (parse "12x" wrapped));
  Alcotest.(check string)
    "message" "Error at 2: expected digit or ',', found 'x'"
    (show_error (parse "12x" wrapped))

let test_failure_restores () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "ab" (fun () ->
        let e =
          capture (fun () ->
              ignore (char 'a');
              warn d "inside";
              ignore (char 'b');
              char 'c'
          )
        in
        let p = position () in
        (e, p, take_while (fun _ -> true))
    )
  in
  ( match r with
  | Ok (Error e, 0, "ab") ->
      Alcotest.(check string)
        "error" "expected 'c', found end of input" (error_message e);
      Alcotest.(check int) "at" 2 e.range.start
  | _ ->
      Alcotest.fail "expected Error at 2, position 0"
  );
  Alcotest.(check int) "diagnostics rolled back" 0 (Diagnostics.length d)

let test_failure_forgotten () =
  Alcotest.(check string)
    "recovered failure does not win" "Error at 0: expected 'x', found 'ab'"
    (show_error
       (parse "ab" (fun () ->
            ignore
              (capture (fun () ->
                   ignore (char 'a');
                   ignore (char 'b');
                   char 'c'
               )
              );
            char 'x'
        )
       )
    );
  Alcotest.(check string)
    "earlier failure kept" "Error at 1: expected 'y' or 'z', found 'b'"
    (show_error
       (parse "ab" (fun () ->
            ignore
              (optional
                 (fun () ->
                   ignore (char 'a');
                   char 'z'
                 )
                 ()
              );
            ignore (capture (fun () -> char 'q'));
            ignore (char 'a');
            char 'y'
        )
       )
    )

let test_cut_does_not_escape () =
  let p () =
    or_
      (fun () ->
        ignore
          (capture (fun () ->
               ignore (char 'a');
               cut ();
               char 'b'
           )
          );
        consume "zz"
      )
      (fun () -> consume "ax")
      ()
  in
  Alcotest.(check (result string string))
    "outer or_ backtracks" (Ok "ax")
    (Result.map_error error_message (parse "ax" p));
  let q () =
    context "outer" (fun () ->
        or_
          (fun () ->
            ignore
              (capture (fun () ->
                   cut ();
                   commit ();
                   char 'b'
               )
              );
            consume "zz"
          )
          (fun () -> consume "ax")
          ()
    )
  in
  Alcotest.(check (result string string))
    "cut in outer context" (Ok "ax")
    (Result.map_error error_message (parse "ax" q))

let test_default_keeps_rewind_point () =
  let sealed advance =
    Result.map_error error_message
      (parse "ax" (fun () ->
           or_
             (fun () ->
               ignore
                 (capture (fun () ->
                      ignore (char 'a');
                      advance ();
                      char 'b'
                  )
                 );
               consume "zz"
             )
             (fun () -> consume "ax")
             ()
       )
      )
  in
  let reached = Alcotest.(result string string) in
  Alcotest.check reached "cut does not reach past capture" (Ok "ax") (sealed cut);
  Alcotest.check reached "commit does not reach past capture" (Ok "ax")
    (sealed commit);
  let retried advance =
    Result.map_error error_message
      (parse "abcd" (fun () ->
           match
             capture (fun () ->
                 ignore (consume "ab");
                 advance ();
                 ignore (char '!')
             )
           with
           | Ok () ->
               (-1, "")
           | Error _ ->
               let start = position () in
               (start, consume "abcd")
       )
      )
  in
  let retry = Alcotest.(result (pair int string) string) in
  Alcotest.check retry "after a cut, the alternative runs from the start"
    (Ok (0, "abcd"))
    (retried cut);
  Alcotest.check retry "after a commit, the alternative runs from the start"
    (Ok (0, "abcd"))
    (retried commit);
  let recovered advance =
    let d = Diagnostics.create () in
    let seen = ref [] in
    let statement () =
      recover d
        ~sync:(fun () ->
          seen := position () :: !seen;
          skip_while (fun c -> c <> ';');
          ignore (optional (fun () -> char ';') ())
        )
        (fun () ->
          ignore
            (recover d
               ~sync:(fun () -> skip_while (fun c -> c <> ',' && c <> ';'))
               (fun () -> ignore (consume "ab"))
               ignore
            );
          ignore (char ',');
          advance ();
          ignore (consume "cd");
          ignore (char ';')
        )
        ignore
    in
    let r =
      parse ~diagnostics:d "ab,cd;xx,cd?ab,cd;ab,c;" (fun () ->
          List.length (many statement ())
      )
    in
    (Result.map_error error_message r, List.rev !seen, errors d)
  in
  let output =
    Alcotest.(triple (result int string) (list int) (list (pair int string)))
  in
  let expected =
    ( Ok 3,
      [ 6; 18 ],
      [ (11, "expected ';', found '?'"); (22, "expected \"d\", found ';'") ]
    )
  in
  Alcotest.check output "recovery with cut" expected (recovered cut);
  Alcotest.check output "recovery with commit" expected (recovered commit);
  Alcotest.check output "recovery without either" expected (recovered ignore)

let test_release_cut_in_context_does_not_escape () =
  let p () =
    or_
      (fun () ->
        ignore
          (capture ~release:true (fun () ->
               context "inner" (fun () ->
                   ignore (char 'a');
                   cut ();
                   char 'b'
               )
           )
          );
        consume "zz"
      )
      (fun () -> consume "ax")
      ()
  in
  Alcotest.(check (result string string))
    "outer or_ backtracks" (Ok "ax")
    (Result.map_error error_message (parse "ax" p));
  let q () =
    or_
      (fun () ->
        ignore
          (capture ~release:true (fun () ->
               ignore (char 'a');
               commit ();
               char 'b'
           )
          );
        consume "zz"
      )
      (fun () -> consume "ax")
      ()
  in
  Alcotest.(check (result string string))
    "commit does not seal the outer or_" (Ok "ax")
    (Result.map_error error_message (parse "ax" q))

let test_release_cut_passes_capture () =
  let p inner () =
    or_
      (fun () ->
        ignore
          (inner (fun () ->
               ignore (char 'a');
               cut ();
               char 'b'
           )
          );
        consume "zz"
      )
      (fun () -> consume "ax")
      ()
  in
  let run inner = Result.map_error error_message (parse "ax" (p inner)) in
  Alcotest.(check (result string string))
    "outer or_ is sealed" (Error "expected \"zz\", found 'x'")
    (run (fun body -> capture ~release:true body));
  Alcotest.(check (result string string))
    "a default capture outside stops the cut" (Ok "ax")
    (run (fun body -> capture (fun () -> capture ~release:true body)))

let test_release_moves_rewind_point () =
  let d = Diagnostics.create () in
  let body cell advance () =
    warn d "before";
    Ref.set cell 1;
    ignore (consume "ab");
    advance ();
    warn d "after";
    Ref.set cell 2;
    ignore (consume "cd");
    char '!'
  in
  let run ?release advance =
    let cell = Ref.create 0 in
    let r =
      parse ~diagnostics:d ~consume:`Partial "abcd?" (fun () ->
          let r = capture ?release (body cell advance) in
          (show_error r, position (), Ref.get cell)
      )
    in
    ( Result.get_ok r,
      List.map (fun (e : _ Diagnostics.entry) -> e.value) (Diagnostics.to_list d)
    )
  in
  let outcome = Alcotest.(pair (triple string int int) (list string)) in
  let failure = "Error at 4: expected '!', found '?'" in
  let start = ((failure, 0, 0), []) in
  let moved = ((failure, 2, 1), [ "before" ]) in
  Alcotest.check outcome "default, commit" start (run commit);
  Alcotest.check outcome "default, cut" start (run cut);
  Alcotest.check outcome "release:false, cut" start (run ~release:false cut);
  let run = run ~release:true in
  Alcotest.check outcome "without commit" start (run ignore);
  Alcotest.check outcome "commit" moved (run commit);
  Alcotest.check outcome "cut" moved (run cut);
  Alcotest.check outcome "commit inside look_ahead" start
    (run (fun () -> look_ahead commit));
  Alcotest.check outcome "cut inside look_ahead" start
    (run (fun () -> look_ahead cut));
  Alcotest.check outcome "commit seals an inner or_ only" start
    (run (fun () -> or_ commit ignore ()));
  Alcotest.check outcome "cut reaches through an inner or_" moved
    (run (fun () -> or_ cut ignore ()));
  Alcotest.check outcome "a default capture inside stops the cut" start
    (run (fun () -> ignore (capture cut)));
  Alcotest.check outcome "a default capture inside stops the commit" start
    (run (fun () -> ignore (capture commit)))

let test_release_cut_moves_outer_captures () =
  let run ~outer =
    let r =
      parse ~consume:`Partial "abc?" (fun () ->
          let outer =
            capture ~release:outer (fun () ->
                ignore (char 'a');
                let inner =
                  capture ~release:true (fun () ->
                      ignore (char 'b');
                      cut ();
                      ignore (char 'c')
                  )
                in
                ignore (char '!');
                inner
            )
          in
          (show_error outer, position ())
      )
    in
    Result.map_error error_message r
  in
  Alcotest.(check (result (pair string int) string))
    "outer release capture rewinds to the cut"
    (Ok ("Error at 3: expected '!', found '?'", 2))
    (run ~outer:true);
  Alcotest.(check (result (pair string int) string))
    "outer default capture rewinds to its start"
    (Ok ("Error at 3: expected '!', found '?'", 0))
    (run ~outer:false)

let test_release_recover_syncs_from_commit () =
  let run ?release () =
    let d = Diagnostics.create () in
    let seen = ref (-1) in
    let r =
      parse ~diagnostics:d ~consume:`Partial "ab?;z" (fun () ->
          recover ?release d
            ~sync:(fun () ->
              seen := position ();
              skip_while (fun c -> c <> ';')
            )
            (fun () ->
              ignore (consume "ab");
              commit ();
              ignore (char '!')
            )
            (fun _ -> ());
          position ()
      )
    in
    (Result.map_error error_message r, !seen, entries d)
  in
  let outcome = Alcotest.(triple (result int string) int errs) in
  let entry = [ (2, "expected '!', found '?'") ] in
  Alcotest.check outcome "release: sync starts at the commit" (Ok 3, 2, entry)
    (run ~release:true ());
  Alcotest.check outcome "default: sync starts at the start" (Ok 3, 0, entry)
    (run ())

let test_inside_or () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "a1" (fun () ->
        or_
          (fun () ->
            ( match
                capture (fun () ->
                    ignore (char 'a');
                    char 'b'
                )
              with
            | Ok _ ->
                ()
            | Error e ->
                warn d e
            );
            char 'z'
          )
          (fun () -> char 'y')
          ()
    )
  in
  Alcotest.(check string)
    "error" "Error at 0: expected 'y' or 'z', found 'a1'" (show_error r);
  Alcotest.(check int) "diagnostics" 0 (Diagnostics.length d)

let test_inside_many () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "1 ? 3"
      (many (fun () ->
           ws ();
           recovering d
             ~sync:(fun () -> ignore (char '?'))
             ~hole:Hole int_elem ()
       )
      )
  in
  Alcotest.(check string) "value" "Ok [1; <hole>; 3]" (show_list pp_elt r);
  Alcotest.check errs "errors" [ (2, "expected integer, found '?'") ] (errors d)

let no_sync () = ()

let test_progress_in_many () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "1 2 x"
      (many
         (recovering d ~sync:no_sync ~hole:Hole (fun () ->
              ws ();
              int_elem ()
          )
         )
      )
  in
  Alcotest.(check string) "value" "Ok [1; 2; <hole>]" (show_list pp_elt r);
  Alcotest.check errs "errors" [ (4, "expected integer, found 'x'") ] (errors d)

let ws_int_many d =
  many (fun () ->
      ws ();
      recovering d ~sync:no_sync ~hole:Hole int_elem ()
  )

let test_progress_whole_character () =
  let input = "1 2 \xc3\xa9 3" in
  let d = Diagnostics.create () in
  let r = parse ~diagnostics:d input (ws_int_many d) in
  Alcotest.(check string) "value" "Ok [1; 2; <hole>; 3]" (show_list pp_elt r);
  Alcotest.check errs "errors"
    [ (4, "expected integer, found '\xc3\xa9'") ]
    (errors d);
  let d = Diagnostics.create () in
  let r =
    parse_source ~diagnostics:d
      (Source.of_seq (Seq.map (String.make 1) (String.to_seq input)))
      (ws_int_many d)
  in
  Alcotest.(check string)
    "streaming value" "Ok [1; 2; <hole>; 3]" (show_list pp_elt r);
  Alcotest.(check (list int))
    "streaming error positions" [ 4 ]
    (List.map fst (errors d))

let test_progress_invalid_byte () =
  List.iter
    (fun input ->
      let d = Diagnostics.create () in
      let r = parse ~diagnostics:d input (ws_int_many d) in
      Alcotest.(check string)
        (String.escaped input ^ ": value")
        "Ok [1; <hole>; 3]" (show_list pp_elt r);
      Alcotest.(check (list int))
        (String.escaped input ^ ": error positions")
        [ 2 ]
        (List.map fst (errors d))
    )
    [ "1 \xff 3"; "1 \xc3 3"; "1 \x80 3" ]

let test_progress_skips_past_error () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "let x = 1; let y = ; let z = 3;"
      (program (recovering d ~sync:no_sync ~hole:SHole stmt))
  in
  Alcotest.(check string)
    "value" "Ok [Let(x,1); <hole>; Let(z,3)]" (show_list pp_stmt r);
  Alcotest.check errs "errors" [ (19, "expected integer, found ';'") ] (errors d)

let test_progress_to_end () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "let x = 1; let y = 2"
      (program (recovering d ~sync:no_sync ~hole:SHole stmt))
  in
  Alcotest.(check string)
    "value" "Error at 20: expected ';', found end of input" (show_list pp_stmt r);
  Alcotest.check errs "errors" [] (errors d)

let test_end_of_input () =
  let same input p_plain p_recover =
    let d = Diagnostics.create () in
    let plain = parse input p_plain in
    let recovered = parse ~diagnostics:d input (p_recover d) in
    Alcotest.(check string)
      (input ^ ": same result") (show_list pp_elt plain)
      (show_list pp_elt recovered);
    ( match (plain, recovered) with
    | Error a, Error b ->
        Alcotest.(check bool) (input ^ ": same error value") true (a = b)
    | _ ->
        ()
    );
    Alcotest.check errs (input ^ ": no errors") [] (errors d)
  in
  same "[1, " (array int_elem) (fun d ->
      array (recovering d ~sync:skip_elem ~hole:Hole int_elem)
  );
  same "1 2 "
    (many (fun () ->
         ws ();
         int_elem ()
     )
    )
    (fun d ->
      many (fun () ->
          ws ();
          recovering d ~sync:no_sync ~hole:Hole int_elem ()
      )
    );
  let d = Diagnostics.create () in
  Alcotest.(check string)
    "parser that succeeds at the end" "Ok [7]"
    (show_list pp_elt
       (parse ~diagnostics:d "" (fun () ->
            [ recover d ~sync:no_sync (fun () -> Int 7) (fun _ -> Hole) ]
        )
       )
    )

let test_from_before_start () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d ~consume:`Partial "xyz!" (fun () ->
        ignore (char 'x');
        recover d ~sync:no_sync
          (fun () ->
            ignore (char 'y');
            fail ~from:0 "bad"
          )
          (fun _ -> ());
        position ()
    )
  in
  Alcotest.(check (result int string))
    "position after recover" (Ok 2)
    (Result.map_error error_message r);
  Alcotest.check errs "entries" [ (0, "bad") ] (entries d)

let test_wrong_collector () =
  let calls = ref 0 in
  let p d () =
    recover d ~record:(fun _ _ -> incr calls) ~sync:no_sync integer (fun _ -> 0)
  in
  let d = Diagnostics.create () in
  let same name run =
    List.iter
      (fun input ->
        Alcotest.(check string)
          (name ^ ", " ^ input ^ ": same as without recover")
          (show_error (parse input integer))
          (show_error (run input));
        Alcotest.(check int) (name ^ ": record not called") 0 !calls;
        Alcotest.(check int)
          (name ^ ": nothing recorded")
          0 (Diagnostics.length d)
      )
      [ "1"; "?"; "1?" ]
  in
  same "no collector" (fun input -> parse input (p d));
  same "other collector" (fun input ->
      parse ~diagnostics:(Diagnostics.create ()) input (p d)
  )

let test_failure_at_end () =
  let paren () =
    ignore (char '(');
    let n = integer () in
    ignore (char ')');
    Int n
  in
  let unfinished () =
    ignore (char '"');
    skip_while (fun c -> c <> '"');
    if peek_char () = None then fail ~from:0 "unfinished string";
    ignore (char '"');
    Hole
  in
  let same input p =
    let d = Diagnostics.create () in
    let plain = parse input p in
    let recovered =
      parse ~diagnostics:d input (fun () ->
          recover d ~sync:no_sync p (fun _ -> Hole)
      )
    in
    Alcotest.(check string)
      (input ^ ": same result")
      (show_list pp_elt (Result.map (fun x -> [ x ]) plain))
      (show_list pp_elt (Result.map (fun x -> [ x ]) recovered));
    ( match (plain, recovered) with
    | Error a, Error b ->
        Alcotest.(check bool) (input ^ ": same error value") true (a = b)
    | _ ->
        Alcotest.fail (input ^ ": expected a failure")
    );
    Alcotest.check errs (input ^ ": no errors") [] (errors d)
  in
  same "(2" paren;
  same "(" paren;
  same "\"abc" unfinished;
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "(2]" (fun () ->
        recover d ~sync:no_sync paren (fun _ -> Hole)
    )
  in
  Alcotest.(check string)
    "a failure before the end is recovered" "Ok" (show_error r);
  Alcotest.check errs "recorded" [ (2, "expected ')', found ']'") ] (errors d)

let test_failure_in_sync_or_hole () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "?x" (fun () ->
        recover d ~sync:(fun () -> ignore (char ';')) integer (fun _ -> 0)
    )
  in
  Alcotest.(check string)
    "sync failure is reported" "Error at 0: expected ';', found '?'"
    (show_error r);
  Alcotest.check errs "entry stays"
    [ (0, "expected integer, found '?'") ]
    (errors d);
  let r =
    parse ~diagnostics:d "?x" (fun () ->
        recover d ~sync:skip_elem integer (fun _ -> fail "no hole")
    )
  in
  Alcotest.(check string)
    "hole failure is reported" "Error at 2: no hole" (show_error r);
  Alcotest.check errs "entry stays after hole failure"
    [ (0, "expected integer, found '?'") ]
    (errors d);
  let r =
    parse ~diagnostics:d "?x" (fun () ->
        or_
          (fun () ->
            string_of_int
              (recover d
                 ~sync:(fun () -> ignore (char ';'))
                 integer
                 (fun _ -> 0)
              )
          )
          (fun () -> consume "?x")
          ()
    )
  in
  Alcotest.(check string) "other branch" "Ok" (show_error r);
  Alcotest.check errs "entry removed with the branch" [] (errors d)

let test_rollback () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "a1" (fun () ->
        or_
          (fun () ->
            ignore
              (recover d ~sync:no_sync
                 (fun () ->
                   ignore (char 'a');
                   char 'b'
                 )
                 (fun _ -> 'b')
              );
            char 'z'
          )
          (fun () -> consume "a1" |> fun _ -> 'y')
          ()
    )
  in
  Alcotest.(check string) "value" "Ok" (show_error r);
  Alcotest.check errs "entry removed" [] (errors d)

let lost_input = "x = 1\nprint(\"hi)\n"

let lost_string () =
  let start = position () in
  ignore (char '"');
  skip_while (fun c -> c <> '"' && c <> '\n');
  match peek_char () with
  | Some '"' ->
      ignore (char '"')
  | _ ->
      fail ~from:start "unfinished string"

let to_line_end () = skip_while (fun c -> c <> '\n')

let lost_argument d ~pos () =
  match capture lost_string with
  | Ok () ->
      ()
  | Error e ->
      warn ~pos:(pos e) d e;
      to_line_end ()

let lost_call d ~pos () =
  ignore (consume "print(");
  lost_argument d ~pos ();
  ignore (char ')')

let lost_top statement () =
  ignore (consume "x = 1\n");
  statement ();
  ignore (char '\n')

let at_start (e : error) = e.range.start

let show_entries l =
  List.map
    (fun { Diagnostics.pos; value = (e : error) } ->
      (pos, (e.range.start, error_message e))
    )
    l

let entries d = show_entries (Diagnostics.to_list d)
let values d = List.map (fun x -> x.Diagnostics.value) (Diagnostics.to_list d)
let entry_list = Alcotest.(list (pair int (pair int string)))
let unfinished = (12, "unfinished string")
let no_closer = (16, "expected ')', found '\\n'")

let test_inner_error_removed () =
  let d = Diagnostics.create () in
  let run statement =
    let r = parse ~diagnostics:d lost_input (lost_top statement) in
    Alcotest.(check string) "value" "Ok" (show_error r);
    errors d
  in
  Alcotest.check errs "the inner error stays when the construct succeeds"
    [ unfinished ]
    (run (fun () ->
         ignore (consume "print(");
         lost_argument d ~pos:at_start ()
     )
    );
  Alcotest.check errs "recover keeps only the outer error" [ no_closer ]
    (run (fun () ->
         recover d ~sync:to_line_end (lost_call d ~pos:at_start) ignore
     )
    );
  Alcotest.check errs "capture removes the inner error" []
    (run (fun () ->
         match capture (lost_call d ~pos:at_start) with
         | Ok () ->
             ()
         | Error _ ->
             to_line_end ()
     )
    )

let test_nested_recovery_removed () =
  let input = "let a = [1, ?] let b = [2];" in
  let d = Diagnostics.create () in
  let arr_stmt () =
    context "statement" (fun () ->
        ignore (consume "let");
        cut ();
        ws ();
        ignore (ident ());
        ws ();
        ignore (char '=');
        ws ();
        let xs = array (recovering d ~sync:skip_elem ~hole:Hole int_elem) () in
        ws ();
        ignore (char ';');
        xs
    )
  in
  let r =
    parse ~diagnostics:d input
      (program (recovering d ~sync:skip_stmt ~hole:[ Hole ] arr_stmt))
  in
  Alcotest.(check string)
    "value" "Ok [[<hole>]]"
    (show_list (fun xs -> "[" ^ String.concat "; " (List.map pp_elt xs) ^ "]") r);
  Alcotest.check errs "only the outer error stays"
    [ (15, "expected ';', found 'let'") ]
    (errors d)

let test_inside_look_ahead () =
  let d = Diagnostics.create () in
  let r =
    parse ~diagnostics:d "ab" (fun () ->
        let inner =
          look_ahead (fun () ->
              let ok = capture (fun () -> char 'a') in
              let ko = capture (fun () -> char 'x') in
              (match ko with Error e -> warn d e | Ok _ -> ());
              (ok, ko)
          )
        in
        let p = position () in
        (inner, p, consume "ab")
    )
  in
  ( match r with
  | Ok ((Ok 'a', Error e), 0, "ab") ->
      Alcotest.(check string)
        "inner error" "expected 'x', found 'b'" (error_message e)
  | _ ->
      Alcotest.fail "expected (Ok 'a', Error _) at position 0"
  );
  Alcotest.(check int) "diagnostics" 0 (Diagnostics.length d)

let test_nested () =
  let d = Diagnostics.create () in
  let inner () =
    context "inner" (fun () ->
        ignore (char 'a');
        char 'b'
    )
  in
  let outer ~last () =
    context "outer" (fun () ->
        ignore (char '(');
        ( match capture inner with
        | Ok _ ->
            ()
        | Error e ->
            warn d e;
            ignore (char 'a')
        );
        char last
    )
  in
  let ctxs (e : error) = List.map (fun (c : context) -> c.name) e.contexts in
  let r1 =
    parse ~consume:`Partial ~diagnostics:d "(ax)" (fun () ->
        capture (outer ~last:')')
    )
  in
  ( match r1 with
  | Ok (Error e) ->
      Alcotest.(check string)
        "outer error" "expected ')', found 'x'" (error_message e);
      Alcotest.(check (list string)) "outer contexts" [ "outer" ] (ctxs e)
  | _ ->
      Alcotest.fail "expected outer Error"
  );
  Alcotest.(check int) "inner entry rolled back" 0 (Diagnostics.length d);
  let r2 = parse ~diagnostics:d "(ax" (fun () -> capture (outer ~last:'x')) in
  (match r2 with Ok (Ok 'x') -> () | _ -> Alcotest.fail "expected outer Ok");
  match Diagnostics.to_list d with
  | [ { value = e; _ } ] ->
      Alcotest.(check string)
        "inner error" "expected 'b', found 'x'" (error_message e);
      Alcotest.(check (list string))
        "inner contexts" [ "outer"; "inner" ] (ctxs e)
  | _ ->
      Alcotest.fail "expected one inner entry"

exception Captured of error

let same_as_runner name input wrap p =
  let direct = parse ~consume:`Partial input (wrap p) in
  let captured =
    match
      parse ~consume:`Partial input
        (wrap (fun () ->
             match capture p with Ok v -> v | Error e -> raise (Captured e)
         )
        )
    with
    | _ ->
        None
    | exception Captured e ->
        Some e
  in
  match (direct, captured) with
  | Error expected, Some e ->
      Alcotest.(check (list (triple string int bool)))
        (name ^ ": contexts")
        (List.map
           (fun (c : context) -> (c.name, c.start, c.delimited))
           expected.contexts
        )
        (List.map
           (fun (c : context) -> (c.name, c.start, c.delimited))
           e.contexts
        );
      Alcotest.(check bool) (name ^ ": same error value") true (expected = e);
      Alcotest.(check string)
        (name ^ ": same rendering")
        (render_error ~source:input expected)
        (render_error ~source:input e)
  | _ ->
      Alcotest.fail (name ^ ": expected a failure in both runs")

let test_outer_contexts () =
  let input = "(\n  {x\n    [1, ?]" in
  let wrap p () =
    context ~delimited:true "paren" (fun () ->
        ignore (char '(');
        ws ();
        context "brace" (fun () ->
            ignore (char '{');
            context "late" (fun () ->
                ignore (char 'x');
                ws ();
                p ()
            )
        )
    )
  in
  same_as_runner "nested, Expected" input wrap (array int_elem);
  same_as_runner "nested, fail" input wrap (fun () ->
      ignore (char '[');
      context "number" (fun () -> fail ~from:(position () - 1) "bad")
  );
  same_as_runner "context opened at the failure" input
    (fun p () -> wrap (fun () -> context "at failure" p) ())
    (fun () -> char '!');
  same_as_runner "no context around" input Fun.id (wrap (array int_elem))

let test_many_outer_contexts () =
  let rec nest i p () =
    if i = 12 then
      p ()
    else
      context
        ~delimited:(i mod 3 = 0)
        ( if i = 5 then
            "reused"
          else
            "level" ^ string_of_int i
        )
        (fun () ->
          ignore (char 'a');
          if i = 4 then ignore (context "old" (fun () -> char 'a'));
          nest (i + 1) p ()
        )
  in
  let input = String.make 13 'a' ^ "!" in
  same_as_runner "12 levels" input (nest 0) (fun () -> char 'b')

let note msg =
  match capture (fun () -> (fail msg : unit)) with
  | Error e ->
      e
  | Ok () ->
      Alcotest.fail "expected a failure"

let one_byte_reads input =
  Source.of_seq (Seq.map (String.make 1) (String.to_seq input))

let test_recover_record () =
  let d = Diagnostics.create () in
  let seen = ref [] in
  let keep_inner e inner =
    seen := (e.range.start, error_message e) :: !seen;
    List.iter (fun (x : _ Diagnostics.entry) -> warn ~pos:x.pos d x.value) inner;
    if inner = [] then warn ~pos:e.range.start d e
  in
  let statement ?record () =
    recover ?record d ~sync:to_line_end (lost_call d ~pos:at_start) ignore
  in
  let run ?(source = false) ?record () =
    seen := [];
    let r =
      if source then
        parse_source ~diagnostics:d
          (one_byte_reads lost_input)
          (lost_top (statement ?record))
      else
        parse ~diagnostics:d lost_input (lost_top (statement ?record))
    in
    Alcotest.(check string) "value" "Ok" (show_error r);
    entries d
  in
  Alcotest.check entry_list "default records only the failure"
    [ (16, no_closer) ]
    (run ());
  Alcotest.check entry_list "record gets the removed entries"
    [ (12, unfinished) ]
    (run ~record:keep_inner ());
  Alcotest.check errs "record gets the failure" [ no_closer ] !seen;
  Alcotest.check entry_list "parse_source, one byte per read"
    [ (12, unfinished) ]
    (run ~source:true ~record:keep_inner ());
  Alcotest.check entry_list "record replaces the default" []
    (run ~record:(fun _ _ -> ()) ())

let test_recover_record_scope () =
  let d = Diagnostics.create () in
  let seen = ref [] in
  let r =
    parse ~diagnostics:d "a" (fun () ->
        warn d (note "before");
        recover d
          ~record:(fun _ inner ->
            seen := List.map (fun x -> error_message x.Diagnostics.value) inner
          )
          ~sync:no_sync
          (fun () ->
            warn d (note "inside");
            ignore
              (optional
                 (fun () ->
                   warn d (note "branch");
                   char 'b'
                 )
                 ()
              );
            warn d (note "inside 2");
            ignore (char 'b')
          )
          ignore
    )
  in
  Alcotest.(check string) "value" "Ok" (show_error r);
  Alcotest.(check (list string))
    "only the entries of the failed parser" [ "inside"; "inside 2" ] !seen;
  Alcotest.(check (list string))
    "failure removes the entries" [ "before" ]
    (List.map error_message (values d))

let test_recover_record_order () =
  let d = Diagnostics.create () in
  let seen = ref [] in
  let r =
    parse ~diagnostics:d ~consume:`Partial "abc?" (fun () ->
        recover d
          ~record:(fun _ inner -> seen := show_entries inner)
          ~sync:(fun () -> ())
          (fun () ->
            ignore (char 'a');
            warn d (note "first");
            ignore (char 'b');
            warn ~pos:0 d (note "second");
            ignore (char 'c');
            ignore (char '!')
          )
          ignore
    )
  in
  Alcotest.(check string) "value" "Ok" (show_error r);
  Alcotest.check entry_list "in the order recorded"
    [ (1, (1, "first")); (0, (2, "second")) ]
    !seen

let test_recover_record_release () =
  let d = Diagnostics.create () in
  let seen = ref [] in
  let run ?record () =
    let r =
      parse ~diagnostics:d ~consume:`Partial "ab?;" (fun () ->
          recover ~release:true ?record d
            ~sync:(fun () -> skip_while (fun c -> c <> ';'))
            (fun () ->
              ignore (char 'a');
              warn d (note "before");
              commit ();
              ignore (char 'b');
              warn d (note "after");
              ignore (char '!')
            )
            ignore
      )
    in
    Alcotest.(check string) "value" "Ok" (show_error r);
    entries d
  in
  Alcotest.check entry_list "default"
    [ (1, (1, "before")); (2, (2, "expected '!', found '?'")) ]
    (run ());
  Alcotest.check entry_list "record gets only the entries after the commit"
    [ (1, (1, "before")); (2, (2, "after")) ]
    (run
       ~record:(fun _ inner ->
         seen := show_entries inner;
         List.iter
           (fun (x : _ Diagnostics.entry) -> warn ~pos:x.pos d x.value)
           inner
       )
       ()
    );
  Alcotest.check entry_list "removed entries" [ (2, (2, "after")) ] !seen

let in_outer p () =
  context ~delimited:true "outer" (fun () ->
      ignore (char '(');
      p ()
  )

let inner_expected () =
  context "inner" (fun () ->
      ignore (char 'a');
      ignore (char 'b')
  )

let inner_fail () =
  context "inner" (fun () ->
      ignore (char 'a');
      fail "bad"
  )

let test_outer_false () =
  let names (e : error) = List.map (fun (c : context) -> c.name) e.contexts in
  let ctx = Alcotest.(list string) in
  let captured wrap p =
    match parse ~consume:`Partial "(ax" (in_outer (fun () -> wrap p)) with
    | Ok (Error e) ->
        names e
    | _ ->
        Alcotest.fail "expected a captured failure"
  in
  List.iter
    (fun (kind, p) ->
      Alcotest.check ctx
        (kind ^ ": capture default")
        [ "outer"; "inner" ] (captured capture p);
      Alcotest.check ctx
        (kind ^ ": capture ~outer:false")
        [ "inner" ]
        (captured (capture ~outer:false) p);
      let d = Diagnostics.create () in
      let recovered outer =
        let r =
          parse ~consume:`Partial ~diagnostics:d "(ax" (fun () ->
              in_outer (fun () -> recover ?outer d ~sync:ignore p ignore) ()
          )
        in
        Alcotest.(check string) (kind ^ ": value") "Ok" (show_error r);
        List.concat_map names (values d)
      in
      Alcotest.check ctx
        (kind ^ ": recover default")
        [ "outer"; "inner" ] (recovered None);
      Alcotest.check ctx
        (kind ^ ": recover ~outer:false")
        [ "inner" ] (recovered (Some false))
    )
    [ ("expected", inner_expected); ("fail", inner_fail) ]

let issue_62_render outer =
  let d = Diagnostics.create () in
  let is_letter c = c >= 'a' && c <= 'z' in
  let statement () =
    ws ();
    ignore (take_while ~at_least:1 ~label:"name" is_letter);
    ws ();
    ignore (char ';')
  in
  let body () =
    many
      (fun () ->
        ws ();
        ignore (look_ahead (fun () -> satisfy ~label:"statement" is_letter));
        recover ?outer d
          ~sync:(fun () ->
            skip_while (fun c -> c <> ';' && c <> '}');
            ignore (optional (fun () -> char ';') ())
          )
          statement
          (fun _ -> ())
      )
      ()
  in
  let call () =
    ignore (consume "call");
    let open_paren = position () in
    ignore (char '(');
    ws ();
    context ~delimited:true ~start:open_paren "argument list" (fun () ->
        ignore (consume "fn");
        ws ();
        ignore (char '{');
        ignore (body ());
        ws ();
        ignore (char '}');
        ws ();
        ignore (char ')')
    )
  in
  let input = "call(fn {\n  a;\n  b;\n  c;\n  d d;\n})" in
  match parse ~diagnostics:d input call with
  | Ok () ->
      List.map
        (fun { Diagnostics.value = e; _ } -> render_error ~source:input e)
        (Diagnostics.to_list d)
  | Error e ->
      [ render_error ~source:input e ]

let test_outer_false_render () =
  Alcotest.(check (list string))
    "default"
    [
      "5:5: [error] expected ';', found 'd'\n\
       1 |   call(fn {\n\
      \  | ╭─────╯\n\
      \  | │ ...\n\
       4 | │   c;\n\
       5 | │   d d;\n\
      \  | ╰─────^\n\
      \  * while parsing argument list, from 1:5";
    ]
    (issue_62_render None);
  Alcotest.(check (list string))
    "~outer:false"
    [ "5:5: [error] expected ';', found 'd'\n4 |   c;\n5 |   d d;\n  |     ^" ]
    (issue_62_render (Some false))

let test_recover_record_nested () =
  let d = Diagnostics.create () in
  let seen = ref [] in
  let r =
    parse ~diagnostics:d ~consume:`Partial "a?b?" (fun () ->
        recover d
          ~record:(fun _ inner -> seen := show_entries inner)
          ~sync:(fun () -> ())
          (fun () ->
            ignore (char 'a');
            recover d ~sync:(fun () -> ()) (fun () -> ignore (char '!')) ignore;
            ignore (char 'b');
            ignore (char '!')
          )
          ignore
    )
  in
  Alcotest.(check string) "value" "Ok" (show_error r);
  Alcotest.check entry_list "the inner recover's error is in inner"
    [ (1, (1, "expected '!', found '?'")) ]
    !seen

let test_recover_record_not_called () =
  let d = Diagnostics.create () in
  let calls = ref 0 in
  let r =
    parse ~diagnostics:d "ab" (fun () ->
        recover d
          ~record:(fun _ _ -> incr calls)
          ~sync:(fun () -> ())
          (fun () ->
            ignore (char 'a');
            ignore (char 'b')
          )
          ignore
    )
  in
  Alcotest.(check string) "value" "Ok" (show_error r);
  Alcotest.(check int) "not called on success" 0 !calls

let test_outer_false_release () =
  let names (e : error) = List.map (fun (c : context) -> c.name) e.contexts in
  let parser () =
    context "inner" (fun () ->
        ignore (char 'a');
        commit ();
        ignore (char 'b')
    )
  in
  let captured =
    parse ~consume:`Partial "(ax" (fun () ->
        in_outer
          (fun () ->
            match capture ~release:true ~outer:false parser with
            | Ok () ->
                Alcotest.fail "expected a failure"
            | Error e ->
                (names e, position ())
          )
          ()
    )
  in
  Alcotest.(check (result (pair (list string) int) string))
    "capture: inner contexts, back at the commit"
    (Ok ([ "inner" ], 2))
    (Result.map_error error_message captured);
  let d = Diagnostics.create () in
  let r =
    parse ~consume:`Partial ~diagnostics:d "(ax" (fun () ->
        in_outer
          (fun () ->
            recover ~release:true ~outer:false d ~sync:ignore parser ignore
          )
          ()
    )
  in
  Alcotest.(check string) "value" "Ok" (show_error r);
  Alcotest.(check (list (list string)))
    "recover: inner contexts" [ [ "inner" ] ]
    (List.map names (values d))

let kind_name = function
  | Ok _ ->
      "Ok"
  | Error { kind = Depth_limit_exceeded _; _ } ->
      "Depth_limit_exceeded"
  | Error { kind = Backtrack_window_exceeded _; _ } ->
      "Backtrack_window_exceeded"
  | Error e ->
      error_message e

let test_limits_propagate () =
  let rec nest () =
    rec_ (fun () ->
        ignore (char '(');
        nest ()
    )
  in
  Alcotest.(check string)
    "depth" "Depth_limit_exceeded"
    (kind_name
       (parse ~max_depth:3 ~consume:`Partial "((((((" (fun () ->
            match capture nest with Ok _ -> "ok" | Error _ -> "caught"
        )
       )
    );
  let input = "abcdefghij!" in
  let body () =
    skip_while (fun c -> c <> '!');
    char '!'
  in
  let source () =
    Source.of_seq (Seq.map (String.make 1) (String.to_seq input))
  in
  Alcotest.(check string)
    "window, without capture" "Ok"
    (kind_name (parse_source ~backtrack_window:4 (source ()) body));
  Alcotest.(check string)
    "window" "Backtrack_window_exceeded"
    (kind_name
       (parse_source ~backtrack_window:4 (source ()) (fun () ->
            match capture body with Ok c -> c | Error _ -> '?'
        )
       )
    )

let test_streaming_pins_start () =
  let input = "let" ^ String.make 40 ' ' ^ "?" in
  let source () =
    Source.of_seq (Seq.map (String.make 1) (String.to_seq input))
  in
  let body () =
    ignore (consume "let");
    cut ();
    skip_while (fun c -> c = ' ');
    char '!'
  in
  Alcotest.(check string)
    "without capture, cut releases the input" "expected '!', found '?'"
    (kind_name (parse_source ~backtrack_window:16 (source ()) body));
  Alcotest.(check string)
    "capture keeps its start" "Backtrack_window_exceeded"
    (kind_name
       (parse_source ~backtrack_window:16 ~consume:`Partial (source ())
          (fun () -> match capture body with Ok c -> c | Error _ -> '?'
        )
       )
    )

exception Io

let byte_reads ?fail_at input =
  let i = ref 0 in
  Source.of_chunks (fun () ->
      if Some !i = fail_at then raise Io;
      if !i >= String.length input then
        None
      else begin
        let c = String.make 1 input.[!i] in
        incr i;
        Some c
      end
  )

let test_guard_read_raises () =
  let outcome run =
    match run () with
    | Ok s ->
        "Ok " ^ s
    | Error e ->
        "Error " ^ error_message e
    | exception Io ->
        "Io"
    | exception exn ->
        "raised " ^ Printexc.to_string exn
  in
  let two_then_fail () =
    ignore (any_char ());
    ignore (any_char ());
    fail "x"
  in
  let in_many p () =
    ignore (many p ());
    take_while (fun _ -> true)
  in
  let cases =
    [
      ( "recover",
        fun d ->
          in_many (fun () -> recover d ~sync:ignore two_then_fail (fun _ -> ()))
      );
      ( "sep_by_recover",
        fun d ->
          in_many (fun () ->
              sep_by_recover d ~sync:ignore two_then_fail
                (fun () -> char ',')
                (fun _ -> ())
                ()
          )
      );
    ]
  in
  List.iter
    (fun (name, p) ->
      let d = Diagnostics.create () in
      Alcotest.(check string)
        (name ^ ": window exceeded in the guard")
        "Error backtrack window of 2 bytes exceeded"
        (outcome (fun () ->
             parse_source ~backtrack_window:2 ~diagnostics:d (byte_reads "abcd")
               (p d)
         )
        );
      Alcotest.(check string)
        (name ^ ": read raises in the guard")
        "Io"
        (outcome (fun () ->
             parse_source ~diagnostics:d (byte_reads ~fail_at:2 "abcd") (p d)
         )
        )
    )
    cases

let test_jump_read_raises () =
  let input = String.make 50 'a' in
  let body d () =
    ignore (take 2);
    recover d ~sync:ignore
      (fun () ->
        let p = position () in
        fail ~from:(p + 20) ~upto:(p + 21) "ahead"
      )
      ignore;
    position ()
  in
  let d = Diagnostics.create () in
  ( match
      parse_source ~diagnostics:d (byte_reads ~fail_at:10 input) (body d)
    with
  | exception Io ->
      ()
  | exception exn ->
      Alcotest.fail ("raised " ^ Printexc.to_string exn)
  | _ ->
      Alcotest.fail "expected Io"
  );
  let d = Diagnostics.create () in
  let r =
    parse_source ~diagnostics:d ~consume:`Partial (byte_reads ~fail_at:10 input)
      (fun () ->
        let p = try body d () with Io -> -1 in
        (p, position ())
    )
  in
  Alcotest.(check (result (pair int int) string))
    "the position after a raising read is inside the input"
    (Ok (-1, 10))
    (Result.map_error error_message r)

let test_streaming_release () =
  let input = "let" ^ String.make 40 ' ' ^ "?" in
  let source () =
    Source.of_seq (Seq.map (String.make 1) (String.to_seq input))
  in
  let body advance () =
    ignore (consume "let");
    advance ();
    skip_while (fun c -> c = ' ');
    char '!'
  in
  let stepwise () =
    ignore (consume "let");
    ignore
      (many
         (fun () ->
           ignore (char ' ');
           cut ()
         )
         ()
      );
    char '!'
  in
  let run ?release body =
    Result.map_error
      (fun e -> kind_name (Error e))
      (parse_source ~backtrack_window:16 ~consume:`Partial (source ())
         (fun () ->
           match capture ?release body with
           | Ok c ->
               (c, -1)
           | Error _ ->
               ('?', position ())
       )
      )
  in
  let outcome = Alcotest.(result (pair char int) string) in
  let exceeded = Error "Backtrack_window_exceeded" in
  Alcotest.check outcome "default capture keeps its start" exceeded
    (run stepwise);
  let run = run ~release:true in
  Alcotest.check outcome "capture without cut keeps its start" exceeded
    (run (body ignore));
  Alcotest.check outcome "capture keeps the input after the last cut" exceeded
    (run (body cut));
  Alcotest.check outcome "each cut releases the input before it"
    (Ok ('?', 43))
    (run stepwise)

let chunks size s =
  let i = ref 0 in
  Source.of_chunks (fun () ->
      if !i >= String.length s then
        None
      else begin
        let n = min size (String.length s - !i) in
        let c = String.sub s !i n in
        i := !i + n;
        Some c
      end
  )

let test_streaming_release_commit_in_recognize () =
  let run advance =
    let cell = Ref.create 0 in
    Result.get_ok
      (parse_source ~consume:`Partial (Source.of_string "abcd?") (fun () ->
           let r =
             capture ~release:true (fun () ->
                 recognize (fun () ->
                     Ref.set cell 1;
                     ignore (consume "ab");
                     advance ();
                     Ref.set cell 2;
                     ignore (consume "cd");
                     char '!'
                 )
             )
           in
           (Result.is_ok r, position (), Ref.get cell)
       )
      )
  in
  let outcome = Alcotest.(triple bool int int) in
  Alcotest.check outcome "commit" (false, 2, 1) (run commit);
  Alcotest.check outcome "cut" (false, 2, 1) (run cut)

let test_streaming_nested_release () =
  let run ?release () =
    let d = Diagnostics.create () in
    let rec statement () =
      recover ?release d
        ~sync:(fun () ->
          skip_while (fun c -> c <> ';' && c <> '}');
          ignore (optional (fun () -> char ';') ())
        )
        (fun () ->
          ( match any_char () with
          | '{' ->
              ignore (many item ());
              ignore (char '}')
          | 'x' ->
              skip_while (fun c -> c = 'x')
          | _ ->
              fail "expected a statement"
          );
          ignore (char ';');
          cut ()
        )
        (fun _ -> ())
    and item () =
      ignore
        (look_ahead (fun () -> satisfy ~label:"statement" (fun c -> c <> '}')));
      statement ()
    in
    let leaf = String.make 100 'x' ^ ";" in
    let block n = "{" ^ String.concat "" (List.init n (fun _ -> leaf)) ^ "};" in
    let input = "{" ^ block 30 ^ "x?;" ^ block 30 ^ "};" ^ leaf in
    Alcotest.(check bool)
      "input is larger than the window" true
      (String.length input > 4 * 1024);
    let r =
      parse_source ~backtrack_window:1024 ~diagnostics:d (chunks 64 input)
        (fun () -> List.length (many statement ())
      )
    in
    (Result.map_error (fun e -> kind_name (Error e)) r, errors d)
  in
  let outcome = Alcotest.(pair (result int string) errs) in
  Alcotest.check outcome "release parses in a small window"
    (Ok 2, [ (3035, "expected ';', found '?'") ])
    (run ~release:true ());
  Alcotest.check outcome "default needs the whole statement"
    (Error "Backtrack_window_exceeded", [])
    (run ())

let release_state run =
  let d = Diagnostics.create () in
  let cell = Ref.create 0 in
  let r =
    parse ~diagnostics:d "x" (fun () ->
        let v = run d cell in
        ignore (char 'x');
        v
    )
  in
  ( (match r with Ok v -> "Ok " ^ v | Error e -> "Error " ^ error_message e),
    Diagnostics.length d,
    Ref.get cell
  )

let release_outcome = Alcotest.(triple string int int)

let test_release_keeps_inner_rewinds () =
  let warning =
    match parse "" (fun () -> fail "inner warning") with
    | Error e ->
        e
    | Ok () ->
        Alcotest.fail "expected a failure"
  in
  let empty_steps d cell () =
    String.concat ""
      (many
         (fun () ->
           Ref.set cell 2;
           warn d warning;
           cut ();
           ""
         )
         ()
      )
  in
  let plain = release_state (fun d cell -> empty_steps d cell ()) in
  Alcotest.check release_outcome "plain many undoes the empty step"
    ("Ok ", 0, 0) plain;
  Alcotest.check release_outcome "capture ~release:true" plain
    (release_state (fun d cell ->
         match capture ~release:true (empty_steps d cell) with
         | Ok v ->
             v
         | Error _ ->
             "E"
     )
    );
  Alcotest.check release_outcome "recover ~release:true" plain
    (release_state (fun d cell ->
         recover ~release:true d ~sync:ignore (empty_steps d cell) (fun _ -> "H")
     )
    );
  Alcotest.check release_outcome "sep_by_recover ~release:true" plain
    (release_state (fun d cell ->
         String.concat ","
           (sep_by_recover ~release:true d ~sync:ignore (empty_steps d cell)
              (fun () -> char ',')
              (fun _ -> "H")
              ()
           )
     )
    );
  let other = Ref.create 0 in
  let set_after_cut d cell () =
    String.concat ""
      (many
         (fun () ->
           Ref.set cell 2;
           cut ();
           Ref.set other 5;
           ""
         )
         ()
      )
    ^ string_of_int (Ref.get other)
    ^
    ( ignore d;
      ""
    )
  in
  Alcotest.check release_outcome
    "a Ref.set after the cut keeps the undo entries"
    (release_state (fun d cell -> set_after_cut d cell ()))
    (release_state (fun d cell ->
         match capture ~release:true (set_after_cut d cell) with
         | Ok v ->
             v
         | Error _ ->
             "E"
     )
    );
  Alcotest.check release_outcome
    "a commit inside many seals many and does not reach the capture"
    (release_state (fun d cell ->
         String.concat ""
           (many
              (fun () ->
                Ref.set cell 2;
                warn d warning;
                commit ();
                ""
              )
              ()
           )
     )
    )
    (release_state (fun d cell ->
         match
           capture ~release:true (fun () ->
               String.concat ""
                 (many
                    (fun () ->
                      Ref.set cell 2;
                      warn d warning;
                      commit ();
                      ""
                    )
                    ()
                 )
           )
         with
         | Ok v ->
             v
         | Error _ ->
             "E"
     )
    )

let test_release_keeps_effects_before_the_cut () =
  let warning =
    match parse "" (fun () -> fail "kept warning") with
    | Error e ->
        e
    | Ok () ->
        Alcotest.fail "expected a failure"
  in
  Alcotest.check release_outcome "the capture keeps what came before the cut"
    ("Ok E", 1, 3)
    (release_state (fun d cell ->
         match
           capture ~release:true (fun () ->
               Ref.set cell 3;
               warn d warning;
               cut ();
               ignore (char 'y');
               "y"
           )
         with
         | Ok v ->
             v
         | Error _ ->
             "E"
     )
    )

let release_live_words elements =
  let r = Ref.create 0 in
  let at = ref 0 and n = ref 0 in
  let result =
    parse_source ~backtrack_window:64
      (Source.of_seq (Seq.init elements (fun _ -> "a")))
      (fun () ->
        match
          capture ~release:true (fun () ->
              ignore
                ( fold_left
                    (fun () ->
                      ignore (any_char ());
                      Ref.set r (Ref.get r + 1);
                      cut ();
                      incr n;
                      if !n = elements then begin
                        Gc.full_major ();
                        at := (Gc.stat ()).Gc.live_words
                      end;
                      1
                    )
                    (fun () -> ( + ))
                    ()
                  : int
                  )
          )
        with
        | Ok () ->
            ()
        | Error _ ->
            ()
      )
  in
  Alcotest.(check bool) "parsed" true (Result.is_ok result);
  !at

let test_release_memory_bounded_with_ref () =
  let small = release_live_words 10_000
  and large = release_live_words 200_000 in
  Alcotest.(check bool)
    (Printf.sprintf "live words %d after 10000 elements, %d after 200000" small
       large
    )
    true
    (large - small < 2_000)

let release_warning () =
  match parse "" (fun () -> fail "step warning") with
  | Error e ->
      e
  | Ok () ->
      Alcotest.fail "expected a failure"

let after_failure ~release ?(input = "x") body =
  let d = Diagnostics.create () in
  let cell = Ref.create 0 in
  let w = release_warning () in
  let effects ~warns () =
    Ref.set cell 1;
    if warns then warn d w;
    cut ()
  in
  let r =
    parse ~diagnostics:d ~consume:`Partial input (fun () ->
        match
          capture ~release (fun () ->
              body d cell effects;
              (fail "after" : unit)
          )
        with
        | Ok () ->
            "Ok"
        | Error e ->
            error_message e
    )
  in
  ( (match r with Ok v -> v | Error e -> "parse error " ^ error_message e),
    Diagnostics.length d,
    Ref.get cell
  )

let test_release_clamps_the_capture () =
  let check name body =
    Alcotest.check release_outcome name ("after", 0, 0)
      (after_failure ~release:true body)
  in
  check "trail: a Ref.set after an empty step is undone" (fun _ cell effects ->
      ignore (many (fun () -> effects ~warns:false ()) ());
      Ref.set cell 2
  );
  check "diagnostics: a warning after an empty step is removed" (fun d _ _ ->
      let w = release_warning () in
      ignore
        (many
           (fun () ->
             warn d w;
             cut ()
           )
           ()
        );
      warn d w
  )

let test_release_construct_rewinds () =
  let x () = ignore (optional (fun () -> char 'x') ()) in
  let num () =
    x ();
    1
  in
  let constructs =
    [
      ("many", fun _ _ effects -> ignore (many (effects ~warns:true) ()));
      ( "fold_left",
        fun _ _ effects ->
          ignore
            (fold_left num
               (fun () ->
                 effects ~warns:true ();
                 ( + )
               )
               ()
            )
      );
      ( "fold_right",
        fun _ _ effects ->
          ignore
            (fold_right num
               (fun () ->
                 effects ~warns:true ();
                 ( + )
               )
               ()
            )
      );
      ("sep_by", fun _ _ effects -> ignore (sep_by num (effects ~warns:true) ()));
      ( "precedence",
        fun _ _ effects ->
          let seen = ref false in
          ignore
            (precedence
               ~operand:(fun () ->
                 if !seen then effects ~warns:true ();
                 num ()
               )
               ~operator:(fun () ->
                 if !seen then
                   None
                 else begin
                   seen := true;
                   Some (1, infix_left (fun () -> ( + )))
                 end
               )
               ()
            )
      );
      ( "expression",
        fun _ _ effects ->
          ignore
            (expression
               ~operand:(fun () ->
                 x ();
                 1
               )
               [
                 [
                   infix_left (fun () ->
                       effects ~warns:true ();
                       ( + )
                   );
                 ];
               ]
               ()
            )
      );
      ( "one_of",
        fun _ _ effects ->
          ignore
            (one_of
               [
                 (fun () ->
                   ignore (many (effects ~warns:true) ());
                   char 'x'
                 );
                 (fun () -> char 'z');
               ]
               ()
            )
      );
      ( "list",
        fun d _ effects ->
          ignore
            (list ~release:true d
               ~close:(fun () -> false)
               ~sync:ignore
               (fun () ->
                 match peek_char () with
                 | Some _ ->
                     ignore (char 'x')
                 | None ->
                     effects ~warns:false ()
               )
               ignore ()
            )
      );
      ( "recover ~release",
        fun d _ effects ->
          recover ~release:true d ~sync:ignore
            (fun () -> ignore (many (effects ~warns:true) ()))
            ignore
      );
      ( "sep_by_iter",
        fun _ _ effects ->
          sep_by_iter num (effects ~warns:true) (fun _ -> ()) ()
      );
      ( "take_while_iter",
        fun _ _ effects ->
          ignore
            (many
               (fun () ->
                 effects ~warns:true ();
                 take_while_iter (fun _ -> false) ignore
               )
               ()
            )
      );
    ]
  in
  List.iter
    (fun (name, body) ->
      Alcotest.check release_outcome
        (name ^ ": the step that goes back undoes its effects")
        ("after", 0, 0)
        (after_failure ~release:true body);
      match after_failure ~release:false body with
      | plain ->
          Alcotest.check release_outcome
            (name ^ ": same as plain capture")
            plain
            (after_failure ~release:true body)
      | exception Invalid_argument _ ->
          ()
    )
    constructs;
  let w = release_warning () in
  let d = Diagnostics.create () in
  let cell = Ref.create 0 in
  let r =
    parse ~diagnostics:d "x" (fun () ->
        recover ~release:true d ~sync:ignore
          (fun () ->
            require d
              (fun () ->
                Ref.set cell 1;
                warn d w;
                cut ();
                ignore (char 'q')
              )
              ignore;
            (fail "after" : unit)
          )
          ignore
    )
  in
  Alcotest.check release_outcome
    "require in recover ~release: the insertion undoes the step and the cut"
    ("Ok", 1, 0)
    ( (match r with Ok () -> "Ok" | Error e -> error_message e),
      Diagnostics.length d,
      Ref.get cell
    )

let spec_ab () =
  ignore (consume "ab");
  "ab"

let spec_ac () =
  ignore (consume "ac");
  "ac"

let spec_hole _ = "<hole>"

let speculation ?(input = "ac") name expected p =
  let d = Diagnostics.create () in
  let r = parse ~diagnostics:d input (p d) in
  Alcotest.(check (pair string int))
    name expected
    ( (match r with Ok v -> "Ok " ^ v | Error e -> "Error " ^ error_message e),
      Diagnostics.length d
    )

let test_no_recovery_while_speculating () =
  let rec_ab d () = recover d ~sync:ignore spec_ab spec_hole in
  speculation "or_" ("Ok ac", 0) (fun d -> or_ (rec_ab d) spec_ac);
  speculation "or_, valid left" ~input:"ab" ("Ok ab", 0) (fun d ->
      or_ (rec_ab d) spec_ac
  );
  speculation "or_, nothing matches" ~input:"ad"
    ("Error expected \"b\" or \"c\", found 'd'", 0) (fun d ->
      or_ (rec_ab d) spec_ac
  );
  speculation "one_of" ("Ok ac", 0) (fun d -> one_of [ rec_ab d; spec_ac ]);
  speculation "optional" ("Ok -ac", 0) (fun d () ->
      let v = optional (rec_ab d) () in
      Option.value v ~default:"-" ^ spec_ac ()
  );
  speculation "look_ahead" ("Error expected \"b\", found 'c'", 0) (fun d () ->
      let v = look_ahead (rec_ab d) in
      v ^ spec_ac ()
  );
  speculation "peek_with" ("Error expected \"b\", found 'c'", 0) (fun d () ->
      let v, _ = peek_with (rec_ab d) in
      v ^ spec_ac ()
  );
  speculation "capture" ("Ok captured", 0) (fun d () ->
      match capture (rec_ab d) with
      | Ok v ->
          v
      | Error _ ->
          ignore (spec_ac ());
          "captured"
  );
  speculation "sep_by_recover in or_" ("Ok ac", 0) (fun d ->
      or_
        (fun () ->
          String.concat ","
            (sep_by_recover d ~sync:ignore spec_ab
               (fun () -> char ',')
               spec_hole ()
            )
        )
        spec_ac
  );
  speculation "or_ with many inside" ("Ok ac", 0) (fun d ->
      or_ (fun () -> String.concat "" (many ~at_least:1 (rec_ab d) ())) spec_ac
  );
  speculation "fold_left ~otherwise, first element" ("Ok Z", 0) (fun d () ->
      fold_left (rec_ab d) (fun () -> fun a b -> a ^ b) ~otherwise:"Z" ()
      ^
      ( ignore (consume "ac");
        ""
      )
  );
  speculation "or_ around a nested recover" ("Ok ac", 0) (fun d ->
      or_
        (fun () ->
          recover d ~sync:ignore
            (fun () -> recover d ~sync:ignore spec_ab spec_hole)
            spec_hole
        )
        spec_ac
  )

let test_recovery_when_decided () =
  let skip_rest () = skip_while (fun _ -> true) in
  let rec_ab d () = recover d ~sync:skip_rest spec_ab spec_hole in
  speculation "top level" ("Ok <hole>", 1) rec_ab;
  speculation "many" ("Ok <hole>", 1) (fun d () ->
      String.concat "" (many (rec_ab d) ())
  );
  speculation "sep_by" ("Ok <hole>", 1) (fun d () ->
      String.concat "," (sep_by (rec_ab d) (fun () -> char ',') ())
  );
  speculation "or_ right branch" ~input:"ax" ("Ok <hole>", 1) (fun d ->
      or_ (fun () -> consume "b") (rec_ab d)
  );
  speculation "after cut in a context" ~input:"xac" ("Ok x<hole>", 1) (fun d ->
      or_
        (fun () ->
          context "s" (fun () ->
              ignore (char 'x');
              cut ();
              "x" ^ rec_ab d ()
          )
        )
        (fun () -> consume "xac")
  );
  speculation "cut inside the recovered parser" ~input:"xac" ("Ok <hole>", 1)
    (fun d ->
      or_
        (fun () ->
          recover d ~sync:skip_rest
            (fun () ->
              context "s" (fun () ->
                  ignore (char 'x');
                  cut ();
                  spec_ab ()
              )
            )
            spec_hole
        )
        (fun () -> consume "xac")
  );
  speculation "after commit" ~input:"xac" ("Ok x<hole>", 1) (fun d ->
      or_
        (fun () ->
          ignore (char 'x');
          commit ();
          "x" ^ rec_ab d ()
        )
        (fun () -> consume "xac")
  );
  speculation "commit inside the recovered parser" ~input:"xac" ("Ok <hole>", 1)
    (fun d ->
      or_
        (fun () ->
          recover d ~sync:skip_rest
            (fun () ->
              ignore (char 'x');
              commit ();
              spec_ab ()
            )
            spec_hole
        )
        (fun () -> consume "xac")
  );
  speculation "commit inside the recovered parser, release" ~input:"xac"
    ("Ok <hole>", 1) (fun d ->
      or_
        (fun () ->
          recover ~release:true d ~sync:skip_rest
            (fun () ->
              ignore (char 'x');
              commit ();
              spec_ab ()
            )
            spec_hole
        )
        (fun () -> consume "xac")
  );
  speculation "fold_left" ~input:"ab+ac" ("Ok ab<hole>", 1) (fun d () ->
      fold_left (rec_ab d)
        (fun () ->
          ignore (char '+');
          fun a b -> a ^ b
        )
        ()
  );
  speculation "fold_left ~otherwise" ~input:"ab+ac" ("Ok ab<hole>", 1)
    (fun d () ->
      fold_left (rec_ab d)
        (fun () ->
          ignore (char '+');
          fun a b -> a ^ b
        )
        ~otherwise:"Z" ()
  );
  speculation "fold_right ~otherwise" ~input:"ab+ac" ("Ok ab<hole>", 1)
    (fun d () ->
      fold_right (rec_ab d)
        (fun () ->
          ignore (char '+');
          fun a b -> a ^ b
        )
        ~otherwise:"Z" ()
  );
  speculation "fold_right" ~input:"ab+ac" ("Ok ab<hole>", 1) (fun d () ->
      fold_right (rec_ab d)
        (fun () ->
          ignore (char '+');
          fun a b -> a ^ b
        )
        ()
  );
  speculation "nested recover" ("Ok <hole>", 1) (fun d () ->
      recover d ~sync:skip_rest
        (fun () -> recover d ~sync:skip_rest spec_ab spec_hole)
        spec_hole
  )

let state_after ?(input = "abx;") run =
  let d = Diagnostics.create () in
  let cell = Ref.create 0 in
  let r = parse ~diagnostics:d input (run d cell) in
  ( (match r with Ok v -> "Ok " ^ v | Error e -> "Error " ^ error_message e),
    List.map
      (fun (x : _ Diagnostics.entry) -> error_message x.value)
      (Diagnostics.to_list d),
    Ref.get cell
  )

let state = Alcotest.(triple string (list string) int)

let test_rule_a_inner_release () =
  let inner_warning =
    match parse "" (fun () -> fail "inner warning") with
    | Error e ->
        e
    | Ok () ->
        Alcotest.fail "expected a failure"
  in
  let nested ~release decide d cell () =
    let inner () =
      recover d
        ~sync:(fun () -> skip_while (fun c -> c <> ';'))
        (fun () ->
          ignore (char 'a');
          Ref.set cell 1;
          warn d inner_warning;
          decide ();
          ignore (char 'b');
          ignore (char 'c');
          "abc"
        )
        (fun _ -> "hole")
    in
    let v = recover ~release d ~sync:ignore inner (fun _ -> "outer hole") in
    ignore (char ';');
    v
  in
  List.iter
    (fun (name, decide) ->
      Alcotest.check state
        (name ^ ": an outer release does not keep what the inner recover undoes")
        (state_after (nested ~release:false decide))
        (state_after (nested ~release:true decide))
    )
    [ ("cut", cut); ("commit", commit) ];
  Alcotest.check state "the inner recover undoes its own changes"
    ("Ok hole", [ "expected 'c', found 'x'" ], 0)
    (state_after (nested ~release:true cut))

let test_barrier_outside_cut_context () =
  let ab () =
    ignore (consume "ab");
    "ab"
  in
  let ac () =
    ignore (consume "ac");
    "ac"
  in
  List.iter
    (fun (name, wrap) ->
      let run use_recover =
        state_after ~input:"ac" (fun d _ () ->
            let body () =
              if use_recover then
                recover d ~sync:ignore ab (fun _ -> "H")
              else
                ab ()
            in
            or_
              (fun () ->
                wrap (fun () ->
                    context "c" (fun () ->
                        cut ();
                        body ()
                    )
                )
              )
              ac ()
        )
      in
      Alcotest.check state
        (name ^ ": same as without recover")
        (run false) (run true)
    )
    [
      ("look_ahead", fun p -> look_ahead p);
      ( "capture",
        fun p -> match capture p with Ok v -> v | Error _ -> fail "captured"
      );
    ]

let test_commit_forgets_outer_failures () =
  let run use_recover =
    state_after ~input:"ax" (fun d _ () ->
        or_
          (fun () ->
            ignore
              (optional
                 (fun () ->
                   ignore (char 'a');
                   char 'b'
                 )
                 ()
              );
            let body () =
              ignore (char 'a');
              commit ();
              "a"
            in
            let v =
              if use_recover then
                recover d ~sync:ignore body (fun _ -> "H")
              else
                body ()
            in
            ignore (char 'q');
            v
          )
          (fun () -> "R")
          ()
    )
  in
  Alcotest.check state "same message as without recover" (run false) (run true)

let test_rule_a_expression () =
  let run use_recover =
    let d = Diagnostics.create () in
    let atom () = String.make 1 (digit ()) in
    let operand () =
      if use_recover then
        recover d ~sync:ignore atom (fun _ -> "H")
      else
        atom ()
    in
    let table =
      [
        [
          infix_left (fun () ->
              ignore (char '+');
              fun a b -> "(" ^ a ^ "+" ^ b ^ ")"
          );
          postfix (fun () ->
              ignore (consume "++");
              fun a -> "(" ^ a ^ "++)"
          );
        ];
      ]
    in
    let r =
      parse ~diagnostics:d "1++" (fun () -> expression ~operand table ())
    in
    ( (match r with Ok v -> "Ok " ^ v | Error e -> "Error " ^ error_message e),
      Diagnostics.length d
    )
  in
  Alcotest.(check (pair string int))
    "a recover in the operand does not take the infix branch of valid input"
    ("Ok (1++)", 0) (run true);
  Alcotest.(check (pair string int))
    "same as without recover" (run false) (run true)

let test_rule_a_precedence () =
  let d = Diagnostics.create () in
  let atom () = String.make 1 (digit ()) in
  let operand () = recover d ~sync:ignore atom (fun _ -> "H") in
  let operator () =
    match peek_char () with
    | Some '+' ->
        ignore (char '+');
        Some (1, infix_left (fun () a b -> "(" ^ a ^ "+" ^ b ^ ")"))
    | _ ->
        None
  in
  let r =
    parse ~diagnostics:d "1+x" (fun () -> precedence ~operand ~operator ())
  in
  Alcotest.(check (pair string int))
    "an operand after an operator replaces the end of the loop" ("Ok (1+H)", 1)
    ( (match r with Ok v -> "Ok " ^ v | Error e -> "Error " ^ error_message e),
      Diagnostics.length d
    )

type custom_error += Rule_probe

let rule_warning () =
  match parse "" (fun () -> fail "w") with
  | Error e ->
      e
  | Ok () ->
      Alcotest.fail "expected a failure"

let rule_show d r =
  ( ( match r with
    | Ok s ->
        "Ok " ^ s
    | Error e ->
        Printf.sprintf "Error %d %s" e.range.start (error_message e)
    ),
    List.map
      (fun (e : _ Diagnostics.entry) ->
        Printf.sprintf "%d %s" e.pos (error_message e.value)
      )
      (Diagnostics.to_list d)
  )

let rule_outcome = Alcotest.(pair string (list string))

let rule_run input g =
  let d = Diagnostics.create () in
  rule_show d (parse ~consume:`Partial ~diagnostics:d input (g d))

let rule_list d plain ?sep element () =
  if plain then
    match sep with None -> many element () | Some s -> sep_by element s ()
  else
    list ?sep d
      ~close:(fun () -> peek_char () = Some ')')
      ~sync:ignore element
      (fun _ -> "H")
      ()

let test_rule_a_user_failures () =
  let check name input expected g =
    Alcotest.check rule_outcome name expected (rule_run input g)
  in
  let bad d () =
    recover d
      ~sync:(fun () -> ignore (char 'x'))
      (fun () -> fail "bad")
      (fun _ -> "H")
  in
  let recovered = ("Ok Ha", [ "0 bad" ]) in
  check "fail in a branch of or_" "xa" recovered (fun d () ->
      let v = or_ (bad d) (fun () -> "B") () in
      v ^ String.make 1 (char 'a')
  );
  check "fail in optional" "xa" recovered (fun d () ->
      let v = optional (bad d) () in
      Option.value v ~default:"N" ^ String.make 1 (char 'a')
  );
  check "fail in one_of" "xa" recovered (fun d () ->
      let v = one_of [ bad d; (fun () -> "B") ] () in
      v ^ String.make 1 (char 'a')
  );
  check "fail in look_ahead" "xa" ("Ok H", []) (fun d () -> look_ahead (bad d));
  check "fail in require in or_" "xa" ("Ok Mxa", [ "0 bad" ]) (fun d () ->
      let v =
        or_
          (fun () ->
            require d (fun () -> fail "bad") (fun _ -> ());
            "M"
          )
          (fun () -> "B")
          ()
      in
      let x = String.make 1 (char 'x') in
      v ^ x ^ String.make 1 (char 'a')
  );
  check "fail in capture is not recovered" "xa" ("Ok Ex", []) (fun d () ->
      match capture (bad d) with
      | Ok v ->
          v
      | Error _ ->
          "E" ^ String.make 1 (char 'x')
  );
  check "error in a branch of or_ is not recovered" "xa" ("Ok Bx", [])
    (fun d () ->
      let v =
        or_
          (fun () ->
            recover d
              ~sync:(fun () -> ignore (char 'x'))
              (fun () -> error Rule_probe)
              (fun _ -> "H")
          )
          (fun () -> "B")
          ()
      in
      v ^ String.make 1 (char 'x')
  )

let test_rule_a_require_commit_far () =
  let check name pre =
    let with_require =
      rule_run "abd" (fun d () ->
          or_
            (fun () ->
              pre ();
              require d
                (fun () ->
                  commit ();
                  ignore (char ';')
                )
                ignore;
              ignore (char 'b');
              String.make 1 (char 'z')
            )
            (fun () -> "alt")
            ()
      )
    in
    let with_recover =
      rule_run "abd" (fun d () ->
          or_
            (fun () ->
              pre ();
              recover d ~sync:ignore
                (fun () ->
                  commit ();
                  ignore (char ';')
                )
                ignore;
              String.make 1 (char 'z')
            )
            (fun () -> "alt")
            ()
      )
    in
    Alcotest.check rule_outcome
      (name ^ ": the same errors as with recover")
      with_recover with_require
  in
  check "saved failure after the start" (fun () ->
      ignore (or_ (fun () -> consume "abc") (fun () -> consume "a") ())
  );
  check "saved failure at the start" (fun () ->
      ignore (or_ (fun () -> consume "ax") (fun () -> consume "a") ())
  )

let test_rule_a_release_commit_far () =
  let pre () =
    ignore (or_ (fun () -> consume "abc") (fun () -> consume "a") ())
  in
  let run release =
    rule_run "abd" (fun d () ->
        pre ();
        recover ~release d ~sync:ignore
          (fun () ->
            ignore (char 'b');
            commit ()
          )
          ignore;
        String.make 1 (char 'z')
    )
  in
  let plain =
    rule_run "abd" (fun _ () ->
        pre ();
        ignore (char 'b');
        commit ();
        String.make 1 (char 'z')
    )
  in
  Alcotest.check rule_outcome "without ~release" plain (run false);
  Alcotest.check rule_outcome "with ~release" plain (run true)

let test_rule_a_list_as_plain () =
  let same name input g =
    Alcotest.check rule_outcome
      (name ^ ": same as the plain form")
      (rule_run input (fun d -> g d true))
      (rule_run input (fun d -> g d false))
  in
  let w = rule_warning () in
  let r = Ref.create 0 in
  same "element fails in or_" "ab" (fun d plain () ->
      or_
        (fun () ->
          String.concat ","
            (rule_list d plain (fun () -> String.make 1 (char 'a')) ())
        )
        (fun () -> "alt")
        ()
  );
  same "element after a separator fails in or_" "a,b" (fun d plain () ->
      or_
        (fun () ->
          let v =
            String.concat ","
              (rule_list d plain
                 ~sep:(fun () -> ignore (char ','))
                 (fun () -> String.make 1 (char 'a'))
                 ()
              )
          in
          v ^ "@" ^ string_of_int (position ())
        )
        (fun () -> "alt")
        ()
  );
  same "an element that consumes nothing undoes its Ref.set" "a"
    (fun d plain () ->
      Ref.set r 0;
      let v =
        String.concat ","
          (rule_list d plain
             (fun () ->
               Ref.set r 7;
               "w"
             )
             ()
          )
      in
      v ^ string_of_int (Ref.get r)
  );
  same "a captured warning in an element in or_" "ab" (fun d plain () ->
      or_
        (fun () ->
          Ref.set r 0;
          let v =
            String.concat ","
              (rule_list d plain
                 (fun () ->
                   match capture (fun () -> char 'a') with
                   | Ok c ->
                       String.make 1 c
                   | Error e ->
                       Ref.set r 3;
                       warn d e;
                       "hole"
                 )
                 ()
              )
          in
          v ^ string_of_int (Ref.get r)
        )
        (fun () -> "alt")
        ()
  );
  same "a warning in an element in or_" "a" (fun d plain () ->
      or_
        (fun () ->
          String.concat ","
            (rule_list d plain
               (fun () ->
                 warn d w;
                 "w"
               )
               ()
            )
        )
        (fun () -> "alt")
        ()
  );
  same "a missing separator in or_" "a a" (fun d plain () ->
      or_
        (fun () ->
          String.concat ","
            (rule_list d plain
               ~sep:(fun () -> ignore (char ','))
               (fun () -> String.make 1 (char 'a'))
               ()
            )
        )
        (fun () -> "alt")
        ()
  )

let () =
  let open Alcotest in
  run "Capture"
    [
      ( "recovery",
        [
          test_case "grammar 1" `Quick test_grammar1;
          test_case "empty element with capture" `Quick test_empty_element;
          test_case "recover skips a delimiter" `Quick
            test_recover_skips_delimiter;
          test_case "recover: range after the input" `Quick
            test_recover_range_after_input;
          test_case "grammar 2 with cut" `Quick test_grammar2;
          test_case "grammar 2 streaming" `Quick test_grammar2_streaming;
          test_case "stale failure" `Quick test_stale_failure;
          test_case "progress in many" `Quick test_progress_in_many;
          test_case "progress skips a whole character" `Quick
            test_progress_whole_character;
          test_case "progress on an invalid byte" `Quick
            test_progress_invalid_byte;
          test_case "progress skips past the error" `Quick
            test_progress_skips_past_error;
          test_case "progress to the end" `Quick test_progress_to_end;
          test_case "end of input" `Quick test_end_of_input;
          test_case "fail ~from before the start" `Quick test_from_before_start;
          test_case "wrong collector" `Quick test_wrong_collector;
          test_case "failure at the end" `Quick test_failure_at_end;
          test_case "failure in sync or hole" `Quick
            test_failure_in_sync_or_hole;
          test_case "rollback" `Quick test_rollback;
          test_case "nested recovery is removed" `Quick
            test_nested_recovery_removed;
          test_case "inner error is removed" `Quick test_inner_error_removed;
          test_case "record: scope" `Quick test_recover_record_scope;
          test_case "record" `Quick test_recover_record;
          test_case "record: order" `Quick test_recover_record_order;
          test_case "record: release" `Quick test_recover_record_release;
          test_case "record: nested recover" `Quick test_recover_record_nested;
          test_case "record: not called on success" `Quick
            test_recover_record_not_called;
        ]
      );
      ( "rule A",
        [
          test_case "no recovery while speculating" `Quick
            test_no_recovery_while_speculating;
          test_case "recovery when decided" `Quick test_recovery_when_decided;
          test_case "inner recover under an outer release" `Quick
            test_rule_a_inner_release;
          test_case "barrier outside the cut context" `Quick
            test_barrier_outside_cut_context;
          test_case "commit forgets outer failures" `Quick
            test_commit_forgets_outer_failures;
          test_case "expression: infix and postfix on one level" `Quick
            test_rule_a_expression;
          test_case "precedence: operand after an operator" `Quick
            test_rule_a_precedence;
          test_case "fail and error" `Quick test_rule_a_user_failures;
          test_case "require: commit and the furthest failure" `Quick
            test_rule_a_require_commit_far;
          test_case "release: commit and the furthest failure" `Quick
            test_rule_a_release_commit_far;
          test_case "list behaves as its plain form" `Quick
            test_rule_a_list_as_plain;
        ]
      );
      ( "capture",
        [
          test_case "error value" `Quick test_error_value;
          test_case "success" `Quick test_success;
          test_case "success keeps failures" `Quick test_success_keeps_failures;
          test_case "failure restores" `Quick test_failure_restores;
          test_case "failure forgotten" `Quick test_failure_forgotten;
          test_case "cut does not escape" `Quick test_cut_does_not_escape;
          test_case "default keeps the rewind point" `Quick
            test_default_keeps_rewind_point;
          test_case "release: cut in a context does not escape" `Quick
            test_release_cut_in_context_does_not_escape;
          test_case "release: cut passes capture" `Quick
            test_release_cut_passes_capture;
          test_case "release moves the rewind point" `Quick
            test_release_moves_rewind_point;
          test_case "release: cut moves outer captures" `Quick
            test_release_cut_moves_outer_captures;
          test_case "release: recover syncs from the commit" `Quick
            test_release_recover_syncs_from_commit;
          test_case "inside or_" `Quick test_inside_or;
          test_case "inside many" `Quick test_inside_many;
          test_case "inside look_ahead" `Quick test_inside_look_ahead;
          test_case "nested" `Quick test_nested;
          test_case "outer contexts" `Quick test_outer_contexts;
          test_case "more than 8 outer contexts" `Quick test_many_outer_contexts;
          test_case "outer:false" `Quick test_outer_false;
          test_case "outer:false render" `Quick test_outer_false_render;
          test_case "outer:false with release" `Quick test_outer_false_release;
          test_case "limits propagate" `Quick test_limits_propagate;
          test_case "streaming pins start" `Quick test_streaming_pins_start;
          test_case "streaming release" `Quick test_streaming_release;
          test_case "release keeps inner rewinds" `Quick
            test_release_keeps_inner_rewinds;
          test_case "release keeps effects before the cut" `Quick
            test_release_keeps_effects_before_the_cut;
          test_case "release: memory bounded with Ref.set and cut" `Quick
            test_release_memory_bounded_with_ref;
          test_case "release: a step that goes back lowers the capture" `Quick
            test_release_clamps_the_capture;
          test_case "release: each construct undoes its empty step" `Quick
            test_release_construct_rewinds;
          test_case "read raises in the end check" `Quick test_guard_read_raises;
          test_case "read raises in the forced step" `Quick
            test_jump_read_raises;
          test_case "streaming release: commit inside recognize" `Quick
            test_streaming_release_commit_in_recognize;
          test_case "streaming nested release" `Quick
            test_streaming_nested_release;
        ]
      );
    ]
