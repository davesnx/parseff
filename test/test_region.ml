type Parseff.custom_error +=
  | Unterminated_block of { start : int }
  | Bad_item of int
  | Wrapped of Parseff.custom_error

let item () =
  ignore (Parseff.satisfy (fun c -> c >= 'a' && c <= 'z') ~label:"letter")

let unterminated calls ~start (e : Parseff.error) =
  incr calls;
  match e.kind with
  | Expected { found = End; _ } ->
      Some (Unterminated_block { start })
  | _ ->
      None

let block hook () =
  Parseff.region hook (fun () ->
      ignore (Parseff.consume "{");
      let items = Parseff.many item () in
      ignore (Parseff.consume "}");
      List.length items
  )

let custom = function
  | Unterminated_block { start } ->
      Printf.sprintf "unterminated block opened at %d" start
  | Bad_item n ->
      Printf.sprintf "bad item at %d" n
  | Wrapped _ ->
      "wrapped"
  | _ ->
      "?"

let describe = function
  | Ok n ->
      Printf.sprintf "Ok %d" n
  | Error (e : Parseff.error) ->
      Printf.sprintf "Error [%d,%d) %s" e.range.start e.range.stop
        (Parseff.error_message ~custom e)

let check_result name expected r =
  Alcotest.(check string) name expected (describe r)

let test_unterminated_block () =
  let calls = ref 0 in
  let r = Parseff.parse "{abc" (block (unterminated calls)) in
  ( match r with
  | Error { kind = Custom (Unterminated_block { start = 0 }); _ } ->
      ()
  | _ ->
      Alcotest.fail "expected Custom (Unterminated_block { start = 0 })"
  );
  check_result "covers the block" "Error [0,4) unterminated block opened at 0" r;
  Alcotest.(check int) "hook ran once" 1 !calls

let test_unterminated_block_keeps_contexts () =
  let calls = ref 0 in
  let r =
    Parseff.parse "x{ab" (fun () ->
        ignore (Parseff.char 'x');
        Parseff.context ~delimited:true "block" (block (unterminated calls))
    )
  in
  match r with
  | Error
      { kind = Custom (Unterminated_block { start = 1 }); contexts; range; _ }
    ->
      Alcotest.(check (list string))
        "contexts" [ "block" ]
        (List.map (fun (c : Parseff.context) -> c.name) contexts);
      Alcotest.(check (pair int int)) "range" (1, 4) (range.start, range.stop)
  | _ ->
      Alcotest.fail "expected Unterminated_block at 1"

let test_none_passes_through () =
  let plain = Parseff.parse "{a!" (block (fun ~start:_ _ -> None)) in
  let calls = ref 0 in
  let mapped = Parseff.parse "{a!" (block (unterminated calls)) in
  check_result "None keeps the error"
    {|Error [2,3) expected letter or "}", found '!'|} plain;
  check_result "not at end of input, hook declines" (describe plain) mapped;
  Alcotest.(check int) "hook ran once" 1 !calls

let test_failure_at_start_not_rewritten () =
  let calls = ref 0 in
  let r = Parseff.parse "x" (block (unterminated calls)) in
  check_result "failure at the opener is the caller's"
    {|Error [0,1) expected "{", found 'x'|} r;
  Alcotest.(check int) "hook not called" 0 !calls

let test_or_recovered_failure_costs_nothing () =
  let calls = ref 0 in
  let r =
    Parseff.parse "{ab"
      (Parseff.or_
         (block (unterminated calls))
         (fun () ->
           ignore (Parseff.consume "{ab");
           0
         )
      )
  in
  check_result "right branch wins" "Ok 0" r;
  Alcotest.(check int) "hook not called on success" 0 !calls

let test_or_recovered_failure_still_furthest () =
  let calls = ref 0 in
  let r =
    Parseff.parse "{ab"
      (Parseff.or_
         (block (unterminated calls))
         (fun () ->
           ignore (Parseff.consume "{");
           0
         )
      )
  in
  check_result "the furthest failure is inside the region"
    "Error [0,3) unterminated block opened at 0" r;
  Alcotest.(check int) "hook ran once" 1 !calls

let test_or_other_branch_furthest () =
  let calls = ref 0 in
  let r =
    Parseff.parse "{abc"
      (Parseff.or_
         (fun () ->
           Parseff.region (unterminated calls) (fun () ->
               ignore (Parseff.consume "{a");
               ignore (Parseff.consume "}");
               0
           )
         )
         (fun () ->
           ignore (Parseff.consume "{abc");
           ignore (Parseff.consume "}");
           0
         )
      )
  in
  check_result "furthest failure outside the region is untouched"
    {|Error [4,4) expected "}", found end of input|} r;
  Alcotest.(check int) "hook not called" 0 !calls

let test_many_iterations () =
  let calls = ref 0 in
  let group () =
    Parseff.region (unterminated calls) (fun () ->
        ignore (Parseff.consume "(");
        item ();
        ignore (Parseff.consume ")")
    )
  in
  let parser () = List.length (Parseff.many group ()) in
  check_result "many ends cleanly" "Ok 3" (Parseff.parse "(a)(b)(c)" parser);
  Alcotest.(check int) "no call when many stops at an opener" 0 !calls;
  check_result "an open group at the end is rewritten"
    "Error [6,8) unterminated block opened at 6"
    (Parseff.parse "(a)(b)(c" parser);
  Alcotest.(check int) "one call for the escaping failure" 1 !calls

let test_backtracking_region_called_once () =
  let calls = ref 0 in
  let seen = ref [] in
  let hook ~start (e : Parseff.error) =
    incr calls;
    seen := Parseff.error_message e :: !seen;
    Some (Bad_item start)
  in
  let parser () =
    List.length
      (Parseff.many
         (Parseff.or_
            (fun () ->
              Parseff.region hook (fun () ->
                  ignore (Parseff.char 'a');
                  ignore (Parseff.char 'b')
              )
            )
            (fun () -> ignore (Parseff.char 'a'))
         )
         ()
      )
  in
  check_result "success after many failed regions" "Ok 4"
    (Parseff.parse "aaaa" parser);
  Alcotest.(check int) "no call on success" 0 !calls;
  check_result "last region failure is the furthest" "Error [2,3) bad item at 2"
    (Parseff.parse "aaaz" parser);
  Alcotest.(check int) "one call" 1 !calls;
  Alcotest.(check (list string))
    "the hook sees the merged expectation"
    [ "expected 'a', 'b', or end of input, found 'z'" ]
    !seen

let test_nested_innermost_first () =
  let order = ref [] in
  let inner ~start:_ (e : Parseff.error) =
    order := "inner" :: !order;
    match e.kind with Expected _ -> Some (Bad_item 0) | _ -> None
  in
  let outer ~start:_ (e : Parseff.error) =
    order := "outer" :: !order;
    match e.kind with Custom c -> Some (Wrapped c) | _ -> None
  in
  let r =
    Parseff.parse "{{a" (fun () ->
        Parseff.region outer (fun () ->
            ignore (Parseff.consume "{");
            Parseff.region inner (fun () ->
                ignore (Parseff.consume "{");
                item ();
                ignore (Parseff.consume "}")
            );
            ignore (Parseff.consume "}")
        )
    )
  in
  ( match r with
  | Error { kind = Custom (Wrapped (Bad_item 0)); range; _ } ->
      Alcotest.(check (pair int int))
        "outer range" (0, 3) (range.start, range.stop)
  | _ ->
      Alcotest.fail "expected Wrapped (Bad_item 0)"
  );
  Alcotest.(check (list string)) "order" [ "inner"; "outer" ] (List.rev !order)

let test_commit_forgets_region () =
  let calls = ref 0 in
  let r =
    Parseff.parse "{ab" (fun () ->
        Parseff.or_
          (fun () ->
            ignore
              (Parseff.or_
                 (block (unterminated calls))
                 (fun () ->
                   ignore (Parseff.consume "{");
                   0
                 )
                 ()
              );
            Parseff.commit ();
            ignore (Parseff.consume "y");
            0
          )
          (fun () -> 0)
          ()
    )
  in
  check_result "commit drops the region's failure"
    {|Error [1,3) expected "y", found 'ab'|} r;
  Alcotest.(check int) "hook not called" 0 !calls

let test_fail_not_rewritten () =
  let calls = ref 0 in
  let r =
    Parseff.parse "{a" (fun () ->
        Parseff.region (unterminated calls) (fun () ->
            ignore (Parseff.consume "{");
            item ();
            Parseff.fail "boom" + 0
        )
    )
  in
  check_result "fail escapes" "Error [2,2) boom" r;
  Alcotest.(check int) "hook not called" 0 !calls

let words_per_call parser =
  let n = 10_000 in
  let words = ref 0. in
  ( match
      Parseff.parse ~consume:`Partial (String.make n 'a') (fun () ->
          let before = Gc.minor_words () in
          for _ = 1 to n do
            parser ()
          done;
          words := Gc.minor_words () -. before
      )
    with
  | Ok () ->
      ()
  | Error _ ->
      Alcotest.fail "expected success"
  );
  !words /. float_of_int n

let test_success_path_allocates_nothing () =
  let hook ~start:_ _ = None in
  let plain () = item () in
  let wrapped () = Parseff.region hook item in
  let base = words_per_call plain in
  let with_region = words_per_call wrapped in
  Alcotest.(check (float 0.01)) "region adds no words" base with_region

let () =
  let open Alcotest in
  run "Region"
    [
      ( "region",
        [
          test_case "unterminated block" `Quick test_unterminated_block;
          test_case "keeps contexts" `Quick
            test_unterminated_block_keeps_contexts;
          test_case "None passes through" `Quick test_none_passes_through;
          test_case "failure at start not rewritten" `Quick
            test_failure_at_start_not_rewritten;
          test_case "or_ recovered failure costs nothing" `Quick
            test_or_recovered_failure_costs_nothing;
          test_case "or_ recovered failure still furthest" `Quick
            test_or_recovered_failure_still_furthest;
          test_case "or_ other branch furthest" `Quick
            test_or_other_branch_furthest;
          test_case "many iterations" `Quick test_many_iterations;
          test_case "backtracking region called once" `Quick
            test_backtracking_region_called_once;
          test_case "nested innermost first" `Quick test_nested_innermost_first;
          test_case "commit forgets region" `Quick test_commit_forgets_region;
          test_case "fail not rewritten" `Quick test_fail_not_rewritten;
          test_case "success path allocates nothing" `Quick
            test_success_path_allocates_nothing;
        ]
      );
    ]
