let n = 100_000
let letter () = ignore (Parseff.satisfy (fun c -> c = 'a') ~label:"a")
let hook ~start:_ _ = None

let per_iteration name step =
  let words = ref 0. in
  ( match
      Parseff.parse ~consume:`Partial
        (String.make (n + 1) 'a')
        (fun () ->
          let before = Gc.minor_words () in
          for _ = 1 to n do
            step ()
          done;
          words := Gc.minor_words () -. before
        )
    with
  | Ok () ->
      ()
  | Error e ->
      failwith (Parseff.error_message e)
  );
  Printf.printf "%-44s %6.2f words/iter\n" name (!words /. float_of_int n)

let failing_branch () =
  letter ();
  ignore (Parseff.char 'b')

let () =
  per_iteration "success: plain" letter;
  per_iteration "success: region" (fun () -> Parseff.region hook letter);
  per_iteration "recovered failure: or_ plain" (fun () ->
      Parseff.or_ failing_branch letter ()
  );
  per_iteration "recovered failure: or_ region" (fun () ->
      Parseff.or_ (fun () -> Parseff.region hook failing_branch) letter ()
  );
  per_iteration "recovered failure: or_ context" (fun () ->
      Parseff.or_ (fun () -> Parseff.context "c" failing_branch) letter ()
  );
  let input = "{" ^ String.make 200 'a' ^ "\n" ^ String.make 200 'a' in
  let parser () =
    ignore (Parseff.char '{');
    ignore (Parseff.take_while (fun c -> c = 'a' || c = '\n'));
    ignore (Parseff.char '}')
  in
  let reps = 1000 in
  let before = Gc.minor_words () in
  for _ = 1 to reps do
    match Parseff.parse ~consume:`Partial input parser with
    | Ok () ->
        assert false
    | Error _ ->
        ()
  done;
  let fail_words = (Gc.minor_words () -. before) /. float_of_int reps in
  let ok_input = input ^ "}" in
  let before = Gc.minor_words () in
  for _ = 1 to reps do
    match Parseff.parse ~consume:`Partial ok_input parser with
    | Ok () ->
        ()
    | Error _ ->
        assert false
  done;
  let ok_words = (Gc.minor_words () -. before) /. float_of_int reps in
  Printf.printf "%-44s %6.0f words\n"
    "materialize one error (failed - ok parse)" (fail_words -. ok_words)
