open Parseff

let ops = "|&=<>~+-*/%^"
let level_of c = String.index_opt ops c

let number () =
  skip_whitespace ();
  ignore (take_while ~at_least:1 ~label:"digit" (fun c -> c >= '0' && c <= '9'));
  1

let add = infix_left (fun () -> ignore (any_char ()); ( + ))

let operator () =
  skip_whitespace ();
  match peek_char () with
  | Some c -> ( match level_of c with Some l -> Some (l, add) | None -> None)
  | None -> None

let with_precedence () = precedence ~operand:number ~operator ()

let rec climb limit left =
  skip_whitespace ();
  match peek_char () with
  | Some c -> (
      match level_of c with
      | Some level when level >= limit ->
          ignore (any_char ());
          let right = climb (level + 1) (number ()) in
          climb limit (left + right)
      | _ -> left)
  | None -> left

let by_hand () = climb 0 (number ())

let () =
  let mode = Sys.argv.(1) in
  let n = int_of_string Sys.argv.(2) in
  let ops_per = int_of_string Sys.argv.(3) in
  let rng = Random.State.make [| 7 |] in
  let b = Buffer.create (n * 8) in
  for i = 1 to n do
    if i > 1 then Buffer.add_string b " ; ";
    Buffer.add_string b "1";
    for _ = 1 to ops_per do
      Buffer.add_char b ' ';
      Buffer.add_char b ops.[Random.State.int rng (String.length ops)];
      Buffer.add_string b " 1"
    done
  done;
  let input = Buffer.contents b in
  let expr = if mode = "precedence" then with_precedence else by_hand in
  let exprs () =
    List.length (sep_by expr (fun () -> skip_whitespace (); ignore (char ';')) ())
  in
  let t0 = Unix.gettimeofday () in
  let r = parse input exprs in
  Printf.printf "%s: %d expressions of %d operators, %.3f s, %s\n" mode n ops_per
    (Unix.gettimeofday () -. t0)
    (match r with Ok v -> string_of_int v ^ " parsed" | Error e -> error_message e)
