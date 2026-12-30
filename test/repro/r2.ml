open Parseff

type token = Name | Number | Symbol | End

let is_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'

let token () =
  skip_whitespace ();
  match peek_char () with
  | None -> End
  | Some c when is_letter c -> skip_while is_letter; Name
  | Some c when is_digit c -> skip_while is_digit; Number
  | Some _ -> ignore (any_char ()); Symbol

let current = ref End
let hand_advance () = current := token ()

let count_hand () =
  hand_advance ();
  let n = ref 0 in
  while !current <> End do
    incr n;
    hand_advance ()
  done;
  !n

let read_at = ref (-1)
let cached = ref End
let stop = ref 0

let peek () =
  let here = position () in
  if !read_at <> here then begin
    let t, after = peek_with token in
    read_at := here;
    cached := t;
    stop := after
  end;
  !cached

let peek_advance () =
  ignore (peek ());
  skip_to !stop

let count_peek () =
  read_at := -1;
  let n = ref 0 in
  while peek () <> End do
    incr n;
    peek_advance ()
  done;
  skip_whitespace ();
  !n

let () =
  let mode = Sys.argv.(1) in
  let reps = int_of_string Sys.argv.(2) in
  let input =
    String.concat "" (List.init reps (fun _ -> "local x_1 = f(a, 42) + y * 3;\n"))
  in
  let p = if mode = "peek_with" then count_peek else count_hand in
  let t0 = Unix.gettimeofday () in
  let r = parse input p in
  Printf.printf "%s: %.3f s, %s\n" mode (Unix.gettimeofday () -. t0)
    (match r with Ok n -> string_of_int n ^ " tokens" | Error e -> error_message e)
