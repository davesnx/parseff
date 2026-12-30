open Parseff

type line =
  | Heading of int * string
  | Item of string
  | Fence of string
  | Blank
  | Para of string

let rest () =
  let s = take_while (fun c -> c <> '\n') in
  ignore (optional (fun () -> char '\n'));
  s

let line () =
  match peek_char () with
  | Some '#' ->
      let hashes = take_while ~at_most:6 (fun c -> c = '#') in
      let _ = char ' ' in
      Heading (String.length hashes, rest ())
  | Some ('-' | '*') ->
      let _ = any_char () in
      let _ = char ' ' in
      Item (rest ())
  | Some '`' ->
      literal "```";
      Fence (rest ())
  | Some '\n' ->
      let _ = char '\n' in
      Blank
  | _ -> Para (rest ())

let generate path target =
  let oc = open_out_bin path in
  let n = ref 0 in
  let i = ref 0 in
  while !n < target do
    let s =
      match !i mod 8 with
      | 0 -> Printf.sprintf "## Section %d\n" !i
      | 1 | 5 -> "\n"
      | 2 -> Printf.sprintf "- item %d with a short note\n" !i
      | 3 -> Printf.sprintf "* other item %d\n" !i
      | 4 -> "```ocaml\n"
      | 6 -> "```\n"
      | _ ->
          Printf.sprintf
            "Paragraph %d has some prose that runs for a while to make the \
             line long enough to look like real text.\n"
            !i
    in
    output_string oc s;
    n := !n + String.length s;
    incr i
  done;
  close_out oc;
  !i

type counts = {
  mutable heading : int;
  mutable item : int;
  mutable fence : int;
  mutable blank : int;
  mutable para : int;
}

let tally c = function
  | Heading _ -> c.heading <- c.heading + 1
  | Item _ -> c.item <- c.item + 1
  | Fence _ -> c.fence <- c.fence + 1
  | Blank -> c.blank <- c.blank + 1
  | Para _ -> c.para <- c.para + 1

let total c = c.heading + c.item + c.fence + c.blank + c.para

let run path ~first =
  let ic = open_in_bin path in
  let src = Source.of_channel ~buf_size:65536 ic in
  let head = { heading = 0; item = 0; fence = 0; blank = 0; para = 0 } in
  Source.parse_each src line
  |> Seq.take first
  |> Seq.iter (function
       | Ok l -> tally head l
       | Error e -> failwith (render_error ~name:path e));
  let tail = { heading = 0; item = 0; fence = 0; blank = 0; para = 0 } in
  let r = Source.parse src (fun () -> many_iter line (tally tail)) in
  close_in ic;
  (match r with Ok () -> () | Error e -> failwith (render_error ~name:path e));
  (head, tail)

let () =
  match Sys.argv with
  | [| _; "gen"; path; mb |] ->
      Printf.printf "%d lines\n" (generate path (int_of_string mb * 1_000_000))
  | [| _; path; first; expected |] ->
      let t0 = Unix.gettimeofday () in
      let head, tail = run path ~first:(int_of_string first) in
      let dt = Unix.gettimeofday () -. t0 in
      let size = float (Unix.stat path).st_size /. 1e6 in
      let top =
        float ((Gc.quick_stat ()).top_heap_words * (Sys.word_size / 8)) /. 1e6
      in
      Printf.printf
        "head %d lines, tail %d lines (h=%d i=%d f=%d b=%d p=%d), %.1f MB in \
         %.2fs (%.0f MB/s), top heap %.1f MB\n"
        (total head) (total tail) tail.heading tail.item tail.fence tail.blank
        tail.para size dt (size /. dt) top;
      assert (total head = int_of_string first);
      assert (total head + total tail = int_of_string expected);
      print_endline "mdlines: ok"
  | _ -> prerr_endline "usage: main (gen PATH MB | PATH FIRST EXPECTED)"
