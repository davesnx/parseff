open Parseff

let encode_frame kind payload =
  let len = 1 + String.length payload in
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int len);
  Bytes.to_string b ^ String.make 1 (Char.chr kind) ^ payload

let chunked n s =
  let pos = ref 0 in
  Source.of_chunks (fun () ->
      if !pos >= String.length s then None
      else begin
        let k = min n (String.length s - !pos) in
        let c = String.sub s !pos k in
        pos := !pos + k;
        Some c
      end)

let frame_take () =
  let len = BE.any_uint32 () in
  let kind = any_uint8 () in
  (kind, take (len - 1))

let frame_commit () =
  let len = BE.any_uint32 () in
  let kind = any_uint8 () in
  commit ();
  cut ();
  (kind, take (len - 1))

let frame_iter () =
  let len = BE.any_uint32 () in
  let kind = any_uint8 () in
  let buf = Buffer.create (max 0 (len - 1)) in
  take_iter (len - 1) (fun s -> Buffer.add_string buf (Slice.to_string s));
  (kind, Buffer.contents buf)

let frame_within () =
  let len = BE.any_uint32 () in
  within len (fun () ->
      let kind = any_uint8 () in
      (kind, take_while (fun _ -> true)))

let big = String.init 200_000 (fun i -> Char.chr (97 + (i mod 26)))

let stream =
  String.concat ""
    [
      encode_frame 1 "hello";
      encode_frame 2 "";
      encode_frame 3 (String.make 300 'x');
      encode_frame 4 big;
      encode_frame 5 "world";
    ]

let truncated = stream ^ String.sub (encode_frame 6 "cut short") 0 9

let run ?backtrack_window name chunk parser input =
  let src = chunked chunk input in
  let got = ref [] in
  let err = ref None in
  Seq.iter
    (function
      | Ok (k, p) -> got := (k, String.length p) :: !got
      | Error e -> err := Some e)
    (Source.parse_each ?backtrack_window src parser);
  let got = List.rev !got in
  Printf.printf "%s chunk=%d: %d frames [%s]%s\n" name chunk (List.length got)
    (String.concat "; " (List.map (fun (k, n) -> Printf.sprintf "%d:%d" k n) got))
    (match !err with
    | None -> ""
    | Some e -> Printf.sprintf ", then error at %d: %s" e.range.start (error_message e));
  (got, !err)

let () =
  let want = [ (1, 5); (2, 0); (3, 300); (4, 200_000); (5, 5) ] in
  let ok = ref true in
  List.iter
    (fun chunk ->
      List.iter
        (fun (name, backtrack_window, parser, expect_ok) ->
          let check got err trunc =
            let pass = got = want && (err <> None) = trunc in
            if pass <> expect_ok then begin
              ok := false;
              print_endline "  ^ UNEXPECTED"
            end
          in
          let got, err = run ?backtrack_window name chunk parser stream in
          check got err false;
          let got, err =
            run ?backtrack_window (name ^ "+trunc") chunk parser truncated
          in
          check got err true)
        [
          ("take", None, frame_take, false);
          ("take+commit", None, frame_commit, false);
          ("take+window", Some (1 lsl 20), frame_take, true);
          ("take_iter", None, frame_iter, true);
          ("within", None, frame_within, false);
        ])
    [ 3; 1000 ];
  (match
     Source.parse_each (chunked 3 truncated) frame_iter
     |> Seq.filter_map (function Error e -> Some e | Ok _ -> None)
     |> List.of_seq
   with
  | [ e ] -> print_endline (render_error ~name:"truncated.bin" e)
  | _ -> ok := false);
  if !ok then print_endline "frames: ok" else exit 1
