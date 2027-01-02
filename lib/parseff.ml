type span = { buf : string; off : int; len : int }

let one_char_strings = Array.init 256 (fun i -> String.make 1 (Char.chr i))

external bytes_get16 : bytes -> int -> int = "%caml_bytes_get16u"
external bytes_get32 : bytes -> int -> int32 = "%caml_bytes_get32u"
external bytes_get64u : bytes -> int -> int64 = "%caml_bytes_get64u"
external bytes_set16 : bytes -> int -> int -> unit = "%caml_bytes_set16u"
external bytes_set32 : bytes -> int -> int32 -> unit = "%caml_bytes_set32u"
external bytes_set64u : bytes -> int -> int64 -> unit = "%caml_bytes_set64u"

(* For lengths >= 2 the last word can overlap the previous one, keeping both
   reads and writes inside the slice without a byte-by-byte tail. *)
let short_sub inp off len =
  let b = Bytes.create len in
  if len >= 8 then begin
    let last = len - 8 in
    let i = ref 0 in
    while !i < last do
      bytes_set64u b !i (bytes_get64u inp (off + !i));
      i := !i + 8
    done;
    bytes_set64u b last (bytes_get64u inp (off + last))
  end else if len >= 4 then begin
    bytes_set32 b 0 (bytes_get32 inp off);
    bytes_set32 b (len - 4) (bytes_get32 inp (off + len - 4))
  end else begin
    bytes_set16 b 0 (bytes_get16 inp off);
    bytes_set16 b (len - 2) (bytes_get16 inp (off + len - 2))
  end;
  Bytes.unsafe_to_string b

let[@inline always] string_slice inp off len total_len =
  if len = 0 then
    ""
  else if len = 1 then
    Array.unsafe_get one_char_strings (Char.code (Bytes.unsafe_get inp off))
  else if off = 0 && len = total_len then
    Bytes.unsafe_to_string inp
  else if len <= 64 then
    short_sub inp off len
  else
    Bytes.sub_string inp off len

let[@inline always] span_to_string s =
  let total_len = String.length s.buf in
  if s.off < 0 || s.len < 0 || s.off > total_len - s.len then
    invalid_arg "Parseff.Slice.to_string";
  string_slice (Bytes.unsafe_of_string s.buf) s.off s.len total_len

let[@inline always] span_length s = s.len

let[@inline always] span_get s i =
  if i < 0 || i >= s.len then invalid_arg "Parseff.Slice.get";
  String.unsafe_get s.buf (s.off + i)

external string_get64u : string -> int -> int64 = "%caml_string_get64u"
external string_get32u : string -> int -> int32 = "%caml_string_get32u"

let span_of_string s = { buf = s; off = 0; len = String.length s }

(* FxHash rounds over 8-byte words, then the MurmurHash3 64-bit finalizer. A
   tail shorter than 8 bytes is read as overlapping words, so every byte is
   read once or twice and no byte loop runs. *)
let[@inline always] fx_round h w =
  Int64.mul
    (Int64.logxor
       (Int64.logor (Int64.shift_left h 5) (Int64.shift_right_logical h 59))
       w
    )
    0x517cc1b727220a95L

let span_hash s =
  let buf = s.buf in
  let off = s.off in
  let len = s.len in
  let h = ref (Int64.of_int len) in
  if len >= 8 then begin
    let last = off + len - 8 in
    let i = ref off in
    while !i < last do
      h := fx_round !h (string_get64u buf !i);
      i := !i + 8
    done;
    h := fx_round !h (string_get64u buf last)
  end else if len >= 4 then begin
    let lo = Int64.of_int32 (string_get32u buf off) in
    let hi = Int64.of_int32 (string_get32u buf (off + len - 4)) in
    h :=
      fx_round !h
        (Int64.logor (Int64.logand lo 0xFFFFFFFFL) (Int64.shift_left hi 32))
  end else if len > 0 then begin
    let b0 = Char.code (String.unsafe_get buf off) in
    let b1 = Char.code (String.unsafe_get buf (off + (len lsr 1))) in
    let b2 = Char.code (String.unsafe_get buf (off + len - 1)) in
    h := fx_round !h (Int64.of_int (b0 lor (b1 lsl 8) lor (b2 lsl 16)))
  end;
  let h = !h in
  let h = Int64.logxor h (Int64.shift_right_logical h 33) in
  let h = Int64.mul h 0xff51afd7ed558ccdL in
  let h = Int64.logxor h (Int64.shift_right_logical h 33) in
  let h = Int64.mul h 0xc4ceb9fe1a85ec53L in
  let h = Int64.logxor h (Int64.shift_right_logical h 33) in
  Int64.to_int h land max_int

let rec equal_words a ao b bo i last =
  if i + 8 < last then
    string_get64u a (ao + i) = string_get64u b (bo + i)
    && string_get64u a (ao + i + 8) = string_get64u b (bo + i + 8)
    && equal_words a ao b bo (i + 16) last
  else
    (i >= last || string_get64u a (ao + i) = string_get64u b (bo + i))
    && string_get64u a (ao + last) = string_get64u b (bo + last)

let rec equal_bytes a ao b bo i len =
  i = len
  || String.unsafe_get a (ao + i) = String.unsafe_get b (bo + i)
     && equal_bytes a ao b bo (i + 1) len

let span_blit src src_off dst dst_off len =
  if
    len < 0 || src_off < 0
    || src_off > src.len - len
    || dst_off < 0
    || dst_off > Bytes.length dst - len
  then
    invalid_arg "Parseff.Slice.blit";
  Bytes.blit_string src.buf (src.off + src_off) dst dst_off len

(* Compares 8-byte words, then the last 8 bytes, which may overlap the words
   already compared. Below 8 bytes the same goes for 4-byte words. *)
let span_equal a b =
  let len = a.len in
  len = b.len
  &&
  if len >= 8 then
    equal_words a.buf a.off b.buf b.off 0 (len - 8)
  else if len >= 4 then
    (string_get32u a.buf a.off : int32) = string_get32u b.buf b.off
    && (string_get32u a.buf (a.off + len - 4) : int32)
       = string_get32u b.buf (b.off + len - 4)
  else
    equal_bytes a.buf a.off b.buf b.off 0 len

type location = { offset : int; line : int; byte_col : int }
type range_data = { start : int; stop : int }
type note_data = { at : range_data option; text : string }
type proposal = { target : range_data; replacement : string }
type proposal_set = Bounded of proposal list | Overflow

type endian = Big | Little

type custom_error = ..

module Fail_exception = struct
  exception Fail
end

open Fail_exception

type fail_extra = {
  from : int;
  upto : int;
  notes : note_data list;
  help : string option;
  proposals : proposal_set;
}

let no_end = max_int

type over = {
  opos : int;
  mutable oitems : (int * string) list;
  mutable oend : int;
  mutable on : int;
  mutable opushes : int;
  mutable oclip : int;
  mutable ohelp : string option;
  mutable onotes : note_data list;
  mutable oproposals : proposal_set;
}

type far_extra =
  | No_extra
  | Over of over
  | Payload of custom_error
  | Payload_ext of custom_error * fail_extra
  | Payload_failure of string * fail_extra
  | Payload_limit of int * fail_extra
type abort_frames = {
  at : int;
  mutable open_frames : (string * int * bool) list;
}

exception Depth_limit_exceeded of int * bool * abort_frames

type line_index = {
  mutable starts : int array;
  mutable count : int;
  mutable scanned_up_to : int;
  mutable line_base : int;
  mutable cut_line : int;
  mutable cut_at : int;
  mutable cut_chars : int;
  mutable hint : int;
}

type line_tracking =
  | Unindexed
  | Indexed of line_index
  | First_buffer of bytes
  | Deferred of {
      previous : line_tracking;
      input : bytes;
      base : int;
      size : int;
    }

let frame_choice = 0
let frame_repeat = 1
let frame_barrier = 2
let frame_last_branch = 3
let frame_kind_mask = 3
let frame_committed_bit = 4
let frame_pin_bit = 8
let frame_capture_bit = 16
let frame_capture = frame_barrier lor frame_capture_bit
let frame_clamp_bit = 32
let frame_kept_bit = 64
let frame_recovery_bit = 128
let frame_recovery = frame_barrier lor frame_recovery_bit
let frame_recovered_bit = 256
let frame_held_bit = 512
let frame_step_bit = 1024
let frame_alternative = frame_choice
let frame_step = frame_choice lor frame_step_bit
let frame_stride = 2
let frame_trail_shift = 11

type backtrack_window_error = { limit : int; oldest : int }

exception Backtrack_window_exceeded of backtrack_window_error * abort_frames

type bigstring =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type source = {
  mutable unread : bytes;
  mutable unread_off : int;
  mutable unread_len : int;
  mutable stamp : int;
  mutable origin : int;
  mutable offset : int;
  feed : feed;
  mutable eof : bool;
  (* A valid backtrack window is at least two, so zero denotes an idle source. *)
  mutable window : int;
}

and feed =
  | Complete
  | Read of {
      read : bytes -> int -> int -> int;
      mutable tmp : bytes;
      tmp_cap : int;
      mutable grow : bool;
      mutable held : int;
    }
  | Chunks of chunks * (unit -> string option)
  | Pushed of chunks * bool ref
  | Bigstrings of bigstrings
  | Frame of frame

and frame = { outer : source option; limit : int; mutable outer_len : int }

and chunks = { mutable pending : string; mutable pending_pos : int }

and bigstrings = {
  next_slice : unit -> (bigstring * int * int) option;
  mutable slice : bigstring;
  mutable slice_pos : int;
  mutable slice_stop : int;
  mutable first_room : int;
}

type far = {
  mutable pos : int;
  mutable n : int;
  mutable k0 : int;
  mutable s0 : string;
  mutable k1 : int;
  mutable s1 : string;
  mutable kinds : int array;
  mutable strs : string array;
  mutable special : int;
  mutable extra : far_extra;
  mutable fctx : int;
  mutable chain_pos : int;
  mutable chain : (string * int * bool) list;
}

let far_none =
  {
    pos = min_int;
    n = 0;
    k0 = 0;
    s0 = "";
    k1 = 0;
    s1 = "";
    kinds = [||];
    strs = [||];
    special = 0;
    extra = No_extra;
    fctx = 0;
    chain_pos = min_int;
    chain = [];
  }

let far_copy f =
  if f == far_none then
    f
  else
    {
      f with
      kinds = Array.copy f.kinds;
      strs = Array.copy f.strs;
      extra =
        ( match f.extra with
        | Over o ->
            Over { o with oitems = o.oitems }
        | e ->
            e
        );
    }

type expected =
  | Char of Uchar.t
  | Literal of string
  | Label of string
  | End_of_input
  | End_of_frame

type found = Text of string | End | Short of int | Value of string
type range = range_data = { start : int; stop : int }
type context = { name : string; start : int; delimited : bool }
type note = note_data = { at : range option; text : string }

type view = {
  number : int;
  text : string;
  first : int;
  left_cut : bool;
  right_cut : bool;
  ending : string;
      (** The line end right after [text] that display drops ([\r], [\n], or
          [\r\n]), kept for the hex excerpt of [render_binary_error]. *)
}

type shown = {
  views : view list;
  frame_locs : (int * int * int option) option list;
  char_column : int option;
  above : int option;  (** The line shown above the error line, from [views]. *)
  built : bool;
}

type excerpt = {
  mutable shown : shown;
  kept : bytes;
  kept_len : int;
  kept_scanned : int;
  error_pos : int;
  error_place : location option;
  error_frames : (string * int * bool) list;
  marks : note_data list;
  stack_limit : bool;
}

type error_kind =
  | Expected of { items : expected * expected list; found : found; more : int }
  | Failed of string
  | Custom of custom_error
  | Limit_exceeded of { limit : int }
  | Depth_limit_exceeded of { limit : int }
  | Backtrack_window_exceeded of { limit : int; oldest : int }

type severity = [ `Error | `Warning ]

type error = {
  severity : severity;
  kind : error_kind;
  range : range;
  location : location option;
  contexts : context list;
  notes : note list;
  help : string option;
  proposals : proposal list;
  excerpt : excerpt;
}

type diagnostics = {
  busy : bool Atomic.t;
  mutable rev : error list;
  mutable diag_len : int;
  mutable recovery_off : int;
}

let diagnostics_create () =
  { busy = Atomic.make false; rev = []; diag_len = 0; recovery_off = 0 }

let in_source_order entries =
  List.stable_sort
    (fun (a : error) (b : error) -> Int.compare a.range.start b.range.start)
    entries

let diagnostics_to_list t = in_source_order (List.rev t.rev)
let diagnostics_length t = t.diag_len
let diagnostics_is_empty t = t.rev = []

let diagnostics_reset t =
  t.rev <- [];
  t.diag_len <- 0;
  t.recovery_off <- 0

let diagnostics_clear t =
  if not (Atomic.compare_and_set t.busy false true) then
    invalid_arg "Parseff.Diagnostics.clear: a parse is using these diagnostics";
  diagnostics_reset t;
  Atomic.set t.busy false

let rec drop_entries l k =
  if k = 0 then
    l
  else
    match l with _ :: rest -> drop_entries rest (k - 1) | [] -> l

module Diagnostics = struct
  type t = diagnostics

  let create = diagnostics_create
  let to_list = diagnostics_to_list
  let length = diagnostics_length
  let is_empty = diagnostics_is_empty
  let clear = diagnostics_clear
end

type trace_event = ..

module Trace_event = struct
  type trace_event +=
    | Enter of { name : string; pos : int }
    | Return of { name : string; start : int; stop : int }
    | Fail of { name : string; start : int; pos : int }
    | Captured of { start : int; error : error }
end

type 'a cell = {
  mutable value : 'a;
  mutable owner : bool ref;
  mutable mark : int;
}

type trail =
  | Undo : {
      cell : 'a cell;
      old : 'a;
      depth : int;
      token : bool ref;
      mutable next : trail;
    }
      -> trail

let idle_token = ref false
let dummy_cell = { value = (); owner = idle_token; mark = 0 }

let rec not_running =
  Undo
    {
      cell = dummy_cell;
      old = ();
      depth = 0;
      token = idle_token;
      next = not_running;
    }

let rec running_empty =
  Undo
    {
      cell = dummy_cell;
      old = ();
      depth = 0;
      token = idle_token;
      next = running_empty;
    }

type frame_extras = {
  floor_prefix : int array;
  replay_far : far array;
  held_far : far array;
}

let no_frame_extras =
  { floor_prefix = [||]; replay_far = [||]; held_far = [||] }

type config = {
  max_depth : int;
  trace : (trace_event -> unit) option;
  diag : diagnostics option;
}

let default_config = { max_depth = 128; trace = None; diag = None }

type scope = {
  mutable scope_floor : int;
  mutable scope_flags : int;
  mutable scope_name : string;
}

let empty_scope = { scope_floor = 0; scope_flags = 0; scope_name = "" }

type state = {
  mutable input : bytes;
  mutable pos : int;
  mutable input_len : int;
  mutable in_frame : bool;
  mutable base : int;
  mutable current_depth : int;
  mutable far : far;
  mutable ctx_top : int;
  mutable ctx : scope array;
  mutable line_index : line_tracking;
  mutable source : source option;
  mutable frames : int array;
  mutable frames_top : int;
  mutable floor_clean : int;
  mutable frame_extras : frame_extras;
  mutable trail : trail;
  config : config;
}

let[@inline always] imin (a : int) b =
  if a < b then
    a
  else
    b
let[@inline always] imax (a : int) b =
  if a > b then
    a
  else
    b
let default_buffer_size = 4096

let max_young_wosize = 256
let young_buffer_size = (max_young_wosize - 1) * (Sys.word_size / 8)
let default_backtrack_window = 65_536

let check_backtrack_window ?(name = "Source.parse") w =
  if w < 2 then
    invalid_arg ("Parseff." ^ name ^ ": backtrack_window must be at least 2")

let check_max_depth name d =
  if d < 1 then
    invalid_arg ("Parseff." ^ name ^ ": max_depth must be at least 1")

module Byte_source = struct
  type t = source
  type nonrec bigstring = bigstring

  let make ~initial ~window feed : t =
    {
      unread = Bytes.unsafe_of_string initial;
      unread_off = 0;
      unread_len = String.length initial;
      stamp = 0;
      origin = 0;
      offset = 0;
      feed;
      eof = feed == Complete;
      window;
    }

  let of_string s = make ~initial:s ~window:0 Complete

  let of_channel ?(buffer_size = default_buffer_size) ic =
    if buffer_size < 1 then
      invalid_arg "Parseff.Source.of_channel: buffer_size must be at least 1";
    make ~initial:"" ~window:0
      (Read
         {
           read = (fun buf off len -> input ic buf off len);
           tmp = Bytes.create buffer_size;
           tmp_cap = buffer_size;
           grow = false;
           held = 0;
         }
      )

  let of_function ?(initial_buffer_size = young_buffer_size) read =
    if initial_buffer_size < 1 then
      invalid_arg
        "Parseff.Source.of_function: initial_buffer_size must be at least 1";
    make ~initial:"" ~window:0
      (Read
         {
           read;
           tmp = Bytes.create initial_buffer_size;
           tmp_cap = imax initial_buffer_size default_buffer_size;
           grow = false;
           held = 0;
         }
      )

  let of_chunks next =
    make ~initial:"" ~window:0 (Chunks ({ pending = ""; pending_pos = 0 }, next))

  let empty_bigstring = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 0

  let of_bigstring_chunks next_slice =
    make ~initial:"" ~window:0
      (Bigstrings
         {
           next_slice;
           slice = empty_bigstring;
           slice_pos = 0;
           slice_stop = 0;
           first_room = 0;
         }
      )

  let of_seq seq =
    let r = ref seq in
    of_chunks (fun () ->
        match !r () with
        | Seq.Nil ->
            None
        | Seq.Cons (s, rest) ->
            r := rest;
            Some s
    )
end

module State = struct
  type t = state

  let make ~input ~max_depth ~source ~trace ~diagnostics ~trail : t =
    {
      config =
        ( if max_depth = 128 && trace == None && diagnostics == None then
            default_config
          else
            { max_depth; trace; diag = diagnostics }
        );
      input = Bytes.unsafe_of_string input;
      pos = 0;
      input_len = String.length input;
      in_frame = false;
      base = 0;
      current_depth = 0;
      far = far_none;
      ctx_top = 0;
      ctx = [||];
      line_index = Unindexed;
      source;
      frames = [||];
      frames_top = 0;
      floor_clean = 0;
      frame_extras = no_frame_extras;
      trail;
    }

  let for_input ~input ~max_depth ~trace ~diagnostics =
    make ~input ~max_depth ~source:None ~trace ~diagnostics ~trail:running_empty

  let set_unread (src : source) buf off len =
    src.unread <- buf;
    src.unread_off <- off;
    src.unread_len <- len;
    src.stamp <- src.stamp + 1

  let for_source ~(src : source) ~max_depth ~trace ~diagnostics =
    let buf = src.unread and off = src.unread_off and len = src.unread_len in
    set_unread src Bytes.empty 0 0;
    src.origin <- src.offset;
    let t =
      make
        ~input:(Bytes.unsafe_to_string buf)
        ~max_depth ~source:(Some src) ~trace ~diagnostics ~trail:running_empty
    in
    t.base <- -off;
    t.input_len <- len;
    t

  let none =
    make ~input:"" ~max_depth:0 ~source:None ~trace:None ~diagnostics:None
      ~trail:not_running

  external dls_state : unit -> Obj.t array = "%dls_get"

  type slot = {
    mutable dls : Obj.t array;
    mutable state : t;
    mutable live : bool;
  }

  let no_dls = [| Obj.repr 0 |]
  let new_slot () = { dls = no_dls; state = none; live = false }
  let key : slot Domain.DLS.key = Domain.DLS.new_key new_slot
  let unset = new_slot ()

  (* Shared by all domains, so reads and writes race. This is safe because the
     cache is only a hint: a slot's fields are written only by the domain that
     owns it, [dls] holds that domain's DLS array, and readers use a slot only
     when [slot.dls == dls_state ()]. A foreign or stale slot fails that check
     and falls back to [Domain.DLS]. The OCaml 5 memory model guarantees that a
     racy read returns a fully initialised slot. *)
  let cache : slot ref = ref unset

  (* [shared] becomes true once a second domain has run a parse, and stays
     true. From then on nothing writes [cache]: with several domains, those
     writes bounce one cache line between cores on every primitive. *)
  let shared = ref false
  let owner = ref (-1)

  (* Where [key]'s slot sits in each domain's DLS array, found by looking for
     the slot that [Domain.DLS.get] returned. With it, the shared mode reads
     the slot from [dls_state ()] instead of calling [Domain.DLS.get], which
     is not inlined. It stays [-1] if the stdlib stores DLS values in another
     way, and the shared mode then always calls [refresh]. *)
  let index = ref (-1)

  let find_index slot d =
    let i = ref 0 in
    while !i < Array.length d && Array.unsafe_get d !i != Obj.repr slot do
      incr i
    done;
    if !i < Array.length d then index := !i

  let[@inline never] refresh () =
    let slot = Domain.DLS.get key in
    let d = dls_state () in
    slot.dls <- d;
    if !index < 0 then find_index slot d;
    if not !shared then begin
      let self = (Domain.self () :> int) in
      let o = !owner in
      if o = -1 then
        owner := self
      else if o <> self then begin
        shared := true;
        cache := unset
      end
    end else if !cache != unset then
      (* An [activate] that raced with the switch stored its slot. *)
      cache := unset;
    slot

  (* An entry that holds no slot yet is a block whose field 0 is not [d], so
     reading [dls] first is safe. *)
  let[@inline always] shared_slot d =
    let i = !index in
    if i >= 0 && i < Array.length d then
      let slot : slot = Obj.obj (Array.unsafe_get d i) in
      if slot.dls == d then
        slot
      else
        refresh ()
    else
      refresh ()

  let[@inline always] own_slot () =
    let d = dls_state () in
    let slot = !cache in
    if slot.dls == d then
      slot
    else if !shared then
      shared_slot d
    else
      refresh ()

  let[@inline always] activate slot (t : t) =
    if slot.state != t then slot.state <- t;
    slot.live <- true;
    if (not !shared) && !cache != slot then cache := slot

  let deactivate slot =
    slot.state <- none;
    slot.live <- false

  let install (t : t) = activate (own_slot ()) t

  let current () =
    let slot = own_slot () in
    if slot.live then
      slot.state
    else
      none

  let suspend () = (own_slot ()).live <- false

  let release () = deactivate (own_slot ())

  let resume (t : t) = install t

  let leave (t : t) (previous : t) =
    let (Undo top) = t.trail in
    if top.token != idle_token then top.token := false;
    t.trail <- not_running;
    let slot = own_slot () in
    if previous.trail != not_running then
      activate slot previous
    else
      deactivate slot

  let enter (t : t) =
    let slot = own_slot () in
    let previous =
      if slot.live then
        slot.state
      else
        none
    in
    activate slot t;
    if t.trail == not_running then t.trail <- running_empty;
    previous

  let[@inline always] diag_len (t : t) =
    match t.config.diag with None -> 0 | Some c -> c.diag_len

  (* Positions and flags grow from the front. Only a diagnostics collector
     needs saved counts, which grow from the other end. *)
  let[@inline always] diag_slot frames frame = Array.length frames - 1 - frame

  let[@inline always] save_diags t frame =
    match t.config.diag with
    | None ->
        ()
    | Some c ->
        t.frames.(diag_slot t.frames frame) <- c.diag_len

  let[@inline always] frame_diag_len t frame =
    match t.config.diag with
    | None ->
        0
    | Some _ ->
        t.frames.(diag_slot t.frames frame)

  let[@inline always] trail_depth (t : t) =
    let (Undo u) = t.trail in
    u.depth

  let[@inline never] undo_trail (t : t) saved =
    let rec go (Undo u as node) =
      if u.depth > saved then begin
        u.cell.value <- u.old;
        u.cell.mark <- 0;
        go u.next
      end else
        t.trail <- node
    in
    go t.trail

  let[@inline never] grow_frames t index =
    let old = t.frames in
    let frames = Array.make (2 * Array.length old) 0 in
    Array.blit old 0 frames 0 (index * frame_stride);
    if t.config.diag != None then
      Array.blit old
        (Array.length old - index)
        frames
        (Array.length frames - index)
        index;
    t.frames <- frames

  let push_rewind_frame (t : t) kind =
    let index = t.frames_top in
    let flags = kind lor (trail_depth t lsl frame_trail_shift) in
    if Array.length t.frames = 0 then
      t.frames <-
        ( match t.config.diag with
        | None ->
            [| t.pos; flags; 0; 0; 0; 0; 0; 0 |]
        | Some c ->
            [| t.pos; flags; 0; 0; 0; 0; 0; 0; 0; 0; 0; c.diag_len |]
        )
    else begin
      let base = index * frame_stride in
      ( match t.config.diag with
      | None ->
          if base = Array.length t.frames then grow_frames t index
      | Some c ->
          if base + index = Array.length t.frames then grow_frames t index;
          t.frames.(diag_slot t.frames index) <- c.diag_len
      );
      let frames = t.frames in
      Array.unsafe_set frames base t.pos;
      Array.unsafe_set frames (base + 1) flags
    end;
    t.frames_top <- index + 1;
    index

  let[@inline always] touch_frame (t : t) frame =
    if frame < t.floor_clean then t.floor_clean <- frame

  let pop_rewind_frame (t : t) frame =
    if t.frames_top - 1 = frame then begin
      t.frames_top <- frame;
      touch_frame t frame
    end else
      invalid_arg "Parseff.State.pop_rewind_frame"

  let[@inline always] frame_committed (t : t) frame =
    Array.unsafe_get t.frames ((frame * frame_stride) + 1)
    land frame_committed_bit
    <> 0

  let[@inline always] set_frame_kind (t : t) frame kind =
    touch_frame t frame;
    let slot = (frame * frame_stride) + 1 in
    let flags = Array.unsafe_get t.frames slot in
    Array.unsafe_set t.frames slot
      (flags land lnot (frame_kind_mask lor frame_committed_bit) lor kind)

  let[@inline always] reset_repeat_frame (t : t) frame base pos =
    touch_frame t frame;
    let frames = t.frames in
    Array.unsafe_set frames base pos;
    Array.unsafe_set frames (base + 1)
      (frame_repeat lor (trail_depth t lsl frame_trail_shift));
    save_diags t frame

  let[@inline always] reset_frame (t : t) frame kind =
    touch_frame t frame;
    let base = frame * frame_stride in
    let frames = t.frames in
    Array.unsafe_set frames base t.pos;
    Array.unsafe_set frames (base + 1)
      (kind lor (trail_depth t lsl frame_trail_shift));
    save_diags t frame

  let keep_frame_diags (t : t) frame = save_diags t frame

  let[@inline always] frame_trail_depth (t : t) frame =
    Array.unsafe_get t.frames ((frame * frame_stride) + 1) lsr frame_trail_shift

  let[@inline always] frame_trail_depth_below (t : t) top =
    Array.unsafe_get t.frames (((top - 1) * frame_stride) + 1)
    lsr frame_trail_shift

  let[@inline always] trail_cut_allowed (t : t) depth =
    let first = Array.unsafe_get t.frames 1 in
    depth <= first lsr frame_trail_shift && first land frame_kept_bit = 0

  let[@inline always] frame_pos (t : t) frame =
    Array.unsafe_get t.frames (frame * frame_stride)

  let[@inline never] clamp_below (t : t) frame =
    let frames = t.frames in
    let base = frame * frame_stride in
    let diag = frame_diag_len t frame in
    let depth = Array.unsafe_get frames (base + 1) lsr frame_trail_shift in
    let mask = (1 lsl frame_trail_shift) - 1 in
    for i = frame - 1 downto 0 do
      let b = i * frame_stride in
      if frame_diag_len t i > diag then frames.(diag_slot frames i) <- diag;
      let flags = Array.unsafe_get frames (b + 1) in
      if flags lsr frame_trail_shift > depth then
        Array.unsafe_set frames (b + 1)
          (flags land mask lor (depth lsl frame_trail_shift))
    done

  let[@inline never] undo_frame_trail (t : t) frame saved =
    undo_trail t saved;
    if
      Array.unsafe_get t.frames ((frame * frame_stride) + 1)
      land frame_clamp_bit
      <> 0
    then
      clamp_below t frame

  let[@inline never] drop_frame_diags (t : t) frame c saved =
    c.rev <- drop_entries c.rev (c.diag_len - saved);
    c.diag_len <- saved;
    if
      Array.unsafe_get t.frames ((frame * frame_stride) + 1)
      land frame_clamp_bit
      <> 0
    then
      clamp_below t frame

  let[@inline never] restore_effects (t : t) frame frames base =
    ( match t.config.diag with
    | None ->
        ()
    | Some c ->
        let saved = frames.(diag_slot frames frame) in
        if c.diag_len > saved then drop_frame_diags t frame c saved
    );
    let trail = Array.unsafe_get frames (base + 1) lsr frame_trail_shift in
    if trail_depth t > trail then undo_frame_trail t frame trail

  let restore_rewind_frame (t : t) frame =
    let base = frame * frame_stride in
    let frames = t.frames in
    t.pos <- Array.unsafe_get frames base;
    if diag_len t > 0 || t.trail != running_empty then
      restore_effects t frame frames base

  let[@inline never] advance_capture_frame (t : t) i =
    touch_frame t i;
    let base = i * frame_stride in
    let frames = t.frames in
    Array.unsafe_set frames base t.pos;
    Array.unsafe_set frames (base + 1)
      (frame_capture
      lor (Array.unsafe_get frames (base + 1)
          land (frame_recovery_bit lor frame_recovered_bit lor frame_held_bit)
          )
      lor (trail_depth t lsl frame_trail_shift)
      );
    save_diags t i

  let[@inline never] keep_before_advance (t : t) advanced =
    let frames = t.frames in
    let depth = trail_depth t in
    let low = ref depth in
    for i = advanced + 1 to t.frames_top - 1 do
      let base = i * frame_stride in
      let flags = Array.unsafe_get frames (base + 1) in
      let d = flags lsr frame_trail_shift in
      if d < depth || frame_diag_len t i < diag_len t then begin
        Array.unsafe_set frames (base + 1) (flags lor frame_clamp_bit);
        if d < !low then low := d
      end
    done;
    if !low < depth then begin
      let rec unmark (Undo u) =
        if u.depth > !low then begin
          u.cell.mark <- 0;
          unmark u.next
        end else if advanced = 0 then
          u.next <- running_empty
      in
      unmark t.trail;
      if advanced = 0 then
        Array.unsafe_set frames 1 (Array.unsafe_get frames 1 lor frame_kept_bit)
    end

  let rec commit_nearest_from (t : t) i lowest =
    if i < 0 then begin
      if lowest >= 0 then keep_before_advance t lowest;
      lowest >= 0
    end else
      let slot = (i * frame_stride) + 1 in
      let flags = Array.unsafe_get t.frames slot in
      if flags land frame_pin_bit <> 0 then
        commit_nearest_from t (i - 1) lowest
      else if flags land frame_kind_mask <> frame_barrier then begin
        if flags land frame_recovered_bit = 0 then begin
          touch_frame t i;
          Array.unsafe_set t.frames slot (flags lor frame_committed_bit)
        end;
        if lowest >= 0 then keep_before_advance t lowest;
        true
      end else if flags land frame_recovery_bit <> 0 then
        if flags land frame_capture_bit <> 0 then begin
          advance_capture_frame t i;
          commit_nearest_from t (i - 1) i
        end else
          commit_nearest_from t (i - 1) lowest
      else if flags land frame_capture_bit <> 0 then begin
        advance_capture_frame t i;
        keep_before_advance t i;
        true
      end else begin
        if lowest >= 0 then keep_before_advance t lowest;
        lowest >= 0
      end

  let commit_nearest (t : t) = commit_nearest_from t (t.frames_top - 1) (-1)

  let seal_frames ?(force = false) (t : t) ~captures ~floor =
    let i = ref (t.frames_top - 1) in
    let reached = ref true in
    let lowest = ref (-1) in
    while !reached && !i >= floor do
      let slot = (!i * frame_stride) + 1 in
      let flags = Array.unsafe_get t.frames slot in
      if flags land frame_kind_mask <> frame_barrier then begin
        touch_frame t !i;
        if force then
          Array.unsafe_set t.frames slot
            (flags land lnot frame_recovered_bit lor frame_committed_bit)
        else if flags land frame_recovered_bit = 0 then
          Array.unsafe_set t.frames slot (flags lor frame_committed_bit);
        decr i
      end else if captures && flags land frame_capture_bit <> 0 then begin
        advance_capture_frame t !i;
        lowest := !i;
        decr i
      end else if flags land frame_recovery_bit <> 0 then
        decr i
      else
        reached := false
    done;
    if !lowest >= 0 then keep_before_advance t !lowest;
    !reached

  let grow_far a n =
    let b = Array.make (imax 8 (2 * n)) far_none in
    Array.blit a 0 b 0 (Array.length a);
    b

  let[@inline never] hold_far (t : t) frame far =
    let extras = t.frame_extras in
    if frame >= Array.length extras.held_far then begin
      let held_far = grow_far extras.held_far (frame + 1) in
      t.frame_extras <- { extras with held_far }
    end;
    t.frame_extras.held_far.(frame) <- far;
    let slot = (frame * frame_stride) + 1 in
    Array.unsafe_set t.frames slot
      (Array.unsafe_get t.frames slot lor frame_held_bit)

  let held_of (t : t) frame =
    if
      Array.unsafe_get t.frames ((frame * frame_stride) + 1) land frame_held_bit
      <> 0
    then
      t.frame_extras.held_far.(frame)
    else
      far_none

  let release_far (t : t) frame =
    let slot = (frame * frame_stride) + 1 in
    Array.unsafe_set t.frames slot
      (Array.unsafe_get t.frames slot land lnot frame_held_bit)

  let clear_recovered (t : t) frame =
    let slot = (frame * frame_stride) + 1 in
    let flags = Array.unsafe_get t.frames slot in
    if flags land frame_recovered_bit <> 0 then begin
      Array.unsafe_set t.frames slot (flags land lnot frame_recovered_bit);
      t.far <- far_copy t.frame_extras.replay_far.(frame)
    end

  let[@inline always] frame_recovered (t : t) frame =
    Array.unsafe_get t.frames ((frame * frame_stride) + 1)
    land frame_recovered_bit
    <> 0

  let[@inline always] frame_settled (t : t) frame =
    Array.unsafe_get t.frames ((frame * frame_stride) + 1)
    land (frame_recovered_bit lor frame_committed_bit)
    <> 0

  let[@inline always] frame_replayable (t : t) frame =
    Array.unsafe_get t.frames ((frame * frame_stride) + 1)
    land (frame_recovered_bit lor frame_committed_bit)
    = frame_recovered_bit

  let always_rewinding_frame_open (t : t) =
    let rec go i =
      i < t.frames_top
      &&
      let flags = Array.unsafe_get t.frames ((i * frame_stride) + 1) in
      flags land frame_kind_mask = frame_barrier
      && flags land frame_capture_bit = 0
      || go (i + 1)
    in
    go 0

  let[@inline always] keep_effects (t : t) i flags depth =
    let mask =
      ((1 lsl frame_trail_shift) - 1)
      land lnot (frame_clamp_bit lor frame_kept_bit)
    in
    Array.unsafe_set t.frames
      ((i * frame_stride) + 1)
      (flags land mask lor depth);
    save_diags t i

  let seal_output (t : t) =
    if
      t.frames_top = 1
      && Array.unsafe_get t.frames 1 land frame_kind_mask <> frame_barrier
    then begin
      touch_frame t 0;
      let flags = Array.unsafe_get t.frames 1 in
      keep_effects t 0
        (flags land lnot frame_recovered_bit lor frame_committed_bit)
        (trail_depth t lsl frame_trail_shift)
    end else if t.frames_top > 0 then begin
      let _ = seal_frames ~force:true t ~captures:true ~floor:0 in
      let depth = trail_depth t lsl frame_trail_shift in
      for i = 0 to t.frames_top - 1 do
        keep_effects t i
          (Array.unsafe_get t.frames ((i * frame_stride) + 1))
          depth
      done
    end

  let[@inline always] frame_floor frames base floor =
    let flags = Array.unsafe_get frames (base + 1) in
    let kind = flags land frame_kind_mask in
    if
      kind = frame_barrier
      || (kind <> frame_last_branch && flags land frame_committed_bit = 0)
      || flags land frame_pin_bit <> 0
    then
      imin floor (Array.unsafe_get frames base)
    else
      floor

  let cached_floor (t : t) ~keep_from =
    let frames = t.frames in
    let top = t.frames_top in
    let clean = t.floor_clean in
    let extras = t.frame_extras in
    if Array.length extras.floor_prefix < top then begin
      let floor_prefix = Array.make (imax 8 (2 * top)) max_int in
      Array.blit extras.floor_prefix 0 floor_prefix 0 clean;
      t.frame_extras <- { extras with floor_prefix }
    end;
    let prefix = t.frame_extras.floor_prefix in
    let floor =
      ref
        ( if clean = 0 then
            max_int
          else
            Array.unsafe_get prefix (clean - 1)
        )
    in
    for i = clean to top - 1 do
      floor := frame_floor frames (i * frame_stride) !floor;
      Array.unsafe_set prefix i !floor
    done;
    t.floor_clean <- top;
    imin keep_from !floor

  let reclaim_floor (t : t) ~keep_from =
    match t.frames_top with
    | 1 ->
        frame_floor t.frames 0 keep_from
    | 2 ->
        frame_floor t.frames frame_stride (frame_floor t.frames 0 keep_from)
    | _ ->
        cached_floor t ~keep_from
end

exception Not_in_parse_context

let () =
  Printexc.register_printer (function
    | Not_in_parse_context ->
        Some
          "Parseff: parser called outside of a parse context. Parser \
           combinators and warn can only be used inside a function passed to \
           Parseff.parse, Parseff.Source.parse or Parseff.Push.parse, not in a \
           function given to an Iter function or to ~trace."
    | _ ->
        None
  )

let[@inline never] get_state_slow () =
  let slot = State.refresh () in
  let st = slot.state in
  if st == State.none || not slot.live then raise Not_in_parse_context;
  if not !State.shared then State.cache := slot;
  st

let[@inline always] get_state () =
  let slot = !State.cache in
  if slot.dls == State.dls_state () && slot.live then
    slot.state
  else if !State.shared then
    let slot = State.shared_slot (State.dls_state ()) in
    if slot.live then
      slot.state
    else
      get_state_slow ()
  else
    get_state_slow ()

let create_line_index () =
  let starts = Array.make 8 0 in
  starts.(0) <- 0;
  {
    starts;
    count = 1;
    scanned_up_to = 0;
    line_base = 0;
    cut_line = -1;
    cut_at = 0;
    cut_chars = 0;
    hint = 0;
  }

let[@inline always] zero_candidates x =
  Int64.logand (Int64.sub x 0x0101010101010101L) (Int64.lognot x)

let[@inline always] zero_bytes x =
  Int64.logand (zero_candidates x) 0x8080808080808080L

let[@inline always] find_byte s from limit byte word =
  let i = ref from in
  while
    !i + 16 <= limit
    &&
    let a = zero_candidates (Int64.logxor (bytes_get64u s !i) word) in
    let b = zero_candidates (Int64.logxor (bytes_get64u s (!i + 8)) word) in
    Int64.logand (Int64.logor a b) 0x8080808080808080L = 0L
  do
    i := !i + 16
  done;
  if !i + 8 <= limit && zero_bytes (Int64.logxor (bytes_get64u s !i) word) = 0L
  then
    i := !i + 8;
  while !i < limit && Bytes.unsafe_get s !i <> byte do
    incr i
  done;
  !i

let find_newline s from limit = find_byte s from limit '\n' 0x0A0A0A0A0A0A0A0AL

let extend_line_index idx ?(base_offset = 0) input up_to =
  let len = Bytes.length input in
  let i = ref idx.scanned_up_to in
  while !i < up_to do
    let rel = !i - base_offset in
    if rel < 0 then
      i := imin up_to base_offset
    else if rel >= len then
      i := up_to
    else begin
      let j = find_newline input rel (imin len (up_to - base_offset)) in
      if j < imin len (up_to - base_offset) then begin
        if idx.count >= Array.length idx.starts then begin
          let new_arr = Array.make (idx.count * 2) 0 in
          Array.blit idx.starts 0 new_arr 0 idx.count;
          idx.starts <- new_arr
        end;
        idx.starts.(idx.count) <- j + base_offset + 1;
        idx.count <- idx.count + 1;
        i := j + base_offset + 1
      end else
        i := up_to
    end
  done;
  idx.scanned_up_to <- imax idx.scanned_up_to up_to

let find_line idx offset =
  let lo = ref 0 and hi = ref (idx.count - 1) in
  while !lo < !hi do
    let mid = !lo + ((!hi - !lo + 1) / 2) in
    if idx.starts.(mid) <= offset then
      lo := mid
    else
      hi := mid - 1
  done;
  !lo

let[@inline always] newline_lanes s i =
  let x = Int64.logxor (bytes_get64u s i) 0x0A0A0A0A0A0A0A0AL in
  let y =
    Int64.logor
      (Int64.add (Int64.logand x 0x7F7F7F7F7F7F7F7FL) 0x7F7F7F7F7F7F7F7FL)
      x
  in
  Int64.shift_right_logical
    (Int64.logand (Int64.lognot y) 0x8080808080808080L)
    7

let[@inline always] newline_lanes32 s i =
  Int64.add
    (Int64.add (newline_lanes s i) (newline_lanes s (i + 8)))
    (Int64.add (newline_lanes s (i + 16)) (newline_lanes s (i + 24)))

(* Each byte holds at most eight matches, so neither the lane sums nor
   the final total can carry into the next byte. *)
let[@inline always] sum_lanes z =
  Int64.to_int (Int64.shift_right_logical (Int64.mul z 0x0101010101010101L) 56)

let count_newlines s from limit =
  let n = ref 0 in
  let i = ref from in
  while !i + 64 <= limit do
    let lanes =
      Int64.add (newline_lanes32 s !i) (newline_lanes32 s (!i + 32))
    in
    n := !n + sum_lanes lanes;
    i := !i + 64
  done;
  while !i + 8 <= limit do
    n := !n + sum_lanes (newline_lanes s !i);
    i := !i + 8
  done;
  while !i < limit do
    if Bytes.unsafe_get s !i = '\n' then incr n;
    incr i
  done;
  !n

let last_text_byte s ~floor stop =
  let i = ref (stop - 1) in
  while
    !i >= floor
    &&
    match Bytes.unsafe_get s !i with
    | ' ' | '\t' | '\r' | '\n' | '\x0b' | '\x0c' ->
        true
    | _ ->
        false
  do
    decr i
  done;
  if !i >= floor then
    Some !i
  else
    None

let[@inline never] cut_width s len i c =
  if c < 0xC2 || c > 0xF4 then
    1
  else
    let d = Bytes.get_utf_8_uchar s i in
    if Uchar.utf_decode_is_valid d then
      Uchar.utf_decode_length d
    else
      let need =
        if c < 0xE0 then
          2
        else if c < 0xF0 then
          3
        else
          4
      in
      if i + need > len then
        need
      else
        1

let rec ascii_stop s i stop =
  if i < stop && Bytes.unsafe_get s i < '\x80' then
    ascii_stop s (i + 1) stop
  else
    i

let rec count_cut_chars idx s len stop i count =
  if i + 8 <= stop && Int64.logand (bytes_get64u s i) 0x8080808080808080L = 0L
  then
    count_cut_chars idx s len stop (i + 8) (count + 8)
  else if i + 4 <= stop then
    let c = Char.code (Bytes.unsafe_get s i) in
    if c < 0x80 then
      let next = ascii_stop s (i + 1) stop in
      count_cut_chars idx s len stop next (count + next - i)
    else
      let width =
        if c < 0xC2 then
          1
        else if c < 0xE0 then
          if Char.code (Bytes.unsafe_get s (i + 1)) land 0xC0 = 0x80 then
            2
          else
            1
        else if c < 0xF0 then
          let pair = Bytes.get_uint16_le s (i + 1) in
          let b = pair land 0xFF in
          if
            pair land 0xC0C0 = 0x8080
            && (c <> 0xE0 || b >= 0xA0)
            && (c <> 0xED || b < 0xA0)
          then
            3
          else
            1
        else if c <= 0xF4 then
          let b = Char.code (Bytes.unsafe_get s (i + 1)) in
          if
            b land 0xC0 = 0x80
            && (c <> 0xF0 || b >= 0x90)
            && (c <> 0xF4 || b < 0x90)
            && Bytes.get_uint16_ne s (i + 2) land 0xC0C0 = 0x8080
          then
            4
          else
            1
        else
          1
      in
      count_cut_chars idx s len stop (i + width) (count + 1)
  else if i >= stop then begin
    idx.cut_chars <- count;
    i
  end else
    (* A cut through a scalar must retain its lead byte for the next refill. *)
    let width = cut_width s len i (Char.code (Bytes.unsafe_get s i)) in
    if i + width <= stop then
      count_cut_chars idx s len stop (i + width) (count + 1)
    else begin
      idx.cut_chars <- count;
      i
    end

let rec last_newline s from limit =
  if (not Sys.big_endian) && limit - from >= 8 then
    let i = limit - 8 in
    let lanes = newline_lanes s i in
    if lanes = 0L then
      last_newline s from i
    else
      let spread n x = Int64.logor x (Int64.shift_right_logical x n) in
      let through_last = spread 32 (spread 16 (spread 8 lanes)) in
      i + sum_lanes through_last - 1
  else if limit > from && Bytes.unsafe_get s (limit - 1) <> '\n' then
    last_newline s from (limit - 1)
  else
    limit - 1

let[@inline always] short_ascii_suffix s from stop =
  stop >= 32
  && from >= stop - 32
  && from <= stop
  && Int64.logand
       (Int64.logor
          (Int64.logor (bytes_get64u s (stop - 32)) (bytes_get64u s (stop - 24)))
          (Int64.logor (bytes_get64u s (stop - 16)) (bytes_get64u s (stop - 8)))
       )
       0x8080808080808080L
     = 0L

let preserve_line_index idx ~input ~base ~input_len up_to =
  if up_to > 0 then begin
    if up_to <= idx.scanned_up_to then begin
      let line = find_line idx up_to in
      if line > 0 then begin
        Array.blit idx.starts line idx.starts 0 (idx.count - line);
        idx.count <- idx.count - line;
        idx.line_base <- idx.line_base + line
      end
    end else begin
      let stop = imin (up_to - base) (input_len - base) in
      let start = imax 0 (idx.scanned_up_to - base) in
      let newlines = count_newlines input start stop in
      idx.line_base <- idx.line_base + idx.count - 1 + newlines;
      idx.starts.(0) <-
        ( if newlines > 0 then
            base + last_newline input start stop + 1
          else
            idx.starts.(idx.count - 1)
        );
      idx.count <- 1;
      idx.scanned_up_to <- up_to
    end;
    let line_start = idx.starts.(0) in
    if line_start >= up_to then
      up_to
    else begin
      let known = idx.cut_line = line_start in
      let from =
        if known then
          idx.cut_at
        else
          line_start
      in
      if from < base || from > up_to then begin
        idx.cut_line <- -1;
        up_to
      end else begin
        let from = from - base in
        let len = input_len - base in
        let stop = imin (up_to - base) len in
        if not known then idx.cut_chars <- 0;
        let i =
          if short_ascii_suffix input from stop then begin
            idx.cut_chars <- idx.cut_chars + (stop - from);
            stop
          end else
            count_cut_chars idx input len stop from idx.cut_chars
        in
        idx.cut_line <- line_start;
        idx.cut_at <- i + base;
        if i < stop then
          i + base
        else
          up_to
      end
    end
  end else
    up_to

let max_deferred_bytes = 1 lsl 12

(* Each cut ends at the next buffer's base. Replay oldest first so a cut
   continues the preceding column. [ascii_before] rules out a split scalar
   and bounds the chain to at most one entry per three retained bytes. *)
let rec replay_lines up_to = function
  | Unindexed ->
      create_line_index ()
  | Indexed idx ->
      idx
  | First_buffer input ->
      let idx = create_line_index () in
      let _ = preserve_line_index idx ~input ~base:0 ~input_len:up_to up_to in
      idx
  | Deferred { previous; input; base; _ } ->
      let idx = replay_lines base previous in
      let _ = preserve_line_index idx ~input ~base ~input_len:up_to up_to in
      idx

let line_index_of st =
  match st.line_index with
  | Indexed idx ->
      idx
  | pending ->
      let idx = replay_lines st.base pending in
      st.line_index <- Indexed idx;
      idx

let[@inline never] ensure_line_index_preserved_through st up_to =
  preserve_line_index (line_index_of st) ~input:st.input ~base:st.base
    ~input_len:st.input_len up_to

let ascii_before input rel =
  rel >= 3
  && Char.code (Bytes.unsafe_get input (rel - 1)) < 0x80
  && Char.code (Bytes.unsafe_get input (rel - 2)) < 0x80
  && Char.code (Bytes.unsafe_get input (rel - 3)) < 0x80

let drop_through st up_to =
  let rel = up_to - st.base in
  let previous = st.line_index in
  let pending =
    match previous with
    | First_buffer input ->
        Bytes.length input
    | Deferred d ->
        d.size
    | Unindexed | Indexed _ ->
        0
  in
  let size = pending + Bytes.length st.input in
  if
    size <= max_deferred_bytes
    && rel <= st.input_len - st.base
    && ascii_before st.input rel
  then begin
    st.line_index <-
      ( if previous == Unindexed && st.base = 0 then
          First_buffer st.input
        else
          Deferred { previous; input = st.input; base = st.base; size }
      );
    up_to
  end else
    ensure_line_index_preserved_through st up_to

let[@inline never] handle_location st =
  let idx = line_index_of st in
  let up_to = min st.pos st.input_len in
  if up_to > idx.scanned_up_to then
    extend_line_index idx ~base_offset:st.base st.input up_to;
  let line_idx = find_line idx st.pos in
  {
    offset = st.pos;
    line = idx.line_base + line_idx + 1;
    byte_col = st.pos - idx.starts.(line_idx) + 1;
  }

module Input_window : sig
  val append_bytes : state -> source -> floor:int -> bytes -> int -> unit
  val append_chunk : state -> source -> chunks -> floor:int -> int -> int
  val append_bigstring :
    state -> source -> floor:int -> bigstrings -> int -> int -> unit
  val detach_pending_prefix : state -> source -> unit
  val keep_unread : copy:bool -> state -> source -> unit
end = struct
  let[@inline] should_copy_unread ~capacity len = 2 * len < capacity

  let keep_unread ~copy st src =
    let off = st.pos - st.base in
    let len = imax 0 (st.input_len - st.pos) in
    if len = 0 then
      State.set_unread src Bytes.empty 0 0
    else
      State.set_unread src st.input off len;
    src.offset <- src.origin + st.pos;
    if copy && len > 0 then begin
      let capacity = Bytes.length st.input in
      if should_copy_unread ~capacity len || (src.eof && off + len < capacity)
      then
        State.set_unread src (Bytes.sub st.input off len) 0 len
    end

  let buffer_room kept n =
    if
      kept + n + imax kept n > young_buffer_size
      && (2 * kept) + n <= young_buffer_size
    then
      young_buffer_size - kept - n
    else
      imax kept n

  (* An extra byte on the initial buffer can delay the first compaction,
     changing which lines a streamed error displays. After compaction,
     reserve it so a full medium refill can still reuse the buffer. *)
  let[@inline] buffer_capacity ~kept wanted =
    if wanted <= young_buffer_size || (kept = 0 && wanted <= max_deferred_bytes)
    then
      wanted
    else
      wanted + 1

  let[@inline] initial_capacity n = buffer_capacity ~kept:0 (n + buffer_room 0 n)

  let can_borrow_prefix src n =
    match src.feed with
    | Pushed _ ->
        true
    | Chunks (c, _) ->
        should_copy_unread ~capacity:(String.length c.pending) n
        && should_copy_unread ~capacity:(initial_capacity n) n
    | _ ->
        false

  type space = Needs_growth | Borrowed_prefix | Writable

  let[@inline always] space st len n ~borrowed =
    if borrowed then
      Borrowed_prefix
    else if Bytes.length st.input - len < n then
      Needs_growth
    else
      Writable

  let[@inline always] borrows_prefix st chunk off =
    off > 0
    && st.input == Bytes.unsafe_of_string chunk
    && off < String.length chunk

  let detach_prefix st len =
    let buf = Bytes.create (initial_capacity len) in
    Bytes.blit st.input 0 buf 0 len;
    st.input <- buf

  let detach_pending_prefix st src =
    match src.feed with
    | Chunks (c, _) when borrows_prefix st c.pending c.pending_pos ->
        detach_prefix st c.pending_pos
    | _ ->
        ()

  let[@inline never] relocate st ~floor n =
    let cur_len = st.input_len - st.base in
    let capacity = Bytes.length st.input in
    (* A predicate can refill while still scanning unread bytes at old offsets. *)
    let reusable =
      cur_len < capacity
      && capacity > young_buffer_size
      && floor = st.input_len && st.pos = st.input_len
    in
    let up_to = imax 0 (floor - 1) in
    let drop = imin (imax 0 (up_to - st.base)) cur_len in
    let drop =
      if drop = 0 then
        0
      else if
        reusable || match st.line_index with Indexed _ -> true | _ -> false
      then
        (* Deferral cannot survive an overwrite and only saves the initial
           index allocation while the stream is still unindexed. *)
        ensure_line_index_preserved_through st up_to - st.base
      else
        drop_through st up_to - st.base
    in
    let kept = cur_len - drop in
    let wanted = kept + n + buffer_room kept n in
    let buf =
      if
        reusable
        && kept + n < capacity
        && capacity <= imax max_deferred_bytes (wanted + 1)
      then
        st.input
      else
        Bytes.create (buffer_capacity ~kept wanted)
    in
    Bytes.blit st.input drop buf 0 kept;
    st.base <- st.base + drop;
    st.input <- buf

  let grow st src ~floor len n =
    match src.feed with
    | Bigstrings b when len = 0 ->
        b.first_room <- buffer_room 0 n;
        st.input <- Bytes.create n
    | Bigstrings b when b.first_room > 0 ->
        (* Delay the spare allocation until the second slice, without dropping
           the first slice's error context earlier than a Read source would. *)
        if n <= b.first_room then begin
          let buf = Bytes.create (len + b.first_room) in
          Bytes.blit st.input 0 buf 0 len;
          st.input <- buf
        end else
          relocate st ~floor n;
        b.first_room <- 0
    | _ when len = 0 ->
        st.input <- Bytes.create (initial_capacity n)
    | _ ->
        relocate st ~floor n

  let[@inline always] reserve st src ~floor ~borrowed n =
    let len = st.input_len - st.base in
    match space st len n ~borrowed with
    | Writable ->
        ()
    | Needs_growth ->
        grow st src ~floor len n
    | Borrowed_prefix ->
        detach_prefix st len;
        if space st len n ~borrowed:false = Needs_growth then
          grow st src ~floor len n

  let[@inline always] append st src ~floor chunk off n =
    reserve st src ~floor ~borrowed:(borrows_prefix st chunk off) n;
    let pos = st.input_len - st.base in
    if n = 1 then
      Bytes.set st.input pos chunk.[off]
    else
      Bytes.blit_string chunk off st.input pos n;
    st.input_len <- st.input_len + n

  let append_bytes st src ~floor buf n =
    append st src ~floor (Bytes.unsafe_to_string buf) 0 n

  let[@inline always] borrow st c n =
    st.input <- Bytes.unsafe_of_string c.pending;
    st.input_len <- st.input_len + n

  let[@inline always] append_chunk st src c ~floor avail =
    let off = c.pending_pos in
    let initial = st.input_len = st.base && off = 0 in
    if avail > 0 && initial && avail = String.length c.pending then begin
      borrow st c avail;
      c.pending_pos <- avail;
      avail
    end else begin
      let n = imin avail default_buffer_size in
      if n > 0 then begin
        if initial && can_borrow_prefix src n then
          borrow st c n
        else
          append st src ~floor c.pending off n;
        c.pending_pos <- off + n
      end;
      n
    end

  external bigstring_get64u : bigstring -> int -> int64
    = "%caml_bigstring_get64u"

  let blit_bigstring src src_off dst dst_off n =
    let i = ref 0 in
    while !i <= n - 8 do
      bytes_set64u dst (dst_off + !i) (bigstring_get64u src (src_off + !i));
      i := !i + 8
    done;
    while !i < n do
      Bytes.unsafe_set dst (dst_off + !i)
        (Bigarray.Array1.unsafe_get src (src_off + !i));
      incr i
    done

  let[@inline always] append_bigstring st src ~floor b off n =
    reserve st src ~floor ~borrowed:false n;
    blit_bigstring b.slice off st.input (st.input_len - st.base) n;
    st.input_len <- st.input_len + n
end

let[@inline never] read_source st read buf off len =
  State.suspend ();
  let n =
    match read buf off len with
    | n ->
        n
    | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        State.resume st;
        Printexc.raise_with_backtrace exn bt
  in
  State.resume st;
  if n < 0 || n > len then
    invalid_arg
      (Printf.sprintf "Parseff.Source: read returned %d, expected 0 to %d" n len);
  n

(* Pull skips empty chunks and Push never resumes a wait with an empty
   feed, so the internal reader can use the empty string for EOF. *)
let rec nonempty_chunk next =
  match next () with
  | Some "" ->
      nonempty_chunk next
  | Some chunk ->
      chunk
  | None ->
      ""

type _ Effect.t += Need : string Effect.t

let pushed_next closed =
  if !closed then
    ""
  else begin
    State.release ();
    Effect.perform Need
  end

let[@inline always] accept_chunk c chunk =
  if String.length chunk <> 0 then begin
    c.pending <- chunk;
    c.pending_pos <- 0
  end

let read_chunk = function
  | Chunks (_, next) ->
      State.suspend ();
      nonempty_chunk next
  | Pushed (_, closed) ->
      pushed_next closed
  | _ ->
      assert false

let[@inline never] next_chunk st src c =
  match read_chunk src.feed with
  | chunk ->
      State.resume st;
      accept_chunk c chunk
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      State.resume st;
      Printexc.raise_with_backtrace exn bt

let rec nonempty_slice b =
  match b.next_slice () with Some (_, _, 0) -> nonempty_slice b | r -> r

let[@inline never] next_slice st b =
  State.suspend ();
  let r =
    match nonempty_slice b with
    | r ->
        r
    | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        State.resume st;
        Printexc.raise_with_backtrace exn bt
  in
  State.resume st;
  match r with
  | Some (slice, off, len) ->
      if off < 0 || len < 0 || off > Bigarray.Array1.dim slice - len then
        invalid_arg
          (Printf.sprintf
             "Parseff.Source: slice off %d len %d is outside a bigstring of %d \
              bytes"
             off len
             (Bigarray.Array1.dim slice)
          );
      b.slice <- slice;
      b.slice_pos <- off;
      b.slice_stop <- off + len
  | None ->
      ()

let chunk_avail st src c len =
  if c.pending_pos = String.length c.pending then next_chunk st src c;
  imin len (String.length c.pending - c.pending_pos)

let[@inline never] rec fill st ~keep_from need =
  match st.source with
  | None ->
      false
  | Some src ->
      if st.input_len >= need then
        true
      else if src.eof then
        false
      else
        let floor =
          if st.frames_top = 0 then
            keep_from
          else
            State.reclaim_floor st ~keep_from
        in
        let limit = src.window in
        let room = limit - (st.input_len - floor) in
        if room <= 0 then
          raise
            (Backtrack_window_exceeded
               ({ limit; oldest = floor }, { at = st.pos; open_frames = [] })
            )
        else
          let n =
            match src.feed with
            | Read r ->
                if r.held = 0 then begin
                  if r.grow then begin
                    r.grow <- false;
                    r.tmp <- Bytes.create r.tmp_cap
                  end;
                  r.held <-
                    read_source st r.read r.tmp 0
                      (imin room (Bytes.length r.tmp))
                end;
                let tmp = r.tmp in
                let n = imin r.held room in
                if n > 0 then begin
                  Input_window.append_bytes st src ~floor tmp n;
                  r.held <- r.held - n;
                  if r.held > 0 then Bytes.blit tmp n tmp 0 r.held;
                  if n = Bytes.length tmp && n < r.tmp_cap then r.grow <- true
                end;
                n
            | Chunks (c, _) | Pushed (c, _) ->
                let avail = chunk_avail st src c room in
                Input_window.append_chunk st src c ~floor avail
            | other -> (
                match other with
                | Bigstrings b ->
                    if b.slice_pos = b.slice_stop then next_slice st b;
                    let off = b.slice_pos in
                    let n =
                      imin room (imin (b.slice_stop - off) young_buffer_size)
                    in
                    if n > 0 then begin
                      Input_window.append_bigstring st src ~floor b off n;
                      b.slice_pos <- off + n
                    end;
                    n
                | Frame fr ->
                    fill_frame st ~keep_from need src fr
                | Complete | Read _ | Chunks _ | Pushed _ ->
                    0
              )
          in
          if n = 0 then begin
            src.eof <- true;
            false
          end else
            fill st ~keep_from need

and[@inline never] fill_frame st ~keep_from need src fr =
  let self = st.source in
  st.source <- fr.outer;
  st.input_len <- fr.outer_len;
  let leave () =
    fr.outer_len <- st.input_len;
    st.source <- self;
    st.input_len <- imin st.input_len fr.limit
  in
  match fill st ~keep_from (imin need fr.limit) with
  | ok ->
      leave ();
      if (not ok) || st.input_len >= fr.limit then src.eof <- true;
      1
  | exception exn ->
      leave ();
      raise exn

let[@inline always] have st n =
  n <= st.input_len - st.pos
  || st.source != None
     && fill st ~keep_from:st.pos
          ( if n > max_int - st.pos then
              max_int
            else
              st.pos + n
          )

let no_keep = max_int

let[@inline never] refill_at st keep_from p =
  match st.source with
  | None ->
      false
  | Some _ ->
      let keep = imin keep_from p in
      st.pos <- keep;
      fill st ~keep_from:keep (st.input_len + 1)

let[@inline always] char_at st pos = Bytes.unsafe_get st.input (pos - st.base)

let[@inline always] slice st off len =
  string_slice st.input (off - st.base) len (Bytes.length st.input)

let[@inline always] span st off len =
  match st.source with
  | None ->
      { buf = Bytes.unsafe_to_string st.input; off; len }
  | Some _ ->
      let s = slice st off len in
      { buf = s; off = 0; len = String.length s }

let tag_char = 0
let tag_byte = 1
let tag_literal = 2
let tag_label = 3
let tag_end_of_input = 4

(* [tag_end_of_input] with payload 1: the end of a [within] frame. *)
let end_of_frame_kind = (1 lsl 3) lor tag_end_of_input
let tag_bytes = 5
let tag_at_least = 6
let tag_big = 7
let max_small_count = max_int lsr 3

(* A token item keeps the token width in its payload, so that the error can
   quote the token even after [expect] relabels it. Other [tag_big] payloads
   stay below [big_token_payload]. *)
let big_token_payload = 16

let[@inline always] token_kind width =
  ((big_token_payload + width) lsl 3) lor tag_big

let is_token_kind k = k land 7 = tag_big && k lsr 3 >= big_token_payload
let far_max_capacity = 62

let[@inline never] far_first_int st p k =
  st.far <-
    {
      pos = p;
      n = 1;
      k0 = k;
      s0 = "";
      k1 = 0;
      s1 = "";
      kinds = [||];
      strs = [||];
      special = 0;
      extra = No_extra;
      fctx = st.ctx_top;
      chain_pos = min_int;
      chain = [];
    }

let[@inline never] far_first_str st p k s =
  st.far <-
    {
      pos = p;
      n = 1;
      k0 = k;
      s0 = s;
      k1 = 0;
      s1 = "";
      kinds = [||];
      strs = [||];
      special = 0;
      extra = No_extra;
      fctx = st.ctx_top;
      chain_pos = min_int;
      chain = [];
    }

let[@inline never] far_advance_special st p =
  let f = st.far in
  if f == far_none then
    st.far <-
      {
        pos = p;
        n = 1;
        k0 = 0;
        s0 = "";
        k1 = 0;
        s1 = "";
        kinds = [||];
        strs = [||];
        special = 0;
        extra = No_extra;
        fctx = st.ctx_top;
        chain_pos = min_int;
        chain = [];
      }
  else begin
    f.pos <- p;
    f.fctx <- st.ctx_top;
    f.special <- 0;
    f.n <- 1
  end

let far_item_kind f i =
  if i = 0 then
    f.k0
  else if i = 1 then
    f.k1
  else
    Array.unsafe_get f.kinds (i - 2)

let far_item_str f i =
  if i = 0 then
    f.s0
  else if i = 1 then
    f.s1
  else
    Array.unsafe_get f.strs (i - 2)

let far_total_capacity = far_max_capacity + 2
let far_max_over = 1000

let far_carries_string k =
  let tag = k land 7 in
  tag = tag_literal || tag = tag_label || tag = tag_big

let far_over f =
  match f.extra with
  | Over o when f.special = 0 && o.opos = f.pos ->
      Some o
  | _ ->
      None

let[@inline never] far_overflow f k s =
  if f.special = 0 then begin
    let s =
      if far_carries_string k then
        s
      else
        ""
    in
    let o =
      match f.extra with
      | Over o when o.opos = f.pos ->
          o
      | _ ->
          let o =
            {
              opos = f.pos;
              oitems = [];
              oend = no_end;
              on = 0;
              opushes = 0;
              oclip = 0;
              ohelp = None;
              onotes = [];
              oproposals = Bounded [];
            }
          in
          f.extra <- Over o;
          o
    in
    o.opushes <- o.opushes + 1;
    let present = ref false in
    for j = 0 to f.n - 1 do
      if
        far_item_kind f j = k
        && ((not (far_carries_string k)) || far_item_str f j = s)
      then
        present := true
    done;
    if
      (not !present)
      && (not (List.mem (k, s) o.oitems))
      && List.length o.oitems < far_max_over
    then
      o.oitems <- (k, s) :: o.oitems
  end

let[@inline never] far_push_slow f k s =
  let cap = Array.length f.kinds in
  if cap < far_max_capacity then begin
    if cap = 0 then begin
      f.kinds <- [| 0; 0; 0; 0; 0; 0 |];
      f.strs <- [| ""; ""; ""; ""; ""; "" |]
    end else begin
      let ncap = imin ((2 * cap) + 2) far_max_capacity in
      let kinds = Array.make ncap 0 in
      let strs = Array.make ncap "" in
      Array.blit f.kinds 0 kinds 0 cap;
      Array.blit f.strs 0 strs 0 cap;
      f.kinds <- kinds;
      f.strs <- strs
    end;
    let i = f.n - 2 in
    f.kinds.(i) <- k;
    if f.strs.(i) != s then f.strs.(i) <- s;
    f.n <- f.n + 1
  end else
    far_overflow f k s

let[@inline always] far_push_int f k =
  let n = f.n in
  if n = 1 then begin
    f.k1 <- k;
    f.n <- 2
  end else begin
    let i = n - 2 in
    if i < Array.length f.kinds then begin
      Array.unsafe_set f.kinds i k;
      f.n <- n + 1
    end else
      far_push_slow f k ""
  end

let[@inline always] far_push_str f k s =
  let n = f.n in
  if n = 1 then begin
    f.k1 <- k;
    if f.s1 != s then f.s1 <- s;
    f.n <- 2
  end else begin
    let i = n - 2 in
    if i < Array.length f.kinds then begin
      Array.unsafe_set f.kinds i k;
      if Array.unsafe_get f.strs i != s then Array.unsafe_set f.strs i s;
      f.n <- n + 1
    end else
      far_push_slow f k s
  end

let far_over_len f =
  match far_over f with Some o -> List.length o.oitems | None -> 0

let far_over_pushes f =
  match f.extra with
  | Over o when f.special = 0 && o.opos = f.pos ->
      o.opushes
  | _ ->
      0

let far_clip f =
  match f.extra with
  | Over o
    when f.special = 0 && o.opos = f.pos && o.on = f.n && o.oclip = o.opushes ->
      o.oend
  | _ ->
      no_end

(* Overflow must survive merges: a later tie cannot turn an incomplete
   set into an apparently unique proposal. *)
let add_proposal acc edit =
  match acc with
  | Overflow ->
      Overflow
  | Bounded edits ->
      if List.mem edit edits then
        acc
      else if List.length edits = 8 then
        Overflow
      else
        Bounded (edits @ [ edit ])

let merge_proposals left right =
  match (left, right) with
  | Overflow, _ | _, Overflow ->
      Overflow
  | Bounded [], _ ->
      right
  | _, Bounded edits ->
      List.fold_left add_proposal left edits

let rec check_targets name = function
  | [] ->
      ()
  | edit :: rest ->
      if edit.target.start < 0 || edit.target.stop < edit.target.start then
        invalid_arg (name ^ ": invalid proposal target");
      check_targets name rest

let check_proposals name edits =
  check_targets name edits;
  List.fold_left add_proposal (Bounded []) edits

let proposal_list = function Bounded edits -> edits | Overflow -> []

let far_has_hint o = o.ohelp != None || o.onotes != []
let far_has_metadata o = far_has_hint o || o.oproposals <> Bounded []

let hint_over pos help notes proposals =
  {
    opos = pos;
    oitems = [];
    oend = no_end;
    on = 0;
    opushes = 0;
    oclip = 0;
    ohelp = help;
    onotes = notes;
    oproposals = proposals;
  }

let[@inline never] far_add_hint f help notes =
  match f.extra with
  | Over o when o.opos = f.pos ->
      if not (far_has_hint o) then begin
        o.ohelp <- help;
        o.onotes <- notes
      end;
      o
  | _ ->
      let o = hint_over f.pos help notes (Bounded []) in
      f.extra <- Over o;
      o

let[@inline] token_width w k =
  if is_token_kind k then
    imax w ((k lsr 3) - big_token_payload)
  else
    w

(* The widest token among the items after the first [n0], and the overflow
   items after the first [o0] when [n0] fills the inline items. *)
let far_token_width f n0 o0 =
  let w = ref 0 in
  for i = n0 to f.n - 1 do
    w := token_width !w (far_item_kind f i)
  done;
  match f.extra with
  | Over o when f.special = 0 && o.opos = f.pos ->
      let fresh =
        List.length o.oitems
        -
        if n0 < far_total_capacity then
          0
        else
          o0
      in
      let rec take width n = function
        | (k, _) :: rest when n > 0 ->
            take (token_width width k) (n - 1) rest
        | _ ->
            width
      in
      take !w fresh o.oitems
  | _ ->
      !w

let far_relabel f n0 o0 label =
  let w = far_token_width f n0 o0 in
  let kind =
    if w > 0 then
      token_kind w
    else
      tag_label
  in
  f.n <- n0;
  begin match far_over f with
  | Some o ->
      if n0 < far_total_capacity then
        f.extra <-
          ( if far_has_metadata o then
              Over (hint_over f.pos o.ohelp o.onotes o.oproposals)
            else
              No_extra
          )
      else
        o.oitems <-
          List.filteri (fun i _ -> i >= List.length o.oitems - o0) o.oitems
  | None ->
      ()
  end;
  if n0 = 0 then begin
    f.k0 <- kind;
    f.s0 <- label;
    f.n <- 1
  end else
    far_push_str f kind label

let[@inline always] fail_int st p k =
  let f = st.far in
  let fp = f.pos in
  if p < fp then raise_notrace Fail;
  if p = fp then
    far_push_int f k
  else if f != far_none then begin
    f.pos <- p;
    f.fctx <- st.ctx_top;
    f.special <- 0;
    f.k0 <- k;
    f.n <- 1
  end else
    far_first_int st p k;
  raise_notrace Fail

let[@inline always] record_str st p k s =
  let f = st.far in
  let fp = f.pos in
  if p = fp then
    far_push_str f k s
  else if p > fp then
    if f != far_none then begin
      f.pos <- p;
      f.fctx <- st.ctx_top;
      f.special <- 0;
      f.k0 <- k;
      if f.s0 != s then f.s0 <- s;
      f.n <- 1
    end else
      far_first_str st p k s

let[@inline always] fail_str st p k s =
  record_str st p k s;
  raise_notrace Fail

let[@inline never] fail_str_cold st p k s = fail_str st p k s

let[@inline never] fail_str_hint st p k s help notes proposals =
  check_targets "Parseff.expected_token" proposals;
  try fail_str st p k s
  with Fail ->
    let f = st.far in
    if f.pos = p && f.special = 0 then begin
      let o = far_add_hint f help notes in
      o.oproposals <- List.fold_left add_proposal o.oproposals proposals
    end;
    raise_notrace Fail

let special_user = 2

let[@inline never] fail_user st p payload =
  let f = st.far in
  if p < f.pos then raise_notrace Fail;
  if p > f.pos then far_advance_special st p;
  let f = st.far in
  if f.special = 0 then begin
    f.special <- special_user;
    f.extra <- payload
  end;
  raise_notrace Fail

let[@inline always] char_kind c =
  let code = Char.code c in
  if code < 0x80 then
    code lsl 3
  else
    (code lsl 3) lor tag_byte

let[@inline always] bytes_kind n = (n lsl 3) lor tag_bytes

let[@inline always] at_least_kind n = (n lsl 3) lor tag_at_least

let big_bytes_payload = 0
let big_at_least_payload = 1
let big_field_payload = 2
let big_none_payload = 8
let negative_count_payload = 9
let[@inline always] big_kind payload = (payload lsl 3) lor tag_big

let[@inline never] fail_bytes st n =
  if n <= max_small_count then
    fail_int st st.pos (bytes_kind n)
  else
    fail_str st st.pos (big_kind big_bytes_payload) (string_of_int n)

let[@inline never] fail_at_least st n =
  if n <= max_small_count then
    fail_int st st.pos (at_least_kind n)
  else
    fail_str st st.pos (big_kind big_at_least_payload) (string_of_int n)
let none_kind = big_kind big_none_payload
let negative_count_kind = big_kind negative_count_payload

let[@inline never] fail_negative_count st n =
  fail_str st st.pos negative_count_kind (string_of_int n)
let label_varint = "varint up to max_int"

let[@inline never] far_commit_reset st = st.far <- far_none

let[@inline] utf8_sequence_length lead =
  if lead < 0xC2 then
    1
  else if lead < 0xE0 then
    2
  else if lead < 0xF0 then
    3
  else if lead < 0xF5 then
    4
  else
    1

let char_start s i =
  let j = ref i in
  while
    !j > 0 && i - !j < 3 && Char.code (String.unsafe_get s !j) land 0xC0 = 0x80
  do
    decr j
  done;
  let lead = Char.code (String.unsafe_get s !j) in
  if lead >= 0xC0 && i - !j < utf8_sequence_length lead then
    !j
  else
    i

let[@inline never] fail_literal st pos matched s =
  let start =
    if Char.code (String.unsafe_get s matched) land 0xC0 = 0x80 then
      char_start s matched
    else
      matched
  in
  fail_str st (pos + start) ((start lsl 3) lor tag_literal) s

let[@inline always] literal_prefix st s start limit =
  let off = st.pos - st.base and input = st.input in
  let i = ref start in
  let last = limit - 8 in
  while !i < last && bytes_get64u input (off + !i) = string_get64u s !i do
    i := !i + 8
  done;
  if
    !i >= last && last >= 0
    && bytes_get64u input (off + last) = string_get64u s last
  then
    i := limit
  else if !i <= limit - 4 && bytes_get32 input (off + !i) = string_get32u s !i
  then
    i := !i + 4;
  while
    !i < limit && Bytes.unsafe_get input (off + !i) = String.unsafe_get s !i
  do
    incr i
  done;
  !i

let rec literal_refilling st s start =
  let len = String.length s in
  let avail = imin len (st.input_len - st.pos) in
  let matched = literal_prefix st s start avail in
  if matched = len then
    st.pos <- st.pos + len
  else if matched < avail || not (have st (matched + 1)) then
    fail_literal st st.pos matched s
  else
    literal_refilling st s matched

let[@inline always] ascii_lower c =
  if c >= 'A' && c <= 'Z' then
    Char.unsafe_chr (Char.code c + 32)
  else
    c

let[@inline never] literal_caseless st s =
  let len = String.length s in
  let pos = st.pos in
  let i = ref 0 in
  let reading = ref true in
  while !reading do
    let avail = imin len (st.input_len - pos) in
    while
      !i < avail
      && ascii_lower (char_at st (pos + !i))
         = ascii_lower (String.unsafe_get s !i)
    do
      incr i
    done;
    if !i < avail || !i = len || not (have st (!i + 1)) then reading := false
  done;
  if !i = len then
    st.pos <- pos + len
  else
    fail_literal st pos !i s

let[@inline never] literal_mismatch st s =
  let matched =
    if char_at st st.pos <> String.unsafe_get s 0 then
      0
    else
      literal_prefix st s 1 (String.length s)
  in
  fail_literal st st.pos matched s

external string_get16 : string -> int -> int = "%caml_string_get16u"
external string_get32 : string -> int -> int32 = "%caml_string_get32u"

let[@inline always] literal_at_offset input off s len =
  if len = 1 then
    Bytes.unsafe_get input off = String.unsafe_get s 0
  else if len = 2 then
    bytes_get16 input off = string_get16 s 0
  else if len = 3 then
    bytes_get16 input off = string_get16 s 0
    && Bytes.unsafe_get input (off + 2) = String.unsafe_get s 2
  else if len <= 8 then
    Int32.equal (bytes_get32 input off) (string_get32 s 0)
    && Int32.equal (bytes_get32 input (off + len - 4)) (string_get32 s (len - 4))
  else
    equal_words (Bytes.unsafe_to_string input) off s 0 0 (len - 8)

let[@inline] handle_literal st s case_sensitive =
  let len = String.length s in
  let pos = st.pos in
  if len <= st.input_len - pos then
    if len = 0 || literal_at_offset st.input (pos - st.base) s len then
      st.pos <- pos + len
    else
      begin match case_sensitive with
      | Some false ->
          literal_caseless st s
      | _ ->
          literal_mismatch st s
      end
  else
    begin match case_sensitive with
    | Some false ->
        literal_caseless st s
    | _ ->
        literal_refilling st s 0
    end

let[@inline never] satisfy_slow st pred label =
  if have st 1 then
    let c = char_at st st.pos in
    if pred c then begin
      st.pos <- st.pos + 1;
      c
    end else
      fail_str st st.pos tag_label label
  else
    fail_str st st.pos tag_label label

let[@inline] handle_satisfy st pred label =
  if st.pos < st.input_len then
    let c = char_at st st.pos in
    if pred c then begin
      st.pos <- st.pos + 1;
      c
    end else
      fail_str st st.pos tag_label label
  else
    satisfy_slow st pred label

let[@inline never] match_char_slow st c =
  if have st 1 && char_at st st.pos = c then begin
    st.pos <- st.pos + 1;
    c
  end else
    fail_int st st.pos (char_kind c)

let[@inline] handle_match_char st c =
  let p = st.pos in
  if p < st.input_len then
    if char_at st p = c then begin
      st.pos <- p + 1;
      c
    end else
      fail_int st p (char_kind c)
  else
    match_char_slow st c

let rec scan_pred pred inp i limit =
  (* Amortize the loop and bounds check without calling an effectful
     predicate twice on the stopping byte. *)
  if i <= limit - 4 then
    if not (pred (Bytes.unsafe_get inp i)) then
      i
    else if not (pred (Bytes.unsafe_get inp (i + 1))) then
      i + 1
    else if not (pred (Bytes.unsafe_get inp (i + 2))) then
      i + 2
    else if not (pred (Bytes.unsafe_get inp (i + 3))) then
      i + 3
    else
      scan_pred pred inp (i + 4) limit
  else
    let j = ref i in
    while !j < limit && pred (Bytes.unsafe_get inp !j) do
      incr j
    done;
    !j

module Charset = struct
  type t = string

  (* Byte 256 selects scalar lookup, one extra byte, up to four extras or
     ASCII bounds. Bytes 264..303 hold the lower threshold and either the
     extra bytes or the distance from the upper bound to 128, each repeated
     eight times. Every excluded byte must be flagged; the table resolves
     false matches such as tab in [c = '\t' || c >= ' ']. *)
  external string_get64u : string -> int -> int64 = "%caml_string_get64u"

  let filter_flag = 256
  let max_extras = 4

  let of_predicate f =
    let set =
      Bytes.init 304 (fun i ->
          if i < 256 && f (Char.chr i) then
            '\001'
          else
            '\000'
      )
    in
    let inside i = Bytes.get set i <> '\000' in
    (* The threshold must be above the fifth highest exclusion. Choose the
       lowest accepted byte above it: moving past an exclusion saves an
       extra, but moving past an accepted byte adds a false hit. *)
    let rec threshold b n first =
      if b < 0 then
        first
      else if inside b then
        threshold (b - 1) n (imin first b)
      else if n < max_extras then
        threshold (b - 1) (n + 1) first
      else
        imax first (b + 1)
    in
    (* [t] stops at 127: the word test [x - t] borrows from the next byte, and
       with [t = 128] that borrow turns ['\000'] into [0x7f], which it misses. *)
    let t = threshold 255 0 127 in
    if t <= 127 then begin
      let fp = ref 0 in
      for b = 0 to t - 1 do
        if inside b then incr fp
      done;
      if !fp <= 16 then begin
        let extras = ref [] in
        for b = 255 downto t do
          if not (inside b) then extras := Char.chr b :: !extras
        done;
        let extras = !extras in
        let n = List.length extras in
        let word k c =
          Bytes.set_int64_le set
            (264 + (8 * k))
            (Int64.mul (Int64.of_int (Char.code c)) 0x0101010101010101L)
        in
        word 0 (Char.chr t);
        if t = 0 && n = 0 then
          ()
        else if
          List.for_all (fun c -> Char.code c >= 128 - n && c < '\128') extras
        then begin
          Bytes.set set filter_flag '\003';
          word 1 (Char.chr n)
        end else begin
          Bytes.set set filter_flag
            ( if n = 1 then
                '\001'
              else
                '\002'
            );
          let extras = Array.of_list extras in
          for k = 0 to max_extras - 1 do
            word (k + 1) extras.(k mod n)
          done
        end
      end
    end;
    Bytes.unsafe_to_string set

  let[@inline always] mem set c = String.unsafe_get set (Char.code c) <> '\000'

  let[@inline always] first_mark m =
    let low = Int64.shift_right_logical (Int64.logand m (Int64.neg m)) 7 in
    Int64.to_int
      (Int64.shift_right_logical (Int64.mul low 0x0001020304050607L) 56)

  type filter = Bounds | Single | Many | Except

  (* Adding [128 - upper] sets the high bit at and above [upper] for ASCII
     bytes. A carry can only add a false match. *)
  let[@inline always] bounds_mask below above x =
    Int64.logand
      (Int64.logor (Int64.sub x below) (Int64.add x above))
      (Int64.lognot x)

  let[@inline always] first_hit set inp i mask =
    let marks = ref (Int64.logand mask 0x8080808080808080L) in
    while
      !marks <> 0L && mem set (Bytes.unsafe_get inp (i + first_mark !marks))
    do
      marks := Int64.logand !marks (Int64.sub !marks 1L)
    done;
    if !marks = 0L then
      -1
    else
      i + first_mark !marks

  (* After a false hit, the same accepted byte can occur throughout the
     run. Seven-bit lanes let both comparisons and the equality test use
     the high bit without carrying into a neighbour. *)
  let[@inline always] excluding lower upper accepted x =
    let bytes = Int64.logand x 0x7f7f7f7f7f7f7f7fL in
    let inside = Int64.logxor (Int64.add bytes lower) (Int64.add bytes upper) in
    let other = Int64.add (Int64.logxor bytes accepted) 0x7f7f7f7f7f7f7f7fL in
    Int64.logand (Int64.lognot (Int64.logor inside x)) other

  let[@inline always] scan_filtered ?(accepted = '\000') filter set inp from
      limit =
    let copies =
      Int64.mul (Int64.of_int (Char.code accepted)) 0x0101010101010101L
    in
    let below = string_get64u set 264 in
    let a = string_get64u set 272 in
    let b = string_get64u set 280 in
    let c = string_get64u set 288 in
    let d = string_get64u set 296 in
    let i = ref from and hit = ref (-1) in
    while
      !i + 8 <= limit
      &&
      let x = bytes_get64u inp !i in
      let m =
        match filter with
        | Except ->
            excluding (Int64.sub 0x8080808080808080L below) a copies x
        | Bounds ->
            bounds_mask below a x
        | Single | Many ->
            let low = Int64.logand (Int64.sub x below) (Int64.lognot x) in
            let first = Int64.logor low (zero_candidates (Int64.logxor x a)) in
            if filter = Single then
              first
            else
              Int64.logor
                (Int64.logor first (zero_candidates (Int64.logxor x b)))
                (Int64.logor
                   (zero_candidates (Int64.logxor x c))
                   (zero_candidates (Int64.logxor x d))
                )
      in
      Int64.logand m 0x8080808080808080L = 0L
      || begin
        hit := first_hit set inp !i m;
        !hit < 0
      end
    do
      i := !i + 8
    done;
    if !i + 8 <= limit then
      !hit
    else begin
      while !i < limit && mem set (Bytes.unsafe_get inp !i) do
        incr i
      done;
      !i
    end

  let[@inline always] pair_mask filter below above copies x =
    if filter = Except then
      excluding (Int64.sub 0x8080808080808080L below) above copies x
    else
      bounds_mask below above x

  let[@inline always] scan_pairs filter accepted set inp from limit =
    let copies =
      Int64.mul (Int64.of_int (Char.code accepted)) 0x0101010101010101L
    in
    let below = string_get64u set 264 in
    let above = string_get64u set 272 in
    let i = ref from in
    while
      !i + 16 <= limit
      &&
      let left = pair_mask filter below above copies (bytes_get64u inp !i) in
      let right =
        pair_mask filter below above copies (bytes_get64u inp (!i + 8))
      in
      Int64.logand (Int64.logor left right) 0x8080808080808080L = 0L
    do
      i := !i + 16
    done;
    if !i + 16 > limit then
      scan_filtered ~accepted filter set inp !i limit
    else
      (* Rechecking the last pair keeps the common loop free of calls. *)
      let lo =
        Int64.logand
          (pair_mask filter below above copies (bytes_get64u inp !i))
          0x8080808080808080L
      in
      if lo <> 0L then
        !i + first_mark lo
      else
        let hi =
          Int64.logand
            (pair_mask filter below above copies (bytes_get64u inp (!i + 8)))
            0x8080808080808080L
        in
        !i + 8 + first_mark hi

  (* A carry can flag an in-range byte. Only an accepted byte below the
     threshold can recur as a false hit in the seven-bit mask. *)
  let[@inline always] prefer_low set accepted candidate =
    let threshold = String.unsafe_get set 264 in
    if accepted >= threshold && candidate < threshold then
      candidate
    else
      accepted

  let[@inline never] scan_except set inp from limit accepted =
    if from = limit then
      from
    else
      let next = Bytes.unsafe_get inp from in
      if not (mem set next) then
        from
      else
        let accepted = prefer_low set accepted next in
        let pos = scan_pairs Except accepted set inp from limit in
        if pos = limit then
          pos
        else
          let ch = Bytes.unsafe_get inp pos in
          if mem set ch then
            let accepted = prefer_low set accepted ch in
            scan_filtered ~accepted Except set inp (pos + 1) limit
          else
            pos

  let[@inline never] scan_bounds set inp from limit =
    let pos = scan_pairs Bounds '\000' set inp from limit in
    if pos = limit then
      pos
    else
      let ch = Bytes.unsafe_get inp pos in
      if mem set ch then
        scan_except set inp (pos + 1) limit ch
      else
        pos

  let[@inline never] scan_single set inp from limit =
    scan_filtered Single set inp from limit

  let[@inline never] scan_many set inp from limit =
    scan_filtered Many set inp from limit

  let rec scan_scalar set inp i limit =
    if i <= limit - 4 then
      if not (mem set (Bytes.unsafe_get inp i)) then
        i
      else if not (mem set (Bytes.unsafe_get inp (i + 1))) then
        i + 1
      else if not (mem set (Bytes.unsafe_get inp (i + 2))) then
        i + 2
      else if not (mem set (Bytes.unsafe_get inp (i + 3))) then
        i + 3
      else
        scan_scalar set inp (i + 4) limit
    else
      let j = ref i in
      while !j < limit && mem set (Bytes.unsafe_get inp !j) do
        incr j
      done;
      !j

  let[@inline always] scan set inp from limit =
    let flag = String.unsafe_get set filter_flag in
    if flag = '\000' || Sys.big_endian || limit - from < 8 then
      scan_scalar set inp from limit
    else if flag = '\003' then
      scan_bounds set inp from limit
    else if flag = '\001' then
      scan_single set inp from limit
    else
      scan_many set inp from limit
end

(* Pass the matcher separately so selecting the scanner allocates no wrapper. *)
type _ byte_scan =
  | Predicate : (char -> bool) byte_scan
  | Table : Charset.t byte_scan

let[@inline always] scan_input (type a) (kind : a byte_scan) (matcher : a) inp
    from limit =
  match kind with
  | Predicate ->
      scan_pred matcher inp from limit
  | Table ->
      Charset.scan matcher inp from limit

let[@inline never] rec scan_refilling st ~keep_from pos stop kind matcher =
  (* A predicate can have read ahead since the last buffer snapshot. *)
  if pos < st.input_len || refill_at st keep_from pos then
    let base = st.base in
    let len = imin st.input_len stop - base in
    let i = scan_input kind matcher st.input (pos - base) len in
    let pos = i + base in
    if i < len || pos >= stop then
      pos
    else
      scan_refilling st ~keep_from pos stop kind matcher
  else
    pos

let[@inline always] scan_bytes st ~keep_from start stop kind matcher =
  let base = st.base in
  let limit = imin st.input_len stop - base in
  let i = scan_input kind matcher st.input (start - base) limit in
  let pos = i + base in
  if i < limit || pos >= stop || st.source == None then
    pos
  else
    scan_refilling st ~keep_from pos stop kind matcher

let[@inline always] scan_while st ~keep_from start pred =
  scan_bytes st ~keep_from start max_int Predicate pred

let[@inline always] scan_while_refilling st ~keep_from start pred =
  scan_refilling st ~keep_from start max_int Predicate pred

let[@inline always] handle_sep_by_take st ws_pred sep_char take_pred =
  let start = st.pos in
  let first_end = scan_while st ~keep_from:start start take_pred in
  if first_end <= start then begin
    st.pos <- first_end;
    []
  end else begin
    let acc = ref [ slice st start (first_end - start) ] in
    let pos = ref first_end in
    let continue_loop = ref true in
    while !continue_loop do
      let ws_end = scan_while st ~keep_from:!pos !pos ws_pred in
      if ws_end < st.input_len && char_at st ws_end = sep_char then begin
        let after_ws = scan_while st ~keep_from:!pos (ws_end + 1) ws_pred in
        let elem_end = scan_while st ~keep_from:!pos after_ws take_pred in
        if elem_end > after_ws then begin
          acc := slice st after_ws (elem_end - after_ws) :: !acc;
          pos := elem_end
        end else
          continue_loop := false
      end else
        continue_loop := false
    done;
    st.pos <- !pos;
    List.rev !acc
  end

let[@inline always] handle_sep_by_take_span st ws_pred sep_char take_pred =
  let start = st.pos in
  let first_end = scan_while st ~keep_from:start start take_pred in
  if first_end <= start then begin
    st.pos <- first_end;
    []
  end else begin
    let acc = ref [ span st start (first_end - start) ] in
    let pos = ref first_end in
    let continue_loop = ref true in
    while !continue_loop do
      let ws_end = scan_while st ~keep_from:!pos !pos ws_pred in
      if ws_end < st.input_len && char_at st ws_end = sep_char then begin
        let after_ws = scan_while st ~keep_from:!pos (ws_end + 1) ws_pred in
        let elem_end = scan_while st ~keep_from:!pos after_ws take_pred in
        if elem_end > after_ws then begin
          acc := span st after_ws (elem_end - after_ws) :: !acc;
          pos := elem_end
        end else
          continue_loop := false
      end else
        continue_loop := false
    done;
    st.pos <- !pos;
    List.rev !acc
  end

let label_utf8 = "valid UTF-8"

let[@inline never] need_bytes_slow st n =
  if not (have st n) then fail_int st st.pos (bytes_kind n)

let[@inline always] need_bytes st n =
  if n > st.input_len - st.pos then need_bytes_slow st n

let[@inline always] read_uint8 st =
  need_bytes st 1;
  let p = st.pos in
  st.pos <- p + 1;
  Char.code (char_at st p)

let[@inline always] read_int8 st =
  need_bytes st 1;
  let p = st.pos in
  st.pos <- p + 1;
  (Char.code (char_at st p) lsl (Sys.int_size - 8)) asr (Sys.int_size - 8)

let[@inline never] handle_any_varint st =
  let start = st.pos in
  let i = ref 0 in
  let acc = ref 0 in
  let continue = ref true in
  while !continue do
    if not (have st (!i + 1)) then fail_int st (start + !i) (bytes_kind 1);
    let b = Char.code (char_at st (start + !i)) in
    if !i = 8 && b > 0x3F then fail_str st start tag_label label_varint;
    acc := !acc lor ((b land 0x7F) lsl (7 * !i));
    incr i;
    continue := b >= 0x80
  done;
  st.pos <- start + !i;
  !acc

let[@inline always] read_int16_be st =
  need_bytes st 2;
  let p = st.pos in
  let v = Bytes.get_int16_be st.input (p - st.base) in
  st.pos <- p + 2;
  v

let[@inline always] read_int16_le st =
  need_bytes st 2;
  let p = st.pos in
  let v = Bytes.get_int16_le st.input (p - st.base) in
  st.pos <- p + 2;
  v

let[@inline always] read_uint16_be st =
  need_bytes st 2;
  let p = st.pos in
  let v = Bytes.get_uint16_be st.input (p - st.base) in
  st.pos <- p + 2;
  v

let[@inline always] read_uint16_le st =
  need_bytes st 2;
  let p = st.pos in
  let v = Bytes.get_uint16_le st.input (p - st.base) in
  st.pos <- p + 2;
  v

let[@inline always] read_uint24_be st =
  need_bytes st 3;
  let p = st.pos in
  let i = p - st.base in
  let v =
    (Bytes.get_uint16_be st.input i lsl 8) lor Bytes.get_uint8 st.input (i + 2)
  in
  st.pos <- p + 3;
  v

let[@inline always] read_uint24_le st =
  need_bytes st 3;
  let p = st.pos in
  let i = p - st.base in
  let v =
    Bytes.get_uint16_le st.input i lor (Bytes.get_uint8 st.input (i + 2) lsl 16)
  in
  st.pos <- p + 3;
  v

let[@inline always] read_int32_be st =
  need_bytes st 4;
  let p = st.pos in
  let v = Bytes.get_int32_be st.input (p - st.base) in
  st.pos <- p + 4;
  v

let[@inline always] read_int32_le st =
  need_bytes st 4;
  let p = st.pos in
  let v = Bytes.get_int32_le st.input (p - st.base) in
  st.pos <- p + 4;
  v

let[@inline always] read_uint32_be st =
  need_bytes st 4;
  let p = st.pos in
  let i = p - st.base in
  let v =
    (Bytes.get_uint16_be st.input i lsl 16)
    lor Bytes.get_uint16_be st.input (i + 2)
  in
  st.pos <- p + 4;
  v

let[@inline always] read_uint32_le st =
  need_bytes st 4;
  let p = st.pos in
  let i = p - st.base in
  let v =
    (Bytes.get_uint16_le st.input (i + 2) lsl 16)
    lor Bytes.get_uint16_le st.input i
  in
  st.pos <- p + 4;
  v

let[@inline always] read_int64_be st =
  need_bytes st 8;
  let p = st.pos in
  let v = Bytes.get_int64_be st.input (p - st.base) in
  st.pos <- p + 8;
  v

let[@inline always] read_int64_le st =
  need_bytes st 8;
  let p = st.pos in
  let v = Bytes.get_int64_le st.input (p - st.base) in
  st.pos <- p + 8;
  v

let[@inline never] take_slow st n =
  if have st n then begin
    let s = slice st st.pos n in
    st.pos <- st.pos + n;
    s
  end else
    fail_bytes st n

let[@inline always] handle_take st n =
  let p = st.pos in
  if n <= st.input_len - p then begin
    st.pos <- p + n;
    slice st p n
  end else
    take_slow st n

let[@inline never] handle_take_span st n =
  if have st n then begin
    let s = span st st.pos n in
    st.pos <- st.pos + n;
    s
  end else
    fail_bytes st n

let[@inline never] utf8_fill st keep_from p =
  match st.source with
  | None ->
      ()
  | Some _ ->
      let keep = imin keep_from p in
      st.pos <- keep;
      if fill st ~keep_from:keep (p + 1) then begin
        let needed = utf8_sequence_length (Char.code (char_at st p)) in
        if needed > 1 then ignore (fill st ~keep_from:keep (p + needed))
      end

let[@inline] fill_uchar st ~keep_from p =
  if p + 4 > st.input_len then utf8_fill st keep_from p

(* A negative scalar fails at the lead byte, even if a frame clips the input. *)
let[@inline always] utf8_two inp i len b0 =
  if b0 >= 0xC2 && i + 1 < len then
    let b1 = Char.code (Bytes.unsafe_get inp (i + 1)) in
    if b1 land 0xC0 = 0x80 then
      ((b0 land 0x1F) lsl 6) lor (b1 land 0x3F)
    else
      -1
  else
    -1

let[@inline always] utf8_three inp i len b0 =
  if i + 2 < len then
    let b1 = Char.code (Bytes.unsafe_get inp (i + 1)) in
    let b2 = Char.code (Bytes.unsafe_get inp (i + 2)) in
    if
      b1 land 0xC0 = 0x80
      && b2 land 0xC0 = 0x80
      && (b0 <> 0xE0 || b1 >= 0xA0)
      && (b0 <> 0xED || b1 < 0xA0)
    then
      ((b0 land 0x0F) lsl 12) lor ((b1 land 0x3F) lsl 6) lor (b2 land 0x3F)
    else
      -1
  else
    -1

let[@inline never] utf8_four inp i len b0 =
  if b0 >= 0xF0 && b0 <= 0xF4 && i + 3 < len then
    let b1 = Char.code (Bytes.unsafe_get inp (i + 1)) in
    let b2 = Char.code (Bytes.unsafe_get inp (i + 2)) in
    let b3 = Char.code (Bytes.unsafe_get inp (i + 3)) in
    let u =
      ((b0 land 7) lsl 18)
      lor ((b1 land 0x3F) lsl 12)
      lor ((b2 land 0x3F) lsl 6)
      lor (b3 land 0x3F)
    in
    if
      b1 land 0xC0 = 0x80
      && b2 land 0xC0 = 0x80
      && b3 land 0xC0 = 0x80
      && u >= 0x10000 && u <= 0x10FFFF
    then
      u
    else
      -1
  else
    -1

let[@inline always] checked_uchar st p u =
  if u < 0 then fail_str st p tag_label label_utf8;
  Uchar.unsafe_of_int u

let[@inline always] utf8_scalar st p =
  let inp = st.input in
  let i = p - st.base and len = st.input_len - st.base in
  let b = Char.code (Bytes.unsafe_get inp i) in
  let u =
    if b < 0x80 then
      b
    else if b < 0xE0 then
      utf8_two inp i len b
    else if b < 0xF0 then
      utf8_three inp i len b
    else
      utf8_four inp i len b
  in
  checked_uchar st p u

let[@inline never] satisfy_uchar_slow st pred label =
  let p = st.pos in
  fill_uchar st ~keep_from:p p;
  if p >= st.input_len then fail_str st p tag_label label;
  let u = utf8_scalar st p in
  if pred u then begin
    st.pos <- p + Uchar.utf_8_byte_length u;
    u
  end else
    fail_str st p tag_label label

let[@inline always] handle_satisfy_uchar st pred label =
  let p = st.pos in
  if p < st.input_len then
    let b = Char.code (char_at st p) in
    if b < 0x80 then
      let u = Uchar.unsafe_of_int b in
      if pred u then begin
        st.pos <- p + 1;
        u
      end else
        fail_str st p tag_label label
    else
      satisfy_uchar_slow st pred label
  else
    satisfy_uchar_slow st pred label

let[@inline never] char_uchar_slow st expected =
  let p = st.pos in
  fill_uchar st ~keep_from:p p;
  let kind = Uchar.to_int expected lsl 3 in
  if p >= st.input_len then fail_int st p kind;
  let u = utf8_scalar st p in
  if Uchar.equal u expected then begin
    st.pos <- p + Uchar.utf_8_byte_length u;
    u
  end else
    fail_int st p kind

let[@inline always] handle_char_uchar st expected =
  let p = st.pos in
  if p < st.input_len then
    let b = Char.code (char_at st p) in
    if b < 0x80 then
      if b = Uchar.to_int expected then begin
        st.pos <- p + 1;
        expected
      end else
        fail_int st p (Uchar.to_int expected lsl 3)
    else
      char_uchar_slow st expected
  else
    char_uchar_slow st expected

let[@inline always] utf8_match_width st p pred =
  let inp = st.input in
  let i = p - st.base and len = st.input_len - st.base in
  let b = Char.code (Bytes.unsafe_get inp i) in
  if b < 0x80 then
    if pred (Uchar.unsafe_of_int b) then
      1
    else
      0
  else if b < 0xE0 then
    if pred (checked_uchar st p (utf8_two inp i len b)) then
      2
    else
      0
  else if b < 0xF0 then
    if pred (checked_uchar st p (utf8_three inp i len b)) then
      3
    else
      0
  else if pred (checked_uchar st p (utf8_four inp i len b)) then
    4
  else
    0

let[@inline always] matches_ascii inp pos pred =
  let b = Char.code (Bytes.unsafe_get inp pos) in
  b < 0x80 && pred (Uchar.unsafe_of_int b)

let[@inline never] rec scan_uchars st inp ~base pos limit pred =
  if pos <= limit - 4 then
    if not (matches_ascii inp pos pred) then
      scan_ascii_stop st inp ~base pos limit pred
    else if not (matches_ascii inp (pos + 1) pred) then
      scan_ascii_stop st inp ~base (pos + 1) limit pred
    else if not (matches_ascii inp (pos + 2) pred) then
      scan_ascii_stop st inp ~base (pos + 2) limit pred
    else if not (matches_ascii inp (pos + 3) pred) then
      scan_ascii_stop st inp ~base (pos + 3) limit pred
    else
      scan_uchars st inp ~base (pos + 4) limit pred
  else if pos >= limit then
    pos
  else if matches_ascii inp pos pred then
    scan_uchars st inp ~base (pos + 1) limit pred
  else
    scan_ascii_stop st inp ~base pos limit pred

and scan_ascii_stop st inp ~base pos limit pred =
  let b = Char.code (Bytes.unsafe_get inp pos) in
  if b < 0x80 then
    pos
  else
    let len = st.input_len - base in
    if b < 0xE0 then
      if pred (checked_uchar st (pos + base) (utf8_two inp pos len b)) then
        scan_uchars st inp ~base (pos + 2) limit pred
      else
        pos
    else if b < 0xF0 then
      if pred (checked_uchar st (pos + base) (utf8_three inp pos len b)) then
        scan_uchars st inp ~base (pos + 3) limit pred
      else
        pos
    else if pred (checked_uchar st (pos + base) (utf8_four inp pos len b)) then
      scan_uchars st inp ~base (pos + 4) limit pred
    else
      pos

let[@inline never] scan_while_uchar_refilling st ~keep_from start pred =
  let p = ref start in
  let continue_loop = ref true in
  while !continue_loop do
    let base = st.base in
    let limit = st.input_len - base - 3 in
    let i = scan_uchars st st.input ~base (!p - base) limit pred in
    p := i + base;
    if i < limit then
      continue_loop := false
    else begin
      utf8_fill st keep_from !p;
      if !p < st.input_len then begin
        let width = utf8_match_width st !p pred in
        if width <> 0 then
          p := !p + width
        else
          continue_loop := false
      end else
        continue_loop := false
    end
  done;
  !p

let[@inline always] scan_while_uchar st ~keep_from start pred =
  match st.source with
  | None ->
      scan_uchars st st.input ~base:0 start st.input_len pred
  | Some _ ->
      scan_while_uchar_refilling st ~keep_from start pred

let[@inline never] handle_take_while_uchar st pred =
  let start = st.pos in
  let end_pos = scan_while_uchar st ~keep_from:start start pred in
  st.pos <- end_pos;
  slice st start (end_pos - start)

let[@inline never] handle_take_while_span_uchar st pred =
  let start = st.pos in
  let end_pos = scan_while_uchar st ~keep_from:start start pred in
  st.pos <- end_pos;
  span st start (end_pos - start)

let[@inline never] handle_skip_while_uchar st pred =
  st.pos <- scan_while_uchar st ~keep_from:no_keep st.pos pred

let[@inline always] restore_rewind_frame st frame =
  State.restore_rewind_frame st frame

let[@inline] literal ?case_sensitive s =
  let st = get_state () in
  handle_literal st s case_sensitive

let label_satisfy = "matching character"

let[@inline] satisfy ?(label = label_satisfy) pred =
  let st = get_state () in
  handle_satisfy st pred label

let[@inline] char c =
  let st = get_state () in
  handle_match_char st c

let some_chars = Array.init 256 (fun i -> Some (Char.chr i))

let[@inline always] some_char c = Array.unsafe_get some_chars (Char.code c)

let[@inline never] peek_char_slow st ahead =
  if ahead < 0 then
    invalid_arg "Parseff.peek_char: ~ahead is negative"
  else if ahead < max_int && have st (ahead + 1) then
    some_char (char_at st (st.pos + ahead))
  else
    None

let[@inline] peek_char ?ahead () =
  let st = get_state () in
  match ahead with
  | None ->
      let p = st.pos in
      if p < st.input_len then
        some_char (char_at st p)
      else
        peek_char_slow st 0
  | Some n ->
      if n >= 0 && n < st.input_len - st.pos then
        some_char (char_at st (st.pos + n))
      else
        peek_char_slow st n

let[@inline] position () =
  let st = get_state () in
  st.pos

let with_range p =
  let st = get_state () in
  let start = st.pos in
  let v = p () in
  (v, { start; stop = st.pos })

let[@inline never] run_pinned st p =
  let frame =
    State.push_rewind_frame st (frame_last_branch lor frame_pin_bit)
  in
  match p () with
  | _ ->
      State.pop_rewind_frame st frame
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let[@inline always] run_keeping_input st p =
  match st.source with None -> ignore (p ()) | Some _ -> run_pinned st p

let recognize p =
  let st = get_state () in
  let start = st.pos in
  run_keeping_input st p;
  slice st start (st.pos - start)

let recognize_span p =
  let st = get_state () in
  let start = st.pos in
  run_keeping_input st p;
  span st start (st.pos - start)

let[@inline] location () =
  let st = get_state () in
  handle_location st

let[@inline never] clip_far st start limit =
  let f = st.far in
  if f.special = 0 && f.pos >= start && f.pos <= limit && far_clip f = no_end
  then
    match far_over f with
    | Some o ->
        o.oend <- limit;
        o.on <- f.n;
        o.oclip <- o.opushes
    | None ->
        f.extra <-
          Over
            {
              opos = f.pos;
              oitems = [];
              oend = limit;
              on = f.n;
              opushes = 0;
              oclip = 0;
              ohelp = None;
              onotes = [];
              oproposals = Bounded [];
            }

let[@inline never] reclip_far st limit n0 p0 =
  let f = st.far in
  if f.special = 0 && f.pos <= limit then
    match far_over f with
    | Some o when o.on = n0 && o.oclip = p0 && o.oend <> no_end ->
        o.oend <- imax o.oend limit;
        o.on <- f.n;
        o.oclip <- o.opushes
    | Some _ | None ->
        ()

let[@inline never] frame_end st stop =
  if st.pos <> stop then
    if have st 1 then
      fail_int st st.pos end_of_frame_kind
    else
      fail_bytes st (stop - st.pos)

let[@inline never] frame_failed st start limit far0 far0_pos far0_n far0_pushes
    =
  if st.far != far0 || st.far.pos <> far0_pos then
    clip_far st start limit
  else if st.far.n <> far0_n || far_over_pushes st.far <> far0_pushes then
    reclip_far st limit far0_n far0_pushes

(* On string input a frame only lowers [input_len]: slices stay zero-copy and
   nothing is allocated. *)
let[@inline never] within_string st stop p =
  let start = st.pos in
  let far0 = st.far in
  let far0_pos = far0.pos in
  let far0_n = far0.n in
  let far0_pushes = far_over_pushes far0 in
  let outer_len = st.input_len in
  let outer_in_frame = st.in_frame in
  let limit = imin stop outer_len in
  st.input_len <- limit;
  st.in_frame <- true;
  match
    let v = p () in
    frame_end st stop;
    v
  with
  | v ->
      st.input_len <- outer_len;
      st.in_frame <- outer_in_frame;
      v
  | exception exn ->
      if exn == Fail then
        frame_failed st start limit far0 far0_pos far0_n far0_pushes;
      st.input_len <- outer_len;
      st.in_frame <- outer_in_frame;
      raise exn

(* On a streaming source a frame installs a [Frame] source that reads from the
   outer one up to [limit], so [n] can exceed the backtrack window. *)
let[@inline never] within_source st stop outer src p =
  let start = st.pos in
  let far0 = st.far in
  let far0_pos = far0.pos in
  let far0_n = far0.n in
  let far0_pushes = far_over_pushes far0 in
  let outer_len = st.input_len in
  let limit =
    match src.feed with
    | Frame fr ->
        imin stop fr.limit
    | Complete | Read _ | Chunks _ | Pushed _ | Bigstrings _ ->
        stop
  in
  let fr = { outer; limit; outer_len } in
  st.source <-
    Some
      {
        unread = Bytes.empty;
        unread_off = 0;
        unread_len = 0;
        stamp = 0;
        origin = 0;
        offset = 0;
        feed = Frame fr;
        eof = src.eof || outer_len >= limit;
        window = src.window;
      };
  let outer_in_frame = st.in_frame in
  st.input_len <- imin outer_len limit;
  st.in_frame <- true;
  match
    let v = p () in
    frame_end st stop;
    v
  with
  | v ->
      st.source <- outer;
      st.input_len <- fr.outer_len;
      st.in_frame <- outer_in_frame;
      v
  | exception exn ->
      if exn == Fail then
        frame_failed st start limit far0 far0_pos far0_n far0_pushes;
      st.source <- outer;
      st.input_len <- fr.outer_len;
      st.in_frame <- outer_in_frame;
      raise exn

let ctx_cut_bit = 1

let cut_state st =
  let d = st.ctx_top in
  if d = 0 then
    ignore (State.seal_frames st ~captures:true ~floor:0)
  else begin
    let frame = Array.unsafe_get st.ctx (d - 1) in
    if State.seal_frames st ~captures:true ~floor:frame.scope_floor then
      frame.scope_flags <- frame.scope_flags lor ctx_cut_bit
  end

let[@inline never] fail_limit st ~from ~upto limit =
  let pos = st.pos in
  st.pos <- upto;
  cut_state st;
  st.pos <- pos;
  fail_user st upto
    (Payload_limit
       (limit, { from; upto; notes = []; help = None; proposals = Bounded [] })
    )

let[@inline never] invalid_at_least name =
  invalid_arg (name ^ ": at_least must be at least 0")

let[@inline never] fail_too_short st at_least label =
  match label with
  | Some l ->
      fail_str_cold st st.pos tag_label l
  | None ->
      fail_at_least st at_least

let[@inline never] invalid_range_bound name bound =
  invalid_arg (name ^ ": " ^ bound ^ " must be at least 0")

let[@inline] range_bound name bound = function
  | None ->
      -1
  | Some n ->
      if n < 0 then invalid_range_bound name bound;
      n

let[@inline never] rec note_ranges name = function
  | [] ->
      []
  | (n :: rest : note_data list) as notes -> (
      ( match n.at with
      | Some r when r.start < 0 ->
          invalid_range_bound name "note.at.start"
      | Some r when r.stop < 0 ->
          invalid_range_bound name "note.at.stop"
      | _ ->
          ()
      );
      let rest' = note_ranges name rest in
      match n.at with
      | Some r when r.start > r.stop ->
          { n with at = Some { start = r.stop; stop = r.start } } :: rest'
      | _ ->
          if rest' == rest then
            notes
          else
            n :: rest'
    )

let[@inline] check_notes name notes =
  if notes == [] then
    notes
  else
    note_ranges name notes

let[@inline never] invalid_at_most name =
  invalid_arg (name ^ ": at_most must be at least 0 and at least at_least")

let[@inline] check_at_most name at_least at_most =
  if at_most < 0 || at_most < at_least then invalid_at_most name

type _ scan_result =
  | Take_string : string scan_result
  | Take_span : span scan_result
  | Skip : unit scan_result

let[@inline always] scan_run (type r) (result : r scan_result) ~name at_least
    at_most label kind matcher : r =
  if at_least < 0 then invalid_at_least name;
  let st = get_state () in
  let start = st.pos in
  let keep_from = match result with Skip -> no_keep | _ -> start in
  let stop =
    match at_most with
    | None ->
        max_int
    | Some n ->
        check_at_most name at_least n;
        if n >= max_int - start then
          max_int
        else
          start + n + 1
  in
  let end_pos = scan_bytes st ~keep_from start stop kind matcher in
  let len = end_pos - start in
  ( match at_most with
  | Some limit when len > limit ->
      st.pos <- imin keep_from end_pos;
      fail_limit st ~from:start ~upto:end_pos limit
  | _ ->
      ()
  );
  st.pos <- end_pos;
  if len < at_least then fail_too_short st at_least label;
  match result with
  | Take_string ->
      slice st start len
  | Take_span ->
      span st start len
  | Skip ->
      ()

let[@inline never] skip_short_misses inp miss limit t =
  let k = ref 1 in
  while Bytes.get inp (miss + !k) = t.[!k] do
    incr k
  done;
  let k = !k in
  let repeat c = Int64.mul (Int64.of_int (Char.code c)) 0x0101010101010101L in
  let first = repeat (String.unsafe_get t 0) in
  let other = repeat (String.unsafe_get t k) in
  let i = ref (miss + 1) in
  while
    !i + 8 <= limit
    &&
    let a = Int64.logxor (bytes_get64u inp !i) first in
    let b = Int64.logxor (bytes_get64u inp (!i + k)) other in
    zero_bytes (Int64.logor a b) = 0L
  do
    i := !i + 8
  done;
  !i

let[@inline never] find_terminator st ~name ~keep_from ~at_most ?label t =
  let m = String.length t in
  if m = 0 then invalid_arg (name ^ ": empty terminator");
  if at_most < 0 then invalid_arg (name ^ ": at_most must be at least 0");
  let start = st.pos in
  let stop =
    if at_most >= max_int - start then
      max_int
    else
      start + at_most + 1
  in
  (* Two-Way search: the later of the two maximal suffixes gives a critical
     split. A mismatch in the right half rules out all intermediate starts.
     Keep the period and verified overlap across refills, not a prefix table. *)
  let long = m > 16 in
  let split = ref 0 and period = ref 1 and overlap = ref 0 in
  if long then begin
    for order = 0 to 1 do
      let left = ref 0 and right = ref 1 and k = ref 0 and step = ref 1 in
      while !right + !k < m do
        let a = String.unsafe_get t (!left + !k) in
        let b = String.unsafe_get t (!right + !k) in
        if a = b then begin
          incr k;
          if !k = !step then begin
            right := !right + !step;
            k := 0
          end
        end else if
              if order = 0 then
                a > b
              else
                a < b
            then begin
          right := !right + !k + 1;
          k := 0;
          step := !right - !left
        end else begin
          left := !right;
          incr right;
          k := 0;
          step := 1
        end
      done;
      if !left > !split then begin
        split := !left;
        period := !step
      end
    done;
    if equal_bytes t 0 t !period 0 !split then
      overlap := m - !period
    else
      period := imax !split (m - !split + 1)
  end;
  let pivot = !split in
  let byte = String.unsafe_get t pivot in
  let word = Int64.mul (Int64.of_int (Char.code byte)) 0x0101010101010101L in
  let known = ref 0 in
  let p = ref start in
  let found = ref (-1) in
  let scanning = ref true in
  while !scanning do
    let base = st.base in
    let inp = st.input in
    let limit = imax start (imin (st.input_len - m + 1) stop) in
    let lim = limit - base in
    let i = ref (!p - base) in
    while !i < lim && !found < 0 do
      if !known = 0 then
        i := find_byte inp (!i + pivot) (lim + pivot) byte word - pivot;
      if !i < lim && not long then
        begin if m = 1 || literal_at_offset inp !i t m then
          found := !i + base
        else if lim - !i > 8 then
          i := skip_short_misses inp !i lim t
        else
          incr i
        end
      else if !i < lim then begin
        let j = ref (imax pivot !known) in
        while
          !j < m && Bytes.unsafe_get inp (!i + !j) = String.unsafe_get t !j
        do
          incr j
        done;
        if !j < m then begin
          i := !i + !j - pivot + 1;
          known := 0
        end else if
              !known >= pivot
              || equal_bytes (Bytes.unsafe_to_string inp) !i t 0 !known pivot
            then
          found := !i + base
        else begin
          i := !i + !period;
          known := !overlap
        end
      end
    done;
    p := !i + base;
    (* A shift may skip beyond the last full candidate. Advance the stream
       only through bytes the bounded search was allowed to inspect. *)
    if !found >= 0 || limit >= stop || not (refill_at st keep_from limit) then begin
      p := limit;
      scanning := false
    end
  done;
  if !found >= 0 then
    !found
  else begin
    st.pos <- imin keep_from !p;
    if !p >= stop || st.input_len >= stop then
      fail_limit st ~from:start ~upto:stop at_most
    else
      match label with
      | Some l ->
          fail_str_cold st st.input_len tag_label l
      | None ->
          fail_str_cold st st.input_len tag_literal t
  end

let[@inline never] end_of_input_slow st =
  ignore (have st 1);
  if st.pos <> st.input_len then
    fail_int st st.pos
      ( if st.in_frame then
          end_of_frame_kind
        else
          tag_end_of_input
      )

let[@inline] end_of_input () =
  let st = get_state () in
  if st.pos <> st.input_len || st.source != None then end_of_input_slow st

let[@inline] take_while ?(at_least = 0) ?at_most ?label pred =
  scan_run Take_string ~name:"Parseff.take_while" at_least at_most label
    Predicate pred

let[@inline] take_while_in ?(at_least = 0) ?at_most ?label set =
  scan_run Take_string ~name:"Parseff.take_while_in" at_least at_most label
    Table set

let[@inline] skip_while ?(at_least = 0) ?at_most ?label pred =
  scan_run Skip ~name:"Parseff.skip_while" at_least at_most label Predicate pred

let[@inline] skip_while_in ?(at_least = 0) ?at_most ?label set =
  scan_run Skip ~name:"Parseff.skip_while_in" at_least at_most label Table set

let[@inline] take_while_span ?(at_least = 0) ?at_most ?label pred =
  scan_run Take_span ~name:"Parseff.Slice.take_while" at_least at_most label
    Predicate pred

let[@inline] take_while_span_in ?(at_least = 0) ?at_most ?label set =
  scan_run Take_span ~name:"Parseff.Slice.take_while_in" at_least at_most label
    Table set

let take_until ?(at_most = max_int) ?label t =
  let st = get_state () in
  let start = st.pos in
  let end_pos =
    find_terminator st ~name:"Parseff.take_until" ~keep_from:start ~at_most
      ?label t
  in
  st.pos <- end_pos;
  slice st start (end_pos - start)

let skip_until ?(at_most = max_int) ?label t =
  let st = get_state () in
  st.pos <-
    find_terminator st ~name:"Parseff.skip_until" ~keep_from:no_keep ~at_most
      ?label t

let[@inline] sep_by_take ~ws:ws_pred ~sep:sep_char take_pred =
  let st = get_state () in
  handle_sep_by_take st ws_pred sep_char take_pred

let[@inline] sep_by_take_span ~ws:ws_pred ~sep:sep_char take_pred =
  let st = get_state () in
  handle_sep_by_take_span st ws_pred sep_char take_pred

let[@inline] fail ?from ?upto ?(notes = []) ?help ?(proposals = []) msg =
  let from = range_bound "Parseff.fail" "from" from in
  let upto = range_bound "Parseff.fail" "upto" upto in
  let notes = check_notes "Parseff.fail" notes in
  let proposals = check_proposals "Parseff.fail" proposals in
  let st = get_state () in
  fail_user st st.pos
    (Payload_failure (msg, { from; upto; notes; help; proposals }))

let[@inline] error ?from ?upto ?(notes = []) ?help ?(proposals = []) e =
  let from = range_bound "Parseff.error" "from" from in
  let upto = range_bound "Parseff.error" "upto" upto in
  let notes = check_notes "Parseff.error" notes in
  let st = get_state () in
  if from < 0 && upto < 0 && notes == [] && help == None && proposals == [] then
    fail_user st st.pos (Payload e)
  else
    let proposals = check_proposals "Parseff.error" proposals in
    fail_user st st.pos (Payload_ext (e, { from; upto; notes; help; proposals }))

let[@inline never] invalid_token_upto () =
  invalid_arg "Parseff.expected_token: upto precedes the position"

let expected_token ?help ?(notes = []) ?(proposals = []) ~upto label =
  let st = get_state () in
  let p = st.pos in
  if upto < p then invalid_token_upto ();
  let kind =
    if upto = p then
      tag_label
    else
      token_kind (imin (upto - p) (max_small_count - big_token_payload))
  in
  if help == None && notes == [] && proposals == [] then
    fail_str_cold st p kind label
  else
    fail_str_hint st p kind label help
      (check_notes "Parseff.expected_token" notes)
      proposals

let[@inline always] owns_diagnostics st c =
  match st.config.diag with Some active -> c == active | None -> false

let[@inline always] record_diagnostic c st value =
  if owns_diagnostics st c then begin
    c.rev <- value :: c.rev;
    c.diag_len <- c.diag_len + 1
  end

let[@inline never] commit_reset_held st =
  let rec commits i =
    i >= 0
    &&
    let flags = Array.unsafe_get st.frames ((i * frame_stride) + 1) in
    if flags land frame_pin_bit <> 0 then
      commits (i - 1)
    else if flags land frame_kind_mask <> frame_barrier then
      true
    else if flags land frame_recovery_bit <> 0 then
      commits (i - 1)
    else
      flags land frame_capture_bit <> 0
  in
  let rec reach i top decided =
    if i < 0 then
      top >= st.pos && decided
    else
      let flags = Array.unsafe_get st.frames ((i * frame_stride) + 1) in
      if
        flags land frame_kind_mask = frame_barrier
        && flags land frame_recovery_bit = 0
      then
        top >= st.pos && (decided || commits i)
      else
        let decided =
          decided
          || flags land frame_pin_bit = 0
             && flags land frame_kind_mask <> frame_barrier
        in
        if flags land frame_held_bit <> 0 then
          reach (i - 1) (imax top st.frame_extras.held_far.(i).pos) decided
        else
          reach (i - 1) top decided
  in
  if reach (st.frames_top - 1) st.far.pos false then begin
    far_commit_reset st;
    let rec clear i =
      if i >= 0 then
        let flags = Array.unsafe_get st.frames ((i * frame_stride) + 1) in
        if
          flags land frame_kind_mask <> frame_barrier
          || flags land frame_recovery_bit <> 0
        then begin
          if flags land frame_held_bit <> 0 then
            st.frame_extras.held_far.(i) <- far_none;
          clear (i - 1)
        end
    in
    clear (st.frames_top - 1)
  end

let[@inline] commit () =
  let st = get_state () in
  if State.commit_nearest st then
    if st.config.diag == None then
      begin if st.far.pos >= st.pos then far_commit_reset st
      end
    else
      commit_reset_held st

let take n =
  if n < 0 then
    fail_negative_count (get_state ()) n
  else if n = 0 then
    ""
  else begin
    let st = get_state () in
    handle_take st n
  end

let take_span n =
  let st = get_state () in
  if n < 0 then
    fail_negative_count st n
  else
    handle_take_span st n

let within n p =
  let st = get_state () in
  if n < 0 then fail_negative_count st n;
  let stop =
    if n > max_int - st.pos then
      max_int
    else
      st.pos + n
  in
  match st.source with
  | None ->
      within_string st stop p
  | Some src as outer ->
      within_source st stop outer src p

let[@inline always] pause_recovery st =
  match st.config.diag with
  | None ->
      ()
  | Some c ->
      c.recovery_off <- c.recovery_off + 1

let[@inline always] resume_recovery st =
  match st.config.diag with
  | None ->
      ()
  | Some c ->
      c.recovery_off <- c.recovery_off - 1

let[@inline never] without_recovery st p =
  pause_recovery st;
  match p () with
  | v ->
      resume_recovery st;
      v
  | exception Fail ->
      resume_recovery st;
      raise_notrace Fail
  | exception exn ->
      resume_recovery st;
      raise exn

let[@inline never] replay st frame p =
  restore_rewind_frame st frame;
  State.clear_recovered st frame;
  State.pop_rewind_frame st frame;
  without_recovery st p

let ctx_delimited_bit = 2
let ctx_start_shift = 2

let open_choice st =
  let d = ref (st.ctx_top - 1) in
  let sealing = ref false in
  let i = ref (st.frames_top - 1) in
  let found = ref false in
  while (not !found) && !i >= 0 do
    while !d >= 0 && (Array.unsafe_get st.ctx !d).scope_floor > !i do
      if (Array.unsafe_get st.ctx !d).scope_flags land ctx_cut_bit <> 0 then
        sealing := true;
      decr d
    done;
    let flags = Array.unsafe_get st.frames ((!i * frame_stride) + 1) in
    if
      flags land frame_kind_mask = frame_barrier
      && flags land frame_recovery_bit = 0
    then
      sealing := false
    else if
      (not !sealing)
      && flags land (frame_kind_mask lor frame_committed_bit lor frame_step_bit)
         = frame_alternative
    then
      found := true;
    decr i
  done;
  !found

let[@inline] or_right st frame right =
  restore_rewind_frame st frame;
  State.set_frame_kind st frame frame_last_branch;
  match right () with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception Fail ->
      State.pop_rewind_frame st frame;
      raise_notrace Fail
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let[@inline never] or_replay st frame left right =
  restore_rewind_frame st frame;
  State.clear_recovered st frame;
  match without_recovery st left with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception Fail when not (State.frame_committed st frame) ->
      or_right st frame right
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let or_ left right =
  let st = get_state () in
  let frame = State.push_rewind_frame st frame_alternative in
  match left () with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception Fail ->
      if State.frame_settled st frame then
        if State.frame_committed st frame then begin
          State.pop_rewind_frame st frame;
          raise_notrace Fail
        end else
          or_replay st frame left right
      else
        or_right st frame right
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let[@inline never] far_merge st saved =
  let t = st.far in
  if t == far_none then
    st.far <- saved
  else if saved == far_none || saved.pos < t.pos then
    ()
  else if saved.pos > t.pos then
    st.far <- saved
  else begin
    if t.special <> 0 && saved.special = 0 then begin
      saved.special <- t.special;
      saved.extra <- t.extra
    end;
    if t.special = 0 && saved.special = 0 then begin
      for i = 0 to t.n - 1 do
        far_push_str saved (far_item_kind t i) (far_item_str t i)
      done;
      match far_over t with
      | Some o ->
          List.iter (fun (k, s) -> far_overflow saved k s) o.oitems;
          if far_has_metadata o then begin
            let dst = far_add_hint saved o.ohelp o.onotes in
            dst.oproposals <- merge_proposals dst.oproposals o.oproposals
          end
      | None ->
          ()
    end;
    st.far <- saved
  end

let allow_recovery st = if open_choice st then raise_notrace Fail

let mark_recovered st base =
  let extras = st.frame_extras in
  if Array.length extras.replay_far < st.frames_top then begin
    let replay_far = State.grow_far extras.replay_far st.frames_top in
    st.frame_extras <- { extras with replay_far }
  end;
  let { replay_far; held_far; _ } = st.frame_extras in
  let acc = ref base in
  for i = st.frames_top - 1 downto 0 do
    let slot = (i * frame_stride) + 1 in
    let flags = Array.unsafe_get st.frames slot in
    if flags land frame_recovered_bit = 0 then begin
      Array.unsafe_set st.frames slot (flags lor frame_recovered_bit);
      replay_far.(i) <- !acc
    end;
    if flags land frame_held_bit <> 0 then acc := far_copy held_far.(i)
  done

let look_ahead p =
  let st = get_state () in
  let frame = State.push_rewind_frame st frame_barrier in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  pause_recovery st;
  match p () with
  | v ->
      resume_recovery st;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      if st.far != saved then st.far <- saved;
      v
  | exception exn ->
      resume_recovery st;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      far_merge st saved;
      raise exn

let peek_with p =
  let st = get_state () in
  let frame = State.push_rewind_frame st frame_barrier in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  pause_recovery st;
  match p () with
  | v ->
      resume_recovery st;
      let stop = st.pos in
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      if st.far != saved then st.far <- saved;
      (v, stop)
  | exception exn ->
      resume_recovery st;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      far_merge st saved;
      raise exn

let label_not_followed_by = "something else"

let not_followed_by ?(label = label_not_followed_by) p =
  let st = get_state () in
  let start = st.pos in
  let frame = State.push_rewind_frame st frame_barrier in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  pause_recovery st;
  match p () with
  | _ ->
      resume_recovery st;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      st.far <- saved;
      fail_str_cold st start tag_label label
  | exception Fail ->
      resume_recovery st;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      st.far <- saved
  | exception exn ->
      resume_recovery st;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      far_merge st saved;
      raise exn

let advance_to target =
  let st = get_state () in
  if target < st.pos || target > st.input_len then
    invalid_arg
      "Parseff.advance_to: target is not in the input after the position";
  st.pos <- target

let[@inline never] ctx_grow st d frame =
  let old = st.ctx in
  if Array.length old = 0 then
    st.ctx <-
      [|
        frame;
        empty_scope;
        empty_scope;
        empty_scope;
        empty_scope;
        empty_scope;
        empty_scope;
        empty_scope;
      |]
  else if d < Array.length old then
    Array.unsafe_set old d frame
  else begin
    let frames = Array.make (2 * Array.length old) empty_scope in
    Array.blit old 0 frames 0 (Array.length old);
    Array.unsafe_set frames d frame;
    st.ctx <- frames
  end

let[@inline never] far_contribute f d name start delimited =
  if f.chain_pos <> f.pos then begin
    f.chain <- [];
    f.chain_pos <- f.pos
  end;
  if f.pos > start then f.chain <- (name, start, delimited) :: f.chain;
  f.fctx <- d

let[@inline always] context_exit st d name start delimited =
  let f = st.far in
  if f.fctx = d + 1 then far_contribute f d name start delimited;
  st.ctx_top <- d

let[@inline never] context_exit_cut st d =
  if (Array.unsafe_get st.ctx d).scope_flags land ctx_cut_bit <> 0 then
    ignore (State.seal_frames st ~captures:false ~floor:0)

let[@inline always] context_run st delimited start name p =
  let d = st.ctx_top in
  let flags =
    (start lsl ctx_start_shift) lor (Bool.to_int delimited * ctx_delimited_bit)
  in
  let frame =
    if d < Array.length st.ctx then
      Array.unsafe_get st.ctx d
    else
      empty_scope
  in
  if frame == empty_scope then
    ctx_grow st d
      { scope_floor = st.frames_top; scope_flags = flags; scope_name = name }
  else begin
    frame.scope_floor <- st.frames_top;
    frame.scope_flags <- flags;
    if frame.scope_name != name then frame.scope_name <- name
  end;

  st.ctx_top <- d + 1;
  match p () with
  | v ->
      context_exit st d name start delimited;
      v
  | exception Fail ->
      context_exit st d name start delimited;
      context_exit_cut st d;
      raise_notrace Fail
  | exception exn ->
      ( match exn with
      | Depth_limit_exceeded (_, _, a) | Backtrack_window_exceeded (_, a) ->
          if a.at > start then
            a.open_frames <- (name, start, delimited) :: a.open_frames
      | _ ->
          ()
      );
      context_exit st d name start delimited;
      raise exn

let[@inline never] trace_emit st f event =
  State.suspend ();
  match f event with
  | () ->
      State.resume st
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      State.resume st;
      Printexc.raise_with_backtrace exn bt

exception Cancelled

let[@inline never] context_traced st f delimited start name p =
  trace_emit st f (Trace_event.Enter { name; pos = start });
  match context_run st delimited start name p with
  | v ->
      trace_emit st f (Trace_event.Return { name; start; stop = st.pos });
      v
  | exception Fail ->
      trace_emit st f (Trace_event.Fail { name; start; pos = st.pos });
      raise_notrace Fail
  | exception Cancelled ->
      raise_notrace Cancelled
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      trace_emit st f (Trace_event.Fail { name; start; pos = st.pos });
      Printexc.raise_with_backtrace exn bt

let[@inline never] context_start st start =
  if start < 0 || start > st.pos then
    invalid_arg "Parseff.context: start is not between 0 and the position";
  start

let context ?(delimited = false) ?start name p =
  let st = get_state () in
  let start =
    match start with None -> st.pos | Some start -> context_start st start
  in
  match st.config.trace with
  | None ->
      context_run st delimited start name p
  | Some f ->
      context_traced st f delimited start name p

let cut () = cut_state (get_state ())

let rec_ p =
  let st = get_state () in
  if st.current_depth >= st.config.max_depth then
    raise
      (Depth_limit_exceeded
         (st.config.max_depth, false, { at = st.pos; open_frames = [] })
      );
  st.current_depth <- st.current_depth + 1;
  match p () with
  | v ->
      st.current_depth <- st.current_depth - 1;
      v
  | exception exn ->
      st.current_depth <- st.current_depth - 1;
      raise exn

let repeat_stop st frame =
  if State.frame_recovered st frame then State.keep_frame_diags st frame;
  restore_rewind_frame st frame;
  State.pop_rewind_frame st frame

let repeat_fail st frame =
  if State.frame_committed st frame then begin
    State.pop_rewind_frame st frame;
    raise_notrace Fail
  end;
  repeat_stop st frame

let required st p =
  let frame = State.push_rewind_frame st frame_last_branch in
  match p () with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let rec many_required st p acc n =
  if n <= 0 then
    acc
  else
    many_required st p (required st p :: acc) (n - 1)

let[@inline never] rec many_at_most st ~lead ~seen at_least at_most first p =
  let acc = ref (many_required st p [] at_least) in
  let n = ref (seen + at_least) in
  let frame = State.push_rewind_frame st frame_repeat in
  let base = frame * frame_stride in
  match
    let start = ref st.pos in
    if lead then begin
      acc := [ first () ];
      n := 1;
      start := st.pos;
      State.reset_repeat_frame st frame base !start
    end;
    let v = ref (p ()) in
    while st.pos <> !start && !n < at_most do
      acc := !v :: !acc;
      incr n;
      let pos = st.pos in
      State.reset_repeat_frame st frame base pos;
      start := pos;
      v := p ()
    done;
    !start
  with
  | start when st.pos <> start ->
      State.pop_rewind_frame st frame;
      fail_limit st ~from:start ~upto:st.pos at_most
  | _ ->
      repeat_stop st frame;
      List.rev !acc
  | exception Fail when State.frame_replayable st frame ->
      let n = !n in
      List.rev_append !acc
        (replay st frame (fun () ->
             if lead && n = 0 then
               many_at_most st ~lead ~seen:0 0 at_most first p
             else
               many_at_most st ~lead:false ~seen:n 0 at_most p p
         )
        )
  | exception Fail ->
      repeat_fail st frame;
      List.rev !acc
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let rec many_loop at_least (p : unit -> 'a) : 'a list =
  let st = get_state () in
  let acc = ref (many_required st p [] at_least) in
  let frame = State.push_rewind_frame st frame_repeat in
  let base = frame * frame_stride in
  match
    let start = ref st.pos in
    let v = ref (p ()) in
    while st.pos <> !start do
      acc := !v :: !acc;
      let pos = st.pos in
      State.reset_repeat_frame st frame base pos;
      start := pos;
      v := p ()
    done
  with
  | () ->
      repeat_stop st frame;
      List.rev !acc
  | exception Fail when State.frame_replayable st frame ->
      List.rev_append !acc (replay st frame (fun () -> many_loop 0 p))
  | exception Fail ->
      repeat_fail st frame;
      List.rev !acc
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let[@inline] many ?(at_least = 0) ?at_most (p : unit -> 'a) : 'a list =
  if at_least < 0 then invalid_at_least "Parseff.many";
  match at_most with
  | None ->
      many_loop at_least p
  | Some at_most ->
      check_at_most "Parseff.many" at_least at_most;
      many_at_most (get_state ()) ~lead:false ~seen:0 at_least at_most p p

let[@inline never] sep_by_at_most st at_least at_most p sep =
  check_at_most "Parseff.sep_by" at_least at_most;
  let sep_then_p () =
    let _ = sep () in
    p ()
  in
  if at_most = 0 then
    many_at_most st ~lead:false ~seen:0 0 0 p p
  else if at_least = 0 then
    many_at_most st ~lead:true ~seen:0 0 at_most p sep_then_p
  else
    let first = required st p in
    first
    :: many_at_most st ~lead:false ~seen:1 (at_least - 1) at_most sep_then_p
         sep_then_p

let rec sep_by ?(at_least = 0) ?at_most (p : unit -> 'a) (sep : unit -> 'b) :
    'a list =
  if at_least < 0 then invalid_at_least "Parseff.sep_by";
  let st = get_state () in
  match at_most with
  | Some at_most ->
      sep_by_at_most st at_least at_most p sep
  | None when at_least = 0 -> (
      let acc = ref [] in
      let frame = State.push_rewind_frame st frame_repeat in
      let base = frame * frame_stride in
      match
        acc := [ p () ];
        let start = ref st.pos in
        State.reset_repeat_frame st frame base !start;
        let _ = sep () in
        let v = ref (p ()) in
        while st.pos <> !start do
          acc := !v :: !acc;
          let pos = st.pos in
          State.reset_repeat_frame st frame base pos;
          start := pos;
          let _ = sep () in
          v := p ()
        done
      with
      | () ->
          repeat_stop st frame;
          List.rev !acc
      | exception Fail when State.frame_replayable st frame ->
          begin match !acc with
          | [] ->
              replay st frame (fun () -> sep_by p sep)
          | acc ->
              List.rev_append acc
                (replay st frame (fun () ->
                     many (fun () ->
                         let _ = sep () in
                         p ()
                     )
                 )
                )
          end
      | exception Fail ->
          repeat_fail st frame;
          List.rev !acc
      | exception exn ->
          State.pop_rewind_frame st frame;
          raise exn
    )
  | None ->
      let first = required st p in
      let sep_then_p () =
        let _ = sep () in
        p ()
      in
      let rest = many ~at_least:(at_least - 1) sep_then_p in
      first :: rest

let between (open_ : unit -> 'a) (close_ : unit -> 'b) (p : unit -> 'c) : 'c =
  let _ = open_ () in
  let value = p () in
  let _ = close_ () in
  value

let end_by ?(at_least = 0) ?at_most (p : unit -> 'a) (sep : unit -> 'b) :
    'a list =
  if at_least < 0 then invalid_at_least "Parseff.end_by";
  let p_then_sep () =
    let value = p () in
    let _ = sep () in
    value
  in
  match at_most with
  | None ->
      many ~at_least p_then_sep
  | Some at_most ->
      check_at_most "Parseff.end_by" at_least at_most;
      many_at_most (get_state ()) ~lead:false ~seen:0 at_least at_most
        p_then_sep p_then_sep

let check_sealable st name =
  if State.always_rewinding_frame_open st then
    invalid_arg
      ("Parseff." ^ name
     ^ ": called inside look_ahead, peek_with, an operator lookup of \
        precedence, capture without ~release:true, require that can recover, \
        or recover or list without ~release:true that can recover, which can \
        rewind before a value that it gives out"
      )

let give st f v =
  State.seal_output st;
  trace_emit st f v

let rec iter_elements st ~at_least ~progress_first first next f =
  for _ = 1 to at_least do
    give st f (required st first)
  done;
  let frame = State.push_rewind_frame st frame_repeat in
  let base = frame * frame_stride in
  let given = ref false in
  match
    let start =
      ref
        ( if progress_first then
            st.pos
          else
            -1
        )
    in
    let v = ref (first ()) in
    while st.pos <> !start do
      give st f !v;
      given := true;
      let pos = st.pos in
      State.reset_repeat_frame st frame base pos;
      start := pos;
      v := next ()
    done
  with
  | () ->
      repeat_stop st frame
  | exception Fail when State.frame_replayable st frame ->
      replay st frame (fun () ->
          if !given then
            iter_elements st ~at_least:0 ~progress_first:true next next f
          else
            iter_elements st ~at_least:0 ~progress_first first next f
      )
  | exception Fail ->
      repeat_fail st frame
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

module Iter = struct
  let many ?(at_least = 0) (p : unit -> 'a) (f : 'a -> unit) =
    if at_least < 0 then invalid_at_least "Parseff.Iter.many";
    let st = get_state () in
    check_sealable st "Iter.many";
    iter_elements st ~at_least ~progress_first:true p p f

  let sep_by ?(at_least = 0) (p : unit -> 'a) (sep : unit -> 'b) (f : 'a -> unit)
      =
    if at_least < 0 then invalid_at_least "Parseff.Iter.sep_by";
    let st = get_state () in
    check_sealable st "Iter.sep_by";
    let next () =
      let _ = sep () in
      p ()
    in
    if at_least = 0 then
      iter_elements st ~at_least:0 ~progress_first:false p next f
    else begin
      give st f (required st p);
      iter_elements st ~at_least:(at_least - 1) ~progress_first:true next next f
    end

  let iter_input st limit scan f =
    let left = ref limit in
    let more = ref true in
    while !more && !left > 0 && have st 1 do
      let p = st.pos in
      let stop = p + imin !left (st.input_len - p) in
      let stop_at = scan p stop in
      let n = stop_at - p in
      if n > 0 then begin
        st.pos <- stop_at;
        left := !left - n;
        give st f
          { buf = Bytes.unsafe_to_string st.input; off = p - st.base; len = n }
      end;
      if stop_at < stop then more := false
    done;
    !left

  let take n (f : span -> unit) =
    let st = get_state () in
    check_sealable st "Iter.take";
    if n < 0 then
      fail_negative_count st n
    else if n > 0 then begin
      let left = iter_input st n (fun _ stop -> stop) f in
      if left > 0 then fail_bytes st left
    end

  (* Scans at most [limit] bytes past [first]. When the limit is reached with
     a byte left to read, that byte decides between stopping and failing. *)
  let scan (type a) ~name ~short at_most (kind : a byte_scan) (matcher : a)
      (f : span -> unit) =
    let limit =
      match at_most with
      | None ->
          max_int
      | Some n ->
          check_at_most name 0 n;
          n
    in
    let st = get_state () in
    check_sealable st short;
    let first = st.pos in
    let more = ref true in
    while !more && have st 1 do
      let base = st.base in
      let input = st.input in
      let start = st.pos - base in
      let stop = st.input_len - base in
      let left = limit - (st.pos - first) in
      let lim =
        if left < stop - start then
          start + left
        else
          stop
      in
      let i = scan_input kind matcher input start lim in
      let n = i - start in
      if n > 0 then begin
        st.pos <- i + base;
        give st f { buf = Bytes.unsafe_to_string input; off = start; len = n }
      end;
      if i < lim then
        more := false
      else if i < stop then begin
        let c = Bytes.unsafe_get input i in
        let matches =
          match kind with
          | Predicate ->
              matcher c
          | Table ->
              Charset.mem matcher c
        in
        if matches then fail_limit st ~from:first ~upto:(i + base + 1) limit;
        more := false
      end
    done

  let take_while ?at_most pred f =
    scan ~name:"Parseff.Iter.take_while" ~short:"Iter.take_while" at_most
      Predicate pred f

  let take_while_in ?at_most set f =
    scan ~name:"Parseff.Iter.take_while_in" ~short:"Iter.take_while_in" at_most
      Table set f
end

let[@inline never] fold_left_replay st frame again p op first =
  replay st frame (fun () -> again st p op first)

let[@inline always] fold_left_from st (p : unit -> 'a)
    (op : unit -> 'a -> 'a -> 'a) first again : 'a =
  let acc = ref first in
  let frame = State.push_rewind_frame st frame_repeat in
  let base = frame * frame_stride in
  let top = frame + 1 in
  match
    let start = ref st.pos in
    let f = ref (op ()) in
    let rhs = ref (p ()) in
    while st.pos <> !start do
      st.frames_top <- frame;
      State.touch_frame st frame;
      acc := !f !acc !rhs;
      st.frames_top <- top;
      let pos = st.pos in
      State.reset_repeat_frame st frame base pos;
      start := pos;
      f := op ();
      rhs := p ()
    done
  with
  | () ->
      repeat_stop st frame;
      !acc
  | exception Fail when st.frames_top = frame + 1 ->
      if State.frame_replayable st frame then
        fold_left_replay st frame again p op !acc
      else begin
        repeat_fail st frame;
        !acc
      end
  | exception exn ->
      if st.frames_top > frame then State.pop_rewind_frame st frame;
      raise exn

let rec fold_left_again st p op first =
  fold_left_from st p op first fold_left_again

let fold_left_one_or_more (p : unit -> 'a) (op : unit -> 'a -> 'a -> 'a) () : 'a
    =
  let st = get_state () in
  fold_left_from st p op (p ()) fold_left_again

let[@inline never] no_first_element st frame otherwise =
  if State.frame_committed st frame then begin
    State.pop_rewind_frame st frame;
    raise_notrace Fail
  end;
  restore_rewind_frame st frame;
  State.pop_rewind_frame st frame;
  otherwise

let rec fold_left_or (p : unit -> 'a) (op : unit -> 'a -> 'a -> 'a) otherwise :
    'a =
  let st = get_state () in
  let frame = State.push_rewind_frame st frame_alternative in
  match p () with
  | first ->
      State.pop_rewind_frame st frame;
      fold_left_from st p op first fold_left_again
  | exception Fail when State.frame_replayable st frame ->
      replay st frame (fun () -> fold_left_or p op otherwise)
  | exception Fail ->
      no_first_element st frame otherwise
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let fold_left ?otherwise (p : unit -> 'a) (op : unit -> 'a -> 'a -> 'a) : 'a =
  match otherwise with
  | None ->
      fold_left_one_or_more p op ()
  | Some d ->
      fold_left_or p op d

let fold_right_limit =
  match (Gc.get ()).stack_limit with n when n > 0 -> n / 32 | _ -> max_int

exception Fold_right_later_step

let rec fold_right_from st (p : unit -> 'a) (op : unit -> 'a -> 'a -> 'a) first
    : 'a =
  let frame = State.push_rewind_frame st frame_step in
  if frame >= fold_right_limit then begin
    State.pop_rewind_frame st frame;
    raise
      (Depth_limit_exceeded
         (fold_right_limit, true, { at = st.pos; open_frames = [] })
      )
  end;
  match
    let start = st.pos in
    let f = op () in
    let rhs = p () in
    if st.pos = start then begin
      restore_rewind_frame st frame;
      first
    end else
      let rest =
        try fold_right_from st p op rhs
        with Fail -> raise_notrace Fold_right_later_step
      in
      f first rest
  with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception Fail when State.frame_replayable st frame ->
      replay st frame (fun () -> fold_right_from st p op first)
  | exception Fail ->
      if State.frame_committed st frame then begin
        State.pop_rewind_frame st frame;
        raise_notrace Fail
      end;
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      first
  | exception Fold_right_later_step ->
      State.pop_rewind_frame st frame;
      raise_notrace Fail
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let fold_right_one_or_more p op () =
  let first = p () in
  fold_right_from (get_state ()) p op first

let rec fold_right_or (p : unit -> 'a) (op : unit -> 'a -> 'a -> 'a) otherwise :
    'a =
  let st = get_state () in
  let frame = State.push_rewind_frame st frame_alternative in
  match p () with
  | first ->
      State.pop_rewind_frame st frame;
      fold_right_from st p op first
  | exception Fail when State.frame_replayable st frame ->
      replay st frame (fun () -> fold_right_or p op otherwise)
  | exception Fail ->
      no_first_element st frame otherwise
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let fold_right ?otherwise (p : unit -> 'a) (op : unit -> 'a -> 'a -> 'a) : 'a =
  match otherwise with
  | None ->
      fold_right_one_or_more p op ()
  | Some d ->
      fold_right_or p op d

type ('a, 'k) operator =
  | Infix_left of (unit -> 'a -> 'a -> 'a)
  | Infix_right of (unit -> 'a -> 'a -> 'a)
  | Prefix of (unit -> 'a -> 'a)
  | Postfix of (unit -> 'a -> 'a)
  | Token of string * ('a, 'k) operator

let after token op () =
  literal token;
  op ()

let infix_left ?token op =
  match token with
  | None ->
      Infix_left op
  | Some s ->
      Token (s, Infix_left (after s op))

let infix_right ?token op =
  match token with
  | None ->
      Infix_right op
  | Some s ->
      Token (s, Infix_right (after s op))

let prefix ?token op =
  match token with None -> Prefix op | Some s -> Token (s, Prefix (after s op))

let postfix ?token op =
  match token with
  | None ->
      Postfix op
  | Some s ->
      Token (s, Postfix (after s op))

let[@inline] token_absent st token =
  String.length token > 0
  && ((not (have st 1)) || char_at st st.pos <> String.unsafe_get token 0)
  && begin
    record_str st st.pos tag_literal token;
    true
  end

exception Prec_build

type 'a prec_node =
  | Prec_base of { min : int; value : 'a }
  | Prec_node of {
      min : int;
      value : 'a;
      build : 'a -> 'a -> 'a;
      below : 'a prec_node;
    }

let[@inline] prec_min = function Prec_base b -> b.min | Prec_node n -> n.min

let[@inline] prec_value = function
  | Prec_base b ->
      b.value
  | Prec_node n ->
      n.value

let[@inline] prec_with top value =
  match top with
  | Prec_base b ->
      Prec_base { min = b.min; value }
  | Prec_node n ->
      Prec_node { min = n.min; value; build = n.build; below = n.below }

let rec prec_fold_into node value =
  match node with
  | Prec_base _ ->
      value
  | Prec_node n ->
      prec_fold_into n.below (n.build (prec_value n.below) value)

let prec_fold = function
  | Prec_base b ->
      b.value
  | Prec_node n ->
      prec_fold_into n.below (n.build (prec_value n.below) n.value)

let rec prec_reduce_into node value prec =
  match node with
  | Prec_node n when prec < n.min ->
      prec_reduce_into n.below (n.build (prec_value n.below) value) prec
  | _ ->
      prec_with node value

let prec_reduce top prec =
  match top with
  | Prec_node n when prec < n.min ->
      prec_reduce_into n.below (n.build (prec_value n.below) n.value) prec
  | _ ->
      top

let prec_shift st operand start top min build =
  let value = operand () in
  if st.pos = start then
    top
  else
    Prec_node { min; value; build; below = top }

let prec_tightest st operand start top build =
  let value = operand () in
  if st.pos = start then
    top
  else
    match build (prec_value top) value with
    | v ->
        prec_with top v
    | exception Fail ->
        raise_notrace Prec_build

let prec_postfix st start top build =
  if st.pos = start then
    top
  else
    match build (prec_value top) with
    | v ->
        prec_with top v
    | exception Fail ->
        raise_notrace Prec_build

let rec prec_accept st operand start top prec = function
  | Infix_left f ->
      if prec = max_int then
        prec_tightest st operand start top (f ())
      else
        prec_shift st operand start top (prec + 1) (f ())
  | Infix_right f ->
      prec_shift st operand start top prec (f ())
  | Postfix f ->
      prec_postfix st start top (f ())
  | Prefix _ ->
      top
  | Token (_, op) ->
      prec_accept st operand start top prec op

let prec_lower st frame start top prec =
  let again =
    State.diag_len st <> State.frame_diag_len st frame
    || State.trail_depth st <> State.frame_trail_depth st frame
  in
  let after = st.pos in
  if again then
    restore_rewind_frame st frame
  else
    st.pos <- start;
  match prec_reduce top prec with
  | top ->
      if again then
        State.pop_rewind_frame st frame
      else begin
        State.reset_repeat_frame st frame (frame * frame_stride) start;
        st.pos <- after
      end;
      top
  | exception Fail ->
      State.pop_rewind_frame st frame;
      raise_notrace Prec_build
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let[@inline] prec_base_stop st frame start value =
  if
    State.diag_len st = State.frame_diag_len st frame
    && State.trail_depth st = State.frame_trail_depth st frame
  then
    st.pos <- start
  else
    restore_rewind_frame st frame;
  State.pop_rewind_frame st frame;
  value

let prec_stop st frame top =
  match top with
  | Prec_base b ->
      prec_base_stop st frame (State.frame_pos st frame) b.value
  | Prec_node _ -> (
      restore_rewind_frame st frame;
      match prec_fold top with
      | value ->
          State.pop_rewind_frame st frame;
          value
      | exception Fail ->
          State.pop_rewind_frame st frame;
          raise_notrace Prec_build
      | exception exn ->
          State.pop_rewind_frame st frame;
          raise exn
    )

let prec_fail st frame top =
  if State.frame_committed st frame then begin
    State.pop_rewind_frame st frame;
    raise_notrace Fail
  end;
  prec_stop st frame top

let prec_lookup st operator = without_recovery st operator

let rec prec_loop st operand operator top =
  prec_look st operand operator (State.push_rewind_frame st frame_barrier) top

and prec_look st operand operator frame top =
  let start = st.pos in
  match prec_lookup st operator with
  | None ->
      prec_stop st frame top
  | Some (prec, op) ->
      if prec >= prec_min top then begin
        State.set_frame_kind st frame frame_repeat;
        prec_try st operand operator frame start top prec op
      end else
        prec_below st operand operator frame start top prec op
  | exception Fail ->
      prec_fail st frame top
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

and prec_below st operand operator frame start top prec op =
  match top with
  | Prec_base _ ->
      prec_stop st frame top
  | Prec_node _ ->
      let top = prec_lower st frame start top prec in
      if st.frames_top = frame then
        prec_loop st operand operator top
      else if prec >= prec_min top then
        prec_try st operand operator frame start top prec op
      else
        prec_stop st frame top

and prec_try st operand operator frame start top prec op =
  match prec_accept st operand start top prec op with
  | next ->
      if next == top then
        prec_stop st frame top
      else begin
        State.reset_frame st frame frame_barrier;
        prec_look st operand operator frame next
      end
  | exception Fail when State.frame_replayable st frame ->
      replay st frame (fun () -> prec_loop st operand operator top)
  | exception Fail ->
      prec_fail st frame top
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let prec_run st min operand operator =
  let value = operand () in
  let frame = State.push_rewind_frame st frame_barrier in
  let start = st.pos in
  match prec_lookup st operator with
  | None ->
      prec_base_stop st frame start value
  | Some (prec, op) ->
      let top = Prec_base { min; value } in
      if prec >= min then begin
        State.set_frame_kind st frame frame_repeat;
        prec_try st operand operator frame start top prec op
      end else
        prec_below st operand operator frame start top prec op
  | exception Fail ->
      prec_fail st frame (Prec_base { min; value })
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let precedence ?(min = min_int) ~operator operand =
  match prec_run (get_state ()) min operand operator with
  | v ->
      v
  | exception Prec_build ->
      raise_notrace Fail

let expr_no_build _ = raise_notrace Fail

type ('a, 'k) expr_table = {
  levels : ('a, 'k) operator list list;
  mutable found : int;
  mutable binary : 'a -> 'a -> 'a;
  mutable unary : 'a -> 'a;
}

type ('a, 'k) expr_node =
  | Expr_base of { min : int }
  | Expr_node of {
      min : int;
      lhs : 'a;
      build : 'a -> 'a -> 'a;
      ops : ('a, 'k) operator list;
      hi : int;
      below : ('a, 'k) expr_node;
    }

let expr_root = Expr_base { min = min_int }

let[@inline] expr_min = function Expr_base b -> b.min | Expr_node n -> n.min

let rec expr_scan st t frame start level hi = function
  | ops :: rest when level < hi ->
      expr_scan_ops st t frame start level hi rest ops
  | _ ->
      []

and expr_scan_ops st t frame start level hi rest = function
  | [] ->
      expr_scan st t frame start (level + 1) hi rest
  | op :: ops as all -> (
      match op with
      | Infix_left f | Infix_right f -> (
          match f () with
          | build ->
              t.found <- level;
              if t.binary != build then t.binary <- build;
              all
          | exception Fail ->
              expr_skip st t frame start level hi rest ops all
        )
      | Postfix f -> (
          match f () with
          | build ->
              t.found <- level;
              if t.unary != build then t.unary <- build;
              all
          | exception Fail ->
              expr_skip st t frame start level hi rest ops all
        )
      | Prefix _ | Token (_, Prefix _) ->
          expr_scan_ops st t frame start level hi rest ops
      | Token (token, op) ->
          if token_absent st token then
            expr_scan_ops st t frame start level hi rest ops
          else
            expr_scan_ops st t frame start level hi rest (op :: ops)
    )

and expr_rescan st t frame start level hi rest ops =
  restore_rewind_frame st frame;
  State.clear_recovered st frame;
  without_recovery st (fun () ->
      expr_scan_ops st t frame start level hi rest ops
  )

and expr_skip st t frame start level hi rest ops all =
  if State.frame_settled st frame then begin
    if State.frame_committed st frame then raise_notrace Fail;
    expr_rescan st t frame start level hi rest all
  end else begin
    if
      State.diag_len st = State.frame_diag_len st frame
      && State.trail_depth st = State.frame_trail_depth st frame
    then
      st.pos <- start
    else
      restore_rewind_frame st frame;
    expr_scan_ops st t frame start level hi rest ops
  end

let rec expr_drop n levels =
  if n <= 0 then
    levels
  else
    match levels with [] -> [] | _ :: rest -> expr_drop (n - 1) rest

let expr_unwind st base =
  while st.frames_top > base do
    State.pop_rewind_frame st (st.frames_top - 1)
  done

let expr_stop_at st = function
  | Expr_node { ops = Infix_right _ :: _; _ } ->
      State.frame_pos st (st.frames_top - 2) = st.pos
  | _ ->
      false

let rec expr_look st operand t base top value =
  expr_band st operand t base top value (imax 0 (expr_min top)) max_int

and expr_band st operand t base top value low hi =
  let frame = st.frames_top - 1 in
  match expr_scan st t frame st.pos low hi (expr_drop low t.levels) with
  | ops ->
      expr_step st operand t base top value hi ops
  | exception Fail ->
      expr_escape st operand t base top
  | exception exn ->
      expr_unwind st base;
      raise exn

and expr_escape st operand t base top =
  match top with
  | Expr_node n ->
      State.pop_rewind_frame st (st.frames_top - 1);
      let frame = st.frames_top - 1 in
      if State.frame_committed st frame then
        expr_escape st operand t base n.below
      else if State.frame_recovered st frame then
        expr_rerun st operand t base n.below n.lhs n.hi
      else begin
        restore_rewind_frame st frame;
        match n.ops with
        | Infix_right _ :: next ->
            expr_retry st operand t base n.below n.lhs n.hi n.min next
        | _ :: next ->
            expr_retry st operand t base n.below n.lhs n.hi (n.min - 1) next
        | [] ->
            assert false
      end
  | Expr_base _ ->
      expr_unwind st base;
      raise_notrace Fail

and expr_step st operand t base top value hi ops =
  let frame = st.frames_top - 1 in
  let start = State.frame_pos st frame in
  match ops with
  | [] ->
      expr_end st operand t base top value
  | Postfix _ :: _ ->
      if st.pos = start then begin
        restore_rewind_frame st frame;
        expr_end st operand t base top value
      end else
        begin match t.unary value with
        | value ->
            expr_moved st operand t base top value
        | exception Fail ->
            expr_unwind st base;
            raise_notrace Prec_build
        | exception exn ->
            expr_unwind st base;
            raise exn
        end
  | ((Infix_left _ | Infix_right _) as op) :: next -> (
      let level = t.found in
      let right = match op with Infix_right _ -> true | _ -> false in
      if right && st.pos = start && expr_stop_at st top then begin
        restore_rewind_frame st frame;
        expr_end st operand t base top value
      end else
        let build = t.binary in
        match operand () with
        | rhs ->
            let node =
              Expr_node
                {
                  min =
                    ( if right then
                        level
                      else
                        level + 1
                    );
                  lhs = value;
                  build;
                  ops;
                  hi;
                  below = top;
                }
            in
            ignore (State.push_rewind_frame st frame_repeat);
            expr_look st operand t base node rhs
        | exception Fail ->
            if State.frame_settled st frame then
              if State.frame_committed st frame then
                expr_escape st operand t base top
              else
                expr_rerun st operand t base top value hi
            else begin
              restore_rewind_frame st frame;
              expr_retry st operand t base top value hi level next
            end
        | exception exn ->
            expr_unwind st base;
            raise exn
    )
  | (Prefix _ | Token _) :: _ ->
      expr_end st operand t base top value

and expr_rerun st operand t base top value hi =
  restore_rewind_frame st (st.frames_top - 1);
  State.clear_recovered st (st.frames_top - 1);
  without_recovery st (fun () ->
      expr_band st operand t base top value (imax 0 (expr_min top)) hi
  )

and expr_moved st operand t base top value =
  State.reset_frame st (st.frames_top - 1) frame_repeat;
  expr_look st operand t base top value

and expr_retry st operand t base top value hi level next =
  let frame = st.frames_top - 1 in
  match
    match expr_drop level t.levels with
    | _ :: rest ->
        expr_scan_ops st t frame st.pos level hi rest next
    | [] ->
        []
  with
  | ops ->
      expr_step st operand t base top value hi ops
  | exception Fail ->
      expr_escape st operand t base top
  | exception exn ->
      expr_unwind st base;
      raise exn

and expr_end st operand t base top value =
  match top with
  | Expr_node n ->
      let frame = st.frames_top - 1 in
      if State.frame_pos st (frame - 1) = st.pos then begin
        restore_rewind_frame st frame;
        State.pop_rewind_frame st frame;
        restore_rewind_frame st (st.frames_top - 1);
        expr_end st operand t base n.below n.lhs
      end else
        expr_reduce st operand t base top value
  | Expr_base _ ->
      let frame = st.frames_top - 1 in
      prec_base_stop st frame (State.frame_pos st frame) value

and expr_reduce st operand t base top value =
  match top with
  | Expr_base _ ->
      expr_end st operand t base top value
  | Expr_node n -> (
      match n.build n.lhs value with
      | value ->
          State.pop_rewind_frame st (st.frames_top - 1);
          State.reset_frame st (st.frames_top - 1) frame_repeat;
          expr_band st operand t base n.below value
            (imax 0 (expr_min n.below))
            n.min
      | exception Fail ->
          expr_unwind st base;
          raise_notrace Prec_build
      | exception exn ->
          expr_unwind st base;
          raise exn
    )

let expr_run st min operand t =
  let value = operand () in
  let base = State.push_rewind_frame st frame_repeat in
  let low = imax 0 min in
  match expr_scan st t base st.pos low max_int (expr_drop low t.levels) with
  | [] ->
      prec_base_stop st base (State.frame_pos st base) value
  | ops ->
      expr_step st operand t base
        ( if min = min_int then
            expr_root
          else
            Expr_base { min }
        )
        value max_int ops
  | exception exn ->
      expr_unwind st base;
      raise exn

let rec expr_has_prefix_op = function
  | [] ->
      false
  | (Prefix _ | Token (_, Prefix _)) :: _ ->
      true
  | _ :: ops ->
      expr_has_prefix_op ops

let rec expr_has_prefix = function
  | [] ->
      false
  | ops :: rest ->
      expr_has_prefix_op ops || expr_has_prefix rest

let rec expr_operand st t operand () =
  let frame = State.push_rewind_frame st frame_alternative in
  match expr_prefix st t operand frame st.pos 0 t.levels with
  | build, value -> (
      State.pop_rewind_frame st frame;
      match build value with
      | v ->
          v
      | exception Fail ->
          raise_notrace Prec_build
    )
  | exception Fail when State.frame_replayable st frame ->
      replay st frame (expr_operand st t operand)
  | exception Fail ->
      State.pop_rewind_frame st frame;
      if State.frame_committed st frame then raise_notrace Fail;
      restore_rewind_frame st frame;
      operand ()
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

and expr_prefix st t operand frame start level = function
  | [] ->
      raise_notrace Fail
  | ops :: rest ->
      expr_prefix_ops st t operand frame start level rest ops

and expr_prefix_ops st t operand frame start level rest = function
  | [] ->
      expr_prefix st t operand frame start (level + 1) rest
  | Prefix f :: ops as all -> (
      match
        let build = f () in
        if st.pos = start then begin
          State.set_frame_kind st frame frame_choice;
          raise_notrace Fail
        end;
        ( build,
          rec_ (fun () -> expr_run st (level + 1) (expr_operand st t operand) t)
        )
      with
      | r ->
          r
      | exception Fail when State.frame_replayable st frame ->
          restore_rewind_frame st frame;
          State.clear_recovered st frame;
          without_recovery st (fun () ->
              expr_prefix_ops st t operand frame start level rest all
          )
      | exception Fail ->
          if State.frame_committed st frame then raise_notrace Fail;
          restore_rewind_frame st frame;
          expr_prefix_ops st t operand frame start level rest ops
    )
  | Token (token, (Prefix _ as op)) :: ops when not (token_absent st token) ->
      expr_prefix_ops st t operand frame start level rest (op :: ops)
  | _ :: ops ->
      expr_prefix_ops st t operand frame start level rest ops

let expression ~operand table =
  let st = get_state () in
  let t =
    { levels = table; found = 0; binary = expr_no_build; unary = expr_no_build }
  in
  let operand =
    if expr_has_prefix table then
      expr_operand st t operand
    else
      operand
  in
  match expr_run st min_int operand t with
  | v ->
      v
  | exception Prec_build ->
      raise_notrace Fail

let rec optional (p : unit -> 'a) : 'a option =
  let st = get_state () in
  let frame = State.push_rewind_frame st frame_alternative in
  match p () with
  | v ->
      State.pop_rewind_frame st frame;
      Some v
  | exception Fail ->
      if State.frame_settled st frame then
        if State.frame_committed st frame then begin
          State.pop_rewind_frame st frame;
          raise_notrace Fail
        end else
          replay st frame (fun () -> optional p)
      else begin
        restore_rewind_frame st frame;
        State.pop_rewind_frame st frame;
        None
      end
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let[@tail_mod_cons] rec count_loop p n =
  if n >= 2 then
    let a = p () in
    let b = p () in
    a :: b :: count_loop p (n - 2)
  else if n = 1 then
    [ p () ]
  else
    []

let count n (p : unit -> 'a) : 'a list =
  if n < 0 then invalid_arg "Parseff.count: n must be at least 0";
  count_loop p n

let expect label p =
  let st = get_state () in
  let start = st.pos in
  let f0 = st.far in
  let n0 =
    if f0.pos = start then
      f0.n
    else
      0
  in
  let o0 =
    if n0 = far_total_capacity then
      far_over_len f0
    else
      0
  in
  let p0 =
    if n0 = far_total_capacity then
      far_over_pushes f0
    else
      0
  in
  match p () with
  | v ->
      v
  | exception Fail ->
      let f = st.far in
      if f.pos = start then
        begin if f != f0 then
          far_relabel f 0 0 label
        else if f.n > n0 || (n0 = far_total_capacity && far_over_pushes f > p0)
        then
          far_relabel f n0 o0 label
        end;
      raise_notrace Fail

let one_of_last st frame p =
  match p () with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception Fail ->
      State.pop_rewind_frame st frame;
      raise_notrace Fail
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let rec one_of_loop st frame p rest =
  match p () with
  | v ->
      State.pop_rewind_frame st frame;
      v
  | exception Fail when State.frame_settled st frame ->
      if State.frame_committed st frame then begin
        State.pop_rewind_frame st frame;
        raise_notrace Fail
      end;
      restore_rewind_frame st frame;
      State.clear_recovered st frame;
      one_of_loop st frame (fun () -> without_recovery st p) rest
  | exception Fail -> (
      restore_rewind_frame st frame;
      match rest with
      | [ q ] ->
          State.set_frame_kind st frame frame_last_branch;
          one_of_last st frame q
      | q :: rest ->
          one_of_loop st frame q rest
      | [] ->
          State.pop_rewind_frame st frame;
          raise_notrace Fail
    )
  | exception exn ->
      State.pop_rewind_frame st frame;
      raise exn

let one_of parsers =
  match parsers with
  | [] ->
      let st = get_state () in
      fail_str st st.pos none_kind ""
  | [ p ] ->
      p ()
  | p :: rest ->
      let st = get_state () in
      let frame = State.push_rewind_frame st frame_alternative in
      one_of_loop st frame p rest

let one_of_labeled labeled_parsers =
  one_of (List.map (fun (label, p) () -> expect label p) labeled_parsers)

let[@inline always] is_digit_char c = c >= '0' && c <= '9'
let label_digit = "digit"

let[@inline] digit () =
  let st = get_state () in
  let c =
    if st.pos < st.input_len then
      let c = char_at st st.pos in
      if is_digit_char c then begin
        st.pos <- st.pos + 1;
        c
      end else
        fail_str st st.pos tag_label label_digit
    else
      satisfy_slow st is_digit_char label_digit
  in
  c

let[@inline always] byte_at st ~keep_from p =
  if p < st.input_len || fill st ~keep_from (p + 1) then
    Char.code (char_at st p)
  else
    -1

let[@inline always] decimal_value b =
  if b >= 0x30 && b <= 0x39 then
    b - 0x30
  else
    -1

let label_integer = "integer"
let label_digit = "digit"
let label_int_range = "integer in int range"
let min_int_div_10 = min_int / 10
let min_int_last = -(min_int mod 10)

let[@inline never] handle_integer st =
  let start = st.pos in
  let negative = byte_at st ~keep_from:start start = Char.code '-' in
  let first =
    if negative then
      start + 1
    else
      start
  in
  let p = ref first in
  let acc = ref 0 in
  let d = ref (decimal_value (byte_at st ~keep_from:start first)) in
  if !d < 0 then
    if negative then
      fail_str st first tag_label label_digit
    else
      fail_str st start tag_label label_integer;
  while !d >= 0 do
    if !acc < min_int_div_10 || (!acc = min_int_div_10 && !d > min_int_last)
    then
      fail_str st start tag_label label_int_range;
    acc := (!acc * 10) - !d;
    incr p;
    d := decimal_value (byte_at st ~keep_from:start !p)
  done;
  if negative then begin
    st.pos <- !p;
    !acc
  end else if !acc = min_int then
    fail_str st start tag_label label_int_range
  else begin
    st.pos <- !p;
    - !acc
  end

let integer () =
  let st = get_state () in
  handle_integer st

let label_number = "number"
let label_float_range = "number in float range"

let rec scan_digits st ~keep_from p =
  let input = st.input and base = st.base in
  let limit = st.input_len - base in
  let i = ref (p - base) in
  while
    !i < limit
    && (Char.code (Bytes.unsafe_get input !i) - Char.code '0') land 0xff < 10
  do
    incr i
  done;
  let p = base + !i in
  if !i = limit && fill st ~keep_from (p + 1) then
    scan_digits st ~keep_from p
  else
    p

(* A 15-digit significand and powers through 10^22 are exact in binary64
   (5^22 fits in 53 bits). Scale once to avoid double rounding. *)
let powers_of_ten =
  let powers = Array.make 23 1. in
  for i = 1 to Array.length powers - 1 do
    powers.(i) <- powers.(i - 1) *. 10.
  done;
  powers

let exact_digits =
  if Sys.int_size >= 54 then
    15
  else
    9

let[@inline always] decimal_digits st initial first stop =
  let value = ref initial in
  for i = first to stop - 1 do
    value := (!value * 10) + Char.code (char_at st i) - Char.code '0'
  done;
  !value

let[@inline never] convert_long_number st start stop =
  let x = float_of_string (slice st start (stop - start)) in
  if Float.abs x = Float.infinity then
    fail_str st start tag_label label_float_range;
  st.pos <- stop;
  x

let[@inline always] scale_decimal power f =
  if power = 0 then
    f
  else if power < 0 then
    f /. powers_of_ten.(-power)
  else
    f *. powers_of_ten.(power)

(* Keep scaled values on libc where extended precision could round twice. *)
let[@inline never] convert_decimal st start first whole mantissa stop exponent =
  let fraction = mantissa - whole - Bool.to_int (mantissa > whole) in
  let power = exponent - fraction in
  if
    whole - first + fraction > exact_digits
    || (Sys.word_size <> 64 && stop <> whole)
    || abs power >= Array.length powers_of_ten
  then
    convert_long_number st start stop
  else begin
    let value = decimal_digits st 0 first whole in
    let value = decimal_digits st value (whole + 1) mantissa in
    st.pos <- stop;
    let f = float_of_int value in
    if start = first then
      scale_decimal power f
    else
      scale_decimal power (-.f)
  end

let[@inline never] convert_exponent st start first whole stop =
  let keep_from = start in
  let b = byte_at st ~keep_from (stop + 1) in
  let d =
    if b = Char.code '+' || b = Char.code '-' then
      stop + 2
    else
      stop + 1
  in
  let digit = decimal_value (byte_at st ~keep_from d) in
  if digit < 0 then
    convert_decimal st start first whole stop stop 0
  else
    let last = scan_digits st ~keep_from (d + 1) in
    if last - d > 2 then
      convert_long_number st start last
    else
      let e = decimal_digits st digit (d + 1) last in
      let exponent =
        if b = Char.code '-' then
          -e
        else
          e
      in
      convert_decimal st start first whole stop last exponent

let digit_floats =
  Array.init 10 (fun i ->
      let x = float_of_int i in
      (x, -.x)
  )

let[@inline never] handle_number st =
  let start = st.pos in
  let keep_from = start in
  let b = byte_at st ~keep_from start in
  let first =
    if b = Char.code '-' then begin
      if decimal_value (byte_at st ~keep_from (start + 1)) < 0 then
        fail_str st (start + 1) tag_label label_digit;
      start + 1
    end else begin
      if decimal_value b < 0 then fail_str st start tag_label label_number;
      start
    end
  in
  let whole = scan_digits st ~keep_from (first + 1) in
  let c = byte_at st ~keep_from whole in
  if c = Char.code '.' && decimal_value (byte_at st ~keep_from (whole + 1)) >= 0
  then
    let stop = scan_digits st ~keep_from (whole + 2) in
    if byte_at st ~keep_from stop lor 0x20 = Char.code 'e' then
      convert_exponent st start first whole stop
    else
      convert_decimal st start first whole stop stop 0
  else if c lor 0x20 = Char.code 'e' then
    convert_exponent st start first whole whole
  else if whole = first + 1 then begin
    st.pos <- whole;
    let positive, negative =
      digit_floats.(Char.code (char_at st first) - Char.code '0')
    in
    if first = start then
      positive
    else
      negative
  end else
    convert_decimal st start first whole whole whole 0

let number () =
  let st = get_state () in
  handle_number st

let hex_digits =
  String.init 256 (fun b ->
      match Char.chr b with
      | '0' .. '9' ->
          Char.chr (b - 0x30)
      | 'A' .. 'F' | 'a' .. 'f' ->
          Char.chr ((b lor 0x20) - 0x57)
      | _ ->
          '\xff'
  )

let label_hex = "hexadecimal integer"
let label_hex_range = "hexadecimal integer in int range"

let finish_hex st start p acc =
  if p = start then fail_str st start tag_label label_hex;
  st.pos <- p;
  acc

let rec scan_hex st start input stop i acc =
  if i < stop then
    let b = Char.code (Bytes.unsafe_get input i) in
    let d = Char.code (String.unsafe_get hex_digits b) in
    if d = 0xff then
      finish_hex st start (st.base + i) acc
    else begin
      if acc > max_int lsr 4 then fail_str st start tag_label label_hex_range;
      scan_hex st start input stop (i + 1) ((acc lsl 4) lor d)
    end
  else
    let p = st.base + i in
    if st.source != None && fill st ~keep_from:start (p + 1) then
      scan_hex st start st.input (st.input_len - st.base) (p - st.base) acc
    else
      finish_hex st start p acc

let hex_integer () =
  let st = get_state () in
  scan_hex st st.pos st.input (st.input_len - st.base) (st.pos - st.base) 0

let is_letter_char c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let[@inline] letter () = satisfy ~label:"letter" is_letter_char

let[@inline always] is_whitespace c =
  c <= ' ' && (c = ' ' || c = '\t' || c = '\n' || c = '\r')

let[@inline never] skip_spaces inp start len =
  let i = ref start in
  while
    !i + 32 <= len
    && bytes_get64u inp !i = 0x2020202020202020L
    && bytes_get64u inp (!i + 8) = 0x2020202020202020L
    && bytes_get64u inp (!i + 16) = 0x2020202020202020L
    && bytes_get64u inp (!i + 24) = 0x2020202020202020L
  do
    i := !i + 32
  done;
  !i

let[@inline always] scan_whitespace st ~keep_from start =
  let base = st.base in
  let inp = st.input in
  let len = st.input_len - base in
  let i = ref (start - base) in
  if !i + 32 <= len && Bytes.unsafe_get inp !i = ' ' then
    i := skip_spaces inp !i len;
  while !i < len && is_whitespace (Bytes.unsafe_get inp !i) do
    incr i
  done;
  if !i < len || st.source == None then
    !i + base
  else
    scan_while_refilling st ~keep_from (!i + base) is_whitespace

let[@inline] whitespace ?(at_least = 0) () =
  if at_least < 0 then invalid_at_least "Parseff.whitespace";
  let st = get_state () in
  let start = st.pos in
  let end_pos = scan_whitespace st ~keep_from:start start in
  st.pos <- end_pos;
  let n = end_pos - start in
  if n < at_least then
    fail_str_cold st end_pos tag_label "whitespace"
  else
    slice st start n

let[@inline] skip_whitespace () =
  let st = get_state () in
  let p = st.pos in
  if p < st.input_len then
    begin if is_whitespace (char_at st p) then
      st.pos <- scan_whitespace st ~keep_from:no_keep (p + 1)
    end
  else if st.source != None then
    st.pos <- scan_while_refilling st ~keep_from:no_keep p is_whitespace

let[@inline] lexeme ?(skip = skip_whitespace) p =
  let v = p () in
  skip ();
  v

let is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let rec literal_at st pos s i =
  i >= String.length s
  || char_at st (pos + i) = String.unsafe_get s i
     && literal_at st pos s (i + 1)

let keyword ?(is_ident = is_ident_char) s =
  let len = String.length s in
  if len = 0 then invalid_arg "Parseff.keyword: empty keyword";
  let st = get_state () in
  let pos = st.pos in
  if
    have st len && literal_at st pos s 0
    && not (have st (len + 1) && is_ident (char_at st (pos + len)))
  then
    st.pos <- pos + len
  else
    fail_str_cold st pos tag_literal s

let accepts_any_word _ = false

let identifier ?(label = "identifier") ?(reserved = accepts_any_word) start
    inner =
  let st = get_state () in
  let pos = st.pos in
  if have st 1 && start (char_at st pos) then begin
    let end_pos = scan_while st ~keep_from:pos (pos + 1) inner in
    let word = slice st pos (end_pos - pos) in
    if reserved word then
      fail_str_cold st pos tag_label label
    else begin
      st.pos <- end_pos;
      word
    end
  end else
    fail_str_cold st pos tag_label label

let is_alphanum_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

let[@inline] alphanum () = satisfy ~label:"alphanumeric" is_alphanum_char

let label_any_char = "any character"
let always_true _ = true

let[@inline] any_char () =
  let st = get_state () in
  let p = st.pos in
  if p < st.input_len then begin
    st.pos <- p + 1;
    char_at st p
  end else
    satisfy_slow st always_true label_any_char

let[@inline] any_uint8 () =
  let st = get_state () in
  read_uint8 st

let[@inline] any_int8 () =
  let st = get_state () in
  read_int8 st

let[@inline] any_varint () =
  let st = get_state () in
  handle_any_varint st

let int_kind index endian =
  let little = match endian with Big -> 0 | Little -> 1 in
  big_kind (big_field_payload + (index * 2) + little)

let[@inline never] int16_mismatch st start endian expected actual =
  let b = Bytes.create 4 in
  Bytes.set_uint16_be b 0 expected;
  Bytes.set_uint16_be b 2 actual;
  fail_str st start (int_kind 0 endian) (Bytes.unsafe_to_string b)

let[@inline never] int32_mismatch st start endian expected actual =
  let b = Bytes.create 8 in
  Bytes.set_int32_be b 0 expected;
  Bytes.set_int32_be b 4 actual;
  fail_str st start (int_kind 1 endian) (Bytes.unsafe_to_string b)

let[@inline never] int64_mismatch st start endian expected actual =
  let b = Bytes.create 16 in
  Bytes.set_int64_be b 0 expected;
  Bytes.set_int64_be b 8 actual;
  fail_str st start (int_kind 2 endian) (Bytes.unsafe_to_string b)

let[@inline never] invalid_int16 () =
  invalid_arg "Parseff.int16: value must be in -32768..65535"

let[@inline always] expect_int16 endian read expected =
  if expected < -0x8000 || expected > 0xFFFF then invalid_int16 ();
  let st = get_state () in
  let start = st.pos in
  let actual = read st in
  let expected = expected land 0xFFFF in
  if actual <> expected then int16_mismatch st start endian expected actual

let[@inline always] expect_int32 endian read expected =
  let st = get_state () in
  let start = st.pos in
  let actual = read st in
  if actual <> expected then int32_mismatch st start endian expected actual

let[@inline always] expect_int64 endian read expected =
  let st = get_state () in
  let start = st.pos in
  let actual = read st in
  if actual <> expected then int64_mismatch st start endian expected actual

module BE = struct
  let[@inline] any_int16 () = read_int16_be (get_state ())
  let[@inline] any_uint16 () = read_uint16_be (get_state ())
  let[@inline] any_uint24 () = read_uint24_be (get_state ())
  let[@inline] any_int32 () = read_int32_be (get_state ())
  let[@inline] any_uint32 () = read_uint32_be (get_state ())
  let[@inline] any_int64 () = read_int64_be (get_state ())
  let[@inline] any_float () = Int32.float_of_bits (any_int32 ())
  let[@inline] any_double () = Int64.float_of_bits (any_int64 ())
  let int16 expected = expect_int16 Big read_uint16_be expected
  let int32 expected = expect_int32 Big read_int32_be expected
  let int64 expected = expect_int64 Big read_int64_be expected
end

module LE = struct
  let[@inline] any_int16 () = read_int16_le (get_state ())
  let[@inline] any_uint16 () = read_uint16_le (get_state ())
  let[@inline] any_uint24 () = read_uint24_le (get_state ())
  let[@inline] any_int32 () = read_int32_le (get_state ())
  let[@inline] any_uint32 () = read_uint32_le (get_state ())
  let[@inline] any_int64 () = read_int64_le (get_state ())
  let[@inline] any_float () = Int32.float_of_bits (any_int32 ())
  let[@inline] any_double () = Int64.float_of_bits (any_int64 ())
  let int16 expected = expect_int16 Little read_uint16_le expected
  let int32 expected = expect_int32 Little read_int32_le expected
  let int64 expected = expect_int64 Little read_int64_le expected
end

module Utf8 = struct
  let[@inline] satisfy ?(label = label_satisfy) pred =
    let st = get_state () in
    handle_satisfy_uchar st pred label

  let[@inline] char u =
    let st = get_state () in
    handle_char_uchar st u

  let[@inline] any_char () =
    let st = get_state () in
    let p = st.pos in
    if p < st.input_len && Char.code (char_at st p) < 0x80 then begin
      st.pos <- p + 1;
      Uchar.unsafe_of_int (Char.code (char_at st p))
    end else
      satisfy_uchar_slow st always_true label_any_char

  let[@inline never] scan_uchar_at_least ~name ~keep at_least at_most label pred
      =
    if at_least < 0 then invalid_at_least name;
    let st = get_state () in
    let start = st.pos in
    let keep_from =
      if keep then
        start
      else
        no_keep
    in
    let p = ref start in
    let n = ref 0 in
    let bound =
      match at_most with
      | None ->
          at_least
      | Some at_most ->
          check_at_most name at_least at_most;
          at_most
    in
    let scanning = ref true in
    while !scanning && !n < bound do
      fill_uchar st ~keep_from !p;
      if !p >= st.input_len then
        scanning := false
      else begin
        let width = utf8_match_width st !p pred in
        if width <> 0 then begin
          p := !p + width;
          incr n
        end else
          scanning := false
      end
    done;
    if !n < at_least then begin
      st.pos <- !p;
      fail_too_short st at_least label
    end;
    ( match at_most with
    | None ->
        st.pos <- scan_while_uchar st ~keep_from !p pred
    | Some at_most ->
        if !scanning then begin
          fill_uchar st ~keep_from !p;
          if !p < st.input_len then begin
            let width = utf8_match_width st !p pred in
            if width <> 0 then begin
              let stop = !p + width in
              st.pos <- imin keep_from !p;
              fail_limit st ~from:start ~upto:stop at_most
            end
          end
        end;
        st.pos <- !p
    );
    start

  let take_while ?(at_least = 0) ?at_most ?label pred =
    match (at_least, at_most) with
    | 0, None ->
        handle_take_while_uchar (get_state ()) pred
    | _ ->
        let start =
          scan_uchar_at_least ~name:"Parseff.Utf8.take_while" ~keep:true
            at_least at_most label pred
        in
        let st = get_state () in
        slice st start (st.pos - start)

  let[@inline] skip_while ?(at_least = 0) ?at_most ?label pred =
    match (at_least, at_most) with
    | 0, None ->
        handle_skip_while_uchar (get_state ()) pred
    | _ ->
        let _ =
          scan_uchar_at_least ~name:"Parseff.Utf8.skip_while" ~keep:false
            at_least at_most label pred
        in
        ()

  let[@inline] take_while_span ?(at_least = 0) ?at_most ?label pred =
    match (at_least, at_most) with
    | 0, None ->
        handle_take_while_span_uchar (get_state ()) pred
    | _ ->
        let start =
          scan_uchar_at_least ~name:"Parseff.Utf8.Slice.take_while" ~keep:true
            at_least at_most label pred
        in
        let st = get_state () in
        span st start (st.pos - start)

  let[@inline] is_whitespace u =
    let i = Uchar.to_int u in
    if i < 0x80 then
      i = 0x20 || (i >= 0x09 && i <= 0x0D)
    else
      Uucp.White.is_white_space u

  let[@inline always] is_alphabetic u =
    let i = Uchar.to_int u in
    if i < 0x80 then
      (i >= 0x61 && i <= 0x7A) || (i >= 0x41 && i <= 0x5A)
    else
      Uucp.Alpha.is_alphabetic u

  let[@inline always] is_alphanumeric u =
    let i = Uchar.to_int u in
    if i < 0x80 then
      (i >= 0x61 && i <= 0x7A)
      || (i >= 0x41 && i <= 0x5A)
      || (i >= 0x30 && i <= 0x39)
    else
      Uucp.Alpha.is_alphabetic u

  let letter () =
    let st = get_state () in
    handle_satisfy_uchar st is_alphabetic "letter"

  let alphanum () =
    let st = get_state () in
    handle_satisfy_uchar st is_alphanumeric "alphanumeric"

  let whitespace ?(at_least = 0) () =
    if at_least < 0 then invalid_at_least "Parseff.Utf8.whitespace";
    take_while ~at_least ~label:"whitespace" is_whitespace

  let skip_whitespace () = skip_while is_whitespace

  module Slice = struct
    let take_while = take_while_span
  end
end

let far_chain st =
  let f = st.far in
  if f.chain_pos = f.pos then
    f.chain
  else
    []

let line_index input up_to =
  let idx = create_line_index () in
  extend_line_index idx (Bytes.unsafe_of_string input) up_to;
  idx

let location_at idx pos =
  let line_idx = find_line idx pos in
  {
    offset = pos;
    line = line_idx + 1;
    byte_col = pos - idx.starts.(line_idx) + 1;
  }

let location_of_position input pos =
  if pos < 0 || pos > String.length input then
    invalid_arg
      "Parseff.location_of_position: pos is not between 0 and the input length";
  location_at (line_index input pos) pos

let window_size = 240
let max_frames = 5

let char_len ?(limit = max_int) s i =
  let need = utf8_sequence_length (Char.code (Bytes.unsafe_get s i)) in
  let d =
    if i + need > limit then
      Bytes.get_utf_8_uchar (Bytes.sub s i (limit - i)) 0
    else
      Bytes.get_utf_8_uchar s i
  in
  if Uchar.utf_decode_is_valid d then
    Uchar.utf_decode_length d
  else if i + need > limit && Uchar.utf_decode_length d = limit - i then
    need
  else
    1

(* The byte length of the character at [i] when the input ends at [stop]: a
   character cut by [stop] counts one byte, as at the end of a string. *)
let char_len_to s i stop =
  if i + utf8_sequence_length (Char.code (Bytes.unsafe_get s i)) > stop then
    1
  else
    char_len s i

let count_code_points ?(source_open = false) ?(limit = max_int) s a b =
  let n = ref 0 and i = ref a in
  while
    !i + 8 <= b
    && Int64.logand (Bytes.get_int64_ne s !i) 0x8080808080808080L = 0L
  do
    i := !i + 8;
    n := !n + 8
  done;
  while !i < b do
    if Char.code (Bytes.unsafe_get s !i) < 0x80 then begin
      incr i;
      incr n
    end else begin
      let len =
        if source_open then
          char_len ~limit s !i
        else
          char_len_to s !i limit
      in
      if !i + len <= b then incr n;
      i := !i + len
    end
  done;
  !n

let escape_code c =
  match c with
  | 10 ->
      "\\n"
  | 9 ->
      "\\t"
  | 13 ->
      "\\r"
  | _ ->
      Printf.sprintf "\\x%02X" c

let hidden_code_point c =
  c = 0xA0
  ||
  match Uucp.Gc.general_category (Uchar.of_int c) with
  | `Cf | `Zl | `Zp ->
      true
  | _ ->
      false

let combining_mark c =
  match Uucp.Gc.general_category (Uchar.of_int c) with
  | `Mn | `Me ->
      true
  | _ ->
      false

let invisible ~first c =
  c >= 0x80 && (c < 0xA0 || hidden_code_point c || (first && combining_mark c))

let escape_text ?(quote = '\'') s =
  let b = Buffer.create (String.length s + 2) in
  let i = ref 0 in
  while !i < String.length s do
    let d = String.get_utf_8_uchar s !i in
    if Uchar.utf_decode_is_valid d then begin
      let n = Uchar.utf_decode_length d in
      let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
      if c < 0x20 || c = 0x7F then
        Buffer.add_string b (escape_code c)
      else if invisible ~first:(!i = 0) c then
        Buffer.add_string b (Printf.sprintf "\\u{%04X}" c)
      else if c = Char.code quote then
        if quote = '"' then
          Buffer.add_string b "\\\""
        else
          Buffer.add_string b "\\'"
      else if c = Char.code '\\' && quote = '"' then
        Buffer.add_string b "\\\\"
      else
        Buffer.add_string b (String.sub s !i n);
      i := !i + n
    end else begin
      Buffer.add_string b
        (Printf.sprintf "\\x%02X" (Char.code (String.get s !i)));
      incr i
    end
  done;
  Buffer.contents b

let utf8_of_uchar u =
  let b = Buffer.create 4 in
  Buffer.add_utf_8_uchar b u;
  Buffer.contents b

let expected_text = function
  | Char u ->
      "'" ^ escape_text (utf8_of_uchar u) ^ "'"
  | Literal s when String.length s = 1 && Char.code s.[0] >= 0x80 ->
      "'" ^ escape_text s ^ "'"
  | Literal s ->
      "\"" ^ escape_text ~quote:'"' s ^ "\""
  | Label l ->
      l
  | End_of_input ->
      "end of input"
  | End_of_frame ->
      "end of frame"

let max_items = 8

let more_alternatives n =
  if n = 1 then
    "1 more alternative"
  else
    string_of_int n ^ " more alternatives"

let int_mismatch payload s =
  let index = (payload - big_field_payload) / 2 in
  let suffix =
    if (payload - big_field_payload) land 1 = 1 then
      "le"
    else
      "be"
  in
  match index with
  | 0 ->
      let expected = String.get_uint16_be s 0 in
      let actual = String.get_uint16_be s 2 in
      ( Printf.sprintf "int16%s 0x%04X" suffix expected,
        Printf.sprintf "0x%04X" actual,
        2
      )
  | 1 ->
      let expected = String.get_int32_be s 0 in
      let actual = String.get_int32_be s 4 in
      ( Printf.sprintf "int32%s 0x%08lX" suffix expected,
        Printf.sprintf "0x%08lX" actual,
        4
      )
  | 2 ->
      let expected = String.get_int64_be s 0 in
      let actual = String.get_int64_be s 8 in
      ( Printf.sprintf "int64%s 0x%016LX" suffix expected,
        Printf.sprintf "0x%016LX" actual,
        8
      )
  | _ ->
      failwith "Parseff: internal error: unknown field payload"

let field_mismatch payload s =
  if payload = negative_count_payload then
    ("non-negative length", s, 0)
  else
    int_mismatch payload s

let join_items = function
  | [ a ] ->
      a
  | [ a; b ] ->
      a ^ " or " ^ b
  | items ->
      let rec go = function
        | [] ->
            ""
        | [ last ] ->
            "or " ^ last
        | x :: tl ->
            x ^ ", " ^ go tl
      in
      go items

let list_expected items more =
  if List.length items <= max_items && more = 0 then
    join_items (List.map expected_text items)
  else begin
    let shown = List.filteri (fun i _ -> i < max_items) items in
    String.concat ", " (List.map expected_text shown)
    ^ ", or "
    ^ more_alternatives (List.length items - List.length shown + more)
  end

let found_text = function
  | End ->
      "end of input"
  | Short n ->
      Printf.sprintf "only %d (end of input)" n
  | Value v ->
      v
  | Text s ->
      let n = String.length s in
      if n > 3 && String.sub s (n - 3) 3 = "..." then
        "'" ^ escape_text (String.sub s 0 (n - 3)) ^ "'..."
      else
        "'" ^ escape_text s ^ "'"

let error_message ?custom e =
  match e.kind with
  | Expected { items = x, xs; found = Text ""; more } ->
      "expected " ^ list_expected (x :: xs) more
  | Expected { items = x, xs; found; more } ->
      "expected " ^ list_expected (x :: xs) more ^ ", found " ^ found_text found
  | Failed m ->
      m
  | Custom v -> (
      match custom with
      | Some f ->
          f v
      | None ->
          "custom error (no ~custom printer given)"
    )
  | Limit_exceeded { limit } ->
      Printf.sprintf "limit of %d exceeded" limit
  | Depth_limit_exceeded { limit } ->
      Printf.sprintf "maximum nesting depth %d exceeded" limit
  | Backtrack_window_exceeded { limit; _ } ->
      Printf.sprintf "backtrack window of %d bytes exceeded" limit

let print_trace ppf =
  let depth = ref 0 in
  let line fmt =
    Format.fprintf ppf ("%s" ^^ fmt ^^ "@.") (String.make (2 * !depth) ' ')
  in
  function
  | Trace_event.Enter { name; pos } ->
      line "%s @%d" name pos;
      incr depth
  | Trace_event.Return { name; start; stop } ->
      decr depth;
      line "%s ok @%d..%d" name start stop
  | Trace_event.Fail { name; start; pos } ->
      decr depth;
      line "%s failed @%d (from @%d)" name pos start
  | Trace_event.Captured { start; error } ->
      line "captured @%d: %s" start (error_message error)
  | _ ->
      ()

let is_continuation s len i =
  i < len && Char.code (Bytes.unsafe_get s i) land 0xC0 = 0x80

let window_start s len line_start focus =
  let start =
    ref (imin len (line_start + imax 0 (focus - (window_size / 2))))
  in
  while !start < line_start + focus && is_continuation s len !start do
    incr start
  done;
  !start

let window_stop s len start limit =
  let stop = imin limit (start + window_size) in
  let back = ref stop in
  while !back > imax start (stop - 3) && is_continuation s len !back do
    decr back
  done;
  if is_continuation s len !back then
    stop
  else
    !back

let last_source : (string, line_index) Ephemeron.K1.t option Atomic.t =
  Atomic.make None

let min_cached_source = 1024

let source_index s =
  let len = String.length s in
  if len < min_cached_source then
    line_index s len
  else
    match
      Option.bind (Atomic.get last_source) (fun e -> Ephemeron.K1.query e s)
    with
    | Some idx ->
        idx
    | None ->
        let idx = line_index s len in
        Atomic.set last_source (Some (Ephemeron.K1.make s idx));
        idx

let source_view s idx number focus =
  if number < 1 || number > idx.count then
    None
  else begin
    let a = idx.starts.(number - 1) in
    let b =
      if number < idx.count then
        idx.starts.(number) - 1
      else
        String.length s
    in
    let b =
      if b > a && String.get s (b - 1) = '\r' then
        b - 1
      else
        b
    in
    let bytes = Bytes.unsafe_of_string s in
    let start =
      if b - a <= window_size then
        a
      else
        window_start bytes b a focus
    in
    let stop = window_stop bytes b start b in
    Some
      {
        number;
        text = String.sub s start (stop - start);
        first = start;
        left_cut = start > a;
        right_cut = stop < b;
        ending = "";
      }
  end

let digits n =
  let rec go n acc =
    if n < 10 then
      acc
    else
      go (n / 10) (acc + 1)
  in
  go n 1

let add_padded b width n =
  for _ = 1 to width - digits n do
    Buffer.add_char b ' '
  done;
  Buffer.add_string b (string_of_int n)

let escaped esc = (esc, String.length esc)

let display_unit text i =
  let c = String.unsafe_get text i in
  if Char.code c < 0x80 then
    begin if c <> '\t' && (c < ' ' || c = '\x7F') then
      (1, escaped (escape_code (Char.code c)))
    else
      (1, ("", 1))
    end
  else begin
    let d = String.get_utf_8_uchar text i in
    if Uchar.utf_decode_is_valid d then begin
      let n = Uchar.utf_decode_length d in
      let u = Uchar.utf_decode_uchar d in
      let cp = Uchar.to_int u in
      if invisible ~first:(i = 0) cp then
        (n, escaped (Printf.sprintf "\\u{%04X}" cp))
      else
        (n, ("", Uucp.Break.tty_width_hint u))
    end else
      (1, escaped (Printf.sprintf "\\x%02X" (Char.code c)))
  end

let add_display b text =
  let i = ref 0 in
  let len = String.length text in
  while !i < len do
    let n, (esc, _) = display_unit text !i in
    if esc = "" then
      Buffer.add_substring b text !i n
    else
      Buffer.add_string b esc;
    i := !i + n
  done

let char_boundary text i =
  if i >= String.length text then
    i
  else
    let j = ref i in
    while
      !j > 0
      && i - !j < 3
      && is_continuation (Bytes.unsafe_of_string text) (String.length text) !j
    do
      decr j
    done;
    let d = String.get_utf_8_uchar text !j in
    if Uchar.utf_decode_is_valid d && !j + Uchar.utf_decode_length d > i then
      !j
    else
      i

let add_padding b text upto =
  let i = ref 0 in
  let upto = char_boundary text upto in
  while !i < upto do
    let n, (_, width) = display_unit text !i in
    if String.unsafe_get text !i = '\t' then
      Buffer.add_char b '\t'
    else
      for _ = 1 to width do
        Buffer.add_char b ' '
      done;
    i := !i + n
  done

let display_width text a z =
  let w = ref 0 and i = ref (char_boundary text a) in
  while !i < z do
    let n, (_, width) = display_unit text !i in
    w := !w + width;
    i := !i + n
  done;
  !w

let add_text b text =
  if text <> "" then begin
    Buffer.add_char b ' ';
    Buffer.add_string b text
  end

let shown_of ~input ~base ~input_len ~source_open ~limit idx ~pos ~notes frames
    =
  extend_line_index idx ~base_offset:base input (imin pos input_len);
  let floor = idx.starts.(0) in
  let here =
    if pos >= floor && pos <= input_len then begin
      let li = find_line idx pos in
      Some (li, idx.starts.(li), idx.line_base + li + 1)
    end else
      None
  in
  let char_column_of line_start p =
    if p > input_len then
      None
    else if line_start >= base then
      Some
        (1
        + count_code_points ~source_open ~limit input (line_start - base)
            (p - base)
        )
    else if idx.cut_line = line_start && idx.cut_at >= base && p >= idx.cut_at
    then
      Some
        (1 + idx.cut_chars
        + count_code_points ~source_open ~limit input (idx.cut_at - base)
            (p - base)
        )
    else
      None
  in
  let char_column =
    Option.bind here (fun (_, line_start, _) -> char_column_of line_start pos)
  in
  let view ~number ~start ~focus =
    if start < base || start > input_len then
      None
    else begin
      let focus = imax 0 (imin focus (input_len - start)) in
      let len = input_len - base in
      let rel = start - base in
      let scan_end from limit = find_newline input from limit in
      let line_end = scan_end rel (imin len (rel + window_size + 1)) in
      let ended = line_end < len && Bytes.unsafe_get input line_end = '\n' in
      let strip_cr stop =
        if stop > rel && Bytes.unsafe_get input (stop - 1) = '\r' then
          stop - 1
        else
          stop
      in
      (* The bytes from [stop], the end of the text, through the newline at
         [nl] if the line [ended]. *)
      let ending ~ended stop nl =
        Bytes.sub_string input stop
          (nl - stop
          +
          if ended then
            1
          else
            0
          )
      in
      if line_end - rel <= window_size && (ended || line_end = len) then begin
        let stop =
          if ended || (line_end = len && not source_open) then
            strip_cr line_end
          else
            line_end
        in
        Some
          {
            number;
            text = Bytes.sub_string input rel (stop - rel);
            first = start;
            left_cut = false;
            right_cut = (not ended) && source_open;
            ending = ending ~ended stop line_end;
          }
      end else begin
        let ws = window_start input len rel focus in
        let limit = imin len (ws + window_size + 1) in
        let nl = scan_end ws limit in
        let ended = nl < len && Bytes.unsafe_get input nl = '\n' in
        let line_stop =
          if ended || (nl = len && not source_open) then
            strip_cr nl
          else
            nl
        in
        let stop = imax ws (window_stop input len ws line_stop) in
        Some
          {
            number;
            text = Bytes.sub_string input ws (stop - ws);
            first = ws + base;
            left_cut = ws > rel;
            right_cut =
              stop < line_stop || ((not ended) && nl = len && source_open);
            ending =
              ( if stop < line_stop then
                  ""
                else
                  ending ~ended stop nl
              );
          }
      end
    end
  in
  let locate p =
    if p < idx.starts.(0) || p > input_len then
      None
    else begin
      let l = find_line idx p in
      Some (idx.line_base + l + 1, p - idx.starts.(l) + 1)
    end
  in
  (* A context can start after the error, as with [fail ~from]. *)
  let max_frame = List.fold_left (fun m (_, s, _) -> imax m s) 0 frames in
  if max_frame > pos then
    extend_line_index idx ~base_offset:base input (imin max_frame input_len);
  let frame_locs =
    List.map
      (fun (_, s, _) ->
        Option.map
          (fun (l, c) -> (l, c, char_column_of (s - c + 1) s))
          (locate s)
      )
      frames
  in
  let error_view =
    Option.bind here (fun (_, line_start, line) ->
        let error_start =
          if line_start >= base then
            line_start
          else begin
            let e = ref base in
            while
              !e < pos && !e < input_len
              && Char.code (Bytes.unsafe_get input (!e - base)) land 0xC0 = 0x80
            do
              incr e
            done;
            !e
          end
        in
        Option.map
          (fun (v : view) ->
            { v with left_cut = v.left_cut || line_start < base }
          )
          (view ~number:line ~start:error_start ~focus:(pos - error_start))
    )
  in
  let prev_view =
    match here with
    | Some (li, line_start, line) when li >= 1 -> (
        let above () =
          view ~number:(line - 1) ~start:idx.starts.(li - 1) ~focus:0
        in
        if pos < input_len || source_open || line_start < base then
          above ()
        else
          (* At end of input the lines above the error can be blank, after the
             last token; show the last one with text instead. Counting bytes
             keeps a long run of blank lines out of the line index. *)
          let rel = line_start - base in
          match last_text_byte input ~floor:0 rel with
          | None ->
              above ()
          | Some q ->
              let nl = last_newline input 0 q in
              if nl < 0 && base > 0 then
                above ()
              else
                view
                  ~number:(line - count_newlines input (nl + 1) rel)
                  ~start:(nl + 1 + base)
                  ~focus:0
      )
    | _ ->
        None
  in
  let opener =
    match here with
    | Some (_, _, line) ->
        List.fold_left2
          (fun acc (_, s, delimited) loc ->
            match loc with
            | Some (l, c, _) when delimited && l < line ->
                Some (s, l, c)
            | _ ->
                acc
          )
          None frames frame_locs
    | None ->
        None
  in
  let opener_view =
    match opener with
    | Some (s, l, c) ->
        view ~number:l ~start:(s - c + 1) ~focus:(c - 1)
    | None ->
        None
  in
  let note_offset (n : note) =
    match n.at with Some r -> r.start | None -> -1
  in
  let max_note = List.fold_left (fun m n -> imax m (note_offset n)) 0 notes in
  if max_note > 0 then
    extend_line_index idx ~base_offset:base input (imin max_note input_len);
  let note_views =
    List.filter_map
      (fun n ->
        let p = note_offset n in
        if p < 0 then
          None
        else
          match locate p with
          | Some (l, c) ->
              view ~number:l ~start:(p - c + 1) ~focus:(c - 1)
          | None ->
              None
      )
      notes
  in
  let views =
    List.fold_left
      (fun acc (v : view) ->
        if List.exists (fun (u : view) -> u.number = v.number) acc then
          acc
        else
          v :: acc
      )
      []
      (List.filter_map Fun.id [ error_view; opener_view; prev_view ]
      @ note_views
      )
    |> List.sort (fun (a : view) (b : view) -> compare a.number b.number)
  in
  let line_start_of n =
    let l = n - 1 - idx.line_base in
    if l >= 0 && l < idx.count then
      Some idx.starts.(l)
    else
      None
  in
  let rec with_middles = function
    | (a : view) :: (b : view) :: rest when b.number = a.number + 2 ->
        let middle =
          match line_start_of (a.number + 1) with
          | Some start ->
              view ~number:(a.number + 1) ~start ~focus:0
          | None ->
              (* The line index can start after [a], which the end-of-input
                 rule picks by scanning bytes; [a]'s line end gives the
                 middle line's start. *)
              let e = a.ending in
              if (not a.right_cut) && e <> "" && e.[String.length e - 1] = '\n'
              then
                view ~number:(a.number + 1)
                  ~start:(a.first + String.length a.text + String.length e)
                  ~focus:0
              else
                None
        in
        a :: (Option.to_list middle @ with_middles (b :: rest))
    | a :: rest ->
        a :: with_middles rest
    | [] ->
        []
  in
  {
    views = with_middles views;
    frame_locs;
    char_column;
    above = Option.map (fun (v : view) -> v.number) prev_view;
    built = true;
  }

let pending =
  {
    views = [];
    frame_locs = [];
    char_column = None;
    above = None;
    built = false;
  }

let window_index x (l : location) =
  let idx = create_line_index () in
  let text = x.kept in
  let line_start = l.offset - l.byte_col + 1 in
  let prev =
    if line_start > 0 then
      last_newline text 0 (line_start - 1) + 1
    else
      line_start
  in
  let w = List.fold_left (fun w (_, s, _) -> imin w s) prev x.error_frames in
  let w =
    List.fold_left
      (fun w (n : note) ->
        match n.at with Some r -> imin w r.start | None -> w
      )
      w x.marks
  in
  let w = imax 0 w in
  let first =
    if w >= prev then
      prev
    else
      last_newline text 0 w + 1
  in
  idx.starts.(0) <- first;
  idx.scanned_up_to <- first;
  idx.line_base <- l.line - 1 - count_newlines text first line_start;
  let reach =
    List.fold_left (fun m (_, s, _) -> imax m s) (-1) x.error_frames
  in
  extend_line_index idx text (imin x.kept_scanned reach);
  idx

let shown x =
  if x.shown.built then
    x.shown
  else begin
    let idx =
      match x.error_place with
      | Some l ->
          window_index x l
      | None ->
          let idx = create_line_index () in
          extend_line_index idx x.kept x.kept_scanned;
          idx
    in
    let s =
      shown_of ~input:x.kept ~base:0 ~input_len:x.kept_len ~source_open:false
        ~limit:max_int idx ~pos:x.error_pos ~notes:x.marks x.error_frames
    in
    x.shown <- s;
    s
  end

let byte_reader ?source e =
  match source with
  | Some s ->
      fun i ->
        if i >= 0 && i < String.length s then
          Some (String.unsafe_get s i)
        else
          None
  | None ->
      let x = e.excerpt in
      let kept i =
        if i >= 0 && i < x.kept_len then
          Some (Bytes.unsafe_get x.kept i)
        else
          None
      in
      if x.kept_len > 0 then
        kept
      else
        let views = (shown x).views in
        fun i ->
          List.find_map
            (fun (v : view) ->
              let j = i - v.first in
              let n = String.length v.text in
              if j >= 0 && j < n then
                Some (String.unsafe_get v.text j)
              else if j >= n && j < n + String.length v.ending then
                Some (String.unsafe_get v.ending (j - n))
              else
                None
            )
            views

(* The column of a row's first ASCII byte: after 16 hex pairs, their 15
   separators, and two spaces. *)
let hex_ascii_column = (16 * 3) + 1

(* The hex excerpt of [render_binary_error]: rows of 16 bytes, in hexadecimal
   and ASCII, with carets under the error bytes and dashes under the notes, in
   both columns. Returns the gutter width, the notes it placed, and the text to
   append. *)
let hex_excerpt e byte_at =
  let row p = p / 16 * 16 in
  let known p = Option.is_some (byte_at p) in
  let has_bytes r =
    let rec go k = k < 16 && (known (r + k) || go (k + 1)) in
    go 0
  in
  (* The last byte to mark: an empty range marks the slot at its start, and a
     range that runs past the known bytes stops at the last one. *)
  let last_of start stop =
    let l = ref (imax start (stop - 1)) in
    while !l > start && not (known !l) do
      decr l
    done;
    !l
  in
  let start = e.range.start in
  let last = last_of start e.range.stop in
  let r0 = row start and r1 = row last in
  let error_rows =
    if
      start > 0 && (not (known start)) && known (start - 1) && not (has_bytes r0)
    then
      [ r0 - 16; r0 ]
    else
      List.filter has_bytes
        ( if r1 > r0 then
            [ r0; r1 ]
          else
            [ r0 ]
        )
  in
  let placed =
    if error_rows = [] then
      []
    else
      List.filter_map
        (fun (n : note) ->
          match n.at with
          | Some r when known r.start || known (r.start - 1) ->
              Some (n, r.start, last_of r.start r.stop)
          | _ ->
              None
        )
        e.notes
  in
  let rows =
    List.sort_uniq compare
      (error_rows @ List.map (fun (_, s, _) -> row s) placed)
  in
  let w = List.fold_left (fun m r -> imax m (digits r)) 1 rows in
  let b = Buffer.create 256 in
  let gutter () =
    Buffer.add_char b '\n';
    for _ = 1 to w do
      Buffer.add_char b ' '
    done;
    Buffer.add_string b " | "
  in
  let underline r c a z =
    if a <= r + 15 && z >= r then begin
      let a = imax a r - r and z = imin z (r + 15) - r in
      gutter ();
      for _ = 1 to 3 * a do
        Buffer.add_char b ' '
      done;
      for _ = 0 to (3 * (z - a)) + 1 do
        Buffer.add_char b c
      done;
      for _ = (3 * z) + 2 to hex_ascii_column + a - 1 do
        Buffer.add_char b ' '
      done;
      for _ = a to z do
        Buffer.add_char b c
      done;
      true
    end else
      false
  in
  let hex_row r =
    let line = Buffer.create 72 in
    for k = 0 to 15 do
      if k > 0 then Buffer.add_char line ' ';
      match byte_at (r + k) with
      | Some c ->
          Buffer.add_string line (Printf.sprintf "%02x" (Char.code c))
      | None ->
          Buffer.add_string line "  "
    done;
    Buffer.add_string line "  ";
    for k = 0 to 15 do
      Buffer.add_char line
        ( match byte_at (r + k) with
        | Some (' ' .. '~' as c) ->
            c
        | Some _ ->
            '.'
        | None ->
            ' '
        )
    done;
    let s = Buffer.contents line in
    let n = ref (String.length s) in
    while !n > 0 && s.[!n - 1] = ' ' do
      decr n
    done;
    Buffer.add_char b '\n';
    add_padded b w r;
    Buffer.add_string b " |";
    if !n > 0 then begin
      Buffer.add_char b ' ';
      Buffer.add_substring b s 0 !n
    end
  in
  let rec emit prev = function
    | [] ->
        ()
    | r :: rest ->
        ( match prev with
        | Some p when r > p + 16 ->
            gutter ();
            Buffer.add_string b "..."
        | _ ->
            ()
        );
        hex_row r;
        if List.mem r error_rows then ignore (underline r '^' start last : bool);
        List.iter
          (fun ((n : note), a, z) ->
            if row a = r && underline r '-' a z then add_text b n.text
          )
          placed;
        emit (Some r) rest
  in
  emit None rows;
  (w, List.map (fun (n, _, _) -> n) placed, Buffer.contents b)

let render ~binary ?name ?source ?custom e =
  let src =
    match source with
    | Some s when not binary ->
        Some (s, source_index s)
    | _ ->
        None
  in
  let where =
    match (src, e.location) with
    | _ when binary ->
        None
    | Some (s, idx), _ ->
        let l = location_at idx e.range.start in
        Some
          ( l,
            Some
              (1
              + count_code_points (Bytes.unsafe_of_string s)
                  idx.starts.(l.line - 1)
                  (imin e.range.start (String.length s))
              )
          )
    | None, Some l ->
        Some
          ( l,
            Some (Option.value (shown e.excerpt).char_column ~default:l.byte_col)
          )
    | None, None ->
        None
  in
  let frame_loc i (f : context) =
    match src with
    | _ when binary ->
        None
    | Some (s, idx) ->
        let l = location_at idx f.start in
        let shown =
          Some
            (1
            + count_code_points (Bytes.unsafe_of_string s)
                idx.starts.(l.line - 1)
                (imin f.start (String.length s))
            )
        in
        Some (l.line, l.byte_col, shown)
    | None ->
        List.nth (shown e.excerpt).frame_locs i
  in
  let get number focus =
    match src with
    | Some (s, idx) ->
        source_view s idx number focus
    | None ->
        List.find_opt (fun v -> v.number = number) (shown e.excerpt).views
  in
  let header_column =
    match where with Some (loc, Some c) -> Some (loc.line, c) | _ -> None
  in
  let b = Buffer.create 256 in
  ( match name with
  | Some n ->
      Buffer.add_string b n;
      Buffer.add_char b ':';
      if header_column = None then Buffer.add_char b ' '
  | None ->
      ()
  );
  ( match header_column with
  | Some (line, c) ->
      Buffer.add_string b (string_of_int line);
      Buffer.add_char b ':';
      Buffer.add_string b (string_of_int c)
  | None ->
      Buffer.add_string b "byte ";
      Buffer.add_string b (string_of_int e.range.start)
  );
  Buffer.add_string b
    (match e.severity with `Error -> ": [error]" | `Warning -> ": [warning]");
  add_text b (error_message ?custom e);
  let frames = List.mapi (fun i f -> (f, frame_loc i f)) e.contexts in
  let note_line (n : note) =
    match n.at with
    | None ->
        None
    | Some r -> (
        let loc =
          match src with
          | Some (_, idx) ->
              let l = location_at idx r.start in
              Some (l.line, l.byte_col)
          | None ->
              None
        in
        match loc with
        | Some (l, c) ->
            Option.map (fun v -> (n, r, v, c)) (get l (c - 1))
        | None ->
            List.find_map
              (fun (v : view) ->
                if
                  r.start >= v.first
                  && r.start <= v.first + String.length v.text
                then
                  Some (n, r, v, r.start - v.first + 1)
                else
                  None
              )
              (shown e.excerpt).views
      )
  in
  let error_view =
    Option.bind where (fun ((loc : location), _) ->
        get loc.line (loc.byte_col - 1)
    )
  in
  let hex =
    if binary then
      Some (hex_excerpt e (byte_reader ?source e))
    else
      None
  in
  let placed =
    if error_view = None then
      []
    else
      List.filter_map note_line e.notes
  in
  let loose =
    List.filter
      (fun (n : note) ->
        not
          (List.exists (fun (m, _, _, _) -> m == n) placed
          ||
          match hex with
          | Some (_, hex_placed, _) ->
              List.memq n hex_placed
          | None ->
              false
          )
      )
      e.notes
  in
  let w =
    match (hex, error_view) with
    | Some (w, _, text), _ ->
        Buffer.add_string b text;
        w
    | None, None ->
        1
    | None, Some error_view ->
        let line = error_view.number in
        let opener =
          List.find_map
            (fun ((f : context), loc) ->
              match loc with
              | Some (l, c, _) when f.delimited && l < line ->
                  Some (l, c, f.start)
              | _ ->
                  None
            )
            (List.rev frames)
        in
        let prev_line =
          match src with
          | Some (s, idx) when e.range.start >= String.length s -> (
              match
                last_text_byte (Bytes.unsafe_of_string s) ~floor:0
                  idx.starts.(line - 1)
              with
              | Some q ->
                  find_line idx q + 1
              | None ->
                  line - 1
            )
          | Some _ ->
              line - 1
          | None ->
              Option.value (shown e.excerpt).above ~default:0
        in
        let prev_view =
          if prev_line >= 1 then
            get prev_line 0
          else
            None
        in
        let opener_view =
          match opener with Some (l, c, _) -> get l (c - 1) | None -> None
        in
        let shown =
          List.fold_left
            (fun acc (v : view) ->
              if List.exists (fun (u : view) -> u.number = v.number) acc then
                acc
              else
                v :: acc
            )
            []
            (List.filter_map Fun.id [ Some error_view; opener_view; prev_view ]
            @ List.map (fun (_, _, v, _) -> v) placed
            )
          |> List.sort (fun (a : view) (b : view) -> compare a.number b.number)
        in
        let w =
          List.fold_left
            (fun m (v : view) -> imax m (digits v.number))
            (digits line) shown
        in
        let gutter () =
          Buffer.add_char b '\n';
          for _ = 1 to w do
            Buffer.add_char b ' '
          done;
          Buffer.add_string b " | "
        in
        let bar = ref "" in
        let line_row (v : view) =
          Buffer.add_char b '\n';
          add_padded b w v.number;
          Buffer.add_string b " |";
          if v.text = "" && (not v.left_cut) && not v.right_cut then
            add_text b (String.trim !bar)
          else begin
            Buffer.add_char b ' ';
            Buffer.add_string b !bar;
            if v.left_cut then Buffer.add_string b "...";
            add_display b v.text;
            if v.right_cut then Buffer.add_string b "..."
          end
        in
        let prefix_pad (v : view) upto =
          if v.left_cut then Buffer.add_string b "   ";
          add_padding b v.text
            (imax 0 (imin (upto - v.first) (String.length v.text)));
          if upto - v.first > String.length v.text then Buffer.add_char b ' '
        in
        let marks (v : view) a z =
          let len = String.length v.text in
          let a = imax 0 (imin (a - v.first) len) in
          let z = imax a (imin (z - v.first) len) in
          imax 1 (display_width v.text a z)
        in
        let note_rows (v : view) =
          List.iter
            (fun ((n : note), (r : range), (nv : view), _) ->
              if nv.number = v.number then begin
                gutter ();
                Buffer.add_string b !bar;
                prefix_pad v r.start;
                for _ = 1 to marks v r.start r.stop do
                  Buffer.add_char b '-'
                done;
                add_text b n.text
              end
            )
            placed
        in
        let framed =
          match (opener, opener_view) with Some _, Some _ -> true | _ -> false
        in
        let cols (v : view) upto =
          let text = v.text in
          let n = imax 0 (imin (upto - v.first) (String.length text)) in
          let n = char_boundary text n in
          let col =
            ref
              (w + 5
              +
              if v.left_cut then
                3
              else
                0
              )
          in
          let i = ref 0 in
          while !i < n do
            let len, (_, width) = display_unit text !i in
            if String.unsafe_get text !i = '\t' then
              col := ((!col / 8) + 1) * 8
            else
              col := !col + width;
            i := !i + len
          done;
          if upto - v.first > String.length text then incr col;
          !col - (w + 3)
        in
        let rule first last upto (v : view) =
          gutter ();
          Buffer.add_string b first;
          for _ = 1 to cols v upto - 1 do
            Buffer.add_string b "\xe2\x94\x80"
          done;
          Buffer.add_string b last
        in
        let carets (v : view) =
          if e.range.start - v.first >= String.length v.text then
            1
          else
            marks v e.range.start e.range.stop
        in
        let add_carets v =
          for _ = 1 to carets v do
            Buffer.add_char b '^'
          done
        in
        let opener_row (v : view) =
          match opener with
          | Some (_, _, start) ->
              rule "\xe2\x95\xad" "\xe2\x95\xaf" start v
          | None ->
              ()
        in
        let caret_row (v : view) =
          if framed && !bar <> "" then begin
            rule "\xe2\x95\xb0" "" e.range.start v;
            add_carets v
          end else begin
            gutter ();
            prefix_pad v e.range.start;
            add_carets v
          end
        in
        let is_opener (v : view) =
          match opener with Some (l, _, _) -> l = v.number | None -> false
        in
        let opener_number =
          match opener with Some (l, _, _) -> l | None -> max_int
        in
        let in_block number =
          framed && number >= opener_number && number < line
        in
        let rec emit = function
          | [] ->
              ()
          | (v : view) :: rest ->
              bar :=
                if (not framed) || v.number < opener_number || v.number > line
                then
                  ""
                else if v.number = opener_number then
                  "  "
                else
                  "\xe2\x94\x82 ";
              line_row v;
              if is_opener v && framed then opener_row v;
              if v.number = line then begin
                if
                  framed
                  || not (e.range.start < v.first && e.range.stop <= v.first)
                then
                  caret_row v;
                if framed then
                  bar :=
                    if !bar = "" then
                      ""
                    else
                      "  "
              end;
              note_rows v;
              ( match rest with
              | (nxt : view) :: _ ->
                  let hidden = nxt.number - v.number - 1 in
                  let elide () =
                    gutter ();
                    if in_block v.number then
                      Buffer.add_string b "\xe2\x94\x82 ";
                    Buffer.add_string b "..."
                  in
                  if hidden = 1 then
                    begin match get (v.number + 1) 0 with
                    | Some m ->
                        bar :=
                          if in_block v.number then
                            "\xe2\x94\x82 "
                          else
                            "";
                        line_row m
                    | None ->
                        elide ()
                    end
                  else if hidden > 1 then
                    elide ()
              | [] ->
                  ()
              );
              emit rest
        in
        emit shown;
        w
  in
  let n_frames = List.length frames in
  let shown_frames =
    if n_frames = max_frames + 1 then
      n_frames
    else
      max_frames
  in
  let gutter_star () =
    Buffer.add_char b '\n';
    for _ = 1 to w do
      Buffer.add_char b ' '
    done;
    Buffer.add_string b " * "
  in
  List.iteri
    (fun i ((f : context), loc) ->
      if i < shown_frames then begin
        gutter_star ();
        Buffer.add_string b "while parsing ";
        Buffer.add_string b f.name;
        Buffer.add_string b ", from ";
        match loc with
        | Some (l, _, Some c) ->
            Buffer.add_string b (string_of_int l);
            Buffer.add_char b ':';
            Buffer.add_string b (string_of_int c)
        | Some (_, _, None) | None ->
            Buffer.add_string b "byte ";
            Buffer.add_string b (string_of_int f.start)
      end else if i = shown_frames then begin
        gutter_star ();
        Buffer.add_string b "... and ";
        Buffer.add_string b (string_of_int (n_frames - shown_frames));
        Buffer.add_string b " more"
      end
    )
    (List.rev frames);
  List.iter
    (fun (n : note) ->
      gutter_star ();
      Buffer.add_string b "note:";
      add_text b n.text
    )
    loose;
  ( match e.help with
  | Some h ->
      gutter_star ();
      Buffer.add_string b "help:";
      add_text b h
  | None ->
      ()
  );
  ( match e.kind with
  | Depth_limit_exceeded _ ->
      gutter_star ();
      Buffer.add_string b
        ( if e.excerpt.stack_limit then
            "help: raise the stack limit with OCAMLRUNPARAM=l"
          else
            "help: raise ~max_depth"
        )
  | Backtrack_window_exceeded _ ->
      gutter_star ();
      Buffer.add_string b
        "help: call commit or cut earlier, or raise ~backtrack_window"
  | _ ->
      ()
  );
  Buffer.contents b

let render_error ?name ?source ?custom e =
  render ~binary:false ?name ?source ?custom e

let render_binary_error ?name ?source ?custom e =
  render ~binary:true ?name ?source ?custom e

let expected_rank = function
  | Label _ ->
      0
  | Char _ ->
      1
  | Literal _ ->
      2
  | End_of_input ->
      3
  | End_of_frame ->
      4

let compare_expected a b =
  match (a, b) with
  | Char x, Char y ->
      Int.compare (Uchar.to_int x) (Uchar.to_int y)
  | Label x, Label y | Literal x, Literal y ->
      String.compare x y
  | _ ->
      Int.compare (expected_rank a) (expected_rank b)

let no_alternative = Failed "no alternative matched"

let expected_of_far f found =
  let describe kind s =
    let payload = kind lsr 3 in
    let tag = kind land 7 in
    if tag = tag_char then
      Char (Uchar.of_int payload)
    else if tag = tag_byte then
      Literal (String.make 1 (Char.chr payload))
    else if tag = tag_literal then
      Literal
        ( if payload = 0 then
            s
          else
            String.sub s payload (String.length s - payload)
        )
    else if tag = tag_label then
      Label s
    else if tag = tag_end_of_input then
      if payload = 0 then
        End_of_input
      else
        End_of_frame
    else if tag = tag_bytes then
      Label
        ( if payload = 1 then
            "1 byte"
          else
            string_of_int payload ^ " bytes"
        )
    else if is_token_kind kind then
      Label s
    else if tag = tag_big && payload >= big_field_payload then begin
      let label, _, _ = field_mismatch payload s in
      Label label
    end else if tag = tag_big then
      Label
        ( if payload = big_bytes_payload then
            s ^ " bytes"
          else
            "at least " ^ s ^ " characters"
        )
    else
      Label
        ( if payload = 1 then
            "at least 1 character"
          else
            "at least " ^ string_of_int payload ^ " characters"
        )
  in
  let total = f.n + far_over_len f in
  if total = 1 && f.n = 1 then
    if f.k0 = none_kind then
      no_alternative
    else
      Expected { items = (describe f.k0 f.s0, []); found; more = 0 }
  else
    let items = Array.make total End_of_input in
    let n = ref 0 in
    for i = 0 to f.n - 1 do
      let k = far_item_kind f i in
      if k <> none_kind then begin
        items.(!n) <- describe k (far_item_str f i);
        incr n
      end
    done;
    ( match far_over f with
    | Some o ->
        let rec add = function
          | [] ->
              ()
          | (k, s) :: rest ->
              add rest;
              if k <> none_kind then begin
                items.(!n) <- describe k s;
                incr n
              end
        in
        add o.oitems
    | None ->
        ()
    );
    let ascii_lo = ref 0 and ascii_hi = ref 0 and ascii_top = ref 0 in
    for i = 0 to !n - 1 do
      match items.(i) with
      | Char u when Uchar.to_int u < 0x80 ->
          let c = Uchar.to_int u in
          if c < 62 then
            ascii_lo := !ascii_lo lor (1 lsl c)
          else if c < 124 then
            ascii_hi := !ascii_hi lor (1 lsl (c - 62))
          else
            ascii_top := !ascii_top lor (1 lsl (c - 124))
      | _ ->
          ()
    done;
    let kept = ref 0 in
    for i = 0 to !n - 1 do
      let e = items.(i) in
      let shadowed =
        match e with
        | Literal l when String.length l = 1 ->
            let c = Char.code l.[0] in
            if c < 62 then
              !ascii_lo land (1 lsl c) <> 0
            else if c < 124 then
              !ascii_hi land (1 lsl (c - 62)) <> 0
            else if c < 0x80 then
              !ascii_top land (1 lsl (c - 124)) <> 0
            else
              false
        | _ ->
            false
      in
      if not shadowed then begin
        items.(!kept) <- e;
        incr kept
      end
    done;
    let n = !kept in
    if n = 0 then
      no_alternative
    else if n = 1 then
      Expected { items = (items.(0), []); found; more = 0 }
    else begin
      let order = Array.make n 0 in
      for k = 1 to n - 1 do
        order.(k) <- k
      done;
      if n <= far_total_capacity then
        for k = 1 to n - 1 do
          let e = items.(k) in
          let j = ref (k - 1) in
          while !j >= 0 && compare_expected items.(order.(!j)) e > 0 do
            order.(!j + 1) <- order.(!j);
            decr j
          done;
          order.(!j + 1) <- k
        done
      else
        Array.stable_sort
          (fun i j -> compare_expected items.(i) items.(j))
          order;
      let d = ref 1 in
      for k = 1 to n - 1 do
        if compare_expected items.(order.(k)) items.(order.(!d - 1)) <> 0 then begin
          order.(!d) <- order.(k);
          incr d
        end
      done;
      let d = !d in
      let order, shown =
        if d <= far_total_capacity then
          (order, d)
        else begin
          let first = Array.sub order 0 d in
          Array.sort Int.compare first;
          let first = Array.sub first 0 far_total_capacity in
          Array.sort (fun i j -> compare_expected items.(i) items.(j)) first;
          (first, far_total_capacity)
        end
      in
      let l = ref [] in
      for k = shown - 1 downto 1 do
        l := items.(order.(k)) :: !l
      done;
      Expected { items = (items.(order.(0)), !l); found; more = d - shown }
    end

(* A frame can end inside a buffered scalar. Only the physical end of the
   stream truncates it for column counting; spare capacity is not input. *)
let rec buffered_end src len =
  match src.feed with
  | Frame { outer = Some outer; outer_len; _ } ->
      buffered_end outer outer_len
  | _ ->
      len

let found_of st ~open_end stop pos =
  if pos >= stop then
    ( ( if open_end then
          Text ""
        else
          End
      ),
      { start = pos; stop = pos }
    )
  else begin
    let p = imax pos st.base in
    let rel = p - st.base in
    let len = stop - st.base in
    let c = Bytes.unsafe_get st.input rel in
    if is_ident_char c then begin
      let k = ref 0 in
      while
        rel + !k < len
        && !k < 33
        && is_ident_char (Bytes.get st.input (rel + !k))
      do
        incr k
      done;
      if !k > 32 then
        ( Text (Bytes.sub_string st.input rel 32 ^ "..."),
          { start = p; stop = p + 32 }
        )
      else
        (Text (Bytes.sub_string st.input rel !k), { start = p; stop = p + !k })
    end else begin
      let n =
        if open_end then
          char_len ~limit:len st.input rel
        else
          char_len_to st.input rel len
      in
      let n =
        if n <= len - rel then
          n
        else if open_end then
          0
        else
          len - rel
      in
      (Text (Bytes.sub_string st.input rel n), { start = p; stop = p + n })
    end
  end

(* The length of the longest prefix of [s] that does not end inside a UTF-8
   character. *)
let whole_chars s =
  let n = String.length s in
  let j = char_start s (n - 1) in
  if j + utf8_sequence_length (Char.code s.[j]) > n then
    j
  else
    n

let token_found st ~open_end stop pos width =
  let upto = imin (pos + width) stop in
  if pos < st.base || upto <= pos then
    found_of st ~open_end stop pos
  else
    let rel = pos - st.base in
    if upto - pos > 32 then
      let text = Bytes.sub_string st.input rel 33 in
      ( Text (String.sub text 0 (char_start text 32) ^ "..."),
        { start = pos; stop = upto }
      )
    else
      let text = Bytes.sub_string st.input rel (upto - pos) in
      (* On an open stream, the rest of a character may not be read yet. *)
      let n =
        if open_end && upto < pos + width then
          whole_chars text
        else
          String.length text
      in
      if n = 0 then
        found_of st ~open_end stop pos
      else
        (Text (String.sub text 0 n), { start = pos; stop = pos + n })

let found_of_far st f pos =
  let clip = far_clip f in
  let stop = imax st.base (imin clip st.input_len) in
  let all_short = ref true and all_value = ref true and value = ref None in
  let token =
    ref
      ( match far_over f with
      | Some o ->
          List.fold_left (fun w (k, _) -> token_width w k) 0 o.oitems
      | None ->
          0
      )
  in
  for i = 0 to f.n - 1 do
    let kind = far_item_kind f i in
    let tag = kind land 7 and payload = kind lsr 3 in
    if kind <> none_kind then begin
      if not (tag = tag_bytes || (tag = tag_big && payload = big_bytes_payload))
      then
        all_short := false;
      if is_token_kind kind then begin
        token := imax !token (payload - big_token_payload);
        all_value := false
      end else if tag = tag_big && payload >= big_field_payload then begin
        let ((_, found, _) as v) = field_mismatch payload (far_item_str f i) in
        match !value with
        | None ->
            value := Some v
        | Some (_, first, _) ->
            if first <> found then all_value := false
      end else
        all_value := false
    end
  done;
  if !all_short then
    if pos >= stop then
      (End, { start = pos; stop = pos })
    else
      (Short (stop - pos), { start = pos; stop })
  else
    match !value with
    | Some (_, found, width) when !all_value ->
        (Value found, { start = pos; stop = imin stop (pos + width) })
    | _ ->
        let open_end =
          match st.source with
          | Some src ->
              (not src.eof) && stop = st.input_len && clip > st.input_len
          | None ->
              false
        in
        if !token > 0 then
          token_found st ~open_end stop pos !token
        else
          found_of st ~open_end stop pos

let scan_location input ~from ~lines ~start pos =
  let n = count_newlines input from pos in
  let start =
    if n > 0 then
      last_newline input from pos + 1
    else
      start
  in
  Some { offset = pos; line = lines + n + 1; byte_col = pos - start + 1 }

let memory_location st pos =
  if pos < 0 || pos > st.input_len then
    None
  else if st.line_index = Unindexed then
    scan_location st.input ~from:0 ~lines:0 ~start:0 pos
  else
    let idx = line_index_of st in
    if idx.scanned_up_to >= pos then
      let li = find_line idx pos in
      Some
        {
          offset = pos;
          line = idx.line_base + li + 1;
          byte_col = pos - idx.starts.(li) + 1;
        }
    else
      scan_location st.input ~from:idx.scanned_up_to
        ~lines:(idx.line_base + idx.count - 1)
        ~start:idx.starts.(idx.count - 1)
        pos

let build st ~last ~pos ?(notes = []) ?help ?(proposals = Bounded [])
    ?(stack_limit = false) kind span frames =
  let proposals = proposal_list proposals in
  let contexts =
    List.map (fun (name, start, delimited) -> { name; start; delimited }) frames
  in
  match st.source with
  | None ->
      let scanned =
        match st.line_index with
        | Unindexed ->
            0
        | Indexed _ | First_buffer _ | Deferred _ ->
            let idx = line_index_of st in
            if idx.hint > idx.scanned_up_to then
              extend_line_index idx ~base_offset:st.base st.input idx.hint;
            idx.scanned_up_to
      in
      let location = memory_location st pos in
      if not last then begin
        let reach =
          List.fold_left
            (fun m (n : note) ->
              match n.at with Some r -> imax m r.start | None -> m
            )
            pos notes
        in
        let reach = imin reach st.input_len in
        if reach > 0 then begin
          let idx = line_index_of st in
          if reach > idx.hint then idx.hint <- reach
        end
      end;
      {
        severity = `Error;
        kind;
        range = span;
        location;
        contexts;
        notes;
        help;
        proposals;
        excerpt =
          {
            shown = pending;
            kept = st.input;
            kept_len = st.input_len;
            kept_scanned = scanned;
            error_pos = pos;
            error_place = location;
            error_frames = frames;
            marks = notes;
            stack_limit;
          };
      }
  | Some src ->
      let idx = line_index_of st in
      if idx.hint > idx.scanned_up_to then
        extend_line_index idx ~base_offset:st.base st.input idx.hint;
      let shown =
        shown_of ~input:st.input ~base:st.base ~input_len:st.input_len
          ~source_open:(not src.eof)
          ~limit:(buffered_end src st.input_len - st.base)
          idx ~pos ~notes frames
      in
      let location =
        if pos >= idx.starts.(0) && pos <= st.input_len then begin
          let li = find_line idx pos in
          Some
            {
              offset = pos;
              line = idx.line_base + li + 1;
              byte_col = pos - idx.starts.(li) + 1;
            }
        end else
          None
      in
      {
        severity = `Error;
        kind;
        range = span;
        location;
        contexts;
        notes;
        help;
        proposals;
        excerpt =
          {
            shown;
            kept = Bytes.empty;
            kept_len = 0;
            kept_scanned = 0;
            error_pos = pos;
            error_place = None;
            error_frames = [];
            marks = [];
            stack_limit;
          };
      }

let extras_span pos (x : fail_extra) =
  let a =
    if x.from < 0 then
      pos
    else
      x.from
  in
  let z =
    if x.upto < 0 then
      pos
    else
      x.upto
  in
  { start = imin a z; stop = imax a z }

let error_of_far ~last st outer =
  let f = st.far in
  let pos = f.pos in
  if pos < 0 then
    failwith "Parseff: internal error: failure without a recorded position";
  let frames = outer @ far_chain st in
  match f.extra with
  | Payload e when f.special = special_user ->
      build st ~last ~pos (Custom e) { start = pos; stop = pos } frames
  | Payload_ext (e, x) when f.special = special_user ->
      let span = extras_span pos x in
      build st ~last ~pos:span.start ~notes:x.notes ?help:x.help
        ~proposals:x.proposals (Custom e) span frames
  | Payload_failure (m, x) when f.special = special_user ->
      let span = extras_span pos x in
      build st ~last ~pos:span.start ~notes:x.notes ?help:x.help
        ~proposals:x.proposals (Failed m) span frames
  | Payload_limit (limit, x) when f.special = special_user ->
      let span = extras_span pos x in
      build st ~last ~pos:span.start (Limit_exceeded { limit }) span frames
  | _ ->
      let found, span = found_of_far st f pos in
      begin match expected_of_far f found with
      | Expected _ as kind ->
          let help, notes, proposals =
            match far_over f with
            | Some o ->
                (o.ohelp, o.onotes, o.oproposals)
            | None ->
                (None, [], Bounded [])
          in
          build st ~last ~pos ~notes ?help ~proposals kind span frames
      | kind ->
          build st ~last ~pos kind { start = pos; stop = pos } frames
      end

let error_plain ?stack_limit ~last st pos kind frames =
  build st ~last ~pos ?stack_limit kind { start = pos; stop = pos } frames

let outer_contexts st pos =
  let acc = ref [] in
  for d = st.ctx_top - 1 downto 0 do
    let frame = Array.unsafe_get st.ctx d in
    let flags = frame.scope_flags in
    let start = flags lsr ctx_start_shift in
    if pos > start then
      acc :=
        (frame.scope_name, start, flags land ctx_delimited_bit <> 0) :: !acc
  done;
  !acc

let warn ?from ?upto ?(notes = []) ?help e =
  let from = range_bound "Parseff.warn" "from" from in
  let upto = range_bound "Parseff.warn" "upto" upto in
  let notes = check_notes "Parseff.warn" notes in
  let st = get_state () in
  match st.config.diag with
  | None ->
      ()
  | Some c ->
      let span =
        extras_span st.pos { from; upto; notes; help; proposals = Bounded [] }
      in
      let e =
        build st ~last:false ~pos:span.start ~notes ?help (Custom e) span
          (outer_contexts st span.start)
      in
      record_diagnostic c st { e with severity = `Warning }

let captured st start e =
  match st.config.trace with
  | None ->
      ()
  | Some f ->
      trace_emit st f (Trace_event.Captured { start; error = e })

let capture_rewind st frame saved e =
  restore_rewind_frame st frame;
  State.pop_rewind_frame st frame;
  st.far <- saved;
  captured st st.pos e;
  Stdlib.Error e

let outer_of st contexts pos =
  match contexts with `All -> outer_contexts st pos | `Inner -> []

let capture ?(release = false) ?(contexts = `All) p =
  let st = get_state () in
  let frame =
    State.push_rewind_frame st
      ( if release then
          frame_capture
        else
          frame_barrier
      )
  in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  State.hold_far st frame saved;
  match
    if st.config.diag == None then
      p ()
    else
      without_recovery st p
  with
  | v ->
      State.pop_rewind_frame st frame;
      far_merge st saved;
      Stdlib.Ok v
  | exception Fail ->
      capture_rewind st frame saved
        (error_of_far ~last:false st (outer_of st contexts st.far.pos))
  | exception exn ->
      State.pop_rewind_frame st frame;
      far_merge st saved;
      raise exn

let rec take_entries l k acc =
  if k = 0 then
    acc
  else
    match l with x :: rest -> take_entries rest (k - 1) (x :: acc) | [] -> acc

let removed_entries st frame c =
  if owns_diagnostics st c then
    in_source_order
      (take_entries c.rev (c.diag_len - State.frame_diag_len st frame) [])
  else
    []

let record_error errors st record e inner =
  match record with
  | None ->
      record_diagnostic errors st e
  | Some f ->
      f e inner

let record_of_keep errors st = function
  | None ->
      None
  | Some keep ->
      Some
        (fun e inner ->
          List.iter (fun x -> record_diagnostic errors st x) (keep e inner)
        )

let recovering_on st ~release ~contexts ~record ~progress errors ~sync parser
    hole =
  let start = st.pos in
  let frame =
    State.push_rewind_frame st
      ( if release then
          frame_capture lor frame_recovery_bit
        else
          frame_recovery
      )
  in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  State.hold_far st frame saved;
  let more pos =
    fill st ~keep_from:(State.frame_pos st frame) (pos + 1)
    || pos < st.input_len
  in
  let leave exn =
    State.pop_rewind_frame st frame;
    far_merge st (State.held_of st frame);
    raise exn
  in
  let fill_hole e =
    if open_choice st then leave Fail;
    let inner =
      match record with None -> [] | Some _ -> removed_entries st frame errors
    in
    let saved = State.held_of st frame in
    restore_rewind_frame st frame;
    State.pop_rewind_frame st frame;
    st.far <- saved;
    let base = far_copy saved in
    let back = st.pos in
    record_error errors st record e inner;
    sync ();
    if progress && st.pos = start then begin
      let target = imax start e.range.start in
      while target > st.input_len && refill_at st st.input_len st.input_len do () done;
      let p = imin target st.input_len in
      st.pos <- p;
      fill_uchar st ~keep_from:p p;
      if p < st.input_len then
        st.pos <- p + char_len_to st.input (p - st.base) (st.input_len - st.base)
    end;
    let v = hole e in
    mark_recovered st base;
    captured st back e;
    v
  in
  let caught exn pos error =
    match
      if more pos then
        Some (error ())
      else
        None
    with
    | Some e ->
        fill_hole e
    | None ->
        leave exn
    | exception other ->
        leave other
  in
  match parser () with
  | v ->
      State.pop_rewind_frame st frame;
      far_merge st (State.held_of st frame);
      v
  | exception Fail ->
      let f = st.far in
      let at =
        match f.extra with
        | (Payload_ext (_, x) | Payload_failure (_, x) | Payload_limit (_, x))
          when f.special = special_user ->
            imin f.pos (extras_span f.pos x).start
        | _ ->
            f.pos
      in
      caught Fail at (fun () ->
          error_of_far ~last:false st (outer_of st contexts st.far.pos)
      )
  | exception exn ->
      leave exn

let recovering st ~release ~contexts ~record ~progress errors ~sync parser hole
    =
  if errors.recovery_off > 0 then
    parser ()
  else
    recovering_on st ~release ~contexts ~record ~progress errors ~sync parser
      hole

let recover ?(release = false) ?(contexts = `All) ?keep ~sync parser hole =
  let st = get_state () in
  match st.config.diag with
  | Some errors when errors.recovery_off = 0 && have st 1 ->
      recovering_on st ~release ~contexts
        ~record:(record_of_keep errors st keep)
        ~progress:true errors ~sync parser hole
  | _ ->
      parser ()

let skip_nested ?atom pairs stop =
  let st = get_state () in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  let rec close_of c = function
    | [] ->
        None
    | (o, k) :: rest ->
        if o = c then
          Some k
        else
          close_of c rest
  in
  let rec drop_through c = function
    | [] ->
        None
    | k :: rest ->
        if k = c then
          Some rest
        else
          drop_through c rest
  in
  let rec go stack =
    if have st 1 then begin
      let start = st.pos in
      (match atom with Some a -> ignore (optional a) | None -> ());
      if st.pos <> start then
        go stack
      else
        let c = char_at st start in
        match (close_of c pairs, stack) with
        | Some k, top :: rest when k = c && top = c ->
            st.pos <- start + 1;
            go rest
        | Some k, _ ->
            st.pos <- start + 1;
            go (k :: stack)
        | None, _ ->
            if List.exists (fun (_, k) -> k = c) pairs then
              begin match drop_through c stack with
              | Some rest ->
                  st.pos <- start + 1;
                  go rest
              | None ->
                  ()
              end
            else if stack == [] && stop c then
              ()
            else begin
              st.pos <- start + 1;
              go stack
            end
    end
  in
  match go [] with
  | () ->
      if st.far != saved then st.far <- saved
  | exception exn ->
      far_merge st saved;
      raise exn

let far_from st start =
  let saved = st.far in
  if saved != far_none && saved.pos <> start then st.far <- far_none;
  saved

let far_back st saved = if st.far != saved then far_merge st saved

let failed_at st start = st.far.pos = start

let require_on st errors parser missing =
  let start = st.pos in
  let frame = State.push_rewind_frame st frame_recovery in
  let saved = st.far in
  if saved != far_none then st.far <- far_none;
  State.hold_far st frame saved;
  match parser () with
  | v ->
      State.pop_rewind_frame st frame;
      far_merge st (State.held_of st frame);
      v
  | exception Fail when failed_at st start ->
      if open_choice st then begin
        State.pop_rewind_frame st frame;
        far_merge st (State.held_of st frame);
        raise_notrace Fail
      end;
      let saved = State.held_of st frame in
      if saved.pos = start then begin
        let own = st.far in
        st.far <- saved;
        far_merge st own
      end;
      let e = error_of_far ~last:false st (outer_of st `All st.far.pos) in
      restore_rewind_frame st frame;
      State.pop_rewind_frame st frame;
      st.far <-
        ( if saved.pos = start then
            far_none
          else
            saved
        );
      let base = far_copy saved in
      record_diagnostic errors st e;
      let v = missing e in
      mark_recovered st base;
      captured st start e;
      v
  | exception exn ->
      State.pop_rewind_frame st frame;
      far_merge st (State.held_of st frame);
      raise exn

let require parser missing =
  let st = get_state () in
  match st.config.diag with
  | Some errors when errors.recovery_off = 0 ->
      require_on st errors parser missing
  | _ ->
      parser ()

let skip_char st =
  let p = st.pos in
  fill_uchar st ~keep_from:p p;
  st.pos <- p + char_len_to st.input (p - st.base) (st.input_len - st.base)

exception Not_an_element

let list_on st errors ~release ~contexts ~keep ~sep ~trailing ~close ~sync
    element hole =
  let record = record_of_keep errors st keep in
  let closed () = (not (have st 1)) || look_ahead close in
  let item () =
    if not (have st 1) then
      element ()
    else
      recovering st ~release ~contexts ~record ~progress:(Option.is_none sep)
        errors ~sync element hole
  in
  let rec attempt ?(again = item) frame f =
    match f () with
    | v ->
        Some v
    | exception Fail when State.frame_replayable st frame ->
        restore_rewind_frame st frame;
        State.clear_recovered st frame;
        attempt frame (fun () -> without_recovery st again)
    | exception Fail when not (State.frame_committed st frame) ->
        restore_rewind_frame st frame;
        State.pop_rewind_frame st frame;
        None
    | exception exn ->
        State.pop_rewind_frame st frame;
        raise exn
  in
  let guarded frame f =
    match f () with
    | v ->
        v
    | exception exn ->
        State.pop_rewind_frame st frame;
        raise exn
  in
  let unrecovered () = without_recovery st element in
  let plain_step ~expected frame =
    let saved = st.far in
    if not expected then begin
      if saved != far_none then st.far <- far_none;
      State.hold_far st frame saved
    end;
    match unrecovered () with
    | v ->
        far_back st (State.held_of st frame);
        State.release_far st frame;
        Some v
    | exception Fail when not (State.frame_committed st frame) ->
        if not expected then st.far <- State.held_of st frame;
        restore_rewind_frame st frame;
        State.pop_rewind_frame st frame;
        None
    | exception exn ->
        far_back st (State.held_of st frame);
        State.pop_rewind_frame st frame;
        raise exn
  in
  let inserted base at e =
    mark_recovered st base;
    record_error errors st record e [];
    captured st at e
  in
  let rec steps acc =
    let start = st.pos in
    if closed () then
      let frame = State.push_rewind_frame st frame_step in
      match plain_step ~expected:false frame with
      | None ->
          List.rev acc
      | Some v ->
          if st.pos <> start then (
            State.pop_rewind_frame st frame;
            steps (v :: acc)
          ) else (
            restore_rewind_frame st frame;
            State.pop_rewind_frame st frame;
            List.rev acc
          )
    else
      let recorded = errors.diag_len in
      let frame = State.push_rewind_frame st frame_step in
      match attempt frame item with
      | None ->
          List.rev acc
      | Some v ->
          if st.pos <> start then (
            State.pop_rewind_frame st frame;
            steps (v :: acc)
          ) else if errors.diag_len = recorded then (
            restore_rewind_frame st frame;
            State.pop_rewind_frame st frame;
            List.rev acc
          ) else begin
            State.pop_rewind_frame st frame;
            allow_recovery st;
            sync ();
            if st.pos = start && have st 1 then skip_char st;
            mark_recovered st (far_copy st.far);
            steps (v :: acc)
          end
  in
  let rec first s =
    let start = st.pos in
    if closed () then begin
      let frame = State.push_rewind_frame st frame_step in
      match plain_step ~expected:true frame with
      | Some v ->
          State.pop_rewind_frame st frame;
          after ~empty:(st.pos = start) s [ v ]
      | None ->
          []
    end else
      let frame = State.push_rewind_frame st frame_step in
      match attempt frame item with
      | None ->
          []
      | Some v ->
          State.pop_rewind_frame st frame;
          after ~empty:(st.pos = start) s [ v ]
  and after ~empty s acc =
    let at = st.pos in
    let saved = far_from st at in
    let frame = State.push_rewind_frame st frame_step in
    if st.far == far_none then State.hold_far st frame saved;
    match optional s with
    | Some _ ->
        let el = st.pos in
        far_back st (State.held_of st frame);
        State.release_far st frame;
        if empty && el = at then begin
          restore_rewind_frame st frame;
          State.pop_rewind_frame st frame;
          List.rev acc
        end else if trailing && guarded frame closed then
          match plain_step ~expected:false frame with
          | None ->
              ignore (optional s);
              List.rev acc
          | Some v ->
              if st.pos <> at then (
                State.pop_rewind_frame st frame;
                after ~empty:(st.pos = el) s (v :: acc)
              ) else (
                restore_rewind_frame st frame;
                State.pop_rewind_frame st frame;
                List.rev acc
              )
        else
          let recorded = errors.diag_len in
          let again () =
            ignore (s ());
            item ()
          in
          begin match attempt ~again frame item with
          | None ->
              if trailing then ignore (optional s);
              List.rev acc
          | Some v ->
              if st.pos <> at then (
                State.pop_rewind_frame st frame;
                after ~empty:(st.pos = el) s (v :: acc)
              ) else if errors.diag_len = recorded then (
                restore_rewind_frame st frame;
                State.pop_rewind_frame st frame;
                List.rev acc
              ) else (
                State.pop_rewind_frame st frame;
                allow_recovery st;
                mark_recovered st (far_copy st.far);
                List.rev (v :: acc)
              )
          end
    | None ->
        let saved = State.held_of st frame in
        State.pop_rewind_frame st frame;
        if closed () then begin
          far_back st saved;
          List.rev acc
        end else if empty then begin
          far_back st saved;
          allow_recovery st;
          List.rev acc
        end else
          let e =
            error_of_far ~last:false st (outer_of st contexts st.far.pos)
          in
          far_back st saved;
          missing_separator s acc at e
    | exception exn ->
        let saved = State.held_of st frame in
        State.pop_rewind_frame st frame;
        far_back st saved;
        raise exn
  and missing_separator s acc at e =
    allow_recovery st;
    let base = far_copy st.far in
    let at_start = ref false in
    let element () =
      match element () with
      | v ->
          v
      | exception Fail ->
          at_start := failed_at st at;
          raise_notrace Fail
    in
    let record e inner =
      if !at_start then raise Not_an_element;
      record_error errors st record e inner
    in
    let frame = State.push_rewind_frame st frame_barrier in
    match
      recovering st ~release ~contexts ~record:(Some record) ~progress:false
        errors ~sync element hole
    with
    | v ->
        State.pop_rewind_frame st frame;
        inserted base at e;
        if st.pos = at then
          List.rev (v :: acc)
        else
          after ~empty:false s (v :: acc)
    | exception Fail ->
        restore_rewind_frame st frame;
        State.pop_rewind_frame st frame;
        st.far <- base;
        List.rev acc
    | exception Not_an_element ->
        State.pop_rewind_frame st frame;
        sync ();
        if st.pos > at then begin
          inserted base at e;
          after ~empty:false s acc
        end else begin
          st.far <- base;
          List.rev acc
        end
    | exception exn ->
        State.pop_rewind_frame st frame;
        raise exn
  in
  match sep with None -> steps [] | Some s -> first s

let list ?(release = false) ?(contexts = `All) ?keep ?sep ?(trailing = false)
    ~close ~sync element hole =
  let st = get_state () in
  match st.config.diag with
  | Some errors when errors.recovery_off = 0 && not (open_choice st) ->
      list_on st errors ~release ~contexts ~keep ~sep ~trailing ~close ~sync
        element hole
  | _ -> (
      match sep with
      | None ->
          many element
      | Some s ->
          let xs = sep_by element s in
          if trailing && xs <> [] then ignore (optional s);
          xs
    )

let resume_at st pos e =
  st.pos <- imax st.base (imin pos st.input_len);
  Stdlib.Error e

let run_detailed st ~all thunk =
  let previous = State.enter st in
  match
    match
      let v = thunk () in
      if all then end_of_input ();
      v
    with
    | v ->
        Stdlib.Ok v
    | exception Fail ->
        resume_at st st.far.pos (error_of_far ~last:true st [])
    | exception Depth_limit_exceeded (limit, stack_limit, a) ->
        resume_at st a.at
          (error_plain ~stack_limit ~last:true st a.at
             (Depth_limit_exceeded { limit })
             a.open_frames
          )
    | exception Backtrack_window_exceeded (info, a) ->
        resume_at st a.at
          (error_plain ~last:true st a.at
             (Backtrack_window_exceeded
                { limit = info.limit; oldest = info.oldest }
             )
             a.open_frames
          )
  with
  | r ->
      State.leave st previous;
      r
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      State.leave st previous;
      Printexc.raise_with_backtrace exn bt

let with_diagnostics st ~all thunk (c : diagnostics) =
  if not (Atomic.compare_and_set c.busy false true) then
    invalid_arg "Parseff: these diagnostics are in use by another parse";
  diagnostics_reset c;
  match run_detailed st ~all thunk with
  | r ->
      Atomic.set c.busy false;
      r
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      Atomic.set c.busy false;
      Printexc.raise_with_backtrace exn bt

let run st ~consume parser =
  let all = match consume with `Partial -> false | `All -> true in
  match st.config.diag with
  | None ->
      run_detailed st ~all parser
  | Some c ->
      with_diagnostics st ~all parser c

let parse ?(max_depth = 128) ?diagnostics ?trace ?(consume = `All) input
    (parser : unit -> 'a) =
  check_max_depth "parse" max_depth;
  run (State.for_input ~input ~max_depth ~trace ~diagnostics) ~consume parser

let run_source ~copy st src ~consume parser =
  match run st ~consume parser with
  | r ->
      Input_window.keep_unread ~copy st src;
      r
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      Input_window.detach_pending_prefix st src;
      Input_window.keep_unread ~copy:false st src;
      Printexc.raise_with_backtrace exn bt

let acquire_source name (src : Byte_source.t) window =
  if src.window <> 0 then
    invalid_arg ("Parseff." ^ name ^ ": the source is in use by another parse");
  src.window <- window

let release_source (src : Byte_source.t) v =
  (* Read-ahead is already in [unread]. Only a suffix not yet handed to
     the parser needs to keep the producer's buffer alive. *)
  ( match src.feed with
  | Chunks (c, _)
    when c.pending_pos > 0 && c.pending_pos = String.length c.pending ->
      c.pending <- "";
      c.pending_pos <- 0
  | Bigstrings b when b.slice_pos > 0 && b.slice_pos = b.slice_stop ->
      b.slice <- Byte_source.empty_bigstring;
      b.slice_pos <- 0;
      b.slice_stop <- 0
  | _ ->
      ()
  );
  src.window <- 0;
  v

let release_source_exn (src : Byte_source.t) exn =
  let bt = Printexc.get_raw_backtrace () in
  release_source src ();
  Printexc.raise_with_backtrace exn bt

let parse_source ?(max_depth = 128)
    ?(backtrack_window = default_backtrack_window) ?diagnostics ?trace
    ?(consume = `All) (src : Byte_source.t) (parser : unit -> 'a) =
  check_max_depth "Source.parse" max_depth;
  check_backtrack_window backtrack_window;
  acquire_source "Source.parse" src backtrack_window;
  match
    let st = State.for_source ~src ~max_depth ~trace ~diagnostics in
    run_source ~copy:true st src ~consume parser
  with
  | v ->
      release_source src v
  | exception exn ->
      release_source_exn src exn

let no_progress st start ~held idle_at =
  if st.pos <> start then
    false
  else if held && !idle_at <> start then begin
    idle_at := start;
    false
  end else
    true

let parse_source_each ?(max_depth = 128)
    ?(backtrack_window = default_backtrack_window) ?diagnostics ?trace ?pending
    (src : Byte_source.t) (parser : unit -> 'a) =
  check_max_depth "Source.parse_each" max_depth;
  check_backtrack_window ~name:"Source.parse_each" backtrack_window;
  let current = ref State.none in
  let stamp = ref (-1) in
  let idle_at = ref (-1) in
  let state () =
    if src.stamp <> !stamp then begin
      current := State.for_source ~src ~max_depth ~trace ~diagnostics;
      idle_at := -1
    end;
    !current
  in
  let held = ref false in
  let element () =
    let st = !current in
    if have st 1 then begin
      Input_window.detach_pending_prefix st src;
      Some (parser ())
    end else
      match pending with
      | Some pending when pending () ->
          held := true;
          Some (parser ())
      | _ ->
          None
  in
  let forced = ref 0 in
  let ended = ref false in
  let raised = ref false in
  let finish st =
    ended := true;
    Input_window.keep_unread ~copy:true st src;
    current := State.none
  in
  let rec node i () =
    if !raised then
      invalid_arg
        "Parseff.Source.parse_each: the sequence stopped after an exception";
    if !forced <> i then
      invalid_arg "Parseff.Source.parse_each: a node was forced twice";
    if !ended then begin
      forced := i + 1;
      Option.iter diagnostics_clear diagnostics;
      Seq.Nil
    end else begin
      acquire_source "Source.parse_each" src backtrack_window;
      match next () with
      | v ->
          release_source src v
      | exception exn ->
          current := State.none;
          release_source_exn src exn
    end
  and next () =
    incr forced;
    let st = state () in
    if st.far != far_none then st.far <- far_none;
    let start = st.pos in
    held := false;
    raised := true;
    if start < st.input_len then
      deliver st start (run_source ~copy:false st src ~consume:`Partial parser)
    else
      match run_source ~copy:false st src ~consume:`Partial element with
      | Ok None ->
          raised := false;
          finish st;
          Seq.Nil
      | Ok (Some v) ->
          deliver st start (Ok v)
      | Error _ as e ->
          deliver st start e
  and deliver st start result =
    stamp := src.stamp;
    raised := false;
    let result =
      match result with
      | Ok _ when no_progress st start ~held:!held idle_at ->
          finish st;
          Error
            (error_plain ~last:false st start
               (Failed "the parser consumed no input") []
            )
      | Ok _ ->
          result
      | Error _ ->
          finish st;
          result
    in
    Seq.Cons (result, node !forced)
  in
  node 0

type 'a step = Await | Done of ('a * string, error) Stdlib.result

type 'r status =
  | Fresh of chunks * (unit -> 'r)
  | Waiting of (string, 'r status) Effect.Deep.continuation
  | Running
  | Ended
  | Finished of 'r

type 'r pushed = { mutable status : 'r status; closed : bool ref }

type 'a partial = 'a step pushed

let start body =
  match body () with
  | r ->
      Finished r
  | exception exn ->
      Printexc.raise_with_backtrace exn (Printexc.get_raw_backtrace ())
  | effect Need, k ->
      Waiting k

let leftover st c =
  let buffered = st.input_len - st.pos in
  let rest = String.length c.pending - c.pending_pos in
  (* The last chunk starts at [input_len - pending_pos], even after a
     refill has dropped earlier bytes. *)
  if buffered = c.pending_pos then
    c.pending
  else if rest = 0 then
    slice st st.pos buffered
  else begin
    let buf = Bytes.create (buffered + rest) in
    Bytes.blit st.input (st.pos - st.base) buf 0 buffered;
    Bytes.blit_string c.pending c.pending_pos buf buffered rest;
    Bytes.unsafe_to_string buf
  end

let parse_partial ?(max_depth = 128)
    ?(backtrack_window = default_backtrack_window) ?diagnostics ?trace
    (parser : unit -> 'a) : 'a partial =
  check_max_depth "Push.parse" max_depth;
  check_backtrack_window ~name:"Push.parse" backtrack_window;
  let t = { status = Ended; closed = ref false } in
  let c = { pending = ""; pending_pos = 0 } in
  let src =
    Byte_source.make ~initial:"" ~window:backtrack_window (Pushed (c, t.closed))
  in
  let st = State.for_source ~src ~max_depth ~trace ~diagnostics in
  t.status <-
    Fresh
      ( c,
        fun () ->
          match run st ~consume:`Partial parser with
          | Ok v ->
              Done (Ok (v, leftover st c))
          | Error _ as e ->
              Done e
      );
  t

let in_parser name =
  if State.current () != State.none then
    invalid_arg ("Parseff." ^ name ^ ": called from inside a parser")

let resume t status chunk closed await =
  if closed then t.closed := true;
  t.status <- Running;
  match
    match status with
    | Fresh (c, body) ->
        c.pending <- chunk;
        start body
    | Waiting k ->
        Effect.Deep.continue k chunk
    | Running | Ended | Finished _ ->
        assert false
  with
  | Waiting _ as r ->
      t.status <- r;
      await
  | Finished r ->
      t.status <- Ended;
      r
  | Fresh _ | Running | Ended ->
      assert false
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      t.status <- Ended;
      Printexc.raise_with_backtrace exn bt

let step name t chunk closed await =
  match t.status with
  | (Fresh _ | Waiting _) as status -> (
      in_parser name;
      match status with
      | Waiting _ when (not closed) && String.length chunk = 0 ->
          await
      | _ ->
          resume t status chunk closed await
    )
  | Running ->
      invalid_arg ("Parseff." ^ name ^ ": called from its own parser")
  | Ended | Finished _ ->
      invalid_arg ("Parseff." ^ name ^ ": the parse is done")

let cancel_pushed name t =
  match t.status with
  | Ended | Finished _ ->
      ()
  | Running ->
      invalid_arg ("Parseff." ^ name ^ ": called from its own parser")
  | Fresh _ ->
      in_parser name;
      t.status <- Ended
  | Waiting k -> (
      in_parser name;
      t.closed := true;
      t.status <- Running;
      match Effect.Deep.discontinue k Cancelled with
      | Finished _ | (exception Cancelled) ->
          t.status <- Ended
      | Waiting _ | Fresh _ | Running | Ended ->
          assert false
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          t.status <- Ended;
          Printexc.raise_with_backtrace exn bt
    )

let feed t chunk = step "Push.feed" t chunk false Await

let finish t =
  match step "Push.finish" t "" true Await with
  | Done r ->
      r
  | Await ->
      assert false

let cancel t = cancel_pushed "Push.cancel" t

module Each_step = struct
  type t = Await | Stopped of string | Error of error | Ended
end

let parse_chunks_each ?(max_depth = 128)
    ?(backtrack_window = default_backtrack_window) ?diagnostics ?trace ?pending
    ~on_value (parser : unit -> 'a) =
  check_max_depth "Push.parse_each" max_depth;
  check_backtrack_window ~name:"Push.parse_each" backtrack_window;
  let t = { status = Ended; closed = ref false } in
  let c = { pending = ""; pending_pos = 0 } in
  let src =
    Byte_source.make ~initial:"" ~window:backtrack_window (Pushed (c, t.closed))
  in
  let st = State.for_source ~src ~max_depth ~trace ~diagnostics in
  let in_on_value = ref false in
  let held = ref false in
  let idle_at = ref (-1) in
  let element () =
    if have st 1 then
      Some (parser ())
    else
      match pending with
      | Some pending when pending () ->
          held := true;
          Some (parser ())
      | _ ->
          None
  in
  let wait () =
    if st.pos = st.input_len && c.pending_pos = String.length c.pending then
      accept_chunk c (pushed_next t.closed)
  in
  let rec loop () =
    wait ();
    if st.far != far_none then st.far <- far_none;
    let start = st.pos in
    held := false;
    if start < st.input_len then
      match run st ~consume:`Partial parser with
      | Ok v ->
          deliver start v
      | Error e ->
          Each_step.Error e
    else
      match run st ~consume:`Partial element with
      | Ok None ->
          Each_step.Ended
      | Ok (Some v) ->
          deliver start v
      | Error e ->
          Each_step.Error e
  and deliver start v =
    if no_progress st start ~held:!held idle_at then
      Each_step.Error
        (error_plain ~last:false st start
           (Failed "the parser consumed no input") []
        )
    else begin
      in_on_value := true;
      match on_value v with
      | `Continue ->
          in_on_value := false;
          loop ()
      | `Stop ->
          in_on_value := false;
          Each_step.Stopped (leftover st c)
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          in_on_value := false;
          Printexc.raise_with_backtrace exn bt
    end
  in
  t.status <- Fresh (c, loop);
  let outside_on_value () =
    if !in_on_value then
      invalid_arg "Parseff.Push.parse_each: called from on_value"
  in
  let push chunk =
    outside_on_value ();
    match chunk with
    | Some s ->
        step "Push.parse_each" t s false Each_step.Await
    | None ->
        step "Push.parse_each" t "" true Each_step.Await
  in
  let cancel () =
    outside_on_value ();
    cancel_pushed "Push.parse_each" t
  in
  (push, cancel)

module Ref = struct
  type 'a t = 'a cell

  let create value = { value; owner = idle_token; mark = 0 }
  let get c = c.value

  let set c value =
    let st = State.current () in
    let (Undo top) = st.trail in
    let token =
      if top.token != idle_token || st.trail == not_running then
        top.token
      else begin
        let token = ref true in
        st.trail <-
          Undo
            {
              cell = dummy_cell;
              old = ();
              depth = top.depth;
              token;
              next = running_empty;
            };
        token
      end
    in
    let owner = c.owner in
    if owner != token then begin
      if !owner then
        invalid_arg
          ( if st == State.none then
              "Parseff.Ref.set: the cell belongs to a running parse, and this \
               call is outside that parse, for example in a function given to \
               an Iter function or to ~trace"
            else
              "Parseff.Ref.set: another running parse uses this cell"
          );
      c.owner <- token;
      c.mark <- 0
    end;
    let top = st.frames_top in
    if top > 0 && c.mark <= State.frame_trail_depth_below st top then begin
      let next = st.trail in
      let (Undo u) = next in
      if State.trail_cut_allowed st u.depth then u.next <- running_empty;
      let depth = u.depth + 1 in
      c.mark <- depth;
      st.trail <- Undo { cell = c; old = c.value; depth; token; next }
    end;
    c.value <- value

  (* On an exception the frames [p] pushed are gone, and [set c value]
     already recorded [c] in the current frame if a backtrack can reach it, so
     a plain write is enough and keeps failing branches cheap. *)
  let with_value c value p =
    let old = c.value in
    set c value;
    match p () with
    | result ->
        set c old;
        result
    | exception exn ->
        c.value <- old;
        raise exn
end

module Slice = struct
  type t = span

  let to_string = span_to_string
  let length = span_length
  let get = span_get
  let blit = span_blit
  let take_while = take_while_span
  let take_while_in = take_while_span_in
  let sep_by_take = sep_by_take_span
  let recognize = recognize_span
  let take = take_span
  let of_string = span_of_string
  let equal = span_equal
  let hash = span_hash
end

module Source = struct
  include Byte_source

  let offset (src : t) = src.offset

  let parse = parse_source
  let parse_each = parse_source_each
end

module Push = struct
  type nonrec 'a t = 'a partial

  type nonrec 'a step = 'a step =
    | Await
    | Done of ('a * string, error) Stdlib.result

  type each_step = Each_step.t =
    | Await
    | Stopped of string
    | Error of error
    | Ended

  let parse = parse_partial
  let feed = feed
  let finish = finish
  let cancel = cancel
  let parse_each = parse_chunks_each
end

type trace_event +=
  | Enter = Trace_event.Enter
  | Return = Trace_event.Return
  | Fail = Trace_event.Fail
  | Captured = Trace_event.Captured
