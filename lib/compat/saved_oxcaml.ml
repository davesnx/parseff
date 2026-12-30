type ('line_index, 'source, 'rewind_frames) state = {
  mutable input : string;
  mutable pos : int;
  mutable input_len : int;
  mutable max_depth : int;
  mutable current_depth : int;
  mutable diagnostics_rev : (int * Obj.t) list;
  mutable line_index : 'line_index;
  mutable source : 'source;
  mutable rewind_frames : 'rewind_frames;
  mutable source_pins : int list;
  mutable backtrack_window : int option;
  mutable active : bool;
}

type ('line_index, 'source, 'rewind_frames) t = {
  global_ saved_input : string;
  global_ saved_pos : int;
  global_ saved_input_len : int;
  global_ saved_max_depth : int;
  global_ saved_current_depth : int;
  global_ saved_diagnostics_rev : (int * Obj.t) list;
  global_ saved_line_index : 'line_index;
  global_ saved_source : 'source;
  global_ saved_rewind_frames : 'rewind_frames;
  global_ saved_source_pins : int list;
  global_ saved_backtrack_window : int option;
  global_ saved_active : bool;
}

let save (t : ('line_index, 'source, 'rewind_frames) state) =
  exclave_ stack_ {
    saved_input = t.input;
    saved_pos = t.pos;
    saved_input_len = t.input_len;
    saved_max_depth = t.max_depth;
    saved_current_depth = t.current_depth;
    saved_diagnostics_rev = t.diagnostics_rev;
    saved_line_index = t.line_index;
    saved_source = t.source;
    saved_rewind_frames = t.rewind_frames;
    saved_source_pins = t.source_pins;
    saved_backtrack_window = t.backtrack_window;
    saved_active = t.active;
  }
