type 'a key = 'a Modes.Portable.t Domain.Safe.DLS.key

(* Domain.Safe.DLS hands out values as contended and requires portable
   closures. A DLS value is only ever read by the domain that owns it, so
   restoring uncontended access and marking the initialiser portable is sound. *)
let new_key make =
  let make = Obj.magic_portable make in
  Domain.Safe.DLS.new_key (fun () ->
      { Modes.Portable.portable = Obj.magic_portable (make ()) }
  )

let[@inline always] get key =
  Obj.magic_uncontended (Domain.Safe.DLS.get key).Modes.Portable.portable

let register_printer printer = Printexc.Safe.register_printer printer
