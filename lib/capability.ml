(* CapabilityMask bits and the canonical transition truth table.
   Copied 1:1 from sci/src/common/capability.zig: the mask is a u16,
   bit values are part of the public contract (TrapReport carries
   expected/actual masks), and TRUTH_TABLE is the normative
   specification the Referee implements imperatively. *)

let mask_uninitialized = 0x0000
let mask_active = 0x0001
let mask_locked_read = 0x0002
let mask_locked_mut = 0x0004
let mask_consumed = 0x0008
let mask_borrow_view = 0x0010
let mask_ffi_borrow = 0x0020
let mask_untracked = 0x0040
let mask_fallible = 0x0080
let mask_immutable = 0x0100
let mask_interior_ptr = 0x0200
let mask_owns_children = 0x0400

let mask_name = function
  | 0x0000 -> "Uninitialized"
  | 0x0001 -> "Active"
  | 0x0002 -> "Locked_Read"
  | 0x0004 -> "Locked_Mut"
  | 0x0008 -> "Consumed"
  | 0x0010 -> "BorrowView"
  | 0x0020 -> "FfiBorrow"
  | 0x0040 -> "Untracked"
  | 0x0080 -> "Fallible"
  | 0x0100 -> "Immutable"
  | 0x0200 -> "InteriorPtr"
  | 0x0400 -> "OwnsChildren"
  | _ -> "Composite"

type cap_op =
  | Op_alloc | Op_borrow_read | Op_borrow_mut | Op_borrow_read_again
  | Op_move | Op_release_borrow | Op_release_own | Op_ffi_raw_cast
  | Op_ffi_assume_safe | Op_ffi_assume_borrow | Op_transfer_own

type transition = {
  prev_mask : int;
  op : cap_op;
  legal : bool;
  new_mask : int;
  trap : Trap.t option;
}

let truth_table =
  [ { prev_mask = 0x00; op = Op_alloc; legal = true; new_mask = 0x01; trap = None };
    { prev_mask = 0x01; op = Op_borrow_read; legal = true; new_mask = 0x02; trap = None };
    { prev_mask = 0x01; op = Op_borrow_mut; legal = true; new_mask = 0x04; trap = None };
    { prev_mask = 0x02; op = Op_borrow_read_again; legal = true; new_mask = 0x02; trap = None };
    { prev_mask = 0x02; op = Op_borrow_mut; legal = false; new_mask = 0x00; trap = Some Trap.Read_write_conflict };
    { prev_mask = 0x04; op = Op_borrow_read; legal = false; new_mask = 0x00; trap = Some Trap.Borrow_conflict };
    { prev_mask = 0x04; op = Op_borrow_mut; legal = false; new_mask = 0x00; trap = Some Trap.Double_mutable_borrow };
    { prev_mask = 0x04; op = Op_move; legal = false; new_mask = 0x00; trap = Some Trap.Borrow_conflict };
    { prev_mask = 0x01; op = Op_move; legal = true; new_mask = 0x08; trap = None };
    { prev_mask = 0x08; op = Op_alloc; legal = false; new_mask = 0x00; trap = Some Trap.Use_after_move };
    { prev_mask = 0x11; op = Op_release_borrow; legal = true; new_mask = 0x01; trap = None };
    { prev_mask = 0x01; op = Op_release_own; legal = true; new_mask = 0x08; trap = None };
    { prev_mask = 0x40; op = Op_ffi_raw_cast; legal = true; new_mask = 0x40; trap = None };
    { prev_mask = 0x40; op = Op_ffi_assume_safe; legal = true; new_mask = 0x01; trap = None };
    { prev_mask = 0x40; op = Op_ffi_assume_borrow; legal = true; new_mask = 0x33; trap = None };
    { prev_mask = 0x100; op = Op_alloc; legal = true; new_mask = 0x100; trap = None };
    { prev_mask = 0x200; op = Op_move; legal = true; new_mask = 0x200; trap = None };
    { prev_mask = 0x01; op = Op_transfer_own; legal = true; new_mask = 0x08; trap = None };
    { prev_mask = 0x10; op = Op_transfer_own; legal = false; new_mask = 0x00; trap = Some Trap.Transfer_into_borrow };
    { prev_mask = 0x101; op = Op_transfer_own; legal = false; new_mask = 0x00; trap = Some Trap.Transfer_into_immutable } ]

let lookup prev op =
  let rec go = function
    | [] -> None
    | t :: r -> if t.prev_mask = prev && t.op = op then Some t else go r
  in
  go truth_table
