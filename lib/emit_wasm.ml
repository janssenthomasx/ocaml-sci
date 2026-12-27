(* SA -> WebAssembly backend (Sunny, 2026-12-26; user order
   overrides the ASM-only scope note in AGENTS.md).
   Cluster 1: integer scalars.  Cluster 2: linear memory
   (wasm32 only, no WasmGC/JS-string per BEAR ruling).
   Memory layout: 0..1024 null guard + reserved static area
   (no statics yet, heap never overlaps it), heap bump from
   1024, 8-aligned, zero-filled, memory.grow on demand.
   Word = i64 (tagged int unchanged); ptr = i64 register
   holding a zero-extended i32 linear offset; null = 0.
   Bounds violations trap, never wrap.  Release is a no-op
   (bump never reclaims; page-growth debt disclosed).
   Cluster 3 (xiaohuoche, 2026-12-26): control flow via
   basic-block dispatch (loop + br_table on a pc local; all
   values live in locals so void branches are stack-balanced
   by construction -- switch is an eq+br chain in SA, the
   MoonBit unit-drop discipline clean-room), fallible
   results as multi-value (status i64, value) mirroring the
   ASM eax/rdx convention, panic mirroring the ASM exn flag
   in exported globals (SA exception vs wasm trap vs JS
   throw stay three distinct classes; try_table deferred,
   see evidence), static consts packed in a data segment
   from 1024 with heap start = max(1024, align8(static end)).
   Cluster 3b (xiaohuoche, 2026-12-26): extern capability
   imports -- on-demand registry (only called externs are
   imported; MoonBit add_import idea clean-room), capability
   mask aligned with cap-dump (Cap_contract.extern_cap_mask
   plus declared cap tokens) encoded in the import module
   name (sa / sa_cap_fs / sa_cap_net / sa_cap_fs_net) so an
   ungranted capability fails instantiation loudly (LinkError,
   never a silent stub); a sa.capability custom section lists
   each extern and the required mask.  JS glue (emit_glue)
   only marshals: grant check, host-throw wrapping (JS throw
   stays distinct from SA exception / wasm trap), ptr+len
   UTF-8 readString, i64 BigInt tag/untag.  Float load/store
   and f64 scalar ops landed here too.
   Cluster 4 (xiaohuoche, 2026-12-26): shrink in BEAR order
   -- reachability (Dce.Full roots main/@export/@ffi_wrapper;
   no root = library unit, nothing provably dead), then
   capability-sensitive equivalent-definition dedup (extern
   name + capability mask in the equivalence key, so imports
   differing only by capability never merge; MoonBit
   elim-equivalent-definitions idea clean-room), then
   single-use inline, then recheck to a fixed point.  Each
   stage is separately emittable (emit_wasm_stage 0..4) for
   A/B size + differential readings.  Atomics lower to plain
   load/store/RMW sequences: memory is exported non-shared
   and no thread cluster exists, so no second agent can
   observe ordering; if shared memory ever lands this must
   switch to real atomic instructions.  Anything outside
   the clusters fails loudly.
   Cluster 5 (xiaohuoche, 2026-12-26): ADT / closure layout
   (MoonBit layout ideas clean-room, linear-memory form).
   Layout spec (all words i64, objects 8-aligned):
   - ADT/enum object: {tag, payload...}; tag word =
     kind<<56 | ctor_tag (ctor_tag < 2^56).  Small-scalar
     kind codes reserved in the tag space: 0=int 1=bool
     2=char 3=byte 4=tag 5=option-char 6=unit 7=ptr;
     payload words inline from offset 8, one word per field
     (narrow fields keep their load/store width discipline).
   - Struct object: fields inline in declaration order,
     one word per field unless packed via @const struct.
   - Array object: {len, cap, elems...}; elems from
     offset 16, element stride = element width rounded up
     to 8 for word elements (predefined word/i32/f64
     layouts; other widths by stride generation).
   - Closure object: {code_index, ncaptures, captures...};
     code_index is the wasm table index (imports first,
     then defined, module order); captures inline from
     offset 16.  call_indirect loads code_index with the
     base-range nail, range-checks it against the table
     size (forged closure traps, never wraps), then
     call_indirect.  Vtable @const slots point at static
     closure objects {code_index, 0}; @const struct packs
     its bytes into the static data segment.  Host side:
     glue makeClosure(name|index, captures) bump-allocates
     a closure object via the exported sa_heap_ptr global;
     arenaCheckpoint/arenaRestore save/restore that global
     (minimal arena checkpoint; SA Release stays a no-op
     and stack/arena alloc still bump -- debt disclosed).
   - Memory: maximum 16384 pages (1 GiB) declared and
     instantiation-verified; grow past it traps via the
     existing grow-failure nail.
   Cluster 6 (xiaohuoche, 2026-12-26): carried_sig narrowing
   for call_indirect ([call_indirect p(&p) : (ptr) -> i64],
   fallible [-> i64!]) -- the carried key must match a
   same-arity candidate when candidates exist, mismatch or
   arity drift is loud; without it the unique-type inference
   and ambiguity error stand.  Stack-exit restore, narrow
   safe form: a function bump-allocating only via stack_alloc
   (no heap/arena Alloc, no call) checkpoints the heap
   pointer on entry and rewinds on return; wider shapes stay
   bump-only (release no-op debt disclosed).
   Cluster 7 (xiaohuoche, 2026-12-26): emission census over
   the in-repo SA corpus (303 samples: test_sci/test_wasm
   embedded sources + examples) drove the fixes.  Top emit
   gap was one register name reused at two widths (47/303:
   [r = call @extern(...) -> i32] then [call @chk(r, 0)]):
   locals are now keyed by (name, width), reads convert
   across integer widths (i32->i64 zero-extend, matching the
   ASM eax convention and the existing binop widening;
   i64->i32 wrap), float/int mixing stays loud.  Programs
   that emitted before have one width per name, so their
   codegen is unchanged; a name written at two widths on
   diverging branches and read after the join reads the
   exact-width slot, which the verifier's linear register
   discipline makes unreachable in practice (disclosed).
   Verifier-only annotations emit as in ASM: assume_borrow
   copies like assume_safe, assume_cap/assert_cap/
   assume_pred/register_contract/handle_fails/transfer are
   nops, assert_pred is a runtime signed-compare check that
   sets the exn globals (code 191, mirroring the ASM
   exit-191) and traps.  Float literals emit f64.const.
   try_table second exception form (opt-in
   [emit_wasm_try_table]/[emit_glue_try_table], default exn
   flag form unchanged): panic sets the exn globals, then
   throws the exported [sa_exn_tag] (i64 code, i64 msg_ptr,
   i64 msg_len) instead of trapping, so a host try_table /
   JS catch sees a WebAssembly.Exception distinct from a
   wasm trap (bounds, forged ptr) and from a JS host throw.
   Support measured: Node v24.22.1 and Chrome for Testing
   159.0.8154.112 both run tag+try_table+throw.
   Cluster 8 (xiaohuoche, 2026-12-26, muse DM 97653):
   thread/goroutine synchronous runtime -- see
   [inject_thread_runtime] below for the model and the
   disclosed limits (no wall-clock waits, supervised sink
   never called, sa_thr_exit traps).
   Cluster 13 (xiaohuoche, 2026-12-26): compress
   (gzip/zlib/raw stored deflate) and multipart
   (parse/builder/buffer) builtin runtime in the same
   handwritten-SA merged module, mirroring interp
   semantics (brotli fmt=4 returns 8; builder boundary
   carries the handle, not the pid); capability
   classification for the residual true-host surface
   (fd/sqlite/dl -> cap_fs, signal/npm/js-handle ->
   wasm-only cap_host) encoded in import module names
   and the sa.capability section.
   Cluster 14: glue default host (npm/js-handle pure JS,
   fd via Node fs sync, http client sync; caller wins,
   grant check first).  Cluster 15: residual 38 accounted
   (1936 corpus: 1930 runnable, 1929 match, 1 disclosed
   fd_read shape, 6 frontend-reject demos), signal/dl/
   sqlite synthetic handles mirroring interp stubs, http
   server seeded queue, perf readings in docs/WASM.md.
   Cluster 16: glue on-demand default-host faces (hello
   glue -81%).  Cluster 17: fallthrough dispatch (next
   block transfer emits nothing; loop bench -59%).
   Cluster 18: structured control flow -- reducible CFGs
   emit nested block/loop/if (forward targets are block
   constructs closing before the target, natural loops are
   loop constructs, back edge = br continue); irreducible
   shapes fall back to dispatch, counted in the
   sa.controlflow custom section, never silent.
   SA_WASM_NO_STRUCTURED=1 forces dispatch for A/B.
   Cluster 25: web host (localStorage virtual FS, fetch
   async, websocket/SSE handle tables).  Cluster 26:
   authorized FS face (File System Access handles in
   IndexedDB, preload/flush; simulated FS is the test
   face, authorized files are the real-use face).
   Cluster 27 (komodo 98163/lion 98172): negative-offset
   load/store folded into the checked base (OCaml header
   at ptr-8), OCaml-runtime default-host extern set
   (io/env/argv/exit/modstate/mem/time/mprotect, hello
   runs in Node host-free), authorized-FS hardening
   (memory-only overlay + revoke/clear, preload caps +
   exclusions, dirty-only flush + conflict detection +
   delete semantics).  See docs/WASM.md.
   Cluster 28: large-program compile scaling (batch
   single-use inline of independent candidates, linear
   rebuild, dedup refinement stops at singleton/stable
   partition) + GC reserve profile -- SA_WASM_GC_RESERVE_MIB
   (emit time, default 512, range 1..960) caps a single
   anonymous mmap in the builtin runtime; glue option
   gcReserveMiB caps the deviating-signature host face.
   A reserve is committed linear memory (wasm has no
   PROT_NONE virtual reserve), so the profile is the
   frontend's promise to shrink OCaml GC reservations to
   fit; over-cap returns MAP_FAILED, never a fake base. *)

open Syntax

exception Emit_error of string

let err msg = raise (Emit_error ("build-wasm: " ^ msg))

let uleb buf n =
  let rec go n =
    let b = n land 0x7f in
    let n = n lsr 7 in
    if n = 0 then Buffer.add_char buf (Char.chr b)
    else begin Buffer.add_char buf (Char.chr (b lor 0x80)); go n end
  in go n

let sleb64 buf v =
  let rec go v =
    let b = Int64.to_int (Int64.logand v 0x7fL) in
    let rest = Int64.shift_right v 7 in
    let sign = b land 0x40 <> 0 in
    if (rest = 0L && not sign) || (rest = -1L && sign) then
      Buffer.add_char buf (Char.chr b)
    else begin Buffer.add_char buf (Char.chr (b lor 0x80)); go rest end
  in go v

let section buf id payload =
  Buffer.add_char buf (Char.chr id);
  uleb buf (Buffer.length payload);
  Buffer.add_buffer buf payload

let vec buf items emit =
  uleb buf (List.length items);
  List.iter (emit buf) items

let name buf s = uleb buf (String.length s); Buffer.add_string buf s

type wty = I32 | I64 | F64

let wty_byte = function I32 -> '\x7f' | I64 -> '\x7e' | F64 -> '\x7c'

let wty_of_prim = function
  | Sa_types.I32 | Sa_types.U32 | Sa_types.I1 | Sa_types.I8 | Sa_types.U8
  | Sa_types.I16 | Sa_types.U16 -> Some I32
  | Sa_types.I64 | Sa_types.U64 | Sa_types.Ptr | Sa_types.Blob_handle -> Some I64
  | Sa_types.F64 | Sa_types.F32 -> Some F64
  | _ -> None

let wty_of_prim_exn ctx ty =
  match wty_of_prim ty with
  | Some w -> w
  | None -> err (ctx ^ ": type " ^ Sa_types.prim_type_name ty
                 ^ " outside wasm cluster 1 (integer scalars)")

let is_compare = function
  | Op_eq | Op_ne | Op_slt | Op_sle | Op_sgt | Op_sge | Op_ult | Op_ule
  | Op_ugt | Op_uge | Op_gt | Op_lt | Op_fcmp_eq | Op_fcmp_ne | Op_fcmp_lt
  | Op_fcmp_le | Op_fcmp_gt | Op_fcmp_ge -> true
  | _ -> false

let binop_byte w = function
  | Op_add -> if w = F64 then 0xa0 else if w = I32 then 0x6a else 0x7c
  | Op_sub when w = F64 -> 0xa1
  | Op_mul when w = F64 -> 0xa2
  | Op_div when w = F64 -> 0xa3
  | Op_eq when w = F64 -> 0x61
  | Op_ne when w = F64 -> 0x62
  | Op_slt | Op_lt when w = F64 -> 0x63
  | Op_sgt | Op_gt when w = F64 -> 0x64
  | Op_sle when w = F64 -> 0x65
  | Op_sge when w = F64 -> 0x66
  | Op_fadd -> 0xa0
  | Op_fsub -> 0xa1
  | Op_fmul -> 0xa2
  | Op_fdiv -> 0xa3
  | Op_fcmp_eq -> 0x61
  | Op_fcmp_ne -> 0x62
  | Op_fcmp_lt -> 0x63
  | Op_fcmp_gt -> 0x64
  | Op_fcmp_le -> 0x65
  | Op_fcmp_ge -> 0x66
  | Op_sub -> if w = I32 then 0x6b else 0x7d
  | Op_mul -> if w = I32 then 0x6c else 0x7e
  | Op_sdiv | Op_div -> if w = I32 then 0x6d else 0x7f
  | Op_udiv -> if w = I32 then 0x6e else 0x80
  | Op_srem | Op_rem -> if w = I32 then 0x6f else 0x81
  | Op_urem -> if w = I32 then 0x70 else 0x82
  | Op_and -> if w = I32 then 0x71 else 0x83
  | Op_or -> if w = I32 then 0x72 else 0x84
  | Op_xor -> if w = I32 then 0x73 else 0x85
  | Op_shl -> if w = I32 then 0x74 else 0x86
  | Op_ashr | Op_shr -> if w = I32 then 0x75 else 0x87
  | Op_lshr -> if w = I32 then 0x76 else 0x88
  | Op_eq -> if w = I32 then 0x46 else 0x51
  | Op_ne -> if w = I32 then 0x47 else 0x52
  | Op_slt | Op_lt -> if w = I32 then 0x48 else 0x53
  | Op_ult -> if w = I32 then 0x49 else 0x54
  | Op_sgt | Op_gt -> if w = I32 then 0x4a else 0x55
  | Op_ugt -> if w = I32 then 0x4b else 0x56
  | Op_sle -> if w = I32 then 0x4c else 0x57
  | Op_ule -> if w = I32 then 0x4d else 0x58
  | Op_sge -> if w = I32 then 0x4e else 0x59
  | Op_uge -> if w = I32 then 0x4f else 0x5a
  | op -> err ("op " ^ op_kind_name op ^ " outside wasm cluster 1")

let load_op = function
  | Sa_types.I8 -> Some (0x2c, true) | Sa_types.I1 | Sa_types.U8 -> Some (0x2d, false)
  | Sa_types.I16 -> Some (0x2e, true) | Sa_types.U16 -> Some (0x2f, false)
  | Sa_types.I32 -> Some (0x28, true) | Sa_types.U32 -> Some (0x28, false)
  | Sa_types.I64 | Sa_types.U64 | Sa_types.Ptr | Sa_types.Blob_handle ->
      Some (0x29, true)
  | Sa_types.F64 -> Some (0x2b, true)
  | Sa_types.F32 -> Some (0x2a, true)
  | _ -> None

let store_op = function
  | Sa_types.I1 | Sa_types.I8 | Sa_types.U8 -> Some 0x3a
  | Sa_types.I16 | Sa_types.U16 -> Some 0x3b
  | Sa_types.I32 | Sa_types.U32 -> Some 0x36
  | Sa_types.I64 | Sa_types.U64 | Sa_types.Ptr | Sa_types.Blob_handle -> Some 0x37
  | Sa_types.F64 -> Some 0x39
  | Sa_types.F32 -> Some 0x38
  | _ -> None

(* Cluster 18: structured control flow counters -- every
   function is counted as structured or dispatch-fallback,
   never silently; the counts land in a sa.controlflow
   custom section (and stderr under SA_WASM_STRUCTURED_STATS). *)
let fst3 (a, _, _) = a

let structured_funcs = ref 0
let dispatch_funcs = ref 0

(* Cluster 19: locals coalescing counters (slots before/after
   coloring, summed over the module; reported in the
   sa.controlflow payload, never silent). *)
let locals_before = ref 0
let locals_after = ref 0

(* Cluster 21: byte-level peephole over the finished function
   body.  The body is decoded into instructions (raw bytes
   kept); an opcode outside the decoder's table bails the
   whole function unchanged, never a partial rewrite.  Every
   rule is a local identity on adjacent instructions:
   set+get same slot -> tee, get+set same slot -> nothing,
   tee+drop -> set, pure producer (get/const/ref.func)+drop
   -> nothing, br 0 directly before its construct's end ->
   fallthrough (never for a loop target, where br 0 is
   continue), const-identity binops (x+0, x-0, x|0, x^0,
   x&-1, shifts by 0), wrap/extend cancellation and
   idempotent extends, const through wrap/extend, integer
   const folding (div/rem excluded: trap semantics), and
   same-slot get/get integer identities.  Counts go to
   stderr under SA_WASM_STRUCTURED_STATS only (payload cost,
   cluster 20); SA_WASM_NO_PEEPHOLE=1 forces the raw form
   for A/B.

   Cluster 22: block-local copy/constant propagation runs
   inside the same fixpoint.  Within a straight-line segment
   (cleared at every construct boundary -- block/loop/if/
   else/end/br/return/throw; calls and memory ops do not
   touch locals, so knowledge survives them) each slot may
   be known as an i32/i64 constant or a copy of another
   slot.  A get of a known slot is forwarded (constant only
   when no larger than the get, or when the next instruction
   can fold it; copy only when the source index is no wider),
   a store of an already-known value is dropped, and a pure
   producer stored to a slot that is overwritten before any
   read in the segment is dropped.  Cross-block knowledge is
   conservatively abandoned.  SA_WASM_NO_PROPAGATE=1 disables
   only this pass for A/B against cluster 21. *)
let peephole_rewrites = ref 0

type pinstr = { pop : int; parg : int; parg64 : int64;
                paux : int; praw : string }

let peephole_body (src : string) : string =
  let n = String.length src in
  let pos = ref 0 in
  let byte () =
    if !pos >= n then raise Exit;
    let c = Char.code src.[!pos] in incr pos; c in
  let uleb_r () =
    let rec go shift acc =
      let b = byte () in
      let acc = acc lor ((b land 0x7f) lsl shift) in
      if b land 0x80 = 0 then acc
      else if shift >= 28 then raise Exit
      else go (shift + 7) acc in
    go 0 0 in
  let sleb_r bits =
    let rec go shift acc =
      let b = byte () in
      let acc =
        Int64.logor acc
          (Int64.shift_left (Int64.of_int (b land 0x7f)) shift) in
      if b land 0x80 = 0 then
        if shift + 7 < bits && b land 0x40 <> 0 then
          Int64.logor acc (Int64.shift_left (-1L) (shift + 7))
        else acc
      else if shift >= bits then raise Exit
      else go (shift + 7) acc in
    go 0 0L in
  (* construct kinds: 0 func 1 block 2 loop 3 if/try *)
  let stack = ref [ 0 ] in
  let decode () =
    let acc = ref [] in
    while !pos < n do
      let start = !pos in
      let op = byte () in
      let arg = ref 0 in
      let arg64 = ref 0L in
      let aux = ref (-1) in
      (match op with
       | 0x00 | 0x01 | 0x0a | 0x0f | 0x19 | 0x1a | 0x1b
       | 0xd1 -> ()
       | 0x05 ->
           (match !stack with
            | 3 :: rest -> stack := 3 :: rest
            | _ -> raise Exit)
       | 0x0b ->
           (match !stack with
            | _ :: rest -> stack := rest
            | [] -> raise Exit)
       | 0x02 | 0x03 | 0x04 | 0x06 ->
           ignore (sleb_r 33);
           stack := (match op with 0x03 -> 2 | 0x02 -> 1 | _ -> 3)
                    :: !stack
       | 0x1f ->
           ignore (sleb_r 33);
           let cnt = uleb_r () in
           for _ = 1 to cnt do
             let kind = byte () in
             if kind = 0 || kind = 1 then ignore (uleb_r ());
             ignore (uleb_r ())
           done;
           stack := 3 :: !stack
       | 0x07 | 0x08 | 0x09 -> arg := uleb_r ()
       | 0x18 ->
           arg := uleb_r ();
           (match !stack with
            | _ :: rest -> stack := rest | [] -> raise Exit)
       | 0x0c | 0x0d ->
           arg := uleb_r ();
           aux := (match List.nth_opt !stack !arg with
                   | Some k -> k | None -> raise Exit)
       | 0x0e ->
           let cnt = uleb_r () in
           for _ = 0 to cnt do ignore (uleb_r ()) done
       | 0x10 | 0x12 | 0x14 | 0x15 -> arg := uleb_r ()
       | 0x11 | 0x13 -> arg := uleb_r (); ignore (uleb_r ())
       | 0x1c ->
           let cnt = uleb_r () in
           for _ = 1 to cnt do ignore (byte ()) done
       | 0x20 | 0x21 | 0x22 | 0x23 | 0x24 | 0x25 | 0x26 ->
           arg := uleb_r ()
       | _ when op >= 0x28 && op <= 0x3e ->
           ignore (uleb_r ()); ignore (uleb_r ())
       | 0x3f | 0x40 -> ignore (byte ())
       | 0x41 -> arg64 := sleb_r 32
       | 0x42 -> arg64 := sleb_r 64
       | 0x43 -> for _ = 1 to 4 do ignore (byte ()) done
       | 0x44 -> for _ = 1 to 8 do ignore (byte ()) done
       | _ when op >= 0x45 && op <= 0xc4 -> ()
       | 0xd0 -> ignore (sleb_r 33)
       | 0xd2 -> arg := uleb_r ()
       | 0xfc ->
           let sub = uleb_r () in
           arg := sub;
           (match sub with
            | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 -> ()
            | 8 | 10 | 12 | 14 -> ignore (uleb_r ()); ignore (uleb_r ())
            | 9 | 11 | 13 | 15 | 16 | 17 -> ignore (uleb_r ())
            | _ -> raise Exit)
       | _ -> raise Exit);
      acc := { pop = op; parg = !arg; parg64 = !arg64;
               paux = !aux;
               praw = String.sub src start (!pos - start) }
             :: !acc
    done;
    if !stack <> [] then raise Exit;
    List.rev !acc in
  let mk op arg =
    let b = Buffer.create 8 in
    Buffer.add_char b (Char.chr op); uleb b arg;
    { pop = op; parg = arg; parg64 = 0L; paux = -1;
      praw = Buffer.contents b } in
  let mkc64 v =
    let b = Buffer.create 12 in
    Buffer.add_char b '\x42'; sleb64 b v;
    { pop = 0x42; parg = 0; parg64 = v; paux = -1;
      praw = Buffer.contents b } in
  let mkc32 v =
    let b = Buffer.create 8 in
    Buffer.add_char b '\x41'; sleb64 b v;
    { pop = 0x41; parg = 0; parg64 = v; paux = -1;
      praw = Buffer.contents b } in
  let mkop op =
    { pop = op; parg = 0; parg64 = 0L; paux = -1;
      praw = String.make 1 (Char.chr op) } in
  let sext bits v =
    let s = 64 - bits in
    Int64.shift_right (Int64.shift_left v s) s in
  let fold64 op a b =
    match op with
    | 0x7c -> Some (mkc64 (Int64.add a b))
    | 0x7d -> Some (mkc64 (Int64.sub a b))
    | 0x7e -> Some (mkc64 (Int64.mul a b))
    | 0x83 -> Some (mkc64 (Int64.logand a b))
    | 0x84 -> Some (mkc64 (Int64.logor a b))
    | 0x85 -> Some (mkc64 (Int64.logxor a b))
    | 0x86 -> Some (mkc64 (Int64.shift_left a
                             (Int64.to_int b land 63)))
    | 0x87 -> Some (mkc64 (Int64.shift_right a
                             (Int64.to_int b land 63)))
    | 0x88 -> Some (mkc64 (Int64.shift_right_logical a
                             (Int64.to_int b land 63)))
    | 0x51 -> Some (mkc32 (if a = b then 1L else 0L))
    | 0x52 -> Some (mkc32 (if a <> b then 1L else 0L))
    | 0x53 -> Some (mkc32 (if a < b then 1L else 0L))
    | 0x54 -> Some (mkc32 (if Int64.unsigned_compare a b < 0
                           then 1L else 0L))
    | 0x55 -> Some (mkc32 (if a > b then 1L else 0L))
    | 0x56 -> Some (mkc32 (if Int64.unsigned_compare a b > 0
                           then 1L else 0L))
    | 0x57 -> Some (mkc32 (if a <= b then 1L else 0L))
    | 0x58 -> Some (mkc32 (if Int64.unsigned_compare a b <= 0
                           then 1L else 0L))
    | 0x59 -> Some (mkc32 (if a >= b then 1L else 0L))
    | 0x5a -> Some (mkc32 (if Int64.unsigned_compare a b >= 0
                           then 1L else 0L))
    | _ -> None in
  let fold32 op a b =
    let a = sext 32 a and b = sext 32 b in
    let r v = Some (mkc32 (sext 32 v)) in
    match op with
    | 0x6a -> r (Int64.add a b)
    | 0x6b -> r (Int64.sub a b)
    | 0x6c -> r (Int64.mul a b)
    | 0x71 -> r (Int64.logand a b)
    | 0x72 -> r (Int64.logor a b)
    | 0x73 -> r (Int64.logxor a b)
    | 0x74 -> r (Int64.shift_left a (Int64.to_int b land 31))
    | 0x75 -> r (Int64.shift_right a (Int64.to_int b land 31))
    | 0x76 -> r (Int64.shift_right_logical
                   (Int64.logand a 0xffffffffL)
                   (Int64.to_int b land 31))
    | 0x46 -> Some (mkc32 (if a = b then 1L else 0L))
    | 0x47 -> Some (mkc32 (if a <> b then 1L else 0L))
    | 0x48 -> Some (mkc32 (if a < b then 1L else 0L))
    | 0x49 -> Some (mkc32 (if Int64.unsigned_compare
                                 (Int64.logand a 0xffffffffL)
                                 (Int64.logand b 0xffffffffL) < 0
                           then 1L else 0L))
    | 0x4a -> Some (mkc32 (if a > b then 1L else 0L))
    | 0x4b -> Some (mkc32 (if Int64.unsigned_compare
                                 (Int64.logand a 0xffffffffL)
                                 (Int64.logand b 0xffffffffL) > 0
                           then 1L else 0L))
    | 0x4c -> Some (mkc32 (if a <= b then 1L else 0L))
    | 0x4d -> Some (mkc32 (if Int64.unsigned_compare
                                 (Int64.logand a 0xffffffffL)
                                 (Int64.logand b 0xffffffffL) <= 0
                           then 1L else 0L))
    | 0x4e -> Some (mkc32 (if a >= b then 1L else 0L))
    | 0x4f -> Some (mkc32 (if Int64.unsigned_compare
                                 (Int64.logand a 0xffffffffL)
                                 (Int64.logand b 0xffffffffL) >= 0
                           then 1L else 0L))
    | _ -> None in
  let rec rewrite = function
    | [] -> []
    | { pop = 0x01; _ } :: rest ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: c :: rest
      when a.pop = 0x20 && b.pop = 0x20 && a.parg = b.parg
           && (match c.pop with
               | 0x7d | 0x85 -> true | _ -> false) ->
        incr peephole_rewrites; mkc64 0L :: rewrite rest
    | a :: b :: c :: rest
      when a.pop = 0x20 && b.pop = 0x20 && a.parg = b.parg
           && (match c.pop with
               | 0x6b | 0x73 -> true | _ -> false) ->
        incr peephole_rewrites; mkc32 0L :: rewrite rest
    | a :: b :: c :: rest
      when a.pop = 0x20 && b.pop = 0x20 && a.parg = b.parg
           && (match c.pop with
               | 0x51 | 0x46 | 0x57 | 0x58 | 0x59 | 0x5a
               | 0x4c | 0x4d | 0x4e | 0x4f -> true
               | _ -> false) ->
        incr peephole_rewrites; mkc32 1L :: rewrite rest
    | a :: b :: c :: rest
      when a.pop = 0x20 && b.pop = 0x20 && a.parg = b.parg
           && (match c.pop with
               | 0x52 | 0x47 | 0x53 | 0x54 | 0x55 | 0x56
               | 0x48 | 0x49 | 0x4a | 0x4b -> true
               | _ -> false) ->
        incr peephole_rewrites; mkc32 0L :: rewrite rest
    | a :: b :: c :: rest
      when a.pop = 0x20 && b.pop = 0x20 && a.parg = b.parg
           && (match c.pop with
               | 0x83 | 0x84 | 0x71 | 0x72 -> true
               | _ -> false) ->
        incr peephole_rewrites; a :: rewrite rest
    | a :: b :: c :: rest
      when a.pop = 0x42 && b.pop = 0x42 ->
        (match fold64 c.pop a.parg64 b.parg64 with
         | Some r
           when String.length r.praw
                <= String.length a.praw + String.length b.praw + 1 ->
             incr peephole_rewrites; r :: rewrite rest
         | _ -> a :: rewrite (b :: c :: rest))
    | a :: b :: c :: rest
      when a.pop = 0x41 && b.pop = 0x41 ->
        (match fold32 c.pop a.parg64 b.parg64 with
         | Some r
           when String.length r.praw
                <= String.length a.praw + String.length b.praw + 1 ->
             incr peephole_rewrites; r :: rewrite rest
         | _ -> a :: rewrite (b :: c :: rest))
    | a :: b :: rest
      when a.pop = 0x21 && b.pop = 0x20 && a.parg = b.parg ->
        incr peephole_rewrites; mk 0x22 a.parg :: rewrite rest
    | a :: b :: rest
      when a.pop = 0x20 && b.pop = 0x21 && a.parg = b.parg ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest when a.pop = 0x22 && b.pop = 0x1a ->
        incr peephole_rewrites; mk 0x21 a.parg :: rewrite rest
    | a :: b :: rest
      when b.pop = 0x1a
           && (match a.pop with
               | 0x20 | 0x23 | 0x41 | 0x42 | 0x43 | 0x44 | 0xd2
                 -> true
               | _ -> false) ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest
      when a.pop = 0x0c && a.parg = 0 && a.paux <> 2
           && b.pop = 0x0b ->
        incr peephole_rewrites; b :: rewrite rest
    | a :: b :: rest
      when a.pop = 0x42 && a.parg64 = 0L
           && (match b.pop with
               | 0x7c | 0x7d | 0x84 | 0x85 | 0x86 | 0x87 | 0x88
                 -> true
               | _ -> false) ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest
      when a.pop = 0x42 && a.parg64 = -1L && b.pop = 0x83 ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest
      when a.pop = 0x41 && a.parg64 = 0L
           && (match b.pop with
               | 0x6a | 0x6b | 0x72 | 0x73 | 0x74 | 0x75 | 0x76
                 -> true
               | _ -> false) ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest
      when a.pop = 0x41 && a.parg64 = -1L && b.pop = 0x71 ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest
      when (a.pop = 0xac || a.pop = 0xad) && b.pop = 0xa7 ->
        incr peephole_rewrites; rewrite rest
    | a :: b :: rest when a.pop = 0xa7 && b.pop = 0xac ->
        incr peephole_rewrites; mkop 0xc2 :: rewrite rest
    | a :: b :: rest
      when a.pop = b.pop
           && (match a.pop with
               | 0xc0 | 0xc1 | 0xc2 | 0xc3 | 0xc4 -> true
               | _ -> false) ->
        incr peephole_rewrites; a :: rewrite rest
    | a :: b :: rest when a.pop = 0x41 && b.pop = 0xad ->
        incr peephole_rewrites;
        mkc64 (Int64.logand a.parg64 0xffffffffL) :: rewrite rest
    | a :: b :: rest when a.pop = 0x41 && b.pop = 0xac ->
        incr peephole_rewrites;
        mkc64 (sext 32 a.parg64) :: rewrite rest
    | a :: b :: rest when a.pop = 0x42 && b.pop = 0xa7 ->
        incr peephole_rewrites;
        mkc32 (sext 32 a.parg64) :: rewrite rest
    | a :: b :: rest when a.pop = 0x42 && b.pop = 0xc0 ->
        incr peephole_rewrites;
        mkc64 (sext 8 a.parg64) :: rewrite rest
    | a :: b :: rest when a.pop = 0x42 && b.pop = 0xc1 ->
        incr peephole_rewrites;
        mkc64 (sext 16 a.parg64) :: rewrite rest
    | a :: b :: rest when a.pop = 0x42 && b.pop = 0xc2 ->
        incr peephole_rewrites;
        mkc64 (sext 32 a.parg64) :: rewrite rest
    | a :: b :: rest
      when (a.pop = 0x42 && b.pop = 0x50)
           || (a.pop = 0x41 && b.pop = 0x45) ->
        incr peephole_rewrites;
        mkc32 (if a.parg64 = 0L then 1L else 0L) :: rewrite rest
    | a :: rest -> a :: rewrite rest in
  (* Cluster 22 propagation.  known: slot -> `C64 v | `C32 v
     | `Copy src.  A store invalidates copies of its slot. *)
  let propagate_enabled =
    Sys.getenv_opt "SA_WASM_NO_PROPAGATE" = None in
  let propagate (instrs : pinstr list) : pinstr list =
    if not propagate_enabled then instrs
    else begin
      let known : (int, [ `C64 of int64 | `C32 of int64
                          | `Copy of int ]) Hashtbl.t =
        Hashtbl.create 32 in
      let boundary op =
        match op with
        | 0x00 | 0x02 | 0x03 | 0x04 | 0x05 | 0x06 | 0x07
        | 0x08 | 0x09 | 0x0a | 0x0b | 0x0c | 0x0e | 0x0f
        | 0x18 | 0x19 | 0x1f -> true
        | _ -> false in
      let invalidate slot =
        Hashtbl.remove known slot;
        let dead =
          Hashtbl.fold (fun k v acc ->
            match v with
            | `Copy s when s = slot && k <> slot -> k :: acc
            | _ -> acc) known [] in
        List.iter (Hashtbl.remove known) dead in
      let pure_producer i =
        match i.pop with
        | 0x20 | 0x23 | 0x41 | 0x42 | 0x43 | 0x44 | 0xd2 -> true
        | _ -> false in
      (* slot read before overwritten later in this segment? *)
      let read_before_overwrite slot rest =
        let rec go = function
          | [] -> false
          | i :: tl ->
              if boundary i.pop then false
              else if i.pop = 0x20 && i.parg = slot then true
              else if (i.pop = 0x21 || i.pop = 0x22)
                      && i.parg = slot then false
              else go tl in
        go rest in
      let foldable_next = function
        | None -> false
        | Some i ->
            (match i.pop with
             | 0x45 | 0x50 | 0xa7 | 0xac | 0xad
             | 0xc0 | 0xc1 | 0xc2 -> true
             | _ -> false) in
      let rec go acc = function
        | [] -> List.rev acc
        | a :: b :: rest
          when pure_producer a && b.pop = 0x21 ->
            let value =
              match a.pop with
              | 0x42 -> Some (`C64 a.parg64)
              | 0x41 -> Some (`C32 a.parg64)
              | 0x20 ->
                  (match Hashtbl.find_opt known a.parg with
                   | Some (`Copy s) -> Some (`Copy s)
                   | Some v -> Some v
                   | None -> Some (`Copy a.parg))
              | _ -> None in
            let already =
              match value, Hashtbl.find_opt known b.parg with
              | Some v, Some w -> v = w
              | _ -> false in
            if already then begin
              incr peephole_rewrites; go acc rest
            end else if not (read_before_overwrite b.parg rest)
                        && List.exists
                             (fun i -> (i.pop = 0x21
                                        || i.pop = 0x22)
                                       && i.parg = b.parg
                                       && not (boundary i.pop))
                             (let rec seg = function
                                | [] -> []
                                | i :: tl ->
                                    if boundary i.pop then []
                                    else i :: seg tl in
                              seg rest) then begin
              (* dead store: overwritten in-segment before read *)
              incr peephole_rewrites; go acc rest
            end else begin
              invalidate b.parg;
              (match value with
               | Some v -> Hashtbl.replace known b.parg v
               | None -> ());
              go (b :: a :: acc) rest
            end
        | a :: b :: rest
          when pure_producer a && b.pop = 0x22 ->
            let value =
              match a.pop with
              | 0x42 -> Some (`C64 a.parg64)
              | 0x41 -> Some (`C32 a.parg64)
              | 0x20 ->
                  (match Hashtbl.find_opt known a.parg with
                   | Some v -> Some v
                   | None -> Some (`Copy a.parg))
              | _ -> None in
            invalidate b.parg;
            (match value with
             | Some v -> Hashtbl.replace known b.parg v
             | None -> ());
            go (b :: a :: acc) rest
        | a :: rest when a.pop = 0x20 ->
            let next = match rest with
              | [] -> None | i :: _ -> Some i in
            (* forwarding must not block set+get -> tee or
               get+set elimination in the rewrite pass *)
            let tee_blocked =
              (match acc with
               | p :: _ -> p.pop = 0x21 && p.parg = a.parg
               | [] -> false)
              || (match next with
                  | Some i -> i.pop = 0x21 && i.parg = a.parg
                  | None -> false) in
            (* const; const; binop ahead that actually folds
               to a net-smaller encoding? *)
            let const_fold_ahead cpop v =
              match rest with
              | i :: j :: _ when i.pop = cpop ->
                  let r =
                    if cpop = 0x42 then fold64 j.pop v i.parg64
                    else fold32 j.pop v i.parg64 in
                  (match r with
                   | Some r ->
                       String.length r.praw
                       <= String.length a.praw
                          + String.length i.praw + 1
                   | None -> false)
              | _ -> false in
            let forwarded =
              if tee_blocked then None
              else match Hashtbl.find_opt known a.parg with
              | Some (`C64 v) ->
                  let c = mkc64 v in
                  if String.length c.praw
                     <= String.length a.praw
                     || (foldable_next next
                         && String.length c.praw
                            <= String.length a.praw + 1)
                     || const_fold_ahead 0x42 v
                  then Some c else None
              | Some (`C32 v) ->
                  let c = mkc32 v in
                  if String.length c.praw
                     <= String.length a.praw
                     || (foldable_next next
                         && String.length c.praw
                            <= String.length a.praw + 1)
                     || const_fold_ahead 0x41 v
                  then Some c else None
              | Some (`Copy s) when s <> a.parg ->
                  let g = mk 0x20 s in
                  if String.length g.praw
                     <= String.length a.praw
                  then Some g else None
              | _ -> None in
            (match forwarded with
             | Some f ->
                 incr peephole_rewrites; go (f :: acc) rest
             | None -> go (a :: acc) rest)
        | a :: rest ->
            if boundary a.pop then Hashtbl.clear known
            else if a.pop = 0x21 || a.pop = 0x22 then
              invalidate a.parg;
            go (a :: acc) rest in
      go [] instrs
    end in
  try
    let instrs = decode () in
    let rec fixpoint rounds cur =
      let before = !peephole_rewrites in
      let next = rewrite (propagate cur) in
      if !peephole_rewrites = before || rounds >= 16 then next
      else fixpoint (rounds + 1) next in
    let out = Buffer.create n in
    List.iter (fun i -> Buffer.add_string out i.praw)
      (fixpoint 0 instrs);
    Buffer.contents out
  with Exit -> src

let emit_func_gen (preassign : (string, int) Hashtbl.t option)
    (m : module_) (sigs : (string, func_sig) Hashtbl.t)
    (index_of : (string, int) Hashtbl.t)
    (const_addr : (string, int) Hashtbl.t)
    (indirect : bool -> wty option list -> string option ->
                string option ->
                int * wty list * wty list * bool *
                Sa_types.prim_type option)
    (table_size : int) (try_table_form : bool)
    (sg : func_sig) : Buffer.t * (string * string * wty * int) list * int =
  let body = Buffer.create 256 in
  (* Cluster 7: locals keyed by (name, width) -- one SA
     register name may be reused at i32 and i64 (census top
     gap); reads convert across integer widths. *)
  let locals : (string, int * wty) Hashtbl.t = Hashtbl.create 32 in
  let next_local = ref 0 in
  let slot_key nm w =
    nm ^ "\x00" ^ (match w with I32 -> "i32" | I64 -> "i64" | F64 -> "f64")
  in
  (* Cluster 12: last-definition width per register (textual
     order).  A name reused at u64 then i1 (eq result) must
     read the i32 slot, not the stale i64 slot.  declare is
     called at definition sites (and read-miss fallback);
     operand widths are snapshotted before dst declare. *)
  let last_width : (string, wty) Hashtbl.t = Hashtbl.create 32 in
  let declare nm w =
    Hashtbl.replace last_width nm w;
    match Hashtbl.find_opt locals (slot_key nm w) with
    | Some (i, _) -> i
    | None ->
        (* Cluster 19: with a preassignment (second pass) the
           index comes from the coloring; activation order is
           unchanged, so find_slot/last_width semantics are
           identical to the first pass. *)
        let i =
          match preassign with
          | Some tbl ->
              (match Hashtbl.find_opt tbl (slot_key nm w) with
               | Some i -> i
               | None -> err ("coalesce preassign missing slot "
                              ^ nm ^ " in " ^ sg.fname))
          | None -> let i = !next_local in incr next_local; i
        in
        Hashtbl.replace locals (slot_key nm w) (i, w); i
  in
  let find_slot nm w = Hashtbl.find_opt locals (slot_key nm w) in
  (* Cluster 11: prim-type tracking mirroring interp frame_ty
     (textual order; joins take the last textual definition,
     same approximation as the width slots).  Drives zext
     source-width masking, unsigned div/rem/shr/cmp aliases,
     and f32 rounding/bitcast. *)
  let prim_ty : (string, Sa_types.prim_type) Hashtbl.t =
    Hashtbl.create 32 in
  (* Cluster 12: vtable provenance, textual order like prim_ty.
     reg -> (const name, slot offset option): [t = &VT] then
     [fp = load t+0 as ptr] gives fp the slot target, which
     pins the call_indirect signature exactly. *)
  let prov : (string, string * int64 option) Hashtbl.t =
    Hashtbl.create 16 in
  let set_prim n t = Hashtbl.replace prim_ty n t in
  let prim_of_reg n =
    match Hashtbl.find_opt prim_ty n with
    | Some t -> t | None -> Sa_types.I64 in
  let prim_of_value = function
    | Reg r -> prim_of_reg r
    | Const_ref _ | Text_lit _ -> Sa_types.Ptr
    | Float_lit _ -> Sa_types.F64
    | Imm _ | Imm_u _ -> Sa_types.I64 in
  let n_params =
    List.fold_left (fun acc p ->
      let i = declare p.pname (wty_of_prim_exn sg.fname p.pty) in
      set_prim p.pname p.pty; max acc (i + 1)) 0 sg.params in
  let type_of_reg nm =
    match Hashtbl.find_opt last_width nm with
    | Some w when find_slot nm w <> None -> w
    | _ ->
        (match find_slot nm I64, find_slot nm I32, find_slot nm F64 with
         | Some _, _, _ -> I64
         | None, Some _, _ -> I32
         | None, None, Some _ -> F64
         | None, None, None ->
             err ("undefined register " ^ nm ^ " in " ^ sg.fname))
  in
  let emit_value w = function
    | Reg nm ->
        (match find_slot nm w with
         | Some (i, _) ->
             Buffer.add_char body '\x20'; uleb body i
         | None ->
             (match w, find_slot nm I32, find_slot nm I64 with
              | I64, Some (i, _), _ ->
                  (* i32 -> i64 widen by prim signedness (interp
                     value semantics; unsigned/ptr zero-extend,
                     signed i8/i16/i32 sign-extend, cluster 11) *)
                  Buffer.add_char body '\x20'; uleb body i;
                  Buffer.add_char body
                    (match prim_of_reg nm with
                     | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 ->
                         '\xac'
                     | _ -> '\xad')
              | I32, _, Some (i, _) ->
                  Buffer.add_char body '\x20'; uleb body i;
                  Buffer.add_char body '\xa7'
              | _ ->
                  if find_slot nm F64 <> None || w = F64 then
                    err ("register " ^ nm
                         ^ " float/integer width mix in " ^ sg.fname);
                  let i = declare nm w in
                  Buffer.add_char body '\x20'; uleb body i))
    | Imm v | Imm_u v ->
        if w = I32 then begin
          Buffer.add_char body '\x41';
          sleb64 body (Int64.of_int32 (Int64.to_int32 v))
        end else begin
          Buffer.add_char body '\x42'; sleb64 body v
        end
    | Const_ref nm ->
        (match Hashtbl.find_opt const_addr nm with
         | Some addr ->
             if w = I32 then begin
               Buffer.add_char body '\x41'; sleb64 body (Int64.of_int addr)
             end else begin
               Buffer.add_char body '\x42'; sleb64 body (Int64.of_int addr)
             end
         | None -> err ("undefined const &" ^ nm ^ " in " ^ sg.fname))
    | Float_lit f ->
        if w <> F64 then
          err ("float literal at integer width in " ^ sg.fname);
        Buffer.add_char body '\x44';
        let bits = Int64.bits_of_float f in
        for i = 0 to 7 do
          Buffer.add_char body
            (Char.chr (Int64.to_int
                         (Int64.logand
                            (Int64.shift_right_logical bits (8 * i))
                            0xffL)))
        done
    | Text_lit _ ->
        err ("text literal value outside wasm cluster 7 in " ^ sg.fname)
  in
  let value_width = function
    | Reg nm -> type_of_reg nm
    | Imm _ | Imm_u _ | Const_ref _ -> I64
    | Float_lit _ -> F64
    | Text_lit _ ->
        err ("text literal value outside wasm cluster 7 in " ^ sg.fname)
  in
  (* Base range nail (BEAR semantic review 2026-12-26, item 1):
     a ptr is an i64 holding a zero-extended i32 offset, so any
     base outside [0, 2^32) is forged and must trap loudly
     instead of i32.wrap aliasing a valid address.  Leaves the
     checked i32 base on the stack. *)
  let emit_checked_base v =
    let tmp = declare "$base_tmp" I64 in
    let b c = Buffer.add_char body (Char.chr c) in
    emit_value I64 v; b 0x21; uleb body tmp;
    b 0x20; uleb body tmp; b 0x42; sleb64 body 0L; b 0x53;
    b 0x04; b 0x40; b 0x00; b 0x0b;
    b 0x20; uleb body tmp; b 0x42; sleb64 body 4294967295L; b 0x55;
    b 0x04; b 0x40; b 0x00; b 0x0b;
    b 0x20; uleb body tmp; b 0xa7
  in
  (* Negative / oversized offsets (cluster 27, komodo 98133:
     OCaml block header at ptr-8 makes [hdr = load v-8]
     ubiquitous; wasm memarg offset is unsigned).  Fold the
     offset into the checked base: base must still be a real
     zero-extended i32 ptr (forged base traps even if the
     effective address lands in range), and the effective
     address base+offset must lie in [0, 2^32) or trap --
     never wrap/alias.  In-range offsets keep the memarg
     form (code size / perf unchanged for existing code). *)
  let emit_checked_addr base offset =
    if offset >= 0L && offset <= 4294967295L then begin
      emit_checked_base (Reg base);
      offset
    end else begin
      let tmp = declare "$base_tmp" I64 in
      let eff = declare "$addr_tmp" I64 in
      let b c = Buffer.add_char body (Char.chr c) in
      emit_checked_base (Reg base);
      b 0xad; (* i64.extend_i32_u: checked base back to i64 *)
      b 0x21; uleb body tmp;
      b 0x20; uleb body tmp; b 0x42; sleb64 body offset; b 0x7c;
      b 0x21; uleb body eff;
      b 0x20; uleb body eff; b 0x42; sleb64 body 0L; b 0x53;
      b 0x04; b 0x40; b 0x00; b 0x0b;
      b 0x20; uleb body eff; b 0x42; sleb64 body 4294967295L; b 0x55;
      b 0x04; b 0x40; b 0x00; b 0x0b;
      b 0x20; uleb body eff; b 0xa7;
      0L
    end
  in
  let emit_load_at dst ty base offset =
    set_prim dst ty;
    match load_op ty with
    | None -> err ("load type " ^ Sa_types.prim_type_name ty
                   ^ " outside wasm cluster 2")
    | Some (op, signed) ->
        let di = declare dst
            (if op = 0x2b || op = 0x2a then F64 else I64) in
        let memarg = emit_checked_addr base offset in
        Buffer.add_char body (Char.chr op);
        uleb body 0; uleb body (Int64.to_int memarg);
        (* f32 held promoted in f64 slot (cluster 12) *)
        if op = 0x2a then Buffer.add_char body '\xbb'
        else if op <> 0x29 && op <> 0x2b then
          Buffer.add_char body (if signed then '\xac' else '\xad');
        Buffer.add_char body '\x21'; uleb body di
  in
  let emit_store_at base offset value ty =
    match store_op ty with
    | None -> err ("store type " ^ Sa_types.prim_type_name ty
                   ^ " outside wasm cluster 2")
    | Some op ->
        let memarg = emit_checked_addr base offset in
        if op = 0x38 then begin
          emit_value F64 value;
          Buffer.add_char body '\xb6' (* f64.demote_f32 *)
        end
        else if op = 0x39 then emit_value F64 value
        else if op = 0x37 then emit_value I64 value
        else begin
          emit_value (value_width value) value;
          if value_width value = I64 then Buffer.add_char body '\xa7'
        end;
        Buffer.add_char body (Char.chr op);
        uleb body 0; uleb body (Int64.to_int memarg)
  in
  let width_mask = function
    | Sa_types.I1 | Sa_types.I8 | Sa_types.U8 -> 0xffL
    | Sa_types.I16 | Sa_types.U16 -> 0xffffL
    | Sa_types.I32 | Sa_types.U32 -> 0xffffffffL
    | _ -> -1L
  in
  let check_atomic_ty ty =
    match ty with
    | Sa_types.I1 | Sa_types.I8 | Sa_types.U8 | Sa_types.I16
    | Sa_types.U16 | Sa_types.I32 | Sa_types.U32 | Sa_types.I64
    | Sa_types.U64 | Sa_types.Ptr -> ()
    | _ -> err ("atomic type " ^ Sa_types.prim_type_name ty
                ^ " outside wasm cluster 4 (integer/ptr only)")
  in
  let stop = snd (func_range m sg) in
  (* Basic-block dispatch (cluster 3): split at labels and
     after terminators, loop + br_table on $pc.  Join points
     are blocks; loops are backward pc assignments -- the
     contification idea (no return_call) at emit level. *)
  let blocks : body list list ref = ref [] in
  let cur : body list ref = ref [] in
  let label_block : (string, int) Hashtbl.t = Hashtbl.create 16 in
  let flush () =
    blocks := List.rev !cur :: !blocks; cur := [] in
  for i = sg.entry to stop - 1 do
    let b = m.insts.(i).body in
    (match b with
     | Label nm ->
         if !cur <> [] then flush ();
         if Hashtbl.mem label_block nm then
           err ("duplicate label " ^ nm ^ " in " ^ sg.fname);
         Hashtbl.replace label_block nm (List.length !blocks)
     | _ -> ());
    cur := b :: !cur;
    if is_terminator b then flush ()
  done;
  if !cur <> [] then flush ();
  let blocks = Array.of_list (List.rev !blocks) in
  let nblocks = Array.length blocks in
  if nblocks = 0 then err ("empty function " ^ sg.fname);
  let block_of nm =
    match Hashtbl.find_opt label_block nm with
    | Some i -> i
    | None -> err ("jump to undefined label " ^ nm ^ " in " ^ sg.fname)
  in
  (* Cluster 18 structured control flow (clean-room; MoonBit
     join-point/contification direction taken to its wasm
     form): when the CFG is reducible in layout order, emit
     nested block/loop/if instead of pc dispatch.  Forward
     jump targets get a block construct that closes just
     before the target block (br exits it onto the target);
     each natural loop [header..latch] gets a loop construct
     (back edge = br to the loop, i.e. continue; exits br to
     the forward target block).  Constructs nest by region:
     a target block inside a loop range opens inside that
     loop, the header's own target block opens outside it.
     Shapes that do not fit -- entry into a loop middle,
     backward jump to a non-header, non-contiguous or
     non-laminar loop ranges, unreachable blocks -- fall
     back to the cluster 3/17 dispatch and are counted in
     sa.controlflow, never silently.  SA_WASM_NO_STRUCTURED=1
     forces dispatch (A/B).  Emission stays in layout order,
     so prim/provenance tracking is unchanged. *)
  let succ = Array.make nblocks [] in
  Array.iteri (fun bi insts ->
    let term =
      List.fold_left (fun acc inst ->
        if is_terminator inst then Some inst else acc) None insts in
    succ.(bi) <- (match term with
      | Some (Jmp t) -> [ block_of t ]
      | Some (Br { then_label; else_label; _ }) ->
          [ block_of then_label; block_of else_label ]
      | Some (Br_null { null_label; notnull_label; _ }) ->
          [ block_of null_label; block_of notnull_label ]
      | Some _ -> []
      | None -> if bi + 1 < nblocks then [ bi + 1 ] else [])) blocks;
  let preds = Array.make nblocks [] in
  Array.iteri (fun bi ts ->
    List.iter (fun t -> preds.(t) <- bi :: preds.(t)) ts) succ;
  let reachable = Array.make nblocks false in
  let rec reach i =
    if not reachable.(i) then begin
      reachable.(i) <- true; List.iter reach succ.(i)
    end in
  reach 0;
  (* dominators, iterative over reachable blocks *)
  let dom = Array.init nblocks (fun i ->
    Array.init nblocks (fun j -> i = 0 && j = 0 || i <> 0)) in
  let dom_changed = ref true in
  while !dom_changed do
    dom_changed := false;
    for i = 1 to nblocks - 1 do
      if reachable.(i) then begin
        let rp = List.filter (fun p -> reachable.(p)) preds.(i) in
        (match rp with
         | [] -> ()
         | p0 :: rest ->
             let nd = Array.copy dom.(p0) in
             List.iter (fun p ->
               for j = 0 to nblocks - 1 do
                 nd.(j) <- nd.(j) && dom.(p).(j)
               done) rest;
             nd.(i) <- true;
             if nd <> dom.(i) then begin
               dom.(i) <- nd; dom_changed := true
             end)
      end
    done
  done;
  (* natural loops from back edges (target dominates source) *)
  let loop_body : (int, bool array) Hashtbl.t = Hashtbl.create 8 in
  Array.iteri (fun bi ts ->
    List.iter (fun t ->
      if reachable.(bi) && dom.(bi).(t) && t <= bi then begin
        let body = match Hashtbl.find_opt loop_body t with
          | Some b -> b
          | None -> let b = Array.make nblocks false in
                    Hashtbl.replace loop_body t b; b in
        body.(t) <- true;
        let rec walk i =
          if not body.(i) then begin
            body.(i) <- true;
            List.iter walk preds.(i)
          end in
        walk bi
      end) ts) succ;
  let loops =
    Hashtbl.fold (fun h body acc ->
      let s = ref h in
      Array.iteri (fun i inb -> if inb && i > !s then s := i) body;
      (h, !s, body) :: acc) loop_body []
    |> List.sort compare in
  let structured_ok = ref
    (Sys.getenv_opt "SA_WASM_NO_STRUCTURED" = None
     && Array.for_all (fun r -> r) reachable) in
  (* loop ranges contiguous and laminar *)
  List.iter (fun (h, s, body) ->
    for i = h to s do
      if not body.(i) then structured_ok := false
    done) loops;
  List.iter (fun (h1, s1, _) ->
    List.iter (fun (h2, s2, _) ->
      if h1 < h2 && h2 <= s1 && s1 < s2 then
        structured_ok := false) loops) loops;
  let is_header t = List.exists (fun (h, _, _) -> h = t) loops in
  let in_loop i (h, s, _) = h <= i && i <= s in
  Array.iteri (fun bi ts ->
    List.iter (fun t ->
      if t <= bi
         && not (is_header t
                 && List.exists (fun lp ->
                      fst3 lp = t && in_loop bi lp) loops)
      then structured_ok := false;
      (* entry into a loop middle from outside the loop *)
      List.iter (fun ((h, s, _) as lp) ->
        if h < t && t <= s && not (in_loop bi lp)
        then structured_ok := false) loops) ts) succ;
  let structured = !structured_ok in
  if preassign = None then
    (if structured then incr structured_funcs else incr dispatch_funcs);
  (* forward targets needing a block construct *)
  let fwd_targets =
    let acc = ref [] in
    Array.iteri (fun bi ts ->
      List.iter (fun t ->
        if t > bi + 1 && not (List.mem t !acc) then acc := t :: !acc) ts)
      succ;
    !acc in
  (* innermost loop region containing target block t as a
     non-header member; None = top region *)
  let region_of t =
    let best = ref None in
    List.iter (fun (h, s, _) ->
      if h < t && t <= s then
        (match !best with
         | Some (bh, _) when bh >= h -> ()
         | _ -> best := Some (h, s))) loops;
    !best in
  let targets_in_region region =
    List.filter (fun t -> region_of t = region) fwd_targets
    |> List.sort (fun a b -> compare b a) in
  (* open construct stack, innermost first: (is_loop, id) *)
  let cstack : (bool * int) list ref = ref [] in
  let pc = if structured then -1 else declare "$pc" I32 in
  let saw_return = ref false in
  let b_ c = Buffer.add_char body (Char.chr c) in
  (* Stack-exit restore, narrow safe form (cluster 6): when a
     function bump-allocates only via stack_alloc -- no heap/
     arena Alloc and no call whose callee allocations could
     escape -- checkpoint the heap pointer on entry and rewind
     it on return, so repeated calls reuse the same region
     instead of growing pages.  Wider shapes stay bump-only
     (release no-op debt disclosed): rewinding past a heap
     object that escaped would corrupt it. *)
  let stack_restore =
    let has_stack = ref false and unsafe = ref false in
    for i = sg.entry to stop - 1 do
      match m.insts.(i).body with
      | Alloc { stack = true; _ } -> has_stack := true
      | Alloc _ | Call _ | Call_indirect _ -> unsafe := true
      | _ -> ()
    done;
    !has_stack && not !unsafe in
  let stack_ckpt =
    if stack_restore then Some (declare "$stack_ckpt" I32) else None in
  let emit_stack_restore () =
    match stack_ckpt with
    | Some ck -> b_ 0x20; uleb body ck; b_ 0x24; uleb body 0
    | None -> () in
  (* clear exn flag on entry; panic sets it before trapping *)
  b_ 0x41; sleb64 body 0L; b_ 0x24; uleb body 1;
  (match stack_ckpt with
   | Some ck -> b_ 0x23; uleb body 0; b_ 0x21; uleb body ck
   | None -> ());
  if structured then begin
    (* open top-region forward-target blocks, outermost
       (largest target) first *)
    List.iter (fun t ->
      b_ 0x02; b_ 0x40; cstack := (false, t) :: !cstack)
      (targets_in_region None)
  end else begin
    b_ 0x03; b_ 0x40;
    for _ = 1 to nblocks do b_ 0x02; b_ 0x40 done;
    b_ 0x20; uleb body pc; b_ 0x0e;
    uleb body nblocks;
    for i = 0 to nblocks - 1 do uleb body i done;
    uleb body (nblocks - 1)
  end;
  Array.iteri (fun bi insts ->
    if structured then begin
      (* close this block's forward-target construct just
         before its code, then open a loop construct if this
         block is a natural-loop header, with the loop
         region's target blocks inside it *)
      if List.mem bi fwd_targets then begin
        (match !cstack with
         | (false, t) :: rest when t = bi -> cstack := rest
         | _ -> err ("structured block stack mismatch in " ^ sg.fname));
        b_ 0x0b
      end;
      List.iter (fun (h, s, _) ->
        if h = bi then begin
          b_ 0x03; b_ 0x40; cstack := (true, h) :: !cstack;
          List.iter (fun t ->
            b_ 0x02; b_ 0x40; cstack := (false, t) :: !cstack)
            (targets_in_region (Some (h, s)))
        end) loops
    end else b_ 0x0b;
    (* Cluster 17 fallthrough: block bi's code sits just before
       block bi+1's code (nested-block dispatch layout), so a
       transfer to the next block is a natural fallthrough --
       emit nothing instead of pc-set + br + loop + br_table.
       Measured on the 10M-iteration loop bench (evidence
       cluster17). *)
    let goto ?(extra = 0) target =
      if target <> bi + 1 then
        if structured then begin
          (* forward: br out of the target block construct;
             back edge: br to the loop construct (continue) *)
          let construct =
            if target <= bi then (true, target) else (false, target) in
          let rec depth d = function
            | [] -> err ("structured goto target not open in "
                         ^ sg.fname)
            | x :: _ when x = construct -> d
            | _ :: rest -> depth (d + 1) rest in
          b_ 0x0c; uleb body (depth 0 !cstack + extra)
        end else begin
          b_ 0x41; sleb64 body (Int64.of_int target);
          b_ 0x21; uleb body pc;
          b_ 0x0c; uleb body (nblocks - 1 - bi + extra)
        end
    in
    let terminated = ref false in
    List.iter (fun inst ->
    if not !terminated then
    match inst with
    | Label _ -> ()
    | Assign { dst; src } ->
        (match src with
         | Const_ref c -> Hashtbl.replace prov dst (c, None)
         | Reg r ->
             (match Hashtbl.find_opt prov r with
              | Some p -> Hashtbl.replace prov dst p
              | None -> Hashtbl.remove prov dst)
         | _ -> Hashtbl.remove prov dst);
        set_prim dst (prim_of_value src);
        let w = value_width src in
        let di = declare dst w in
        emit_value w src;
        Buffer.add_char body '\x21'; uleb body di
    | Op { dst; op; a; b; c; target_ty } ->
        if c <> None then err "ternary op outside wasm cluster 1";
        let lhs_ty = prim_of_value a in
        let rhs_ty = match b with Some bv -> prim_of_value bv | None -> Sa_types.I64 in
        set_prim dst
          (if Syntax.op_is_float op && not (Syntax.op_is_compare op) then
             (match op with
              | Op_fptrunc -> Sa_types.F32
              | Op_fpext -> Sa_types.F64
              | Op_sitofp | Op_uitofp ->
                  (match target_ty with Some t -> t | None -> Sa_types.F64)
              | Op_fptosi -> Sa_types.I64
              | Op_bitcast ->
                  (match target_ty with Some t -> t | None -> lhs_ty)
              | _ -> Sa_types.F64)
           else if Syntax.op_is_compare op then Sa_types.I1
           else if Syntax.op_is_conversion op then
             (match target_ty with Some t -> t | None -> lhs_ty)
           else (match lhs_ty with
                 | Sa_types.U8 | Sa_types.U16 | Sa_types.U32
                 | Sa_types.U64 -> Sa_types.U64
                 | _ -> Sa_types.I64));
        (match b with
         | None ->
             let aw = value_width a in
             (match op with
              | Op_neg when aw = F64 ->
                  let di = declare dst aw in
                  emit_value aw a;
                  Buffer.add_char body '\x9a';
                  Buffer.add_char body '\x21'; uleb body di
              | Op_neg ->
                  let di = declare dst aw in
                  emit_value aw (Imm 0L); emit_value aw a;
                  Buffer.add_char body (Char.chr (binop_byte aw Op_sub));
                  Buffer.add_char body '\x21'; uleb body di
              | Op_not ->
                  let di = declare dst aw in
                  emit_value aw a; emit_value aw (Imm (-1L));
                  Buffer.add_char body (Char.chr (binop_byte aw Op_xor));
                  Buffer.add_char body '\x21'; uleb body di
              | Op_trunc | Op_zext | Op_sext ->
                  (* no target: interp width=None is 64, so trunc/sext
                     are identity and zext masks the source width
                     (cluster 9, sa_std `trunc blen` shape) *)
                  let tw = match target_ty with
                    | Some ty -> wty_of_prim_exn sg.fname ty
                    | None -> aw in
                  let di = declare dst tw in
                  emit_value aw a;
                  (match op with
                   | Op_trunc when aw <> F64 && target_ty <> None ->
                       (* interp: mask to target width, sign-extend
                          signed targets (cluster 11) *)
                       if aw = I32 then Buffer.add_char body '\xac';
                       let t = Option.get target_ty in
                       let bits = Sa_types.prim_type_bits t in
                       if bits < 64 then begin
                         let sh = Int64.of_int (64 - bits) in
                         Buffer.add_char body '\x42'; sleb64 body sh;
                         Buffer.add_char body '\x86';
                         Buffer.add_char body '\x42'; sleb64 body sh;
                         let signed = match t with
                           | Sa_types.I1 | Sa_types.I8 | Sa_types.I16
                           | Sa_types.I32 -> true | _ -> false in
                         Buffer.add_char body
                           (if signed then '\x87' else '\x88')
                       end;
                       if tw = I32 then Buffer.add_char body '\xa7'
                   | Op_zext when aw <> F64 ->
                       (* interp: mask to the *source* prim width
                          (i16 load -1 zexts to 65535, cluster 11) *)
                       if aw = I32 then Buffer.add_char body '\xad';
                       let bits = Sa_types.prim_type_bits lhs_ty in
                       if bits < 64 then begin
                         Buffer.add_char body '\x42';
                         sleb64 body
                           (Int64.sub (Int64.shift_left 1L bits) 1L);
                         Buffer.add_char body '\x83'
                       end;
                       if tw = I32 then Buffer.add_char body '\xa7'
                   | _ ->
                  (match aw, tw, op with
                   | I64, I32, _ -> Buffer.add_char body '\xa7'
                   | I32, I64, Op_sext -> Buffer.add_char body '\xac'
                   | I32, I64, _ -> Buffer.add_char body '\xad'
                   | F64, I64, _ -> Buffer.add_char body '\xb0'
                   | F64, I32, _ -> Buffer.add_char body '\xaa'
                   | I64, F64, _ -> Buffer.add_char body '\xb9'
                   | I32, F64, _ -> Buffer.add_char body '\xb7'
                   | _ -> ()));
                  Buffer.add_char body '\x21'; uleb body di
              | Op_fneg ->
                  let di = declare dst F64 in
                  emit_value aw a;
                  if aw = I64 then Buffer.add_char body '\xbf'
                  else if aw = I32 then begin
                    Buffer.add_char body '\xbe';
                    Buffer.add_char body '\xbb'
                  end;
                  Buffer.add_char body '\x9a';
                  Buffer.add_char body '\x21'; uleb body di
              | Op_bitcast ->
                  (* cluster 9: ptr/int/float bit reinterpret, interp
                     masking for narrow signed targets *)
                  let tw = match target_ty with
                    | Some ty -> wty_of_prim_exn sg.fname ty
                    | None -> aw in
                  let di = declare dst tw in
                  emit_value aw a;
                  (match tw with
                   | F64 ->
                       if aw = I64 then Buffer.add_char body '\xbf'
                       else if aw = I32 then begin
                         (* int -> f32 target: low 32 bits as f32,
                            stored promoted (interp bitcast) *)
                         Buffer.add_char body '\xbe';
                         Buffer.add_char body '\xbb'
                       end
                   | I64 | I32 ->
                       if aw = F64 && lhs_ty = Sa_types.F32 then begin
                         (* f32 value held promoted in f64 slot:
                            demote, reinterpret 32-bit pattern,
                            zero-extend (interp movd eax form) *)
                         Buffer.add_char body '\xb6';
                         Buffer.add_char body '\xbc';
                         Buffer.add_char body '\xad'
                       end else if aw = F64 then Buffer.add_char body '\xbd'
                       else if aw = I32 then Buffer.add_char body '\xad';
                       (match target_ty with
                        | Some t ->
                            let bits = Sa_types.prim_type_bits t in
                            if bits < 64 then begin
                              let sh = Int64.of_int (64 - bits) in
                              Buffer.add_char body '\x42';
                              sleb64 body sh;
                              Buffer.add_char body '\x86';
                              Buffer.add_char body '\x42';
                              sleb64 body sh;
                              let signed = match t with
                                | Sa_types.I1 | Sa_types.I8 | Sa_types.I16
                                | Sa_types.I32 -> true | _ -> false in
                              Buffer.add_char body
                                (if signed then '\x87' else '\x88')
                            end
                        | None -> ());
                       if tw = I32 then Buffer.add_char body '\xa7');
                  Buffer.add_char body '\x21'; uleb body di
              | Op_fptosi | Op_sitofp | Op_uitofp | Op_fptrunc | Op_fpext ->
                  let tw = match op with
                    | Op_fptosi -> I64 | _ -> F64 in
                  let di = declare dst tw in
                  emit_value aw a;
                  (match op, aw with
                   | Op_fptosi, F64 ->
                       (* trunc_sat: interp saturates, plain trunc traps *)
                       Buffer.add_char body '\xfc';
                       Buffer.add_char body '\x06'
                   | Op_fptosi, I32 -> Buffer.add_char body '\xad'
                   | Op_fptosi, I64 -> ()
                   | Op_sitofp, I64 when target_ty = Some Sa_types.F32 ->
                       Buffer.add_char body '\xb4';
                       Buffer.add_char body '\xbb'
                   | Op_sitofp, I32 when target_ty = Some Sa_types.F32 ->
                       Buffer.add_char body '\xb2';
                       Buffer.add_char body '\xbb'
                   | Op_uitofp, I64 when target_ty = Some Sa_types.F32 ->
                       Buffer.add_char body '\xb5';
                       Buffer.add_char body '\xbb'
                   | Op_uitofp, I32 when target_ty = Some Sa_types.F32 ->
                       Buffer.add_char body '\xb3';
                       Buffer.add_char body '\xbb'
                   | Op_sitofp, I64 -> Buffer.add_char body '\xb9'
                   | Op_sitofp, I32 -> Buffer.add_char body '\xb7'
                   | Op_uitofp, I64 -> Buffer.add_char body '\xba'
                   | Op_uitofp, I32 -> Buffer.add_char body '\xb8'
                   | Op_fptrunc, F64 ->
                       Buffer.add_char body '\xb6';
                       Buffer.add_char body '\xbb'
                   | Op_fpext, I32 ->
                       Buffer.add_char body '\xbe';
                       Buffer.add_char body '\xbb'
                   | Op_fpext, I64 -> Buffer.add_char body '\xbf'
                   | _, F64 -> ()
                   | _ -> err ("fp conversion shape outside wasm cluster 9 in "
                               ^ sg.fname));
                  Buffer.add_char body '\x21'; uleb body di
              | _ -> err ("unary op " ^ op_kind_name op ^ " outside wasm cluster 1"))
         | Some bv ->
             let aw = value_width a in
             let bw = value_width bv in
             let is_fcmp = match op with
               | Op_fcmp_eq | Op_fcmp_ne | Op_fcmp_lt | Op_fcmp_le
               | Op_fcmp_gt | Op_fcmp_ge | Op_fadd | Op_fsub
               | Op_fmul | Op_fdiv -> true | _ -> false in
             let w = if is_fcmp || aw = F64 || bw = F64 then F64
                     else if aw = I64 || bw = I64 then I64 else I32 in
             let rw = if is_compare op then I32 else w in
             let di = declare dst rw in
             (* cluster 9 const fold: both-immediate integer binop
                folds at emit (clean-room peephole); div/rem by
                zero stays unfolded so the trap is preserved *)
             let folded = match a, bv with
               | Imm x, Imm y when w <> F64 ->
                   let sh = Int64.to_int (Int64.logand y 63L) in
                   (match op with
                    | Op_add -> Some (Int64.add x y)
                    | Op_sub -> Some (Int64.sub x y)
                    | Op_mul -> Some (Int64.mul x y)
                    | Op_and -> Some (Int64.logand x y)
                    | Op_or -> Some (Int64.logor x y)
                    | Op_xor -> Some (Int64.logxor x y)
                    | Op_shl -> Some (Int64.shift_left x sh)
                    | Op_ashr | Op_shr -> Some (Int64.shift_right x sh)
                    | Op_lshr -> Some (Int64.shift_right_logical x sh)
                    | Op_sdiv | Op_div when y <> 0L && not (x = Int64.min_int && y = -1L) ->
                        Some (Int64.div x y)
                    | Op_srem | Op_rem when y <> 0L ->
                        Some (if x = Int64.min_int && y = -1L then 0L
                              else Int64.rem x y)
                    | Op_eq -> Some (if x = y then 1L else 0L)
                    | Op_ne -> Some (if x <> y then 1L else 0L)
                    | Op_slt | Op_lt -> Some (if x < y then 1L else 0L)
                    | Op_sle -> Some (if x <= y then 1L else 0L)
                    | Op_sgt | Op_gt -> Some (if x > y then 1L else 0L)
                    | Op_sge -> Some (if x >= y then 1L else 0L)
                    | Op_ult -> Some (if Int64.unsigned_compare x y < 0 then 1L else 0L)
                    | Op_ule -> Some (if Int64.unsigned_compare x y <= 0 then 1L else 0L)
                    | Op_ugt -> Some (if Int64.unsigned_compare x y > 0 then 1L else 0L)
                    | Op_uge -> Some (if Int64.unsigned_compare x y >= 0 then 1L else 0L)
                    | _ -> None)
               | _ -> None in
             (match folded with
              | Some v ->
                  let v = if rw = I32 then
                      Int64.shift_right (Int64.shift_left v 32) 32
                    else v in
                  emit_value rw (Imm v)
              | None ->
                  (* widths snapshot before declare: dst may be an
                     operand name gaining a wider slot (cluster 7) *)
                  let emit_widened vw prim v =
                    emit_value vw v;
                    if vw = I32 && w = I64 then
                      Buffer.add_char body
                        (match prim with
                         | Sa_types.I8 | Sa_types.I16 | Sa_types.I32 ->
                             '\xac'
                         | _ -> '\xad')
                    else if is_fcmp && vw = I64 then
                      Buffer.add_char body '\xbf'
                    else if is_fcmp && vw = I32 then begin
                      Buffer.add_char body '\xbe';
                      Buffer.add_char body '\xbb'
                    end
                  in
                  emit_widened aw lhs_ty a;
                  (* interp: div/rem/shr/lt/gt aliases are
                     unsigned when the lhs prim type is unsigned;
                     lshr/shr mask lhs to its prim width first *)
                  let unsigned_lhs = match lhs_ty with
                    | Sa_types.U8 | Sa_types.U16 | Sa_types.U32
                    | Sa_types.U64 -> true | _ -> false in
                  if w = I64 && (op = Op_lshr
                                 || (op = Op_shr && unsigned_lhs)) then begin
                    let bits = Sa_types.prim_type_bits lhs_ty in
                    if bits < 64 then begin
                      Buffer.add_char body '\x42';
                      sleb64 body
                        (Int64.sub (Int64.shift_left 1L bits) 1L);
                      Buffer.add_char body '\x83'
                    end
                  end;
                  emit_widened bw rhs_ty bv;
                  let op = if unsigned_lhs then
                      (match op with
                       | Op_div -> Op_udiv | Op_rem -> Op_urem
                       | Op_shr -> Op_lshr | Op_lt -> Op_ult
                       | Op_gt -> Op_ugt | o -> o)
                    else op in
                  Buffer.add_char body (Char.chr (binop_byte w op)));
             Buffer.add_char body '\x21'; uleb body di)
    | Call { dst; func; args } ->
        (match dst, Hashtbl.find_opt sigs func with
         | Some d, Some callee -> set_prim d callee.return_ty
         | _ -> ());
        (match Hashtbl.find_opt sigs func, Hashtbl.find_opt index_of func with
         | Some callee, Some idx ->
             if List.length args <> List.length callee.params then
               err ("call arity mismatch to " ^ func);
             List.iter2 (fun arg p ->
                 emit_value (wty_of_prim_exn func p.pty) arg.aval)
               args callee.params;
             Buffer.add_char body '\x10'; uleb body idx;
             if callee.return_fallible then begin
               (* multi-value (status, value): value on top *)
               (match dst with
                | Some d ->
                    if callee.return_ty <> Sa_types.Void then begin
                      let di = declare d (wty_of_prim_exn func callee.return_ty) in
                      Buffer.add_char body '\x21'; uleb body di
                    end;
                    let si = declare (d ^ "$status") I64 in
                    Buffer.add_char body '\x21'; uleb body si
                | None ->
                    if callee.return_ty <> Sa_types.Void then
                      Buffer.add_char body '\x1a';
                    Buffer.add_char body '\x1a')
             end else
             (match dst, callee.return_ty with
              | Some d, ty when ty <> Sa_types.Void ->
                  let di = declare d (wty_of_prim_exn func ty) in
                  Buffer.add_char body '\x21'; uleb body di
              | Some _, _ -> err ("call dst for void callee " ^ func)
              | None, ty when ty <> Sa_types.Void -> Buffer.add_char body '\x1a'
              | None, _ -> ())
         | _ -> err ("call to undefined function " ^ func ^ " in wasm backend"))
    | Call_indirect { dst; fn; args; carried_sig } ->
        (* Closure object {code_index, ncaptures, captures...}:
           args first, then checked code_index, call_indirect.
           Signature narrowed by carried_sig when present
           (cluster 6), else inferred uniquely from same-arity
           defined/extern functions (see emit_wasm_stage);
           ambiguity without a carried sig fails loudly. *)
        let arg_hints =
          List.map (fun arg ->
              match arg.aval with
              | Imm _ | Imm_u _ -> None
              | Reg r when not (Hashtbl.mem prim_ty r) -> None
              | v -> wty_of_prim (prim_of_value v)) args in
        let prov_target =
          match (match fn with
                 | Reg r -> Hashtbl.find_opt prov r
                 | _ -> None) with
          | Some (cname, Some offset)
            when Int64.rem offset 8L = 0L ->
              let slot = Int64.to_int (Int64.div offset 8L) in
              (match List.find_opt (fun c -> c.cname = cname) m.consts with
               | Some c when slot < List.length c.vtable_slots ->
                   Some (snd (List.nth c.vtable_slots slot))
               | _ -> None)
          | _ -> None in
        let (type_idx, param_wtys, result_wtys, fallible, result_prim) =
          indirect (dst <> None) arg_hints prov_target carried_sig in
        (match dst, result_prim, result_wtys with
         | Some d, Some prim, _ -> set_prim d prim
         | Some d, None, [ I32 ] -> set_prim d Sa_types.I32
         | Some d, None, [ I64; I32 ] -> set_prim d Sa_types.I32
         | Some d, None, [ F64 ] -> set_prim d Sa_types.F64
         | Some d, None, [ I64; F64 ] -> set_prim d Sa_types.F64
         | Some d, None, _ -> set_prim d Sa_types.I64
         | None, _, _ -> ());
        List.iter2 (fun arg w -> emit_value w arg.aval) args param_wtys;
        let code = declare "$closure_code" I64 in
        emit_checked_base fn;
        Buffer.add_char body '\x29'; uleb body 0; uleb body 0;
        Buffer.add_char body '\x21'; uleb body code;
        Buffer.add_char body '\x20'; uleb body code;
        Buffer.add_char body '\x42'; sleb64 body 0L;
        Buffer.add_char body '\x53';
        Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
        Buffer.add_char body '\x00'; Buffer.add_char body '\x0b';
        Buffer.add_char body '\x20'; uleb body code;
        Buffer.add_char body '\x42';
        sleb64 body (Int64.of_int table_size);
        Buffer.add_char body '\x55';
        Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
        Buffer.add_char body '\x00'; Buffer.add_char body '\x0b';
        Buffer.add_char body '\x20'; uleb body code;
        Buffer.add_char body '\xa7';
        Buffer.add_char body '\x11'; uleb body type_idx; uleb body 0;
        (match result_wtys, dst, fallible with
         | [], None, _ -> ()
         | [ w ], Some d, false ->
             let di = declare d w in
             Buffer.add_char body '\x21'; uleb body di
         | [ _ ], None, _ -> Buffer.add_char body '\x1a'
         | [ I64; w ], Some d, true ->
             let di = declare d w in
             Buffer.add_char body '\x21'; uleb body di;
             let si = declare (d ^ "$status") I64 in
             Buffer.add_char body '\x21'; uleb body si
         | [ I64 ], Some d, true ->
             let si = declare (d ^ "$status") I64 in
             Buffer.add_char body '\x21'; uleb body si
         | _ -> err ("call_indirect result shape outside wasm cluster 5 in "
                     ^ sg.fname))
    | Return v ->
        saw_return := true; terminated := true;
        emit_stack_restore ();
        if sg.return_fallible then begin
          Buffer.add_char body '\x42'; sleb64 body 0L;
          (match v, sg.return_ty with
           | Some value, ty when ty <> Sa_types.Void ->
               emit_value (wty_of_prim_exn sg.fname ty) value
           | None, Sa_types.Void -> ()
           | _ -> err ("return shape mismatch in " ^ sg.fname))
        end else
        (match v, sg.return_ty with
         | Some value, ty when ty <> Sa_types.Void ->
             emit_value (wty_of_prim_exn sg.fname ty) value
         | None, Sa_types.Void -> ()
         | _ -> err ("return shape mismatch in " ^ sg.fname));
        Buffer.add_char body '\x0f'
    | Jmp target -> terminated := true; goto (block_of target)
    | Br { cond; then_label; else_label } ->
        terminated := true;
        let tb = block_of then_label and eb = block_of else_label in
        (* cluster 17: one side is the next block -> conditional
           dispatch only on the other side, fallthrough otherwise *)
        if tb = bi + 1 && eb = bi + 1 then ()
        else if eb = bi + 1 then begin
          emit_value (type_of_reg cond) (Reg cond);
          if type_of_reg cond = I64 then begin
            Buffer.add_char body '\x42'; sleb64 body 0L;
            Buffer.add_char body '\x52'
          end;
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          goto ~extra:1 tb;
          Buffer.add_char body '\x0b'
        end else if tb = bi + 1 then begin
          emit_value (type_of_reg cond) (Reg cond);
          if type_of_reg cond = I64 then begin
            Buffer.add_char body '\x42'; sleb64 body 0L;
            Buffer.add_char body '\x51'
          end else Buffer.add_char body '\x45';
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          goto ~extra:1 eb;
          Buffer.add_char body '\x0b'
        end else if structured then begin
          emit_value (type_of_reg cond) (Reg cond);
          if type_of_reg cond = I64 then begin
            Buffer.add_char body '\x42'; sleb64 body 0L;
            Buffer.add_char body '\x52'
          end;
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          goto ~extra:1 tb;
          Buffer.add_char body '\x05';
          goto ~extra:1 eb;
          Buffer.add_char body '\x0b';
          Buffer.add_char body '\x00'
        end else begin
          emit_value (type_of_reg cond) (Reg cond);
          if type_of_reg cond = I64 then begin
            Buffer.add_char body '\x42'; sleb64 body 0L;
            Buffer.add_char body '\x52'
          end;
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          b_ 0x41; sleb64 body (Int64.of_int tb);
          b_ 0x21; uleb body pc;
          Buffer.add_char body '\x05';
          b_ 0x41; sleb64 body (Int64.of_int eb);
          b_ 0x21; uleb body pc;
          Buffer.add_char body '\x0b';
          b_ 0x0c; uleb body (nblocks - 1 - bi)
        end
    | Br_null { reg; null_label; notnull_label } ->
        terminated := true;
        let nb = block_of null_label and nnb = block_of notnull_label in
        if nb = bi + 1 && nnb = bi + 1 then ()
        else if nnb = bi + 1 then begin
          emit_value I64 (Reg reg);
          Buffer.add_char body '\x50';
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          goto ~extra:1 nb;
          Buffer.add_char body '\x0b'
        end else if nb = bi + 1 then begin
          emit_value I64 (Reg reg);
          Buffer.add_char body '\x42'; sleb64 body 0L;
          Buffer.add_char body '\x52';
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          goto ~extra:1 nnb;
          Buffer.add_char body '\x0b'
        end else if structured then begin
          emit_value I64 (Reg reg);
          Buffer.add_char body '\x50';
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          goto ~extra:1 nb;
          Buffer.add_char body '\x05';
          goto ~extra:1 nnb;
          Buffer.add_char body '\x0b';
          Buffer.add_char body '\x00'
        end else begin
          emit_value I64 (Reg reg);
          Buffer.add_char body '\x50';
          Buffer.add_char body '\x04'; Buffer.add_char body '\x40';
          b_ 0x41; sleb64 body (Int64.of_int nb);
          b_ 0x21; uleb body pc;
          Buffer.add_char body '\x05';
          b_ 0x41; sleb64 body (Int64.of_int nnb);
          b_ 0x21; uleb body pc;
          Buffer.add_char body '\x0b';
          b_ 0x0c; uleb body (nblocks - 1 - bi)
        end
    | Panic code ->
        saw_return := true; terminated := true;
        b_ 0x41; sleb64 body 1L; b_ 0x24; uleb body 1;
        emit_value I64 code; b_ 0x24; uleb body 2;
        b_ 0x42; sleb64 body 0L; b_ 0x24; uleb body 3;
        b_ 0x42; sleb64 body 0L; b_ 0x24; uleb body 4;
        if try_table_form then begin
          (* second form: throw sa_exn_tag(code, 0, 0);
             exn globals already set for flag readers *)
          b_ 0x23; uleb body 2; b_ 0x23; uleb body 3;
          b_ 0x23; uleb body 4; b_ 0x08; uleb body 0
        end else b_ 0x00
    | Panic_msg { code; msg; len } ->
        saw_return := true; terminated := true;
        b_ 0x41; sleb64 body 1L; b_ 0x24; uleb body 1;
        emit_value I64 code; b_ 0x24; uleb body 2;
        (match msg with
         | Some mv -> emit_value I64 mv
         | None -> b_ 0x42; sleb64 body 0L);
        b_ 0x24; uleb body 3;
        (match len with
         | Some lv -> emit_value I64 lv
         | None -> b_ 0x42; sleb64 body 0L);
        b_ 0x24; uleb body 4;
        if try_table_form then begin
          b_ 0x23; uleb body 2; b_ 0x23; uleb body 3;
          b_ 0x23; uleb body 4; b_ 0x08; uleb body 0
        end else b_ 0x00
    | Early_return ->
        saw_return := true; terminated := true;
        emit_stack_restore ();
        if sg.return_fallible then begin
          b_ 0x42; sleb64 body 1L;
          if sg.return_ty <> Sa_types.Void then begin
            let w = wty_of_prim_exn sg.fname sg.return_ty in
            emit_value w (Imm 0L)
          end
        end else if sg.return_ty <> Sa_types.Void then begin
          (* interp: early_return in a non-fallible frame returns
             status 1 as the frame's value (main rc=1) *)
          let w = wty_of_prim_exn sg.fname sg.return_ty in
          emit_value w (Imm 1L)
        end;
        b_ 0x0f
    | Try_op { dst; src } ->
        set_prim dst (prim_of_reg src);
        let si = declare (src ^ "$status") I64 in
        b_ 0x20; uleb body si; b_ 0x50;
        b_ 0x04; b_ 0x40;
        (* status = 0: dst = payload (src local already holds it) *)
        let di = declare dst (type_of_reg src) in
        emit_value (type_of_reg src) (Reg src); b_ 0x21; uleb body di;
        b_ 0x05;
        if sg.return_fallible then begin
          b_ 0x20; uleb body si;
          if sg.return_ty <> Sa_types.Void then
            emit_value (wty_of_prim_exn sg.fname sg.return_ty) (Reg src)
        end else if sg.return_ty <> Sa_types.Void then begin
          (* interp: error status propagates as the non-fallible
             frame's return value (main rc=status) *)
          b_ 0x20; uleb body si;
          (match wty_of_prim_exn sg.fname sg.return_ty with
           | I64 -> ()
           | I32 -> b_ 0xa7
           | F64 -> b_ 0xb9)
        end;
        b_ 0x0f;
        b_ 0x0b
    | Try_bare src ->
        let si = declare (src ^ "$status") I64 in
        b_ 0x20; uleb body si; b_ 0x50;
        b_ 0x04; b_ 0x40;
        b_ 0x05;
        if sg.return_fallible then begin
          b_ 0x20; uleb body si;
          if sg.return_ty <> Sa_types.Void then
            emit_value (wty_of_prim_exn sg.fname sg.return_ty) (Reg src)
        end else if sg.return_ty <> Sa_types.Void then begin
          b_ 0x20; uleb body si;
          (match wty_of_prim_exn sg.fname sg.return_ty with
           | I64 -> ()
           | I32 -> b_ 0xa7
           | F64 -> b_ 0xb9)
        end;
        b_ 0x0f;
        b_ 0x0b
    | Alloc { dst; size; _ } ->
        set_prim dst Sa_types.Ptr;
        let sz = declare "$alloc_sz" I64 in
        let nw = declare "$alloc_new" I64 in
        let pt = declare "$alloc_ptr" I32 in
        let di = declare dst I64 in
        let b c = Buffer.add_char body (Char.chr c) in
        let lg i = b 0x20; uleb body i in
        let ls i = b 0x21; uleb body i in
        let imm64 v = b 0x42; sleb64 body v in
        let trap_if () = b 0x04; b 0x40; b 0x00; b 0x0b in
        b 0x23; uleb body 0; ls pt;
        emit_value I64 size; ls sz;
        lg sz; imm64 0L; b 0x53; trap_if ();
        (* new = heap + 8 + align8(size), i64 checked vs i32
           space.  Cluster 12: 8-byte size header at heap ptr,
           object at ptr+8, so realloc knows the old size and
           can zero-fill the growth tail like interp. *)
        lg pt; b 0xad; imm64 8L; b 0x7c; lg sz; imm64 7L; b 0x7c;
        imm64 (-8L); b 0x83; b 0x7c; ls nw;
        lg nw; imm64 4294967296L; b 0x55; trap_if ();
        (* grow if new > memory.size * 65536 *)
        lg nw; b 0x3f; b 0x00; b 0xad; imm64 65536L; b 0x7e; b 0x55;
        b 0x04; b 0x40;
        lg nw; b 0x3f; b 0x00; b 0xad; imm64 65536L; b 0x7e; b 0x7d;
        imm64 65535L; b 0x7c; imm64 65536L; b 0x80; b 0xa7;
        b 0x40; b 0x00; b 0x41; sleb64 body (-1L); b 0x46; trap_if ();
        b 0x0b;
        lg nw; b 0xa7; b 0x24; uleb body 0;
        lg pt; lg sz; b 0x37; uleb body 0; uleb body 0;
        lg pt; b 0xad; imm64 8L; b 0x7c; ls di
    | Load { dst; base; offset; ty; _ } ->
        (match Hashtbl.find_opt prov base with
         | Some (c, None) when ty = Sa_types.Ptr ->
             Hashtbl.replace prov dst (c, Some offset)
         | _ -> Hashtbl.remove prov dst);
        emit_load_at dst ty base offset
    | Store { base; offset; value; ty; _ } ->
        let ty = match ty with Some t -> t
          | None -> if value_width value = I64 then Sa_types.I64 else Sa_types.I32 in
        emit_store_at base offset value ty
    (* Atomics (cluster 4): plain lowering, mirroring interp.
       Memory is non-shared and there is no thread cluster, so
       ordering is unobservable by any second agent; width
       masking/normalisation matches interp + ASM. *)
    | Atomic_load { dst; base; offset; ty; _ } ->
        check_atomic_ty ty;
        emit_load_at dst ty base offset
    | Atomic_store { base; offset; value; ty; _ } ->
        let ty = match ty with Some t -> t
          | None -> if value_width value = I64 then Sa_types.I64 else Sa_types.I32 in
        check_atomic_ty ty;
        emit_store_at base offset value ty
    | Cmpxchg { dst; ok; base; offset; expected; new_value; ty; _ } ->
        set_prim dst (match ty with Some t -> t | None -> Sa_types.U64);
        (match ok with Some o -> set_prim o Sa_types.I1 | None -> ());
        let ty = match ty with Some t -> t | None -> Sa_types.U64 in
        check_atomic_ty ty;
        emit_load_at "$atomic_cur" ty base offset;
        let cur = declare "$atomic_cur" I64 in
        let eq = declare "$atomic_eq" I32 in
        let b c = Buffer.add_char body (Char.chr c) in
        b 0x20; uleb body cur; b 0x42; sleb64 body (width_mask ty); b 0x83;
        emit_value I64 expected; b 0x42; sleb64 body (width_mask ty); b 0x83;
        b 0x51; b 0x21; uleb body eq;
        b 0x20; uleb body eq; b 0x04; b 0x40;
        emit_store_at base offset new_value ty;
        b 0x0b;
        let di = declare dst I64 in
        b 0x20; uleb body cur; b 0x21; uleb body di;
        (match ok with
         | Some o ->
             let oi = declare o I32 in
             b 0x20; uleb body eq; b 0x21; uleb body oi
         | None -> ())
    | Atomic_rmw { dst; base; offset; value; rmw_op; ty; _ } ->
        set_prim dst (match ty with Some t -> t | None -> Sa_types.U64);
        let ty = match ty with Some t -> t | None -> Sa_types.U64 in
        check_atomic_ty ty;
        emit_load_at "$atomic_cur" ty base offset;
        let cur = declare "$atomic_cur" I64 in
        let nv = declare "$atomic_new" I64 in
        let b c = Buffer.add_char body (Char.chr c) in
        (* normalise operand to atomic width (interp/ASM):
           mask, then sign-extend for signed narrow types *)
        emit_value I64 value;
        b 0x42; sleb64 body (width_mask ty); b 0x83;
        (match ty with
         | Sa_types.I8 -> b 0xa7; b 0xc0; b 0xac
         | Sa_types.I16 -> b 0xa7; b 0xc1; b 0xac
         | Sa_types.I32 -> b 0xc2
         | _ -> ());
        b 0x21; uleb body nv;
        let lg i = b 0x20; uleb body i in
        (match rmw_op with
         | Sa_types.Rmw_xchg -> ()
         | Sa_types.Rmw_add -> lg cur; lg nv; b 0x7c; b 0x21; uleb body nv
         | Sa_types.Rmw_sub -> lg cur; lg nv; b 0x7d; b 0x21; uleb body nv
         | Sa_types.Rmw_and -> lg cur; lg nv; b 0x83; b 0x21; uleb body nv
         | Sa_types.Rmw_or -> lg cur; lg nv; b 0x84; b 0x21; uleb body nv
         | Sa_types.Rmw_xor -> lg cur; lg nv; b 0x85; b 0x21; uleb body nv
         | Sa_types.Rmw_min | Sa_types.Rmw_max
         | Sa_types.Rmw_umin | Sa_types.Rmw_umax ->
             lg cur; lg nv;
             b (match rmw_op with
                | Sa_types.Rmw_min -> 0x53 | Sa_types.Rmw_max -> 0x55
                | Sa_types.Rmw_umin -> 0x54 | _ -> 0x56);
             b 0x04; b 0x40; lg cur; b 0x21; uleb body nv; b 0x0b);
        emit_store_at base offset (Reg "$atomic_new") ty;
        let di = declare dst I64 in
        lg cur; b 0x21; uleb body di
    | Fence _ -> ()
    | Ptr_add { dst; base; off } ->
        set_prim dst Sa_types.Ptr;
        let di = declare dst I64 in
        let tmp = declare "$ptr_tmp" I64 in
        let b c = Buffer.add_char body (Char.chr c) in
        emit_value I64 (Reg base); emit_value I64 off; b 0x7c;
        b 0x21; uleb body tmp;
        b 0x20; uleb body tmp; b 0x42; sleb64 body 0L; b 0x53;
        b 0x04; b 0x40; b 0x00; b 0x0b;
        b 0x20; uleb body tmp; b 0x42; sleb64 body 4294967295L; b 0x55;
        b 0x04; b 0x40; b 0x00; b 0x0b;
        b 0x20; uleb body tmp; b 0x21; uleb body di
    | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
        let b c = Buffer.add_char body (Char.chr c) in
        let chk v =
          let tmp = declare "$mem_tmp" I64 in
          emit_value I64 v; b 0x21; uleb body tmp;
          b 0x20; uleb body tmp; b 0x42; sleb64 body 0L; b 0x53;
          b 0x04; b 0x40; b 0x00; b 0x0b;
          emit_value I64 n; b 0x20; uleb body tmp; b 0x7c;
          b 0x42; sleb64 body 4294967296L; b 0x55;
          b 0x04; b 0x40; b 0x00; b 0x0b
        in
        chk dst; chk src;
        emit_checked_base dst;
        emit_checked_base src;
        emit_value I64 n; b 0xa7;
        b 0xfc; uleb body 10; b 0x00; b 0x00
    | Memset { dst; val_byte; n } ->
        let b c = Buffer.add_char body (Char.chr c) in
        let tmp = declare "$mem_tmp" I64 in
        emit_value I64 dst; b 0x21; uleb body tmp;
        b 0x20; uleb body tmp; b 0x42; sleb64 body 0L; b 0x53;
        b 0x04; b 0x40; b 0x00; b 0x0b;
        emit_value I64 n; b 0x20; uleb body tmp; b 0x7c;
        b 0x42; sleb64 body 4294967296L; b 0x55;
        b 0x04; b 0x40; b 0x00; b 0x0b;
        emit_checked_base (Reg "$mem_tmp");
        emit_value I64 val_byte; b 0xa7;
        emit_value I64 n; b 0xa7;
        b 0xfc; uleb body 11; b 0x00
    | Borrow { dst; src; _ } | Raw_cast { dst; src }
    | Assume_safe { dst; src } | Assume_borrow { dst; src; _ } ->
        if Hashtbl.mem const_addr src then
          Hashtbl.replace prov dst (src, None)
        else (match Hashtbl.find_opt prov src with
              | Some p -> Hashtbl.replace prov dst p
              | None -> Hashtbl.remove prov dst);
        let di = declare dst I64 in
        if Hashtbl.mem const_addr src then
          emit_value I64 (Const_ref src)
        else
          emit_value I64 (Reg src);
        Buffer.add_char body '\x21'; uleb body di
    | Release _ | Move_inst _ -> ()
    (* Cluster 7: verifier-only annotations, ASM parity --
       assume_cap/assert_cap/assume_pred/register_contract/
       handle_fails/transfer emit nothing; assert_pred is a
       runtime signed-compare check (ASM exit 191 on failure)
       mirrored as exn globals code=191 + trap, or a thrown
       sa_exn_tag in the try_table form. *)
    | Assume_cap _ | Assert_cap _ | Register_contract _
    | Assume_pred _ | Handle_fails _ | Transfer _ -> ()
    | Assert_pred { reg; op; bound } ->
        let cmp =
          match op with
          | "lt" -> 0x53 | "le" -> 0x57 | "gt" -> 0x55
          | "ge" -> 0x59 | "eq" -> 0x51 | "ne" -> 0x52
          | _ -> err ("assert_pred op " ^ op ^ " in " ^ sg.fname)
        in
        emit_value I64 (Reg reg);
        emit_value I64 bound;
        b_ cmp; b_ 0x45 (* i32.eqz: predicate false *);
        b_ 0x04; b_ 0x40;
        b_ 0x41; sleb64 body 1L; b_ 0x24; uleb body 1;
        b_ 0x42; sleb64 body 191L; b_ 0x24; uleb body 2;
        b_ 0x42; sleb64 body 0L; b_ 0x24; uleb body 3;
        b_ 0x42; sleb64 body 0L; b_ 0x24; uleb body 4;
        if try_table_form then begin
          b_ 0x23; uleb body 2; b_ 0x23; uleb body 3;
          b_ 0x23; uleb body 4; b_ 0x08; uleb body 0
        end else b_ 0x00;
        b_ 0x0b
    | Native text ->
        (* empty asm template is a no-op, mirroring interp/ASM;
           non-empty inline asm stays loud (cluster 12) *)
        let trimmed = String.trim text in
        let empty_template =
          trimmed = ""
          || (try
                let i = String.index trimmed '"' in
                let j = String.index_from trimmed (i + 1) '"' in
                j = i + 1
              with Not_found -> false) in
        if not empty_template then
          err ("native inline asm outside wasm cluster 12 in "
               ^ sg.fname)
    | other ->
        err ("instruction " ^ inst_kind_name (kind_tag other)
             ^ " outside wasm cluster 1 in " ^ sg.fname)
    ) insts;
    if not !terminated then begin
      if bi + 1 >= nblocks then
        err ("fallthrough past last block in " ^ sg.fname);
      goto (bi + 1)
    end;
    if structured then
      (* close loop constructs whose latch is this block,
         innermost (largest header) first *)
      List.iter (fun (h, s, _) ->
        if s = bi then begin
          (match !cstack with
           | (true, t) :: rest when t = h -> cstack := rest
           | _ -> err ("structured loop stack mismatch in "
                       ^ sg.fname));
          b_ 0x0b
        end)
        (List.sort (fun (a, _, _) (b, _, _) -> compare b a) loops)
  ) blocks;
  if not !saw_return then err ("no return in " ^ sg.fname);
  if structured then begin
    if !cstack <> [] then
      err ("structured constructs left open in " ^ sg.fname);
    Buffer.add_char body '\x00';
    Buffer.add_char body '\x0b'
  end else begin
    Buffer.add_char body '\x00';
    Buffer.add_char body '\x0b';
    Buffer.add_char body '\x00';
    Buffer.add_char body '\x0b'
  end;
  let body =
    if Sys.getenv_opt "SA_WASM_NO_PEEPHOLE" <> None then body
    else begin
      let b = Buffer.create (Buffer.length body) in
      Buffer.add_string b (peephole_body (Buffer.contents body));
      b
    end in
  (* dedup by index: coalesced slots share one declaration *)
  let extra =
    Hashtbl.fold (fun _ (i, w) acc -> if i >= n_params then (i, w) :: acc else acc)
      locals [] |> List.sort compare
    |> List.fold_left (fun acc (i, w) ->
         match acc with
         | (j, _) :: _ when j = i -> acc
         | _ -> (i, w) :: acc) []
    |> List.rev |> List.map snd
  in
  let groups =
    List.fold_left (fun acc w ->
        match acc with
        | (c, w') :: rest when w' = w -> (c + 1, w) :: rest
        | _ -> (1, w) :: acc) [] extra |> List.rev
  in
  let out = Buffer.create (Buffer.length body + 16) in
  vec out groups (fun buf (c, w) -> uleb buf c; Buffer.add_char buf (wty_byte w));
  Buffer.add_buffer out body;
  let snapshot =
    Hashtbl.fold (fun key (i, w) acc ->
      let nm = String.sub key 0 (String.index key '\x00') in
      (key, nm, w, i) :: acc) locals []
  in
  (out, snapshot, n_params)

(* Cluster 19: locals coalescing / slot reuse.  First pass
   emits with one local per (name, width) slot; name-level
   backward liveness over the block CFG (uses/defs from the
   IR bodies) then graph-colors same-wty slots whose names
   are never simultaneously live, and a second pass emits
   with the colored indices.  Params keep their ABI indices;
   scratch/status slots (names containing '$': $pc, $base_tmp,
   dst$status, ...) are pinned -- their reads/writes are
   emitter-internal and not in the IR operand sets.  A name
   read before any definition is live-in, so coloring never
   merges it with a slot defined before that read.
   SA_WASM_NO_COALESCE=1 forces the single-pass form (A/B). *)
let emit_func (m : module_) (sigs : (string, func_sig) Hashtbl.t)
    (index_of : (string, int) Hashtbl.t)
    (const_addr : (string, int) Hashtbl.t)
    (indirect : bool -> wty option list -> string option ->
                string option ->
                int * wty list * wty list * bool *
                Sa_types.prim_type option)
    (table_size : int) (try_table_form : bool)
    (sg : func_sig) : Buffer.t =
  let (out1, slots, n_params) =
    emit_func_gen None m sigs index_of const_addr indirect
      table_size try_table_form sg in
  locals_before := !locals_before + List.length slots;
  (* cluster 28: coalesce cost is superlinear in slot count
     (list-set liveness/interference); skip it for large
     functions (SA_WASM_COALESCE_MAX_SLOTS, default 128) --
     on the 54571-line shape it cost ~90% of build time for
     no volume win.  Small functions keep cluster 19. *)
  (* cluster 30 (lion 98333 #5): caps are clamped, so a huge
     env value cannot turn a performance knob into unbounded
     compile time/memory; semantics unchanged at any cap. *)
  let coalesce_max =
    match Sys.getenv_opt "SA_WASM_COALESCE_MAX_SLOTS" with
    | Some v -> (match int_of_string_opt v with
        | Some n -> max 0 (min 1024 n) | None -> 128)
    | None -> 128 in
  if Sys.getenv_opt "SA_WASM_NO_COALESCE" <> None
     || List.length slots > coalesce_max then begin
    locals_after := !locals_after + List.length slots; out1
  end else begin
    (* split blocks exactly as the emitter does *)
    let stop = snd (func_range m sg) in
    let blocks_r : body list list ref = ref [] in
    let cur : body list ref = ref [] in
    let label_block : (string, int) Hashtbl.t = Hashtbl.create 16 in
    let flush () =
      blocks_r := List.rev !cur :: !blocks_r; cur := [] in
    for i = sg.entry to stop - 1 do
      let b = m.insts.(i).body in
      (match b with
       | Label nm ->
           if !cur <> [] then flush ();
           Hashtbl.replace label_block nm (List.length !blocks_r)
       | _ -> ());
      cur := b :: !cur;
      if is_terminator b then flush ()
    done;
    if !cur <> [] then flush ();
    let blocks = Array.of_list (List.rev !blocks_r) in
    let nblocks = Array.length blocks in
    let block_of nm =
      match Hashtbl.find_opt label_block nm with
      | Some i -> i | None -> -1 in
    let succ = Array.make nblocks [] in
    Array.iteri (fun bi insts ->
      let term =
        List.fold_left (fun acc inst ->
          if is_terminator inst then Some inst else acc) None insts in
      succ.(bi) <- (match term with
        | Some (Jmp t) -> [ block_of t ]
        | Some (Br { then_label; else_label; _ }) ->
            [ block_of then_label; block_of else_label ]
        | Some (Br_null { null_label; notnull_label; _ }) ->
            [ block_of null_label; block_of notnull_label ]
        | Some _ -> []
        | None -> if bi + 1 < nblocks then [ bi + 1 ] else [])
      |> List.filter (fun t -> t >= 0)) blocks;
    (* uses/defs per instruction, name level *)
    let uses_defs (b : body) : string list * string list =
      let v = function Reg r -> [ r ] | _ -> [] in
      let vo = function Some x -> v x | None -> [] in
      let args l = List.concat_map (fun a -> v a.aval) l in
      match b with
      | Alloc { dst; size; _ } -> (v size, [ dst ])
      | Load { dst; base; _ } -> ([ base ], [ dst ])
      | Store { base; value; _ } -> (base :: v value, [])
      | Atomic_load { dst; base; _ } -> ([ base ], [ dst ])
      | Atomic_store { base; value; _ } -> (base :: v value, [])
      | Cmpxchg { dst; ok; base; expected; new_value; _ } ->
          (base :: v expected @ v new_value,
           dst :: (match ok with Some o -> [ o ] | None -> []))
      | Atomic_rmw { dst; base; value; _ } -> (base :: v value, [ dst ])
      | Fence _ -> ([], [])
      | Borrow { dst; src; _ } -> ([ src ], [ dst ])
      | Move_inst r | Release r -> ([ r ], [])
      | Assign { dst; src } -> (v src, [ dst ])
      | Op { dst; a; b; c; _ } -> (v a @ vo b @ vo c, [ dst ])
      | Ptr_add { dst; base; off } -> (base :: v off, [ dst ])
      | Jmp _ -> ([], [])
      | Br { cond; _ } -> ([ cond ], [])
      | Br_null { reg; _ } -> ([ reg ], [])
      | Call { dst; args = a; _ } ->
          (args a, match dst with Some d -> [ d ] | None -> [])
      | Call_indirect { dst; fn; args = a; _ } ->
          (v fn @ args a, match dst with Some d -> [ d ] | None -> [])
      | Try_op { dst; src } -> ([ src ], [ dst ])
      | Try_bare r -> ([ r ], [])
      | Early_return -> ([], [])
      | Panic x -> (v x, [])
      | Panic_msg { code; msg; len } -> (v code @ vo msg @ vo len, [])
      | Return x -> (vo x, [])
      | Raw_cast { dst; src } -> ([ src ], [ dst ])
      | Assume_safe { dst; src } -> ([ src ], [ dst ])
      | Assume_borrow { dst; src; _ } -> ([ src ], [ dst ])
      | Assume_cap _ | Assert_cap _ | Register_contract _ -> ([], [])
      | Assume_pred { reg; bound; _ } -> (reg :: v bound, [])
      | Assert_pred { reg; bound; _ } -> (reg :: v bound, [])
      | Handle_fails _ -> ([], [])
      | Transfer { container; value_reg } -> ([ container; value_reg ], [])
      | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
          (v dst @ v src @ v n, [])
      | Memset { dst; val_byte; n } -> (v dst @ v val_byte @ v n, [])
      | Va_op { operands; _ } -> (operands, [])
      | Rdtsc dst -> ([], [ dst ])
      | Label _ | Native _ -> ([], [])
    in
    (* backward liveness at block granularity with in-block
       replay for interference: live_out[bi], then walk the
       block backwards; at each def, the defined name
       interferes with everything live after the instruction
       (copy source excluded for Assign/Borrow-like moves). *)
    let block_use = Array.make nblocks [] in
    let block_def = Array.make nblocks [] in
    Array.iteri (fun bi insts ->
      let defined = ref [] in
      List.iter (fun inst ->
        let (u, d) = uses_defs inst in
        List.iter (fun x ->
          if not (List.mem x !defined)
             && not (List.mem x block_use.(bi))
          then block_use.(bi) <- x :: block_use.(bi)) u;
        List.iter (fun x ->
          if not (List.mem x !defined) then defined := x :: !defined) d)
        insts;
      block_def.(bi) <- !defined) blocks;
    let live_in = Array.make nblocks [] in
    let live_out = Array.make nblocks [] in
    let changed = ref true in
    while !changed do
      changed := false;
      for bi = nblocks - 1 downto 0 do
        let out =
          List.fold_left (fun acc t ->
            List.fold_left (fun acc x ->
              if List.mem x acc then acc else x :: acc) acc live_in.(t))
            [] succ.(bi) in
        let inn =
          List.fold_left (fun acc x ->
            if List.mem x acc then acc else x :: acc)
            block_use.(bi)
            (List.filter (fun x -> not (List.mem x block_def.(bi))) out) in
        if out <> live_out.(bi) || inn <> live_in.(bi) then begin
          live_out.(bi) <- out; live_in.(bi) <- inn; changed := true
        end
      done
    done;
    let interfere : (string, string list) Hashtbl.t =
      Hashtbl.create 64 in
    let add_interf a b =
      if a <> b then begin
        let add x y =
          let cur = match Hashtbl.find_opt interfere x with
            | Some l -> l | None -> [] in
          if not (List.mem y cur) then
            Hashtbl.replace interfere x (y :: cur) in
        add a b; add b a
      end in
    Array.iteri (fun bi insts ->
      let live = ref live_out.(bi) in
      List.iter (fun inst ->
        let (u, d) = uses_defs inst in
        let copy_src =
          match inst with
          | Assign { src = Reg r; _ } -> Some r
          | Borrow { src; _ } | Raw_cast { src; _ }
          | Assume_safe { src; _ } | Assume_borrow { src; _ }
          | Try_op { src; _ } -> Some src
          | _ -> None in
        List.iter (fun dst ->
          List.iter (fun x ->
            if Some x <> copy_src then add_interf dst x) !live) d;
        live := List.filter (fun x -> not (List.mem x d)) !live;
        List.iter (fun x ->
          if not (List.mem x !live) then live := x :: !live) u)
        (List.rev insts);
      (* names live-in together at block entry interfere *)
      List.iter (fun a -> List.iter (add_interf a) !live) !live)
      blocks;
    (* coloring: params and '$' slots pinned at their index;
       other slots greedy by descending interference degree,
       same-wty classes colored independently *)
    let pinned (nm, i) =
      i < n_params || String.contains nm '$' in
    let preassign : (string, int) Hashtbl.t = Hashtbl.create 64 in
    (* final indices are contiguous from n_params: params keep
       ABI indices, every other class (pinned slots are their
       own class) gets a fresh sequential index *)
    let next_idx = ref n_params in
    let fresh_idx () =
      let i = !next_idx in incr next_idx; i in
    List.iter (fun (key, nm, _w, i) ->
      if pinned (nm, i) then
        Hashtbl.replace preassign key
          (if i < n_params then i else fresh_idx ())) slots;
    let degree nm =
      match Hashtbl.find_opt interfere nm with
      | Some l -> List.length l | None -> 0 in
    let rest =
      List.filter (fun (_key, nm, _w, i) -> not (pinned (nm, i))) slots
      |> List.sort (fun (_, a, _, _) (_, b, _, _) ->
           compare (degree b) (degree a)) in
    (* color classes: (wty, index, member names) *)
    let classes : (wty * int * string list) list ref = ref [] in
    List.iter (fun (key, nm, w, _i) ->
      let bad = match Hashtbl.find_opt interfere nm with
        | Some l -> l | None -> [] in
      let rec pick = function
        | [] -> None
        | (w', i, members) :: _ when w' = w
            && not (List.exists (fun m -> List.mem m bad) members) ->
            Some i
        | _ :: tl -> pick tl in
      let idx =
        match pick !classes with
        | Some i -> i
        | None -> fresh_idx () in
      classes :=
        (match List.find_opt (fun (w', i, _) -> w' = w && i = idx)
                 !classes with
         | Some _ ->
             List.map (fun (w', i, members) ->
               if w' = w && i = idx then (w', i, nm :: members)
               else (w', i, members)) !classes
         | None -> (w, idx, [ nm ]) :: !classes);
      Hashtbl.replace preassign key idx) rest;
    let distinct =
      Hashtbl.fold (fun _ i acc ->
        if List.mem i acc then acc else i :: acc) preassign [] in
    locals_after := !locals_after + List.length distinct;
    if List.length distinct >= List.length slots then out1
    else
      let (out2, _, _) =
        emit_func_gen (Some preassign) m sigs index_of const_addr
          indirect table_size try_table_form sg in
      out2
  end

(* Extern capability imports (cluster 3b; classification
   extended cluster 13).  Capability mask aligned with
   cap-dump: backend classification
   (Cap_contract.extern_cap_mask, FS/NET prefix table) plus
   cap tokens declared on the extern signature, plus the
   wasm-side classification below for the residual true-host
   surface cap-dump leaves unclassified (proposal to
   muse/bear, cluster 13): fd_*/sqlite3_*/dlopen family ->
   cap_fs (filesystem / code loaded from it); signal, the
   npm_* and sa_js_* families and the exact JS-handle demo
   names -> cap_host, a wasm-only third class (bit 4; the
   cap_contract annotation surface stays FS/NET, so no
   frontend check changes).  The mask is encoded in the
   import module name so instantiation with an ungranted
   capability fails loudly (LinkError) instead of silently
   stubbing. *)
let cap_host_bit = 4

let wasm_extern_cap_mask name =
  let starts p =
    String.length name >= String.length p
    && String.sub name 0 (String.length p) = p in
  let mask = ref 0 in
  if starts "fd_" || starts "sqlite3_"
     || List.mem name [ "dlopen"; "dlsym"; "dlclose" ]
  then mask := !mask lor Cap_contract.cap_fs_bit;
  if starts "npm_" || starts "sa_js_" || starts "sa_env_"
     || starts "sa_time_" || starts "sa_modstate_"
     || List.mem name
          [ "signal"; "ee_new"; "ee_on"; "ee_emit";
            "ee_max_listeners"; "os_user_info"; "ui_username";
            "hash_new"; "hash_update"; "hash_digest";
            "buf_length";
            (* cluster 27 OCaml-runtime host surface *)
            "sys_exit"; "sa_sys_exit"; "sys_argc"; "sys_argv";
            "mprotect"; "time" ]
  then mask := !mask lor cap_host_bit;
  !mask

let extern_cap_mask (sg : func_sig) : int =
  let declared =
    List.fold_left (fun acc p ->
        match p.pnominal with
        | Some "cap_fs" -> acc lor Cap_contract.cap_fs_bit
        | Some "cap_net" -> acc lor Cap_contract.cap_net_bit
        | _ -> acc) 0 sg.params
  in
  declared lor Cap_contract.extern_cap_mask sg.fname
  lor wasm_extern_cap_mask sg.fname

let cap_module_name mask =
  if mask = 0 then "sa"
  else
    "sa"
    ^ (if mask land Cap_contract.cap_fs_bit <> 0 then "_cap_fs" else "")
    ^ (if mask land Cap_contract.cap_net_bit <> 0 then "_cap_net" else "")
    ^ (if mask land cap_host_bit <> 0 then "_cap_host" else "")

let cap_mask_names mask =
  let parts =
    (if mask land Cap_contract.cap_fs_bit <> 0 then [ "cap_fs" ] else [])
    @ (if mask land Cap_contract.cap_net_bit <> 0 then [ "cap_net" ] else [])
    @ (if mask land cap_host_bit <> 0 then [ "cap_host" ] else [])
  in
  match parts with [] -> "none" | _ -> String.concat "+" parts

(* On-demand import registry: only externs actually called
   from defined functions are imported (first-use order). *)
let collect_externs (m : module_) (defined : func_sig list)
    : func_sig list =
  let by_name = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace by_name s.fname s) m.sigs;
  let seen = Hashtbl.create 16 in
  let acc = ref [] in
  List.iter (fun sg ->
      let (start, stop) = func_range m sg in
      for i = start to stop - 1 do
        match m.insts.(i).body with
        | Call { func; _ } ->
            (match Hashtbl.find_opt by_name func with
             | Some callee
               when (callee.fkind = Sa_types.External
                     || callee.fkind = Sa_types.Exported_decl)
                    && not (Hashtbl.mem seen func) ->
                 Hashtbl.replace seen func ();
                 acc := callee :: !acc
             | _ -> ())
        | _ -> ()
      done) defined;
  List.rev !acc

let cap_names_list mask =
  (if mask land Cap_contract.cap_fs_bit <> 0 then [ "cap_fs" ] else [])
  @ (if mask land Cap_contract.cap_net_bit <> 0 then [ "cap_net" ] else [])
  @ (if mask land cap_host_bit <> 0 then [ "cap_host" ] else [])

(* Shrink (cluster 4), BEAR order: reachability ->
   capability-sensitive dedup -> single-use inline ->
   recheck.  Stages 0..4 are separately emittable so each
   step gets its own A/B size + differential reading. *)

type prepared = {
  pmodule : module_;
  pexports : (string * string) list; (* export name -> defined fname *)
}

let defined_of m =
  List.filter (fun s -> has_body s && s.fkind <> Test_func) m.sigs

let is_wasm_root s =
  s.fname = "main" || s.fkind = Exported || s.fkind = Ffi_wrapper
  || s.fkind = Gpu

let body_insts m sg =
  let (lo, hi) = func_range m sg in
  List.init (hi - lo) (fun i -> m.insts.(lo + i))

let rebuild m (items : (func_sig * instruction list) list) consts =
  (* linear: rev-append per body (cluster 28; the old
     [!insts @ body] was O(functions * instructions) and
     dominated shrink on large programs) *)
  let insts_rev = ref [] in
  let count = ref 0 in
  let sigs =
    List.map (fun (sg, body) ->
        let entry = !count in
        if has_body sg then begin
          insts_rev := List.rev_append body !insts_rev;
          count := !count + List.length body
        end;
        { sg with entry }) items
  in
  { sigs; consts; insts = Array.of_list (List.rev !insts_rev) }
  |> fun m' -> ignore m; m'

let items_of m =
  List.map (fun sg -> (sg, if has_body sg then body_insts m sg else []))
    m.sigs


(* Thread/goroutine cluster (cluster 8, muse DM 97653):
   SA IR has no spawn/go/channel instruction; the thread
   surface is runtime externs (sa_task_/sa_chan_/sa_sync_/
   sa_thr_/pthread_ families).  Built-in runtime in the synchronous
   model, mirroring interp observable semantics (create/spawn
   runs the entry to completion now, writes through the
   shared arg block are visible before join; no parallelism
   is faked).  Runtime is handwritten SA source parsed and
   merged into the module (MoonBit runtime-IR-with-module
   idea, clean-room), only for externs actually called whose
   declared signature matches the canonical one; a mismatched
   declaration stays a host import.  Handles are small ints
   indexing a slot table in a static state block (interp
   handles start at 100000, ours at 1 -- opaque either way);
   objects live on the bump heap and are never reclaimed
   (release debt).  Entry convention: task/coop/once entries
   are (ptr) -> void, thr/pthread entries (ptr) -> i64; a
   deviating entry traps loudly on call_indirect signature
   mismatch.  Disclosed limits: sleep/yield/select-timeout
   do not wait on a wall clock (select timeout>0 returns -2
   at once, timeout<0 returns the BLOCKED code at once);
   supervised sink is never called (entry panic traps and
   propagates); sa_thr_exit traps with exn_code = result
   instead of unwinding to create (main-thread exit_group
   analogue); main tid is 1, not the pid; chan capacity is
   recorded, not enforced (interp queue is unbounded). *)
let thread_runtime_src =
  let zeros = String.concat "" (List.init 96 (fun _ -> "\\x00")) in
  "@const SA_WASM_THR_STATE = hex:" ^ zeros ^ "\n"
  ^ "@const SA_WASM_CHAN_CLOSED_MSG = utf8:\"sa_task: send on closed channel\"\n"
  ^ {|
@sa_wasm_thr_entry_void(arg: ptr) -> void:
L_ENTRY:
    call_indirect arg(arg) : (ptr) -> void
    return
@sa_wasm_thr_entry_i64(arg: ptr) -> i64:
L_ENTRY:
    r = call_indirect arg(arg) : (ptr) -> i64
    return r
@sa_wasm_thr_check(h: i64, kind: i64) -> i64:
L_ENTRY:
    dummy = eq kind, 999999
    br dummy -> L_DUMMY, L_REAL
L_DUMMY:
    call @sa_wasm_thr_entry_void(0)
    r = call @sa_wasm_thr_entry_i64(0)
    return r
L_REAL:
    bad = slt h, 1
    br bad -> L_NO, L_HI
L_HI:
    st = &SA_WASM_THR_STATE
    used = load st+16 as i64
    bad2 = sgt h, used
    br bad2 -> L_NO, L_SLOT
L_SLOT:
    table = load st+0 as i64
    idx = sub h, 1
    off = mul idx, 8
    sp = ptr_add table, off
    obj = load sp+0 as i64
    br_null obj -> L_NO, L_MAGIC
L_MAGIC:
    magic = load obj+0 as i64
    ok = eq magic, 6000000000000000001
    br ok -> L_KIND, L_NO
L_KIND:
    k = load obj+8 as i64
    ok2 = eq k, kind
    br ok2 -> L_YES, L_NO
L_YES:
    return obj
L_NO:
    return 0
@sa_wasm_thr_clear(h: i64) -> void:
L_ENTRY:
    bad = slt h, 1
    br bad -> L_DONE, L_HI
L_HI:
    st = &SA_WASM_THR_STATE
    used = load st+16 as i64
    bad2 = sgt h, used
    br bad2 -> L_DONE, L_SLOT
L_SLOT:
    table = load st+0 as i64
    idx = sub h, 1
    off = mul idx, 8
    sp = ptr_add table, off
    store sp+0, 0 as i64
    return
L_DONE:
    return
@sa_wasm_thr_grow(need: i64) -> void:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    cap = load st+8 as i64
    ok = sge cap, need
    br ok -> L_DONE, L_NEWCAP
L_NEWCAP:
    newcap = cap
    z = eq newcap, 0
    br z -> L_16, L_LOOP
L_16:
    newcap = 16
    jmp L_LOOP
L_LOOP:
    ok2 = sge newcap, need
    br ok2 -> L_ALLOC, L_DBL
L_DBL:
    newcap = mul newcap, 2
    jmp L_LOOP
L_ALLOC:
    bytes = mul newcap, 8
    nt = alloc bytes
    memset nt, 0, bytes
    table = load st+0 as i64
    br_null table -> L_STORE, L_COPY
L_COPY:
    used = load st+16 as i64
    cbytes = mul used, 8
    memcpy nt, table, cbytes
    jmp L_STORE
L_STORE:
    store st+0, nt as i64
    store st+8, newcap as i64
    return
L_DONE:
    return
@sa_wasm_thr_new(kind: i64, size: i64) -> i64:
L_ENTRY:
    t = call @sa_wasm_thr_check(0, 0)
    obj = alloc size
    memset obj, 0, size
    store obj+0, 6000000000000000001 as i64
    store obj+8, kind as i64
    st = &SA_WASM_THR_STATE
    used = load st+16 as i64
    need = add used, 1
    call @sa_wasm_thr_grow(need)
    table = load st+0 as i64
    off = mul used, 8
    sp = ptr_add table, off
    store sp+0, obj as i64
    store st+16, need as i64
    return need
@sa_wasm_thr_or_create(h: i64, kind: i64, size: i64) -> i64:
L_ENTRY:
    obj = call @sa_wasm_thr_check(h, kind)
    br_null obj -> L_MAKE, L_HAVE
L_HAVE:
    return obj
L_MAKE:
    lo = slt h, 1
    br lo -> L_ORPHAN, L_HI
L_HI:
    hi = sgt h, 1000000
    br hi -> L_ORPHAN, L_SLOTCHK
L_SLOTCHK:
    st = &SA_WASM_THR_STATE
    used = load st+16 as i64
    beyond = sgt h, used
    br beyond -> L_PLACE, L_OCC
L_OCC:
    table = load st+0 as i64
    idx = sub h, 1
    off = mul idx, 8
    sp = ptr_add table, off
    cur = load sp+0 as i64
    br_null cur -> L_PLACE, L_ORPHAN
L_PLACE:
    call @sa_wasm_thr_grow(h)
    obj2 = alloc size
    memset obj2, 0, size
    store obj2+0, 6000000000000000001 as i64
    store obj2+8, kind as i64
    table2 = load st+0 as i64
    idx2 = sub h, 1
    off2 = mul idx2, 8
    sp2 = ptr_add table2, off2
    store sp2+0, obj2 as i64
    used2 = load st+16 as i64
    grow_used = slt used2, h
    br grow_used -> L_SETUSED, L_RET
L_SETUSED:
    store st+16, h as i64
    jmp L_RET
L_RET:
    return obj2
L_ORPHAN:
    obj3 = alloc size
    memset obj3, 0, size
    store obj3+0, 6000000000000000001 as i64
    store obj3+8, kind as i64
    return obj3
@sa_wasm_thr_tid() -> i64:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    tid = load st+32 as i64
    z = eq tid, 0
    br z -> L_MAIN, L_CUR
L_MAIN:
    return 1
L_CUR:
    return tid
@sa_task_spawn(*entry: ptr, arg: ptr, &out_handle: ptr) -> i32:
L_ENTRY:
    br_null entry -> L_BAD, L_GO
L_GO:
    h = call @sa_wasm_thr_new(1, 32)
    store out_handle+0, h as u64
    call_indirect entry(arg) : (ptr) -> void
    obj = call @sa_wasm_thr_check(h, 1)
    br_null obj -> L_OK, L_DONE
L_DONE:
    store obj+16, 1 as i64
    jmp L_OK
L_OK:
    return 0
L_BAD:
    return 2
@sa_task_spawn_supervised(*entry: ptr, arg: ptr, *sink: ptr, *sink_ctx: ptr, &out_handle: ptr) -> i32:
L_ENTRY:
    br_null entry -> L_BAD, L_GO
L_GO:
    h = call @sa_wasm_thr_new(1, 32)
    store out_handle+0, h as u64
    call_indirect entry(arg) : (ptr) -> void
    obj = call @sa_wasm_thr_check(h, 1)
    br_null obj -> L_OK, L_DONE
L_DONE:
    store obj+16, 1 as i64
    jmp L_OK
L_OK:
    return 0
L_BAD:
    return 2
@sa_task_detach(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 1)
    br_null obj -> L_BAD, L_OK
L_OK:
    call @sa_wasm_thr_clear(handle)
    return 0
L_BAD:
    return 2
@sa_task_join(handle: u64) -> i32:
L_ENTRY:
    return 0
@sa_task_current(&out_handle: ptr) -> i32:
L_ENTRY:
    store out_handle+0, 0 as u64
    return 0
@sa_task_live_count(&out_count: ptr) -> i32:
L_ENTRY:
    store out_count+0, 0 as u64
    return 0
@sa_task_deadlock_guard_arm() -> i32:
L_ENTRY:
    return 0
@sa_task_trap_info(handle: u64, &out_code: ptr, &out_msg_ptr: ptr, &out_msg_len: ptr) -> i32:
L_ENTRY:
    return 2
@sa_task_monitor(handle: u64, &out_chan: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 1)
    br_null obj -> L_BAD, L_GO
L_GO:
    slot = alloc 8
    st = call @sa_chan_make(1, &slot)
    ch = load slot+0 as u64
    val = alloc 16
    store val+0, handle as u64
    store val+8, 0 as i64
    st2 = call @sa_chan_send(ch, *val)
    store out_chan+0, ch as u64
    return 0
L_BAD:
    store out_chan+0, 0 as u64
    return 2
@sa_task_net_wait(handle: u64, interest: u32, timeout_ns: i64, &out_ready: ptr) -> i32:
L_ENTRY:
    store out_ready+0, 0 as u32
    z = eq interest, 0
    br z -> L_ONE, L_BITS
L_BITS:
    bad = and interest, -8
    br bad -> L_ONE, L_TWO
L_ONE:
    return 1
L_TWO:
    return 2
@sa_task_sleep_ns(ns: u64) -> i32:
L_ENTRY:
    return 0
@sa_task_sleep_ms(ms: u64) -> i32:
L_ENTRY:
    neg = slt ms, 0
    br neg -> L_ONE, L_HI
L_HI:
    big = sgt ms, 18446744073709
    br big -> L_ONE, L_OK
L_OK:
    return 0
L_ONE:
    return 1
@sa_task_yield() -> i32:
L_ENTRY:
    return 0
@sa_chan_make(capacity: u32, &out_handle: ptr) -> i32:
L_ENTRY:
    h = call @sa_wasm_thr_new(2, 64)
    obj = call @sa_wasm_thr_check(h, 2)
    store obj+16, capacity as u64
    store out_handle+0, h as u64
    return 0
@sa_wasm_chan_push(obj: i64, v: i64, second: i64) -> void:
L_ENTRY:
    node = alloc 32
    memset node, 0, 32
    store node+8, v as i64
    store node+16, second as i64
    tail = load obj+48 as i64
    br_null tail -> L_FIRST, L_APPEND
L_FIRST:
    store obj+40, node as i64
    jmp L_TAIL
L_APPEND:
    store tail+0, node as i64
    jmp L_TAIL
L_TAIL:
    store obj+48, node as i64
    len = load obj+24 as i64
    len2 = add len, 1
    store obj+24, len2 as i64
    return
@sa_chan_send(handle: u64, *value: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_or_create(handle, 2, 64)
    closed = load obj+32 as i64
    br closed -> L_CLOSED, L_GO
L_GO:
    v = load value+0 as i64
    second = load value+8 as i64
    call @sa_wasm_chan_push(obj, v, second)
    return 0
L_CLOSED:
    panic_msg(109, &SA_WASM_CHAN_CLOSED_MSG, 31)
@sa_chan_recv(handle: u64, &out_value: ptr, &out_closed: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_or_create(handle, 2, 64)
    head = load obj+40 as i64
    br_null head -> L_EMPTY, L_POP
L_POP:
    v = load head+8 as i64
    second = load head+16 as i64
    next = load head+0 as i64
    store obj+40, next as i64
    br_null next -> L_CLEAR_TAIL, L_LEN
L_CLEAR_TAIL:
    store obj+48, 0 as i64
    jmp L_LEN
L_LEN:
    len = load obj+24 as i64
    len2 = sub len, 1
    store obj+24, len2 as i64
    store out_value+0, v as i64
    store out_value+8, second as i64
    store out_closed+0, 0 as u64
    return 0
L_EMPTY:
    store out_value+0, 0 as i64
    store out_value+8, 0 as i64
    store out_closed+0, 1 as u64
    return 0
@sa_chan_len(handle: u64, &out_len: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 2)
    br_null obj -> L_BAD, L_OK
L_OK:
    len = load obj+24 as i64
    store out_len+0, len as u64
    return 0
L_BAD:
    return 3
@sa_chan_cap(handle: u64, &out_cap: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 2)
    br_null obj -> L_BAD, L_OK
L_OK:
    cap = load obj+16 as i64
    store out_cap+0, cap as u64
    return 0
L_BAD:
    return 3
@sa_chan_destroy(handle: u64) -> i32:
L_ENTRY:
    z = eq handle, 0
    br z -> L_ONE, L_CHK
L_CHK:
    obj = call @sa_wasm_thr_check(handle, 2)
    br_null obj -> L_BAD, L_OK
L_OK:
    call @sa_wasm_thr_clear(handle)
    return 0
L_ONE:
    return 1
L_BAD:
    return 3
@sa_chan_close(handle: u64) -> i32:
L_ENTRY:
    z = eq handle, 0
    br z -> L_ONE, L_CHK
L_CHK:
    obj = call @sa_wasm_thr_check(handle, 2)
    br_null obj -> L_BAD, L_OK
L_OK:
    store obj+32, 1 as i64
    return 0
L_ONE:
    return 1
L_BAD:
    return 3
@sa_chan_select(*cases: ptr, *ops: ptr, *slots: ptr, count: u64, has_default: u32, timeout_ns: i64, &out_index: ptr, &out_closed: ptr) -> i32:
L_ENTRY:
    store out_closed+0, 0 as u64
    i = 0
L_LOOP:
    done = sge i, count
    br done -> L_NONE, L_CASE
L_CASE:
    coff = mul i, 8
    cp = ptr_add cases, coff
    ch = load cp+0 as u64
    ooff = mul i, 4
    op_p = ptr_add ops, ooff
    op = load op_p+0 as u32
    soff = mul i, 16
    slot = ptr_add slots, soff
    is_recv = eq op, 0
    br is_recv -> L_RECV, L_SEND
L_RECV:
    obj = call @sa_wasm_thr_or_create(ch, 2, 64)
    head = load obj+40 as i64
    br_null head -> L_NEXT, L_POP
L_POP:
    v = load head+8 as i64
    second = load head+16 as i64
    next = load head+0 as i64
    store obj+40, next as i64
    br_null next -> L_CT, L_LEN
L_CT:
    store obj+48, 0 as i64
    jmp L_LEN
L_LEN:
    len = load obj+24 as i64
    len2 = sub len, 1
    store obj+24, len2 as i64
    store slot+0, v as i64
    store slot+8, second as i64
    jmp L_CHOSEN
L_SEND:
    obj2 = call @sa_wasm_thr_or_create(ch, 2, 64)
    v2 = load slot+0 as i64
    second2 = load slot+8 as i64
    call @sa_wasm_chan_push(obj2, v2, second2)
    jmp L_CHOSEN
L_NEXT:
    i = add i, 1
    jmp L_LOOP
L_CHOSEN:
    store out_index+0, i as i64
    return 0
L_NONE:
    br has_default -> L_DEFAULT, L_TIMEOUT
L_DEFAULT:
    store out_index+0, -1 as i64
    return 0
L_TIMEOUT:
    z = eq timeout_ns, 0
    br z -> L_TWO, L_NEG
L_NEG:
    neg = slt timeout_ns, 0
    br neg -> L_BLOCKED, L_TWO
L_TWO:
    store out_index+0, -2 as i64
    return 0
L_BLOCKED:
    return 1073741824
@sa_sync_mutex_new(&out_handle: ptr) -> i32:
L_ENTRY:
    h = call @sa_wasm_thr_new(3, 32)
    store out_handle+0, h as u64
    return 0
@sa_sync_mutex_lock(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_or_create(handle, 3, 32)
    store obj+16, 1 as i64
    return 0
@sa_sync_mutex_unlock(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_or_create(handle, 3, 32)
    store obj+16, 0 as i64
    return 0
@sa_sync_mutex_try_lock(handle: u64, &out_acquired: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_or_create(handle, 3, 32)
    locked = load obj+16 as i64
    br locked -> L_NO, L_YES
L_YES:
    store obj+16, 1 as i64
    store out_acquired+0, 1 as u32
    return 0
L_NO:
    store out_acquired+0, 0 as u32
    return 0
@sa_sync_rwlock_new(&out_handle: ptr) -> i32:
L_ENTRY:
    h = call @sa_wasm_thr_new(4, 32)
    store out_handle+0, h as u64
    return 0
@sa_sync_rwlock_rlock(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 4)
    br_null obj -> L_BAD, L_OK
L_OK:
    cnt = load obj+16 as i64
    nonneg = sge cnt, 0
    br nonneg -> L_INC, L_RET
L_INC:
    cnt2 = add cnt, 1
    store obj+16, cnt2 as i64
    jmp L_RET
L_RET:
    return 0
L_BAD:
    return 3
@sa_sync_rwlock_runlock(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 4)
    br_null obj -> L_BAD, L_OK
L_OK:
    cnt = load obj+16 as i64
    pos = sgt cnt, 0
    br pos -> L_DEC, L_RET
L_DEC:
    cnt2 = sub cnt, 1
    store obj+16, cnt2 as i64
    jmp L_RET
L_RET:
    return 0
L_BAD:
    return 3
@sa_sync_rwlock_lock(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 4)
    br_null obj -> L_BAD, L_OK
L_OK:
    store obj+16, -1 as i64
    return 0
L_BAD:
    return 3
@sa_sync_rwlock_unlock(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 4)
    br_null obj -> L_BAD, L_OK
L_OK:
    store obj+16, 0 as i64
    return 0
L_BAD:
    return 3
@sa_sync_once_new(&out_handle: ptr) -> i32:
L_ENTRY:
    h = call @sa_wasm_thr_new(5, 32)
    store out_handle+0, h as u64
    return 0
@sa_sync_once_do(handle: u64, *entry: ptr, arg: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 5)
    br_null obj -> L_BAD, L_CHK
L_CHK:
    done = load obj+16 as i64
    br done -> L_OK, L_RUN
L_RUN:
    store obj+16, 1 as i64
    br_null entry -> L_TWO, L_CALL
L_CALL:
    call_indirect entry(arg) : (ptr) -> void
    jmp L_OK
L_OK:
    return 0
L_TWO:
    return 2
L_BAD:
    return 3
@sa_sync_waitgroup_new(&out_handle: ptr) -> i32:
L_ENTRY:
    h = call @sa_wasm_thr_new(6, 32)
    store out_handle+0, h as u64
    return 0
@sa_sync_waitgroup_add(handle: u64, delta: i64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_or_create(handle, 6, 32)
    cnt = load obj+16 as i64
    cnt2 = add cnt, delta
    neg = slt cnt2, 0
    br neg -> L_ZERO, L_STORE
L_ZERO:
    cnt2 = 0
    jmp L_STORE
L_STORE:
    store obj+16, cnt2 as i64
    return 0
@sa_sync_waitgroup_done(handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 6)
    br_null obj -> L_OK, L_DEC
L_DEC:
    cnt = load obj+16 as i64
    cnt2 = sub cnt, 1
    neg = slt cnt2, 0
    br neg -> L_ZERO, L_STORE
L_ZERO:
    cnt2 = 0
    jmp L_STORE
L_STORE:
    store obj+16, cnt2 as i64
    jmp L_OK
L_OK:
    return 0
@sa_sync_waitgroup_wait(handle: u64) -> i32:
L_ENTRY:
    return 0
@sa_sync_destroy(handle: u64) -> i32:
L_ENTRY:
    z = eq handle, 0
    br z -> L_ONE, L_K3
L_K3:
    o3 = call @sa_wasm_thr_check(handle, 3)
    br_null o3 -> L_K4, L_OK
L_K4:
    o4 = call @sa_wasm_thr_check(handle, 4)
    br_null o4 -> L_K5, L_OK
L_K5:
    o5 = call @sa_wasm_thr_check(handle, 5)
    br_null o5 -> L_K6, L_OK
L_K6:
    o6 = call @sa_wasm_thr_check(handle, 6)
    br_null o6 -> L_BAD, L_OK
L_OK:
    call @sa_wasm_thr_clear(handle)
    return 0
L_ONE:
    return 1
L_BAD:
    return 3
@sa_coop_take_result(&out_status: ptr) -> i32:
L_ENTRY:
    store out_status+0, 0 as i32
    return 1
@sa_coop_finish() -> void:
L_ENTRY:
    return
@sa_coop_run_main(*entry: ptr, arg: ptr) -> i32:
L_ENTRY:
    t = call @sa_wasm_thr_check(0, 0)
    br_null entry -> L_OK, L_CALL
L_CALL:
    call_indirect entry(arg) : (ptr) -> void
    jmp L_OK
L_OK:
    return 0
@pthread_spawn(*entry: ptr, *arg: ptr) -> i32:
L_ENTRY:
    br_null entry -> L_ZERO, L_CALL
L_CALL:
    result = call_indirect entry(arg) : (ptr) -> i64
    jmp L_REG
L_ZERO:
    result = 0
    jmp L_REG
L_REG:
    h = call @sa_wasm_thr_new(8, 32)
    obj = call @sa_wasm_thr_check(h, 8)
    store obj+16, result as i64
    return h
@pthread_spawn_detached(*entry: ptr, *arg: ptr) -> i32:
L_ENTRY:
    t = call @sa_wasm_thr_check(0, 0)
    br_null entry -> L_OK, L_CALL
L_CALL:
    result = call_indirect entry(arg) : (ptr) -> i64
    jmp L_OK
L_OK:
    return 0
@sa_pthread_join(handle: i32, *out: ptr) -> i32:
L_ENTRY:
    return 0
@pthread_drop(handle: i32) -> void:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 8)
    br_null obj -> L_DONE, L_CLEAR
L_CLEAR:
    call @sa_wasm_thr_clear(handle)
    return
L_DONE:
    return
@sa_thread_current_id() -> u64:
L_ENTRY:
    tid = call @sa_wasm_thr_tid()
    return tid
@sa_thread_yield_now() -> i32:
L_ENTRY:
    return 0
@sa_thread_as_pthread_t(handle: i32, &out_raw: ptr) -> i32:
L_ENTRY:
    store out_raw+0, handle as u64
    z = eq handle, 0
    br z -> L_TWO, L_OK
L_OK:
    return 0
L_TWO:
    return 2
@sa_thread_into_pthread_t(handle: i32, &out_raw: ptr) -> i32:
L_ENTRY:
    store out_raw+0, handle as u64
    z = eq handle, 0
    br z -> L_TWO, L_OK
L_OK:
    return 0
L_TWO:
    return 2
@sa_thread_raw_pthread_join(raw: u64, *out: ptr) -> i32:
L_ENTRY:
    br_null out -> L_CHK, L_ZERO_OUT
L_ZERO_OUT:
    store out+0, 0 as u32
    jmp L_CHK
L_CHK:
    z = eq raw, 0
    br z -> L_TWO, L_OBJ
L_OBJ:
    obj = call @sa_wasm_thr_check(raw, 8)
    br_null obj -> L_TWO, L_OK
L_OK:
    result = load obj+16 as i64
    call @sa_wasm_thr_clear(raw)
    br_null out -> L_RET, L_STORE
L_STORE:
    store out+0, result as u32
    jmp L_RET
L_RET:
    return 0
L_TWO:
    return 2
@sa_thread_local_supported(&out_supported: ptr) -> i32:
L_ENTRY:
    br_null out_supported -> L_BAD, L_OK
L_OK:
    store out_supported+0, 1 as u32
    return 0
L_BAD:
    return -22
@sa_thread_local_slot(key: u64) -> ptr:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    node = load st+48 as i64
L_LOOP:
    br_null node -> L_MAKE, L_CHK
L_CHK:
    k = load node+0 as i64
    hit = eq k, key
    br hit -> L_HIT, L_NEXT
L_NEXT:
    node = load node+8 as i64
    jmp L_LOOP
L_HIT:
    cell = load node+16 as i64
    return cell
L_MAKE:
    cell2 = alloc 8
    memset cell2, 0, 8
    node2 = alloc 24
    memset node2, 0, 24
    store node2+0, key as i64
    head = load st+48 as i64
    store node2+8, head as i64
    store node2+16, cell2 as i64
    store st+48, node2 as i64
    return cell2
@sa_thr_create(*entry: ptr, arg: u64, stack_bytes: u64, &out: ptr) -> i32:
L_ENTRY:
    br_null entry -> L_BAD, L_STACK
L_STACK:
    neg = slt stack_bytes, 0
    br neg -> L_BAD, L_BIG
L_BIG:
    big = sgt stack_bytes, 1073741824
    br big -> L_BAD, L_GO
L_GO:
    st = &SA_WASM_THR_STATE
    saved_tls = load st+24 as i64
    saved_tid = load st+32 as i64
    next_tid = load st+40 as i64
    z = eq next_tid, 0
    br z -> L_INIT_TID, L_TID
L_INIT_TID:
    next_tid = 100001
    jmp L_TID
L_TID:
    tid = add next_tid, 1
    store st+40, tid as i64
    store st+32, tid as i64
    store st+24, 0 as i64
    result = call_indirect entry(arg) : (ptr) -> i64
    store st+24, saved_tls as i64
    store st+32, saved_tid as i64
    h = call @sa_wasm_thr_new(7, 32)
    obj = call @sa_wasm_thr_check(h, 7)
    store obj+16, result as i64
    store out+0, h as i64
    return 0
L_BAD:
    br_null out -> L_RET_BAD, L_ZERO_OUT
L_ZERO_OUT:
    store out+0, 0 as i64
    jmp L_RET_BAD
L_RET_BAD:
    return -22
@sa_thr_join(handle: ptr, out_result: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 7)
    br_null obj -> L_BAD, L_CHK
L_CHK:
    claimed = load obj+24 as i64
    br claimed -> L_BAD, L_OK
L_OK:
    store obj+24, 1 as i64
    br_null out_result -> L_RET, L_STORE
L_STORE:
    result = load obj+16 as i64
    store out_result+0, result as i64
    jmp L_RET
L_RET:
    return 0
L_BAD:
    return -22
@sa_thr_detach(handle: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 7)
    br_null obj -> L_BAD, L_CHK
L_CHK:
    claimed = load obj+24 as i64
    br claimed -> L_BAD, L_OK
L_OK:
    store obj+24, 1 as i64
    return 0
L_BAD:
    return -22
@sa_thr_exit(result: u64) -> i32:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    store st+56, result as i64
    panic(result)
@sa_thr_self_id() -> u64:
L_ENTRY:
    tid = call @sa_wasm_thr_tid()
    return tid
@sa_thr_yield() -> i32:
L_ENTRY:
    return 0
@sa_thr_tls_get() -> u64:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    v = load st+24 as i64
    return v
@sa_thr_tls_set(v: u64) -> i32:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    store st+24, v as i64
    return 0
@sa_thr_after_fork_child() -> i32:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    store st+24, 0 as i64
    store st+32, 0 as i64
    return 0
@sa_thr_mutex_init(m: ptr) -> i32:
L_ENTRY:
    br_null m -> L_BAD, L_OK
L_OK:
    store m+0, 0 as i64
    store m+8, 0 as i64
    return 0
L_BAD:
    return -22
@sa_thr_cond_init(c: ptr) -> i32:
L_ENTRY:
    br_null c -> L_BAD, L_OK
L_OK:
    store c+0, 0 as i64
    store c+8, 0 as i64
    return 0
L_BAD:
    return -22
@sa_thr_mutex_lock(m: ptr) -> i32:
L_ENTRY:
    state = load m+0 as i64
    br state -> L_BUSY, L_OK
L_OK:
    store m+0, 1 as i64
    tid = call @sa_wasm_thr_tid()
    store m+8, tid as i64
    return 0
L_BUSY:
    return -16
@sa_thr_mutex_try_lock(m: ptr) -> i32:
L_ENTRY:
    state = load m+0 as i64
    br state -> L_BUSY, L_OK
L_OK:
    store m+0, 1 as i64
    tid = call @sa_wasm_thr_tid()
    store m+8, tid as i64
    return 0
L_BUSY:
    return -16
@sa_thr_mutex_unlock(m: ptr) -> i32:
L_ENTRY:
    store m+0, 0 as i64
    store m+8, 0 as i64
    return 0
@sa_thr_mutex_owner(m: ptr) -> u64:
L_ENTRY:
    state = load m+0 as i64
    br state -> L_HELD, L_FREE
L_HELD:
    owner = load m+8 as i64
    return owner
L_FREE:
    return 0
@sa_thr_cond_wait(c: ptr, m: ptr, timeout_ms: i64) -> i32:
L_ENTRY:
    store m+0, 0 as i64
    store m+8, 0 as i64
    store m+0, 1 as i64
    tid = call @sa_wasm_thr_tid()
    store m+8, tid as i64
    neg = slt timeout_ms, 0
    br neg -> L_OK, L_TIMEOUT
L_OK:
    return 0
L_TIMEOUT:
    return -110
@sa_thr_cond_signal(c: ptr) -> i32:
L_ENTRY:
    seq = load c+0 as i64
    seq2 = add seq, 1
    store c+0, seq2 as i64
    return 0
@sa_thr_cond_broadcast(c: ptr) -> i32:
L_ENTRY:
    seq = load c+0 as i64
    seq2 = add seq, 1
    store c+0, seq2 as i64
    return 0
@memcpy(dst: ptr, src: ptr, n: u64) -> ptr:
L_ENTRY:
    memcpy dst, src, n
    return dst
@realloc(p: ptr, size: u64) -> ptr:
L_ENTRY:
    br_null p -> L_ALLOC, L_COPY
L_ALLOC:
    q = alloc size
    memset q, 0, size
    return q
L_COPY:
    hdr = sub p, 8
    old = load hdr+0 as u64
    big = ugt old, size
    br big -> L_SHRINK, L_GROW
L_SHRINK:
    q2 = alloc size
    memcpy q2, p, size
    return q2
L_GROW:
    q3 = alloc size
    memcpy q3, p, old
    tail = add q3, old
    tlen = sub size, old
    memset tail, 0, tlen
    return q3
@sa_mem_free(p: ptr) -> void:
L_ENTRY:
    return
@sa_time_sleep_ns(ns: u64) -> i32:
L_ENTRY:
    return 0
@mmap(addr: ptr, len: u64, prot: i32, flags: i32, fd: i32, offset: u64) -> ptr:
L_ENTRY:
    badfd = ne fd, -1
    br badfd -> L_EINVAL, L_FIXED
L_FIXED:
    fixed = and flags, 16
    br fixed -> L_EINVAL, L_OK
L_OK:
    badaddr = ne addr, 0
    br badaddr -> L_EINVAL, L_LEN
L_LEN:
    badlen = ugt len, 536870912
    br badlen -> L_ENOMEM, L_ZERO
L_ZERO:
    zerolen = eq len, 0
    br zerolen -> L_EINVAL, L_SCAN
L_SCAN:
    st = &SA_WASM_THR_STATE
    prev = add st, 64
    node = load prev+0 as i64
    jmp L_LOOP
L_LOOP:
    br_null node -> L_ALLOC, L_CHK
L_CHK:
    nlen = load node+8 as i64
    fits = uge nlen, len
    br fits -> L_TAKE, L_NEXT
L_NEXT:
    prev = add node, 0
    node = load node+0 as i64
    jmp L_LOOP
L_TAKE:
    nxt = load node+0 as i64
    store prev+0, nxt as i64
    t = add len, 15
    alen = and t, -16
    rem = sub nlen, alen
    hasrem = sge rem, 16
    br hasrem -> L_SPLIT, L_ZEROIT
L_SPLIT:
    rnode = add node, alen
    head = load st+64 as i64
    store rnode+0, head as i64
    store rnode+8, rem as i64
    store st+64, rnode as i64
    jmp L_ZEROIT
L_ZEROIT:
    memset node, 0, len
    return node
L_ALLOC:
    q = alloc len
    memset q, 0, len
    return q
L_EINVAL:
    st2 = &SA_WASM_THR_STATE
    store st2+72, 22 as i64
    return -1
L_ENOMEM:
    st3 = &SA_WASM_THR_STATE
    store st3+72, 12 as i64
    return -1
@munmap(addr: ptr, len: u64) -> i32:
L_ENTRY:
    br_null addr -> L_BAD, L_LEN
L_LEN:
    zerolen = eq len, 0
    br zerolen -> L_BAD, L_SMALL
L_SMALL:
    small = ult len, 16
    br small -> L_OK, L_INIT
L_INIT:
    st = &SA_WASM_THR_STATE
    cur = add addr, 0
    curlen = add len, 0
    jmp L_SCAN
L_SCAN:
    prev = add st, 64
    node = load prev+0 as i64
    jmp L_LOOP
L_LOOP:
    br_null node -> L_PUSH, L_CHK
L_CHK:
    nlen = load node+8 as i64
    cend = add cur, curlen
    nend = add node, nlen
    adj1 = eq cend, node
    br adj1 -> L_MERGE, L_ADJ2
L_ADJ2:
    adj2 = eq nend, cur
    br adj2 -> L_MERGE, L_OVL
L_OVL:
    o1 = ult cur, nend
    o2 = ult node, cend
    ovl = and o1, o2
    br ovl -> L_BAD, L_NEXT
L_NEXT:
    prev = add node, 0
    node = load node+0 as i64
    jmp L_LOOP
L_MERGE:
    nxt = load node+0 as i64
    store prev+0, nxt as i64
    lt = ult node, cur
    br lt -> L_MLO, L_MLEN
L_MLO:
    cur = add node, 0
    jmp L_MLEN
L_MLEN:
    curlen = add curlen, nlen
    jmp L_SCAN
L_PUSH:
    head = load st+64 as i64
    store cur+0, head as i64
    store cur+8, curlen as i64
    store st+64, cur as i64
    jmp L_OK
L_OK:
    return 0
L_BAD:
    st2 = &SA_WASM_THR_STATE
    store st2+72, 22 as i64
    return -1
@sa_wasm_last_errno() -> i32:
L_ENTRY:
    st = &SA_WASM_THR_STATE
    e = load st+72 as i64
    return e
@sa_fmt_u64(value: u64, base: u32) -> u64:
L_ENTRY:
    buf = alloc 48
    data = add buf, 16
    is16 = eq base, 16
    br is16 -> L_HEX, L_DEC
L_HEX:
    b = 16 as u64
    jmp L_CONV
L_DEC:
    b2 = 10 as u64
    jmp L_CONV2
L_CONV:
    pos = 32 as i64
    v = add value, 0
    jmp L_LOOP
L_CONV2:
    pos2 = 32 as i64
    v2 = add value, 0
    b3 = add b2, 0
    jmp L_LOOP2
L_LOOP:
    d = rem v, b
    q = div v, b
    pos3 = sub pos, 1
    isdig = slt d, 10
    br isdig -> L_DIG, L_ALPHA
L_DIG:
    ch = add d, 48
    jmp L_STORE
L_ALPHA:
    ch2 = add d, 87
    jmp L_STORE2
L_STORE:
    dst = add data, pos3
    store dst+0, ch as u8
    done = eq q, 0
    br done -> L_FIN, L_NEXT
L_STORE2:
    dst2 = add data, pos3
    store dst2+0, ch2 as u8
    done2 = eq q, 0
    br done2 -> L_FIN2, L_NEXT2
L_NEXT:
    pos = add pos3, 0
    v = add q, 0
    jmp L_LOOP
L_NEXT2:
    pos = add pos3, 0
    v = add q, 0
    jmp L_LOOP
L_FIN:
    len = sub 32, pos3
    store buf+0, data as u64
    store buf+8, len as u64
    srcp = add data, pos3
    memcpy data, srcp, len
    return buf
L_FIN2:
    len2 = sub 32, pos3
    store buf+0, data as u64
    store buf+8, len2 as u64
    srcp2 = add data, pos3
    memcpy data, srcp2, len2
    return buf
L_LOOP2:
    d3 = rem v2, b3
    q3 = div v2, b3
    pos4 = sub pos2, 1
    ch3 = add d3, 48
    dst3 = add data, pos4
    store dst3+0, ch3 as u8
    done3 = eq q3, 0
    br done3 -> L_FIN3, L_NEXT3
L_NEXT3:
    pos2 = add pos4, 0
    v2 = add q3, 0
    jmp L_LOOP2
L_FIN3:
    len3 = sub 32, pos4
    store buf+0, data as u64
    store buf+8, len3 as u64
    srcp3 = add data, pos4
    memcpy data, srcp3, len3
    return buf
@sa_fmt_buffer_data(buffer: u64) -> ptr:
L_ENTRY:
    p = load buffer+0 as u64
    return p
@sa_fmt_buffer_len(buffer: u64) -> u64:
L_ENTRY:
    n = load buffer+8 as u64
    return n
@sa_fmt_buffer_free(buffer: u64) -> i32:
L_ENTRY:
    return 0
@const SA_WASM_MP_BOUNDARY_EQ = utf8:"boundary="
@const SA_WASM_MP_DISP = utf8:"content-disposition"
@const SA_WASM_MP_CTYPE = utf8:"content-type"
@const SA_WASM_MP_NAME = utf8:"name"
@const SA_WASM_MP_FILENAME = utf8:"filename"
@const SA_WASM_MP_HDR_END = utf8:"\r\n\r\n"
@const SA_WASM_MP_BND_PREFIX = utf8:"----sa-std-multipart-0-"
@const SA_WASM_MP_CT_PREFIX = utf8:"multipart/form-data; boundary="
@const SA_WASM_MP_DASHES = utf8:"--"
@const SA_WASM_MP_CRLF = utf8:"\r\n"
@const SA_WASM_MP_FIELD_MID = utf8:"\r\nContent-Disposition: form-data; name=\""
@const SA_WASM_MP_FILE_MID1 = utf8:"\"; filename=\""
@const SA_WASM_MP_FILE_MID2 = utf8:"\"\r\nContent-Type: "
@const SA_WASM_MP_HDR_SEP = utf8:"\"\r\n\r\n"
@sa_wasm_cz_byte(p: i64, i: i64) -> i64:
L_ENTRY:
    q = ptr_add p, i
    b = load q+0 as u8
    w = zext b as u64
    return w
@sa_wasm_cz_putc(p: i64, i: i64, c: i64) -> void:
L_ENTRY:
    q = ptr_add p, i
    store q+0, c as u8
    return
@sa_wasm_cz_find(hay: i64, hlen: i64, ndl: i64, nlen: i64, start: i64) -> i64:
L_ENTRY:
    z = eq nlen, 0
    br z -> L_START, L_LOOP
L_START:
    return start
L_LOOP:
    i = add start, 0
    jmp L_COND
L_COND:
    lim = sub hlen, nlen
    more = sle i, lim
    br more -> L_TRY, L_NO
L_TRY:
    j = 0 as i64
    jmp L_JCOND
L_JCOND:
    jmore = slt j, nlen
    br jmore -> L_JBODY, L_HIT
L_JBODY:
    hp = add i, j
    hb = call @sa_wasm_cz_byte(hay, hp)
    nb = call @sa_wasm_cz_byte(ndl, j)
    same = eq hb, nb
    br same -> L_JNEXT, L_NEXT
L_JNEXT:
    j = add j, 1
    jmp L_JCOND
L_NEXT:
    i = add i, 1
    jmp L_COND
L_HIT:
    return i
L_NO:
    return -1
@sa_wasm_cz_lower(c: i64) -> i64:
L_ENTRY:
    ge = sge c, 65
    br ge -> L_HI, L_SAME
L_HI:
    le = sle c, 90
    br le -> L_DOWN, L_SAME
L_DOWN:
    r = add c, 32
    return r
L_SAME:
    return c
@sa_wasm_cz_memeq_ci(a: i64, alen: i64, b: i64, blen: i64) -> i64:
L_ENTRY:
    same_len = eq alen, blen
    br same_len -> L_LOOP, L_NO
L_LOOP:
    i = 0 as i64
    jmp L_COND
L_COND:
    more = slt i, alen
    br more -> L_BODY, L_YES
L_BODY:
    ab = call @sa_wasm_cz_byte(a, i)
    bb = call @sa_wasm_cz_byte(b, i)
    la = call @sa_wasm_cz_lower(ab)
    lb = call @sa_wasm_cz_lower(bb)
    same = eq la, lb
    br same -> L_NEXT, L_NO
L_NEXT:
    i = add i, 1
    jmp L_COND
L_YES:
    return 1
L_NO:
    return 0
@sa_wasm_cz_crc32(p: i64, len: i64) -> i64:
L_ENTRY:
    crc = 4294967295 as i64
    i = 0 as i64
    jmp L_COND
L_COND:
    more = slt i, len
    br more -> L_BODY, L_FIN
L_BODY:
    b = call @sa_wasm_cz_byte(p, i)
    crc = xor crc, b
    k = 0 as i64
    jmp L_KCOND
L_KCOND:
    kmore = slt k, 8
    br kmore -> L_KBODY, L_NEXT
L_KBODY:
    lsb = and crc, 1
    crc = shr crc, 1
    z = eq lsb, 0
    br z -> L_KNEXT, L_POLY
L_POLY:
    crc = xor crc, 3988292384
    jmp L_KNEXT
L_KNEXT:
    k = add k, 1
    jmp L_KCOND
L_NEXT:
    i = add i, 1
    jmp L_COND
L_FIN:
    r = xor crc, 4294967295
    return r
@sa_wasm_cz_adler(p: i64, len: i64) -> i64:
L_ENTRY:
    a = 1 as i64
    b = 0 as i64
    i = 0 as i64
    jmp L_COND
L_COND:
    more = slt i, len
    br more -> L_BODY, L_FIN
L_BODY:
    byte = call @sa_wasm_cz_byte(p, i)
    a = add a, byte
    a = rem a, 65521
    b = add b, a
    b = rem b, 65521
    i = add i, 1
    jmp L_COND
L_FIN:
    hi = shl b, 16
    r = or hi, a
    return r
@sa_wasm_cz_stored_size(len: i64) -> i64:
L_ENTRY:
    chunks = div len, 65535
    chunks = add chunks, 1
    hdr = mul chunks, 5
    r = add len, hdr
    return r
@sa_wasm_cz_stored_write(dst: i64, pos: i64, src: i64, len: i64) -> i64:
L_ENTRY:
    off = 0 as i64
    jmp L_LOOP
L_LOOP:
    rem = sub len, off
    chunk = add rem, 0
    big = sgt chunk, 65535
    br big -> L_CAP, L_LAST
L_CAP:
    chunk = 65535
    jmp L_LAST
L_LAST:
    end = add off, chunk
    last = sge end, len
    br last -> L_ONE, L_ZERO
L_ONE:
    call @sa_wasm_cz_putc(dst, pos, 1)
    jmp L_HDR
L_ZERO:
    call @sa_wasm_cz_putc(dst, pos, 0)
    jmp L_HDR
L_HDR:
    lo = and chunk, 255
    p1 = add pos, 1
    call @sa_wasm_cz_putc(dst, p1, lo)
    hi = shr chunk, 8
    hi = and hi, 255
    p2 = add pos, 2
    call @sa_wasm_cz_putc(dst, p2, hi)
    nlo = xor lo, 255
    p3 = add pos, 3
    call @sa_wasm_cz_putc(dst, p3, nlo)
    nhi = xor hi, 255
    p4 = add pos, 4
    call @sa_wasm_cz_putc(dst, p4, nhi)
    dpos = add pos, 5
    dd = ptr_add dst, dpos
    ss = ptr_add src, off
    memcpy dd, ss, chunk
    pos = add dpos, chunk
    off = add off, chunk
    done = sge off, len
    br done -> L_FIN, L_LOOP
L_FIN:
    return pos
@sa_wasm_cz_stored_len(src: i64, len: i64, start: i64) -> i64:
L_ENTRY:
    pos = add start, 0
    out = 0 as i64
    jmp L_LOOP
L_LOOP:
    need = add pos, 5
    ok = sle need, len
    br ok -> L_HDR, L_ERR
L_HDR:
    hdr = call @sa_wasm_cz_byte(src, pos)
    t = shr hdr, 1
    t = and t, 3
    bad = ne t, 0
    br bad -> L_ERR, L_LEN
L_LEN:
    p1 = add pos, 1
    lo = call @sa_wasm_cz_byte(src, p1)
    p2 = add pos, 2
    hi = call @sa_wasm_cz_byte(src, p2)
    hi = shl hi, 8
    clen = or lo, hi
    cend = add need, clen
    ok2 = sle cend, len
    br ok2 -> L_ADV, L_ERR
L_ADV:
    out = add out, clen
    pos = add cend, 0
    fin = and hdr, 1
    z = eq fin, 0
    br z -> L_LOOP, L_DONE
L_DONE:
    return out
L_ERR:
    return -1
@sa_wasm_cz_stored_copy(dst: i64, src: i64, len: i64, start: i64) -> void:
L_ENTRY:
    pos = add start, 0
    out = 0 as i64
    jmp L_LOOP
L_LOOP:
    p1 = add pos, 1
    lo = call @sa_wasm_cz_byte(src, p1)
    p2 = add pos, 2
    hi = call @sa_wasm_cz_byte(src, p2)
    hi = shl hi, 8
    clen = or lo, hi
    dpos = add pos, 5
    dd = ptr_add dst, out
    ss = ptr_add src, dpos
    memcpy dd, ss, clen
    out = add out, clen
    pos = add dpos, clen
    hdrpos = sub dpos, 5
    hdr = call @sa_wasm_cz_byte(src, hdrpos)
    fin = and hdr, 1
    z = eq fin, 0
    br z -> L_LOOP, L_DONE
L_DONE:
    return
@sa_wasm_cz_buf_wrap(kind: i64, data: i64, len: i64) -> i64:
L_ENTRY:
    h = call @sa_wasm_thr_new(kind, 32)
    obj = call @sa_wasm_thr_check(h, kind)
    store obj+16, data as i64
    store obj+24, len as i64
    return h
@sa_wasm_cz_le32(dst: i64, pos: i64, v: i64) -> void:
L_ENTRY:
    b0 = and v, 255
    call @sa_wasm_cz_putc(dst, pos, b0)
    t = shr v, 8
    b1 = and t, 255
    p1 = add pos, 1
    call @sa_wasm_cz_putc(dst, p1, b1)
    t = shr v, 16
    b2 = and t, 255
    p2 = add pos, 2
    call @sa_wasm_cz_putc(dst, p2, b2)
    t = shr v, 24
    b3 = and t, 255
    p3 = add pos, 3
    call @sa_wasm_cz_putc(dst, p3, b3)
    return
@sa_wasm_cz_be32(dst: i64, pos: i64, v: i64) -> void:
L_ENTRY:
    t = shr v, 24
    b0 = and t, 255
    call @sa_wasm_cz_putc(dst, pos, b0)
    t = shr v, 16
    b1 = and t, 255
    p1 = add pos, 1
    call @sa_wasm_cz_putc(dst, p1, b1)
    t = shr v, 8
    b2 = and t, 255
    p2 = add pos, 2
    call @sa_wasm_cz_putc(dst, p2, b2)
    b3 = and v, 255
    p3 = add pos, 3
    call @sa_wasm_cz_putc(dst, p3, b3)
    return
@sa_std_compress_supported(&out_flags: ptr) -> i32:
L_ENTRY:
    store out_flags+0, 1 as u32
    return 0
@sa_std_compress_encode(format: u32, &data: ptr, data_len: u64, &out_handle: ptr) -> i32:
L_ENTRY:
    f = zext format as u64
    is1 = eq f, 1
    br is1 -> L_GZIP, L_F2
L_F2:
    is2 = eq f, 2
    br is2 -> L_ZLIB, L_F3
L_F3:
    is3 = eq f, 3
    br is3 -> L_RAW, L_F4
L_F4:
    is4 = eq f, 4
    br is4 -> L_EIGHT, L_ONE
L_EIGHT:
    return 8
L_ONE:
    return 1
L_RAW:
    ssize = call @sa_wasm_cz_stored_size(data_len)
    out = alloc ssize
    endpos = call @sa_wasm_cz_stored_write(out, 0, data, data_len)
    h = call @sa_wasm_cz_buf_wrap(101, out, endpos)
    store out_handle+0, h as u64
    return 0
L_GZIP:
    ssize2 = call @sa_wasm_cz_stored_size(data_len)
    total = add ssize2, 18
    out2 = alloc total
    call @sa_wasm_cz_putc(out2, 0, 31)
    call @sa_wasm_cz_putc(out2, 1, 139)
    call @sa_wasm_cz_putc(out2, 2, 8)
    call @sa_wasm_cz_putc(out2, 3, 0)
    call @sa_wasm_cz_putc(out2, 4, 0)
    call @sa_wasm_cz_putc(out2, 5, 0)
    call @sa_wasm_cz_putc(out2, 6, 0)
    call @sa_wasm_cz_putc(out2, 7, 0)
    call @sa_wasm_cz_putc(out2, 8, 0)
    call @sa_wasm_cz_putc(out2, 9, 255)
    endpos2 = call @sa_wasm_cz_stored_write(out2, 10, data, data_len)
    crc = call @sa_wasm_cz_crc32(data, data_len)
    call @sa_wasm_cz_le32(out2, endpos2, crc)
    ipos = add endpos2, 4
    isize = and data_len, 4294967295
    call @sa_wasm_cz_le32(out2, ipos, isize)
    total2 = add endpos2, 8
    h2 = call @sa_wasm_cz_buf_wrap(101, out2, total2)
    store out_handle+0, h2 as u64
    return 0
L_ZLIB:
    ssize3 = call @sa_wasm_cz_stored_size(data_len)
    total3 = add ssize3, 6
    out3 = alloc total3
    call @sa_wasm_cz_putc(out3, 0, 120)
    call @sa_wasm_cz_putc(out3, 1, 1)
    endpos3 = call @sa_wasm_cz_stored_write(out3, 2, data, data_len)
    ad = call @sa_wasm_cz_adler(data, data_len)
    call @sa_wasm_cz_be32(out3, endpos3, ad)
    total4 = add endpos3, 4
    h3 = call @sa_wasm_cz_buf_wrap(101, out3, total4)
    store out_handle+0, h3 as u64
    return 0
@sa_std_compress_decode(format: u32, &data: ptr, data_len: u64, &out_handle: ptr) -> i32:
L_ENTRY:
    f = zext format as u64
    is1 = eq f, 1
    br is1 -> L_GZIP, L_F2
L_F2:
    is2 = eq f, 2
    br is2 -> L_ZLIB, L_F3
L_F3:
    is3 = eq f, 3
    br is3 -> L_RAW, L_F4
L_F4:
    is4 = eq f, 4
    br is4 -> L_EIGHT, L_ONE
L_EIGHT:
    return 8
L_ONE:
    return 1
L_RAW:
    start = 0 as i64
    jmp L_DECODE
L_ZLIB:
    short = slt data_len, 2
    br short -> L_ONE, L_ZOK
L_ZOK:
    start = 2 as i64
    jmp L_DECODE
L_GZIP:
    short2 = slt data_len, 18
    br short2 -> L_ONE, L_GHDR
L_GHDR:
    m0 = call @sa_wasm_cz_byte(data, 0)
    ok0 = eq m0, 31
    br ok0 -> L_G1, L_ONE
L_G1:
    m1 = call @sa_wasm_cz_byte(data, 1)
    ok1 = eq m1, 139
    br ok1 -> L_G2, L_ONE
L_G2:
    m2 = call @sa_wasm_cz_byte(data, 2)
    ok2 = eq m2, 8
    br ok2 -> L_GFLG, L_ONE
L_GFLG:
    flg = call @sa_wasm_cz_byte(data, 3)
    pos = 10 as i64
    hasx = and flg, 4
    z = eq hasx, 0
    br z -> L_GNAME, L_GEXTRA
L_GEXTRA:
    need = add pos, 2
    ok3 = sle need, data_len
    br ok3 -> L_GXLEN, L_ONE
L_GXLEN:
    lo = call @sa_wasm_cz_byte(data, pos)
    p1 = add pos, 1
    hi = call @sa_wasm_cz_byte(data, p1)
    hi = shl hi, 8
    xlen = or lo, hi
    pos = add need, xlen
    jmp L_GNAME
L_GNAME:
    hasn = and flg, 8
    z2 = eq hasn, 0
    br z2 -> L_GCOMMENT, L_GNSKIP
L_GNSKIP:
    more = slt pos, data_len
    br more -> L_GNCHK, L_GNDONE
L_GNCHK:
    c = call @sa_wasm_cz_byte(data, pos)
    nz = ne c, 0
    br nz -> L_GNINC, L_GNDONE
L_GNINC:
    pos = add pos, 1
    jmp L_GNSKIP
L_GNDONE:
    pos = add pos, 1
    jmp L_GCOMMENT
L_GCOMMENT:
    hasc = and flg, 16
    z3 = eq hasc, 0
    br z3 -> L_GCRC, L_GCSKIP
L_GCSKIP:
    more2 = slt pos, data_len
    br more2 -> L_GCCHK, L_GCDONE
L_GCCHK:
    c2 = call @sa_wasm_cz_byte(data, pos)
    nz2 = ne c2, 0
    br nz2 -> L_GCINC, L_GCDONE
L_GCINC:
    pos = add pos, 1
    jmp L_GCSKIP
L_GCDONE:
    pos = add pos, 1
    jmp L_GCRC
L_GCRC:
    hash = and flg, 2
    z4 = eq hash, 0
    br z4 -> L_GPOS, L_GSKIP2
L_GSKIP2:
    pos = add pos, 2
    jmp L_GPOS
L_GPOS:
    ok4 = sle pos, data_len
    br ok4 -> L_GSTART, L_ONE
L_GSTART:
    start = add pos, 0
    jmp L_DECODE
L_DECODE:
    outlen = call @sa_wasm_cz_stored_len(data, data_len, start)
    bad = slt outlen, 0
    br bad -> L_ONE, L_ALLOC
L_ALLOC:
    asize = add outlen, 0
    z5 = eq asize, 0
    br z5 -> L_ONEBYTE, L_DOALLOC
L_ONEBYTE:
    asize = 1
    jmp L_DOALLOC
L_DOALLOC:
    out = alloc asize
    call @sa_wasm_cz_stored_copy(out, data, data_len, start)
    h = call @sa_wasm_cz_buf_wrap(101, out, outlen)
    store out_handle+0, h as u64
    return 0
@sa_std_compress_buffer_data(buffer: u64) -> ptr:
L_ENTRY:
    obj = call @sa_wasm_thr_check(buffer, 101)
    br_null obj -> L_NULL, L_HAVE
L_HAVE:
    p = load obj+16 as i64
    return p
L_NULL:
    return 0
@sa_std_compress_buffer_len(buffer: u64) -> u64:
L_ENTRY:
    obj = call @sa_wasm_thr_check(buffer, 101)
    br_null obj -> L_ZERO, L_HAVE
L_HAVE:
    n = load obj+24 as i64
    return n
L_ZERO:
    return 0
@sa_std_compress_buffer_free(^buffer: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(buffer, 101)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    call @sa_wasm_thr_clear(buffer)
    return 0
L_TWO:
    return 2
@sa_wasm_mp_is_ws(c: i64) -> i64:
L_ENTRY:
    sp = eq c, 32
    br sp -> L_YES, L_TAB
L_TAB:
    tb = eq c, 9
    br tb -> L_YES, L_NO
L_YES:
    return 1
L_NO:
    return 0
@sa_wasm_mp_write_out(src: i64, len: i64, out: i64, cap: i64, out_len: i64) -> i32:
L_ENTRY:
    store out_len+0, len as u64
    small = slt cap, len
    br small -> L_NINE, L_COPY
L_COPY:
    memcpy out, src, len
    return 0
L_NINE:
    return 9
@sa_wasm_mp_hdr(hdrs: i64, hlen: i64, name: i64, nlen: i64, slots: i64) -> i64:
L_ENTRY:
    pos = 0 as i64
    jmp L_LOOP
L_LOOP:
    more = slt pos, hlen
    br more -> L_LINE, L_NO
L_LINE:
    e = add pos, 0
    jmp L_ECOND
L_ECOND:
    emore = slt e, hlen
    br emore -> L_ECHK, L_EEND
L_ECHK:
    c = call @sa_wasm_cz_byte(hdrs, e)
    nl = eq c, 10
    br nl -> L_EEND, L_EINC
L_EINC:
    e = add e, 1
    jmp L_ECOND
L_EEND:
    lend = add e, 0
    has = sgt lend, pos
    br has -> L_CR, L_COLON
L_CR:
    lasti = sub lend, 1
    lc = call @sa_wasm_cz_byte(hdrs, lasti)
    iscr = eq lc, 13
    br iscr -> L_STRIP, L_COLON
L_STRIP:
    lend = sub lend, 1
    jmp L_COLON
L_COLON:
    ci = add pos, 0
    jmp L_CCOND
L_CCOND:
    cmore = slt ci, lend
    br cmore -> L_CCHK, L_NEXT
L_CCHK:
    cc = call @sa_wasm_cz_byte(hdrs, ci)
    iscolon = eq cc, 58
    br iscolon -> L_NAME, L_CINC
L_CINC:
    ci = add ci, 1
    jmp L_CCOND
L_NAME:
    ns = add pos, 0
    ne2 = add ci, 0
    jmp L_NTRIML
L_NTRIML:
    nmore = slt ns, ne2
    br nmore -> L_NLCHK, L_NTRIMR
L_NLCHK:
    nc = call @sa_wasm_cz_byte(hdrs, ns)
    ws = call @sa_wasm_mp_is_ws(nc)
    z = eq ws, 0
    br z -> L_NTRIMR, L_NLINC
L_NLINC:
    ns = add ns, 1
    jmp L_NTRIML
L_NTRIMR:
    rmore = sgt ne2, ns
    br rmore -> L_NRCHK, L_CMP
L_NRCHK:
    ri = sub ne2, 1
    rc = call @sa_wasm_cz_byte(hdrs, ri)
    ws2 = call @sa_wasm_mp_is_ws(rc)
    z2 = eq ws2, 0
    br z2 -> L_CMP, L_NRDEC
L_NRDEC:
    ne2 = sub ne2, 1
    jmp L_NTRIMR
L_CMP:
    np = ptr_add hdrs, ns
    nln = sub ne2, ns
    same = call @sa_wasm_cz_memeq_ci(np, nln, name, nlen)
    z3 = eq same, 0
    br z3 -> L_NEXT, L_VALUE
L_VALUE:
    vs = add ci, 1
    ve = add lend, 0
    jmp L_VTRIML
L_VTRIML:
    vmore = slt vs, ve
    br vmore -> L_VLCHK, L_VTRIMR
L_VLCHK:
    vc = call @sa_wasm_cz_byte(hdrs, vs)
    ws3 = call @sa_wasm_mp_is_ws(vc)
    z4 = eq ws3, 0
    br z4 -> L_VTRIMR, L_VLINC
L_VLINC:
    vs = add vs, 1
    jmp L_VTRIML
L_VTRIMR:
    vrmore = sgt ve, vs
    br vrmore -> L_VRCHK, L_STORE
L_VRCHK:
    vri = sub ve, 1
    vrc = call @sa_wasm_cz_byte(hdrs, vri)
    ws4 = call @sa_wasm_mp_is_ws(vrc)
    z5 = eq ws4, 0
    br z5 -> L_STORE, L_VRDEC
L_VRDEC:
    ve = sub ve, 1
    jmp L_VTRIMR
L_STORE:
    vp = ptr_add hdrs, vs
    store slots+0, vp as i64
    vlen = sub ve, vs
    store slots+8, vlen as i64
    return 1
L_NEXT:
    pos = add e, 1
    jmp L_LOOP
L_NO:
    return 0
@sa_wasm_mp_param(disp: i64, dlen: i64, param: i64, plen: i64, slots: i64) -> i64:
L_ENTRY:
    start = 0 as i64
    jmp L_LOOP
L_LOOP:
    i = call @sa_wasm_cz_find(disp, dlen, param, plen, start)
    neg = slt i, 0
    br neg -> L_NO, L_PREV
L_PREV:
    z = eq i, 0
    br z -> L_EQ, L_PREVCHK
L_PREVCHK:
    pi = sub i, 1
    pc = call @sa_wasm_cz_byte(disp, pi)
    semi = eq pc, 59
    br semi -> L_EQ, L_PREVWS
L_PREVWS:
    ws = call @sa_wasm_mp_is_ws(pc)
    z2 = eq ws, 0
    br z2 -> L_SKIP, L_EQ
L_SKIP:
    start = add i, plen
    jmp L_LOOP
L_EQ:
    j = add i, plen
    jmp L_SKIPWS
L_SKIPWS:
    more = slt j, dlen
    br more -> L_WSCHK, L_SKIP
L_WSCHK:
    c = call @sa_wasm_cz_byte(disp, j)
    ws2 = call @sa_wasm_mp_is_ws(c)
    z3 = eq ws2, 0
    br z3 -> L_EQCHK, L_WSINC
L_WSINC:
    j = add j, 1
    jmp L_SKIPWS
L_EQCHK:
    c2 = call @sa_wasm_cz_byte(disp, j)
    iseq = eq c2, 61
    br iseq -> L_VAL, L_SKIP
L_VAL:
    j = add j, 1
    jmp L_SKIPWS2
L_SKIPWS2:
    more2 = slt j, dlen
    br more2 -> L_WS2CHK, L_TOKEN
L_WS2CHK:
    c3 = call @sa_wasm_cz_byte(disp, j)
    ws3 = call @sa_wasm_mp_is_ws(c3)
    z4 = eq ws3, 0
    br z4 -> L_QUOTE, L_WS2INC
L_WS2INC:
    j = add j, 1
    jmp L_SKIPWS2
L_QUOTE:
    c4 = call @sa_wasm_cz_byte(disp, j)
    isq = eq c4, 34
    br isq -> L_QSCAN, L_TOKEN
L_QSCAN:
    vs = add j, 1
    k = add vs, 0
    jmp L_QCOND
L_QCOND:
    kmore = slt k, dlen
    br kmore -> L_QCHK, L_NO
L_QCHK:
    qc = call @sa_wasm_cz_byte(disp, k)
    isq2 = eq qc, 34
    br isq2 -> L_QSTORE, L_QINC
L_QINC:
    k = add k, 1
    jmp L_QCOND
L_QSTORE:
    vp = ptr_add disp, vs
    store slots+0, vp as i64
    vlen = sub k, vs
    store slots+8, vlen as i64
    return 1
L_TOKEN:
    vs2 = add j, 0
    k2 = add j, 0
    jmp L_TCOND
L_TCOND:
    tmore = slt k2, dlen
    br tmore -> L_TCHK, L_TSTORE
L_TCHK:
    tc = call @sa_wasm_cz_byte(disp, k2)
    semi2 = eq tc, 59
    br semi2 -> L_TSTORE, L_TWS
L_TWS:
    ws4 = call @sa_wasm_mp_is_ws(tc)
    z5 = eq ws4, 0
    br z5 -> L_TINC, L_TSTORE
L_TINC:
    k2 = add k2, 1
    jmp L_TCOND
L_TSTORE:
    vp2 = ptr_add disp, vs2
    store slots+0, vp2 as i64
    vlen2 = sub k2, vs2
    store slots+8, vlen2 as i64
    return 1
L_NO:
    return 0
@sa_wasm_mp_part(handle: i64, index: i64) -> i64:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 102)
    br_null obj -> L_NO, L_HAVE
L_HAVE:
    cnt = load obj+24 as i64
    neg = slt index, 0
    br neg -> L_NO, L_HI
L_HI:
    hi = sge index, cnt
    br hi -> L_NO, L_PTR
L_PTR:
    parts = load obj+16 as i64
    off = mul index, 80
    part = ptr_add parts, off
    return part
L_NO:
    return 0
@sa_std_multipart_parse(&body: ptr, body_len: u64, &content_type: ptr, content_type_len: u64, &out_handle: ptr) -> i32:
L_ENTRY:
    store out_handle+0, 0 as u64
    slots = alloc 128
    memset slots, 0, 128
    bnd = &SA_WASM_MP_BOUNDARY_EQ
    bi = call @sa_wasm_cz_find(content_type, content_type_len, bnd, 9, 0)
    neg = slt bi, 0
    br neg -> L_NOBND, L_BNDREST
L_NOBND:
    i = 0 as i64
    jmp L_SCANCOND
L_SCANCOND:
    more = slt i, content_type_len
    br more -> L_SCANCHK, L_TRIMALL
L_SCANCHK:
    c = call @sa_wasm_cz_byte(content_type, i)
    slash = eq c, 47
    br slash -> L_INVALID, L_SEMI
L_SEMI:
    semi = eq c, 59
    br semi -> L_INVALID, L_SCANINC
L_SCANINC:
    i = add i, 1
    jmp L_SCANCOND
L_TRIMALL:
    lo = 0 as i64
    hi = add content_type_len, 0
    jmp L_TLCOND
L_TLCOND:
    tmore = slt lo, hi
    br tmore -> L_TLCHK, L_TRCOND
L_TLCHK:
    tc = call @sa_wasm_cz_byte(content_type, lo)
    ws = call @sa_wasm_mp_is_ws(tc)
    z = eq ws, 1
    br z -> L_TLINC, L_TLCR
L_TLCR:
    cr = eq tc, 13
    br cr -> L_TLINC, L_TLLF
L_TLLF:
    lf = eq tc, 10
    br lf -> L_TLINC, L_TRCOND
L_TLINC:
    lo = add lo, 1
    jmp L_TLCOND
L_TRCOND:
    rmore = sgt hi, lo
    br rmore -> L_TRCHK, L_BNDSTORE
L_TRCHK:
    ri = sub hi, 1
    rc = call @sa_wasm_cz_byte(content_type, ri)
    ws2 = call @sa_wasm_mp_is_ws(rc)
    z2 = eq ws2, 1
    br z2 -> L_TRDEC, L_TRCR
L_TRCR:
    cr2 = eq rc, 13
    br cr2 -> L_TRDEC, L_TRLF
L_TRLF:
    lf2 = eq rc, 10
    br lf2 -> L_TRDEC, L_BNDSTORE
L_TRDEC:
    hi = sub hi, 1
    jmp L_TRCOND
L_BNDSTORE:
    bp = ptr_add content_type, lo
    store slots+0, bp as i64
    bl = sub hi, lo
    store slots+8, bl as i64
    jmp L_BNDCHK
L_BNDREST:
    rs = add bi, 9
    re = add content_type_len, 0
    jmp L_RTLCOND
L_RTLCOND:
    rmore2 = slt rs, re
    br rmore2 -> L_RTLCHK, L_RTRCOND
L_RTLCHK:
    rc2 = call @sa_wasm_cz_byte(content_type, rs)
    ws3 = call @sa_wasm_mp_is_ws(rc2)
    z3 = eq ws3, 0
    br z3 -> L_RTRCOND, L_RTLINC
L_RTLINC:
    rs = add rs, 1
    jmp L_RTLCOND
L_RTRCOND:
    rrmore = sgt re, rs
    br rrmore -> L_RTRCHK, L_BNDVAL
L_RTRCHK:
    rri = sub re, 1
    rrc = call @sa_wasm_cz_byte(content_type, rri)
    ws4 = call @sa_wasm_mp_is_ws(rrc)
    z4 = eq ws4, 0
    br z4 -> L_BNDVAL, L_RTRDEC
L_RTRDEC:
    re = sub re, 1
    jmp L_RTRCOND
L_BNDVAL:
    empty = sge rs, re
    br empty -> L_BNDEMPTY, L_BNDQ
L_BNDEMPTY:
    store slots+0, content_type as i64
    store slots+8, 0 as i64
    jmp L_BNDCHK
L_BNDQ:
    qc = call @sa_wasm_cz_byte(content_type, rs)
    isq = eq qc, 34
    br isq -> L_BNDQSCAN, L_BNDTOKEN
L_BNDQSCAN:
    k = add rs, 1
    jmp L_QCOND
L_QCOND:
    kmore = slt k, re
    br kmore -> L_QCHK, L_INVALID
L_QCHK:
    qc2 = call @sa_wasm_cz_byte(content_type, k)
    isq2 = eq qc2, 34
    br isq2 -> L_QSTORE, L_QINC
L_QINC:
    k = add k, 1
    jmp L_QCOND
L_QSTORE:
    vs = add rs, 1
    vp = ptr_add content_type, vs
    store slots+0, vp as i64
    vlen = sub k, vs
    store slots+8, vlen as i64
    jmp L_BNDCHK
L_BNDTOKEN:
    k2 = add rs, 0
    jmp L_TCOND
L_TCOND:
    tmore2 = slt k2, re
    br tmore2 -> L_TCHK, L_TSTORE
L_TCHK:
    tc2 = call @sa_wasm_cz_byte(content_type, k2)
    semi2 = eq tc2, 59
    br semi2 -> L_TSTORE, L_TWS
L_TWS:
    ws5 = call @sa_wasm_mp_is_ws(tc2)
    z5 = eq ws5, 1
    br z5 -> L_TSTORE, L_TCR
L_TCR:
    cr3 = eq tc2, 13
    br cr3 -> L_TSTORE, L_TLF
L_TLF:
    lf3 = eq tc2, 10
    br lf3 -> L_TSTORE, L_TINC
L_TINC:
    k2 = add k2, 1
    jmp L_TCOND
L_TSTORE:
    tp = ptr_add content_type, rs
    store slots+0, tp as i64
    tlen = sub k2, rs
    store slots+8, tlen as i64
    jmp L_BNDCHK
L_BNDCHK:
    blen = load slots+8 as i64
    z6 = eq blen, 0
    br z6 -> L_INVALID, L_BNDHI
L_BNDHI:
    big = sgt blen, 200
    br big -> L_INVALID, L_DELIM
L_DELIM:
    bptr = load slots+0 as i64
    dlen = add blen, 2
    delim = alloc dlen
    call @sa_wasm_cz_putc(delim, 0, 45)
    call @sa_wasm_cz_putc(delim, 1, 45)
    dd = ptr_add delim, 2
    memcpy dd, bptr, blen
    asize = add body_len, 0
    z7 = eq asize, 0
    br z7 -> L_ONEBYTE, L_COPYBODY
L_ONEBYTE:
    asize = 1
    jmp L_COPYBODY
L_COPYBODY:
    copy = alloc asize
    memcpy copy, body, body_len
    store slots+16, copy as i64
    first = call @sa_wasm_cz_find(copy, body_len, delim, dlen, 0)
    neg2 = slt first, 0
    br neg2 -> L_INVALID, L_CURSOR
L_CURSOR:
    cursor = add first, dlen
    store slots+24, cursor as i64
    store slots+32, delim as i64
    store slots+40, dlen as i64
    jmp L_LOOP
L_LOOP:
    cursor2 = load slots+24 as i64
    need = add cursor2, 2
    ok = sle need, body_len
    br ok -> L_ENDCHK, L_CRLFREQ
L_ENDCHK:
    c1 = call @sa_wasm_cz_byte(copy, cursor2)
    d1 = eq c1, 45
    br d1 -> L_END2, L_CRLFREQ
L_END2:
    ci1 = add cursor2, 1
    c2 = call @sa_wasm_cz_byte(copy, ci1)
    d2 = eq c2, 45
    br d2 -> L_SUCCESS, L_CRLFREQ
L_CRLFREQ:
    ok2 = sle need, body_len
    br ok2 -> L_CRLFCHK, L_INVALID
L_CRLFCHK:
    c3 = call @sa_wasm_cz_byte(copy, cursor2)
    iscr = eq c3, 13
    br iscr -> L_LFCHK, L_INVALID
L_LFCHK:
    ci2 = add cursor2, 1
    c4 = call @sa_wasm_cz_byte(copy, ci2)
    islf = eq c4, 10
    br islf -> L_HDRS, L_INVALID
L_HDRS:
    hstart = add cursor2, 2
    store slots+48, hstart as i64
    hendc = &SA_WASM_MP_HDR_END
    hend = call @sa_wasm_cz_find(copy, body_len, hendc, 4, hstart)
    neg3 = slt hend, 0
    br neg3 -> L_INVALID, L_CONTENT
L_CONTENT:
    store slots+56, hend as i64
    cstart = add hend, 4
    delim2 = load slots+32 as i64
    dlen2 = load slots+40 as i64
    ndelim = call @sa_wasm_cz_find(copy, body_len, delim2, dlen2, cstart)
    neg4 = slt ndelim, 0
    br neg4 -> L_INVALID, L_CEND
L_CEND:
    cend = add ndelim, 0
    room = sub ndelim, cstart
    has2 = sge room, 2
    br has2 -> L_CRLFSTRIP, L_DISP
L_CRLFSTRIP:
    si = sub ndelim, 2
    sc = call @sa_wasm_cz_byte(copy, si)
    iscr2 = eq sc, 13
    br iscr2 -> L_LFSTRIP, L_DISP
L_LFSTRIP:
    si2 = sub ndelim, 1
    sc2 = call @sa_wasm_cz_byte(copy, si2)
    islf2 = eq sc2, 10
    br islf2 -> L_STRIP, L_DISP
L_STRIP:
    cend = sub ndelim, 2
    jmp L_DISP
L_DISP:
    disp = alloc 64
    memset disp, 0, 64
    hp = ptr_add copy, hstart
    hlen = sub hend, hstart
    dname = &SA_WASM_MP_DISP
    found = call @sa_wasm_mp_hdr(hp, hlen, dname, 19, disp)
    z8 = eq found, 0
    br z8 -> L_INVALID, L_NAME
L_NAME:
    dp = load disp+0 as i64
    dl = load disp+8 as i64
    pname = &SA_WASM_MP_NAME
    nslots = ptr_add disp, 16
    found2 = call @sa_wasm_mp_param(dp, dl, pname, 4, nslots)
    z9 = eq found2, 0
    br z9 -> L_INVALID, L_FILENAME
L_FILENAME:
    pfname = &SA_WASM_MP_FILENAME
    fslots = ptr_add disp, 32
    found3 = call @sa_wasm_mp_param(dp, dl, pfname, 8, fslots)
    z10 = eq found3, 0
    br z10 -> L_FNABSENT, L_CT
L_FNABSENT:
    store disp+32, 0 as i64
    store disp+40, -1 as i64
    jmp L_CT
L_CT:
    ctname = &SA_WASM_MP_CTYPE
    cslots = ptr_add disp, 48
    found4 = call @sa_wasm_mp_hdr(hp, hlen, ctname, 12, cslots)
    z11 = eq found4, 0
    br z11 -> L_CTABSENT, L_APPEND
L_CTABSENT:
    store disp+48, 0 as i64
    store disp+56, -1 as i64
    jmp L_APPEND
L_APPEND:
    cnt = load slots+72 as i64
    cap = load slots+80 as i64
    room2 = slt cnt, cap
    br room2 -> L_FILL, L_GROW
L_GROW:
    newcap = mul cap, 2
    z12 = eq newcap, 0
    br z12 -> L_CAP4, L_GROWALLOC
L_CAP4:
    newcap = 4
    jmp L_GROWALLOC
L_GROWALLOC:
    nbytes = mul newcap, 80
    nparts = alloc nbytes
    memset nparts, 0, nbytes
    oparts = load slots+64 as i64
    br_null oparts -> L_GROWSTORE, L_GROWCOPY
L_GROWCOPY:
    obytes = mul cnt, 80
    memcpy nparts, oparts, obytes
    jmp L_GROWSTORE
L_GROWSTORE:
    store slots+64, nparts as i64
    store slots+80, newcap as i64
    jmp L_FILL
L_FILL:
    parts = load slots+64 as i64
    poff = mul cnt, 80
    part = ptr_add parts, poff
    np2 = load disp+16 as i64
    store part+0, np2 as i64
    nl2 = load disp+24 as i64
    store part+8, nl2 as i64
    fp2 = load disp+32 as i64
    store part+16, fp2 as i64
    fl2 = load disp+40 as i64
    store part+24, fl2 as i64
    cp2 = load disp+48 as i64
    store part+32, cp2 as i64
    cl2 = load disp+56 as i64
    store part+40, cl2 as i64
    store part+48, hp as i64
    store part+56, hlen as i64
    bodyp = ptr_add copy, cstart
    store part+64, bodyp as i64
    bodyl = sub cend, cstart
    store part+72, bodyl as i64
    ncnt = add cnt, 1
    store slots+72, ncnt as i64
    jmp L_ADVANCE
L_ADVANCE:
    ncur = add ndelim, dlen2
    store slots+24, ncur as i64
    jmp L_LOOP
L_SUCCESS:
    h = call @sa_wasm_thr_new(102, 32)
    obj = call @sa_wasm_thr_check(h, 102)
    fparts = load slots+64 as i64
    store obj+16, fparts as i64
    fcnt = load slots+72 as i64
    store obj+24, fcnt as i64
    store out_handle+0, h as u64
    return 0
L_INVALID:
    return 1
@sa_std_multipart_free(^handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 102)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    call @sa_wasm_thr_clear(handle)
    return 0
L_TWO:
    return 2
@sa_std_multipart_count(handle: u64) -> u64:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 102)
    br_null obj -> L_ZERO, L_HAVE
L_HAVE:
    n = load obj+24 as i64
    return n
L_ZERO:
    return 0
@sa_wasm_mp_part_field(handle: i64, index: i64, field: i64, out: i64, cap: i64, out_len: i64) -> i32:
L_ENTRY:
    part = call @sa_wasm_mp_part(handle, index)
    br_null part -> L_THREE, L_HAVE
L_HAVE:
    foff = mul field, 16
    fp = ptr_add part, foff
    src = load fp+0 as i64
    len = load fp+8 as i64
    absent = slt len, 0
    br absent -> L_ABSENT, L_WRITE
L_ABSENT:
    store out_len+0, 0 as u64
    return 100
L_WRITE:
    st = call @sa_wasm_mp_write_out(src, len, out, cap, out_len)
    return st
L_THREE:
    return 3
@sa_std_multipart_part_name(handle: u64, index: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32:
L_ENTRY:
    st = call @sa_wasm_mp_part_field(handle, index, 0, out, cap, out_len)
    return st
@sa_std_multipart_part_filename(handle: u64, index: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32:
L_ENTRY:
    st = call @sa_wasm_mp_part_field(handle, index, 1, out, cap, out_len)
    return st
@sa_std_multipart_part_content_type(handle: u64, index: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32:
L_ENTRY:
    st = call @sa_wasm_mp_part_field(handle, index, 2, out, cap, out_len)
    return st
@sa_std_multipart_part_header(handle: u64, index: u64, &name: ptr, name_len: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32:
L_ENTRY:
    part = call @sa_wasm_mp_part(handle, index)
    br_null part -> L_THREE, L_HAVE
L_HAVE:
    hp = load part+48 as i64
    hlen = load part+56 as i64
    slots = alloc 16
    memset slots, 0, 16
    found = call @sa_wasm_mp_hdr(hp, hlen, name, name_len, slots)
    z = eq found, 0
    br z -> L_THREE, L_WRITE
L_WRITE:
    src = load slots+0 as i64
    len = load slots+8 as i64
    st = call @sa_wasm_mp_write_out(src, len, out, cap, out_len)
    return st
L_THREE:
    return 3
@sa_std_multipart_part_body(handle: u64, index: u64, &out_ptr: ptr, &out_len: ptr) -> i32:
L_ENTRY:
    part = call @sa_wasm_mp_part(handle, index)
    br_null part -> L_THREE, L_HAVE
L_HAVE:
    bp = load part+64 as i64
    store out_ptr+0, bp as ptr
    bl = load part+72 as i64
    store out_len+0, bl as u64
    return 0
L_THREE:
    return 3
@sa_wasm_mp_ensure(bobj: i64, addlen: i64) -> void:
L_ENTRY:
    len = load bobj+40 as i64
    cap = load bobj+48 as i64
    need = add len, addlen
    ok = sge cap, need
    br ok -> L_DONE, L_GROW
L_GROW:
    newcap = mul cap, 2
    small = slt newcap, need
    br small -> L_NEED, L_MIN
L_NEED:
    newcap = add need, 0
    jmp L_MIN
L_MIN:
    tiny = slt newcap, 64
    br tiny -> L_64, L_ALLOC
L_64:
    newcap = 64
    jmp L_ALLOC
L_ALLOC:
    nbody = alloc newcap
    obody = load bobj+32 as i64
    br_null obody -> L_STORE, L_COPY
L_COPY:
    memcpy nbody, obody, len
    jmp L_STORE
L_STORE:
    store bobj+32, nbody as i64
    store bobj+48, newcap as i64
    return
L_DONE:
    return
@sa_wasm_mp_append(bobj: i64, src: i64, len: i64) -> void:
L_ENTRY:
    call @sa_wasm_mp_ensure(bobj, len)
    body = load bobj+32 as i64
    blen = load bobj+40 as i64
    dst = ptr_add body, blen
    memcpy dst, src, len
    nlen = add blen, len
    store bobj+40, nlen as i64
    return
@sa_wasm_mp_putc(bobj: i64, c: i64) -> void:
L_ENTRY:
    call @sa_wasm_mp_ensure(bobj, 1)
    body = load bobj+32 as i64
    blen = load bobj+40 as i64
    call @sa_wasm_cz_putc(body, blen, c)
    nlen = add blen, 1
    store bobj+40, nlen as i64
    return
@sa_wasm_mp_append_esc(bobj: i64, src: i64, len: i64) -> void:
L_ENTRY:
    i = 0 as i64
    jmp L_COND
L_COND:
    more = slt i, len
    br more -> L_BODY, L_DONE
L_BODY:
    c = call @sa_wasm_cz_byte(src, i)
    cr = eq c, 13
    br cr -> L_NEXT, L_LF
L_LF:
    lf = eq c, 10
    br lf -> L_NEXT, L_QUOTE
L_QUOTE:
    q = eq c, 34
    br q -> L_ESC, L_BACK
L_BACK:
    bs = eq c, 92
    br bs -> L_ESC, L_PUT
L_ESC:
    call @sa_wasm_mp_putc(bobj, 92)
    jmp L_PUT
L_PUT:
    call @sa_wasm_mp_putc(bobj, c)
    jmp L_NEXT
L_NEXT:
    i = add i, 1
    jmp L_COND
L_DONE:
    return
@sa_wasm_mp_builder(handle: i64) -> i64:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 103)
    return obj
@sa_std_multipart_builder_new(&out_handle: ptr) -> i32:
L_ENTRY:
    h = call @sa_wasm_thr_new(103, 64)
    obj = call @sa_wasm_thr_check(h, 103)
    bnd = alloc 64
    memset bnd, 0, 64
    prefix = &SA_WASM_MP_BND_PREFIX
    memcpy bnd, prefix, 23
    digits = alloc 32
    memset digits, 0, 32
    v = add h, 0
    pos = 32 as i64
    jmp L_DLOOP
L_DLOOP:
    d = rem v, 10
    q = div v, 10
    pos = sub pos, 1
    ch = add d, 48
    call @sa_wasm_cz_putc(digits, pos, ch)
    done = eq q, 0
    br done -> L_DCOPY, L_DNEXT
L_DNEXT:
    v = add q, 0
    jmp L_DLOOP
L_DCOPY:
    dlen = sub 32, pos
    dst = ptr_add bnd, 23
    src = ptr_add digits, pos
    memcpy dst, src, dlen
    blen = add 23, dlen
    store obj+16, bnd as i64
    store obj+24, blen as i64
    store out_handle+0, h as u64
    return 0
@sa_std_multipart_builder_free(^handle: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(handle, 103)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    call @sa_wasm_thr_clear(handle)
    return 0
L_TWO:
    return 2
@sa_wasm_mp_builder_open(handle: i64) -> i64:
L_ENTRY:
    obj = call @sa_wasm_mp_builder(handle)
    br_null obj -> L_NO, L_HAVE
L_HAVE:
    fin = load obj+56 as i64
    z = eq fin, 0
    br z -> L_OPEN, L_FIN
L_OPEN:
    return obj
L_FIN:
    return -1
L_NO:
    return 0
@sa_std_multipart_builder_add_field(handle: u64, &name: ptr, name_len: u64, &value: ptr, value_len: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_mp_builder_open(handle)
    z = eq obj, 0
    br z -> L_TWO, L_FINCHK
L_FINCHK:
    neg = slt obj, 0
    br neg -> L_ONE, L_APPEND
L_APPEND:
    dashes = &SA_WASM_MP_DASHES
    call @sa_wasm_mp_append(obj, dashes, 2)
    bnd = load obj+16 as i64
    blen = load obj+24 as i64
    call @sa_wasm_mp_append(obj, bnd, blen)
    mid = &SA_WASM_MP_FIELD_MID
    call @sa_wasm_mp_append(obj, mid, 40)
    call @sa_wasm_mp_append_esc(obj, name, name_len)
    sep = &SA_WASM_MP_HDR_SEP
    call @sa_wasm_mp_append(obj, sep, 5)
    call @sa_wasm_mp_append(obj, value, value_len)
    crlf = &SA_WASM_MP_CRLF
    call @sa_wasm_mp_append(obj, crlf, 2)
    return 0
L_TWO:
    return 2
L_ONE:
    return 1
@sa_std_multipart_builder_add_file(handle: u64, &name: ptr, name_len: u64, &filename: ptr, filename_len: u64, &content_type: ptr, content_type_len: u64, &data: ptr, data_len: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_mp_builder_open(handle)
    z = eq obj, 0
    br z -> L_TWO, L_FINCHK
L_FINCHK:
    neg = slt obj, 0
    br neg -> L_ONE, L_APPEND
L_APPEND:
    dashes = &SA_WASM_MP_DASHES
    call @sa_wasm_mp_append(obj, dashes, 2)
    bnd = load obj+16 as i64
    blen = load obj+24 as i64
    call @sa_wasm_mp_append(obj, bnd, blen)
    mid = &SA_WASM_MP_FIELD_MID
    call @sa_wasm_mp_append(obj, mid, 40)
    call @sa_wasm_mp_append_esc(obj, name, name_len)
    mid1 = &SA_WASM_MP_FILE_MID1
    call @sa_wasm_mp_append(obj, mid1, 13)
    call @sa_wasm_mp_append_esc(obj, filename, filename_len)
    mid2 = &SA_WASM_MP_FILE_MID2
    call @sa_wasm_mp_append(obj, mid2, 17)
    call @sa_wasm_mp_append(obj, content_type, content_type_len)
    crlf = &SA_WASM_MP_CRLF
    call @sa_wasm_mp_append(obj, crlf, 2)
    call @sa_wasm_mp_append(obj, crlf, 2)
    call @sa_wasm_mp_append(obj, data, data_len)
    call @sa_wasm_mp_append(obj, crlf, 2)
    return 0
L_TWO:
    return 2
L_ONE:
    return 1
@sa_std_multipart_builder_boundary(handle: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_mp_builder(handle)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    src = load obj+16 as i64
    len = load obj+24 as i64
    st = call @sa_wasm_mp_write_out(src, len, out, cap, out_len)
    return st
L_TWO:
    return 2
@sa_std_multipart_builder_content_type(handle: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32:
L_ENTRY:
    obj = call @sa_wasm_mp_builder(handle)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    blen = load obj+24 as i64
    total = add blen, 30
    tmp = alloc total
    prefix = &SA_WASM_MP_CT_PREFIX
    memcpy tmp, prefix, 30
    bnd = load obj+16 as i64
    dst = ptr_add tmp, 30
    memcpy dst, bnd, blen
    st = call @sa_wasm_mp_write_out(tmp, total, out, cap, out_len)
    return st
L_TWO:
    return 2
@sa_std_multipart_builder_finish(handle: u64, &out_handle: ptr) -> i32:
L_ENTRY:
    store out_handle+0, 0 as u64
    obj = call @sa_wasm_mp_builder(handle)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    fin = load obj+56 as i64
    nz = ne fin, 0
    br nz -> L_ONE, L_FINISH
L_FINISH:
    store obj+56, 1 as i64
    dashes = &SA_WASM_MP_DASHES
    call @sa_wasm_mp_append(obj, dashes, 2)
    bnd = load obj+16 as i64
    blen = load obj+24 as i64
    call @sa_wasm_mp_append(obj, bnd, blen)
    call @sa_wasm_mp_append(obj, dashes, 2)
    crlf = &SA_WASM_MP_CRLF
    call @sa_wasm_mp_append(obj, crlf, 2)
    body = load obj+32 as i64
    blen2 = load obj+40 as i64
    h = call @sa_wasm_cz_buf_wrap(104, body, blen2)
    store out_handle+0, h as u64
    return 0
L_TWO:
    return 2
L_ONE:
    return 1
@sa_std_multipart_buffer_data(buffer: u64) -> &ptr:
L_ENTRY:
    obj = call @sa_wasm_thr_check(buffer, 104)
    br_null obj -> L_NULL, L_HAVE
L_HAVE:
    p = load obj+16 as i64
    return p
L_NULL:
    return 0
@sa_std_multipart_buffer_len(buffer: u64) -> u64:
L_ENTRY:
    obj = call @sa_wasm_thr_check(buffer, 104)
    br_null obj -> L_ZERO, L_HAVE
L_HAVE:
    n = load obj+24 as i64
    return n
L_ZERO:
    return 0
@sa_std_multipart_buffer_free(^buffer: u64) -> i32:
L_ENTRY:
    obj = call @sa_wasm_thr_check(buffer, 104)
    br_null obj -> L_TWO, L_HAVE
L_HAVE:
    call @sa_wasm_thr_clear(buffer)
    return 0
L_TWO:
    return 2
|}

let thread_runtime_deps = function
  | "sa_task_monitor" -> [ "sa_chan_make"; "sa_chan_send" ]
  | _ -> []

let is_thread_helper name =
  String.length name >= 12 && String.sub name 0 12 = "sa_wasm_thr_"
  || String.length name >= 13 && String.sub name 0 13 = "sa_wasm_chan_"
  || String.length name >= 11 && String.sub name 0 11 = "sa_wasm_cz_"
  || String.length name >= 11 && String.sub name 0 11 = "sa_wasm_mp_"

let inject_thread_runtime (m : module_) : module_ =
  let defined = defined_of m in
  let called = collect_externs m defined in
  (* Cluster 11: pthread entry convention is (ptr) -> i64 in
     the canonical runtime, but corpus workers are
     (ptr) -> i32 (vtable targets).  When every vtable target
     is the i32 form, parse the runtime variant whose two
     pthread call_indirects carry the i32 signature (the
     sa_thr_create i64 form stays). *)
  let entry_i32 =
    let targets =
      List.concat_map (fun c -> List.map snd c.vtable_slots) m.consts in
    let sigs_of n = List.find_opt (fun sg -> sg.fname = n) defined in
    let is_form ret n = match sigs_of n with
      | Some sg -> List.length sg.params = 1
                   && sg.return_ty = ret && not sg.return_fallible
      | None -> false in
    List.exists (is_form Sa_types.I32) targets
    && not (List.exists (is_form Sa_types.I64) targets) in
  let gc_reserve_cap =
    match Sys.getenv_opt "SA_WASM_GC_RESERVE_MIB" with
    | None -> 536870912
    | Some v ->
        (match int_of_string_opt v with
         | Some mib when mib >= 1 && mib <= 960 -> mib * 1048576
         | _ -> raise (Emit_error
             ("SA_WASM_GC_RESERVE_MIB=" ^ v
              ^ " unknown (want 1..960)"))) in
  let runtime_src0 =
    if not entry_i32 then thread_runtime_src
    else begin
      let needle = "result = call_indirect entry(arg) : (ptr) -> i64" in
      let repl = "result = call_indirect entry(arg) : (ptr) -> i32" in
      let buf = Buffer.create (String.length thread_runtime_src) in
      let n = String.length needle and len = String.length thread_runtime_src in
      let replaced = ref 0 in
      let i = ref 0 in
      while !i < len do
        if !replaced < 2 && !i + n <= len
           && String.sub thread_runtime_src !i n = needle then begin
          Buffer.add_string buf repl; incr replaced; i := !i + n
        end else begin
          Buffer.add_char buf thread_runtime_src.[!i]; incr i
        end
      done;
      Buffer.contents buf
    end in
  let runtime_src =
    if gc_reserve_cap = 536870912 then runtime_src0
    else begin
      let needle = "ugt len, 536870912" in
      let repl = "ugt len, " ^ string_of_int gc_reserve_cap in
      let buf = Buffer.create (String.length runtime_src0) in
      let n = String.length needle and len = String.length runtime_src0 in
      let i = ref 0 in
      while !i < len do
        if !i + n <= len && String.sub runtime_src0 !i n = needle
        then begin Buffer.add_string buf repl; i := !i + n end
        else begin Buffer.add_char buf runtime_src0.[!i]; incr i end
      done;
      Buffer.contents buf
    end in
  let rt = lazy (Flattener.parse_string runtime_src) in
  let rt_sig name =
    List.find_opt (fun s -> s.fname = name) (Lazy.force rt).sigs in
  let sig_key sg =
    (List.map (fun p -> wty_of_prim p.pty) sg.params,
     (if sg.return_ty = Sa_types.Void then None
      else wty_of_prim sg.return_ty),
     sg.return_fallible)
  in
  let wanted =
    List.filter_map (fun sg ->
        match rt_sig sg.fname with
        | Some canon when sig_key sg = sig_key canon -> Some sg.fname
        | _ -> None) called
  in
  if wanted = [] then m
  else begin
    let rt = Lazy.force rt in
    if List.exists (fun s -> is_thread_helper s.fname) m.sigs
       || List.exists (fun c -> String.length c.cname >= 8
                                && String.sub c.cname 0 8 = "SA_WASM_")
            m.consts
    then err "thread runtime name collision (sa_wasm_thr_/SA_WASM_ names)";
    let keep = ref wanted in
    List.iter (fun n ->
        List.iter (fun d ->
            if not (List.mem d !keep) then keep := d :: !keep)
          (thread_runtime_deps n)) wanted;
    let rt_items =
      List.filter_map (fun sg ->
          if is_thread_helper sg.fname || List.mem sg.fname !keep
          then Some (sg, body_insts rt sg) else None) rt.sigs in
    let user_items =
      List.filter (fun (sg, _) -> not (List.mem sg.fname wanted))
        (items_of m) in
    let items = user_items @ rt_items in
    let items =
      List.mapi (fun i (sg, body) -> ({ sg with fid = i }, body)) items in
    rebuild m items (m.consts @ rt.consts)
  end

(* Stage 1: reachability.  Test functions are not wasm
   definitions, so drop them first or Dce would keep their
   callees alive.  No root = library unit: Dce.Full prunes
   nothing and every definition stays exported. *)
let shrink_reachable (p : prepared) : prepared =
  let m = p.pmodule in
  let no_test =
    rebuild m
      (List.filter (fun (sg, _) -> sg.fkind <> Test_func) (items_of m))
      m.consts
  in
  let dce = Dce.analyze no_test Dce.Full in
  let kept =
    List.filter (fun (sg, _) ->
        not (has_body sg) || not (Hashtbl.mem dce.Dce.dead_fids sg.fid))
      (items_of no_test)
  in
  let consts =
    List.filter (fun c -> not (Hashtbl.mem dce.Dce.dead_consts c.cname))
      no_test.consts
  in
  let kept_names =
    List.filter_map (fun (sg, _) ->
        if has_body sg && sg.fkind <> Test_func then Some sg.fname else None)
      kept
  in
  { pmodule = rebuild no_test kept consts;
    pexports =
      List.filter (fun (_, target) -> List.mem target kept_names)
        p.pexports }

(* Stage 2: capability-sensitive equivalent-definition dedup.
   Partition refinement over defined functions: signature +
   alpha-renamed body, call targets by current class for
   defined callees and by name + capability mask for externs
   (capability-different imports never merge).  Unsupported
   instruction forms key on the function name (never merge). *)
let shrink_dedup (p : prepared) : prepared =
  let m = p.pmodule in
  let defined = defined_of m in
  let by_name = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace by_name s.fname s) m.sigs;
  let const_by_name = Hashtbl.create 16 in
  List.iter (fun c -> Hashtbl.replace const_by_name c.cname c) m.consts;
  let vtable_refs =
    List.concat_map (fun c ->
        if c.ckind = VTable then List.map snd c.vtable_slots else [])
      m.consts in
  let eligible sg =
    (sg.fkind = Normal || sg.fkind = Exported || sg.fname = "main")
    && not (List.mem sg.fname vtable_refs) in
  let sig_key sg =
    String.concat ","
      (List.map (fun pr ->
           Sa_types.prim_type_name pr.pty ^ ":"
           ^ Sa_types.cap_text pr.pcap ^ ":"
           ^ (match pr.pnominal with Some n -> n | None -> "-"))
         sg.params)
    ^ "->" ^ Sa_types.prim_type_name sg.return_ty ^ ":"
    ^ (match sg.return_nominal with Some n -> n | None -> "-")
    ^ (if sg.return_fallible then "!" else "")
    ^ ":fails" ^ (match sg.fails_declared with
                  | Some f -> string_of_int f | None -> "-")
    ^ (if sg.is_variadic then ":..." else "")
  in
  let body_key class_of sg =
    let regs = Hashtbl.create 16 in
    let labels = Hashtbl.create 8 in
    let reg r =
      match Hashtbl.find_opt regs r with
      | Some i -> "r" ^ string_of_int i
      | None ->
          let i = Hashtbl.length regs in
          Hashtbl.replace regs r i; "r" ^ string_of_int i
    in
    let label l =
      match Hashtbl.find_opt labels l with
      | Some i -> "L" ^ string_of_int i
      | None ->
          let i = Hashtbl.length labels in
          Hashtbl.replace labels l i; "L" ^ string_of_int i
    in
    List.iter (fun pr -> ignore (reg pr.pname)) sg.params;
    let value = function
      | Reg r -> reg r
      | Const_ref c ->
          (match Hashtbl.find_opt const_by_name c with
           | Some cd -> "const:" ^ cd.cbytes
           | None -> "const?:" ^ c)
      | Imm v -> "i" ^ Int64.to_string v
      | Imm_u v -> "u" ^ Int64.to_string v
      | Float_lit f -> "f" ^ string_of_float f
      | Text_lit t -> "t:" ^ t
    in
    let opt f = function None -> "-" | Some v -> f v in
    let inst_key = function
      | Label l -> "label " ^ label l
      | Assign { dst; src } -> reg dst ^ "=" ^ value src
      | Op { dst; op; a; b; c; target_ty } ->
          reg dst ^ "=" ^ op_kind_name op ^ "(" ^ value a ^ ","
          ^ opt value b ^ "," ^ opt value c ^ ","
          ^ opt Sa_types.prim_type_name target_ty ^ ")"
      | Call { dst; func; args } ->
          let target =
            match Hashtbl.find_opt by_name func with
            | Some callee when has_body callee && callee.fkind <> Test_func ->
                "def#" ^ string_of_int (class_of func)
            | Some callee ->
                (* extern: name + capability mask, never merged
                   across capabilities *)
                "ext:" ^ func ^ ":cap"
                ^ string_of_int (extern_cap_mask callee)
            | None -> "undef:" ^ func
          in
          opt reg dst ^ "=call " ^ target ^ "("
          ^ String.concat "," (List.map (fun a -> value a.aval) args) ^ ")"
      | Return v -> "return " ^ opt value v
      | Jmp l -> "jmp " ^ label l
      | Br { cond; then_label; else_label } ->
          "br " ^ reg cond ^ " " ^ label then_label ^ " " ^ label else_label
      | Br_null { reg = r; null_label; notnull_label } ->
          "br_null " ^ reg r ^ " " ^ label null_label ^ " "
          ^ label notnull_label
      | Alloc { dst; size; stack; arena; nozero } ->
          reg dst ^ "=alloc " ^ value size
          ^ (if stack then " stack" else "")
          ^ (if arena then " arena" else "")
          ^ (if nozero then " nozero" else "")
      | Load { dst; base; offset; ty; is_take } ->
          reg dst ^ "=load " ^ reg base ^ "+" ^ Int64.to_string offset
          ^ " " ^ Sa_types.prim_type_name ty
          ^ (if is_take then " take" else "")
      | Store { base; offset; value = v; ty; move } ->
          "store " ^ reg base ^ "+" ^ Int64.to_string offset ^ " "
          ^ value v ^ " " ^ opt Sa_types.prim_type_name ty
          ^ (if move then " move" else "")
      | Atomic_load { dst; base; offset; ty; ordering } ->
          reg dst ^ "=atomic_load " ^ reg base ^ "+"
          ^ Int64.to_string offset ^ " " ^ Sa_types.prim_type_name ty
          ^ " " ^ Sa_types.ordering_name ordering
      | Atomic_store { base; offset; value = v; ordering; ty; move } ->
          "atomic_store " ^ reg base ^ "+" ^ Int64.to_string offset
          ^ " " ^ value v ^ " " ^ opt Sa_types.prim_type_name ty
          ^ " " ^ Sa_types.ordering_name ordering
          ^ (if move then " move" else "")
      | Cmpxchg { dst; ok; base; offset; expected; new_value; ty;
                  succ_ordering; fail_ordering } ->
          reg dst ^ "," ^ opt reg ok ^ "=cmpxchg " ^ reg base ^ "+"
          ^ Int64.to_string offset ^ " " ^ value expected ^ " "
          ^ value new_value ^ " " ^ opt Sa_types.prim_type_name ty
          ^ " " ^ opt Sa_types.ordering_name succ_ordering
          ^ " " ^ opt Sa_types.ordering_name fail_ordering
      | Atomic_rmw { dst; base; offset; value = v; rmw_op; ordering; ty } ->
          reg dst ^ "=atomic_rmw " ^ string_of_int (Sa_types.rmw_tag rmw_op)
          ^ " " ^ reg base ^ "+" ^ Int64.to_string offset ^ " "
          ^ value v ^ " " ^ opt Sa_types.prim_type_name ty
          ^ " " ^ Sa_types.ordering_name ordering
      | Fence o -> "fence " ^ opt Sa_types.ordering_name o
      | Ptr_add { dst; base; off } ->
          reg dst ^ "=ptr_add " ^ reg base ^ " " ^ value off
      | Memcpy { dst; src; n } ->
          "memcpy " ^ value dst ^ " " ^ value src ^ " " ^ value n
      | Memmove { dst; src; n } ->
          "memmove " ^ value dst ^ " " ^ value src ^ " " ^ value n
      | Memset { dst; val_byte; n } ->
          "memset " ^ value dst ^ " " ^ value val_byte ^ " " ^ value n
      | Borrow { dst; src; mut } ->
          reg dst ^ "=borrow " ^ reg src ^ (if mut then " mut" else "")
      | Raw_cast { dst; src } -> reg dst ^ "=raw_cast " ^ reg src
      | Assume_safe { dst; src } -> reg dst ^ "=assume_safe " ^ reg src
      | Assume_borrow { dst; src; mut } ->
          reg dst ^ "=assume_borrow " ^ reg src
          ^ (if mut then " mut" else "")
      | Release r -> "release " ^ reg r
      | Move_inst r -> "move " ^ reg r
      | Panic v -> "panic " ^ value v
      | Panic_msg { code; msg; len } ->
          "panic_msg " ^ value code ^ " " ^ opt value msg ^ " "
          ^ opt value len
      | Early_return -> "early_return"
      | Try_op { dst; src } -> reg dst ^ "=? " ^ reg src
      | Try_bare src -> "try_bare " ^ reg src
      | _ -> "unique:" ^ sg.fname
    in
    sig_key sg ^ "\n"
    ^ String.concat "\n"
        (List.map (fun inst -> inst_key inst.body) (body_insts m sg))
  in
  let classes = Hashtbl.create 16 in
  let class_of name =
    match Hashtbl.find_opt classes name with Some i -> i | None -> -1 in
  (* Cluster 28: SCC-ordered partition refinement.  The old
     global refine ran one round per call-chain level
     (O(functions^2) body keys on a 54571-line program).
     Acyclic SCCs are keyed once, callees first (exact);
     only cyclic SCCs refine internally. *)
  let defined_set = Hashtbl.create 16 in
  List.iter (fun sg -> Hashtbl.replace defined_set sg.fname sg) defined;
  let callees_of sg =
    let acc = ref [] in
    List.iter (fun inst ->
        match inst.body with
        | Call { func; _ } when Hashtbl.mem defined_set func ->
            if not (List.mem func !acc) then acc := func :: !acc
        | _ -> ()) (body_insts m sg);
    !acc in
  let edges = Hashtbl.create 16 in
  let redges = Hashtbl.create 16 in
  List.iter (fun sg ->
      let cs = callees_of sg in
      Hashtbl.replace edges sg.fname cs;
      List.iter (fun c ->
          let prev = match Hashtbl.find_opt redges c with
            | Some l -> l | None -> [] in
          Hashtbl.replace redges c (sg.fname :: prev)) cs) defined;
  (* Kosaraju pass 1: iterative DFS finishing order *)
  let visited = Hashtbl.create 16 in
  let finish = ref [] in
  List.iter (fun sg ->
      if not (Hashtbl.mem visited sg.fname) then begin
        let stack = ref [ (sg.fname, false) ] in
        while !stack <> [] do
          let (name, expanded) = List.hd !stack in
          stack := List.tl !stack;
          if expanded then finish := name :: !finish
          else if not (Hashtbl.mem visited name) then begin
            Hashtbl.replace visited name ();
            stack := (name, true) :: !stack;
            List.iter (fun c ->
                if not (Hashtbl.mem visited c)
                then stack := (c, false) :: !stack)
              (match Hashtbl.find_opt edges name with
               | Some l -> l | None -> [])
          end
        done
      end) defined;
  (* pass 2 on reversed graph; components come out caller-first,
     so process the list reversed (callees first) *)
  let assigned = Hashtbl.create 16 in
  let components = ref [] in
  List.iter (fun name ->
      if not (Hashtbl.mem assigned name) then begin
        let comp = ref [] in
        let stack = ref [ name ] in
        Hashtbl.replace assigned name ();
        while !stack <> [] do
          let n = List.hd !stack in
          stack := List.tl !stack;
          comp := n :: !comp;
          List.iter (fun c ->
              if not (Hashtbl.mem assigned c) then begin
                Hashtbl.replace assigned c ();
                stack := c :: !stack
              end)
            (match Hashtbl.find_opt redges n with
             | Some l -> l | None -> [])
        done;
        components := !comp :: !components
      end) !finish;
  let key_ids = Hashtbl.create 16 in
  let global_id key =
    match Hashtbl.find_opt key_ids key with
    | Some i -> i
    | None ->
        let i = Hashtbl.length key_ids in
        Hashtbl.replace key_ids key i; i in
  List.iter (fun comp ->
      match comp with
      | [ name ]
        when not (List.mem name
                    (match Hashtbl.find_opt edges name with
                     | Some l -> l | None -> [])) ->
          let sg = Hashtbl.find defined_set name in
          let key =
            if eligible sg then body_key class_of sg
            else "unique:" ^ name in
          Hashtbl.replace classes name (global_id key)
      | _ ->
          (* cyclic SCC: refine internally, external callee
             classes are already final *)
          let members =
            List.map (Hashtbl.find defined_set) comp in
          List.iter (fun sg -> Hashtbl.replace classes sg.fname 0)
            members;
          let rec refine rounds prev_count =
            if rounds > 0 then begin
              let local_ids = Hashtbl.create 16 in
              let next = Hashtbl.create 16 in
              List.iter (fun sg ->
                  let key =
                    if eligible sg then body_key class_of sg
                    else "unique:" ^ sg.fname in
                  let id =
                    match Hashtbl.find_opt local_ids key with
                    | Some i -> i
                    | None ->
                        let i = Hashtbl.length local_ids in
                        Hashtbl.replace local_ids key i; i in
                  Hashtbl.replace next sg.fname id) members;
              let changed =
                List.exists (fun sg ->
                    class_of sg.fname
                    <> Hashtbl.find next sg.fname) members in
              List.iter (fun sg ->
                  Hashtbl.replace classes sg.fname
                    (Hashtbl.find next sg.fname)) members;
              let count = Hashtbl.length local_ids in
              if changed && count <> prev_count
                 && count < List.length members
              then refine (rounds - 1) count
            end in
          refine (List.length members + 2) (-1);
          (* lift local ids into the global id space *)
          let lift = Hashtbl.create 16 in
          List.iter (fun sg ->
              let local = class_of sg.fname in
              let gid =
                match Hashtbl.find_opt lift local with
                | Some i -> i
                | None ->
                    let i = Hashtbl.length key_ids in
                    Hashtbl.replace key_ids
                      ("scc:" ^ sg.fname) i;
                    Hashtbl.replace lift local i; i in
              Hashtbl.replace classes sg.fname gid) members)
    !components;
  (* canonical per class: export target first, then earliest *)
  let export_targets =
    List.fold_left (fun acc (_, t) ->
        if List.mem t acc then acc else t :: acc) [] p.pexports in
  let canonical = Hashtbl.create 16 in
  List.iter (fun sg ->
      let c = class_of sg.fname in
      match Hashtbl.find_opt canonical c with
      | None -> Hashtbl.replace canonical c sg
      | Some cur ->
          if List.mem sg.fname export_targets
             && not (List.mem cur.fname export_targets)
          then Hashtbl.replace canonical c sg) defined;
  let rename = Hashtbl.create 16 in
  List.iter (fun sg ->
      let canon = Hashtbl.find canonical (class_of sg.fname) in
      if canon.fname <> sg.fname then
        Hashtbl.replace rename sg.fname canon.fname) defined;
  if Hashtbl.length rename = 0 then p
  else begin
    let rewrite inst =
      match inst.body with
      | Call ({ func; _ } as c) ->
          (match Hashtbl.find_opt rename func with
           | Some f -> { inst with body = Call { c with func = f };
                                   raw_text = "" }
           | None -> inst)
      | _ -> inst
    in
    let kept =
      List.filter_map (fun (sg, body) ->
          if has_body sg && Hashtbl.mem rename sg.fname then None
          else Some (sg, List.map rewrite body)) (items_of m)
    in
    { pmodule = rebuild m kept m.consts;
      pexports =
        List.map (fun (name, target) ->
            (name,
             match Hashtbl.find_opt rename target with
             | Some f -> f | None -> target)) p.pexports }
  end

(* Stage 3: inline.  Eligible: defined Normal, not an
   export target/root, not self-recursive, non-fallible,
   i64-family params and i64/void return (so argument
   assignment preserves width semantics), body in the
   supported instruction set.  Single-use callees inline
   at any size (the function frame is removed outright).
   Cluster 23: multi-use callees also inline when the body
   is small (<= SA_WASM_INLINE_MULTI_MAX non-label insts,
   default 4), the site count is bounded
   (<= SA_WASM_INLINE_MULTI_SITES, default 8) and the
   estimated growth sites*(body+params+2)-body is bounded
   (<= SA_WASM_INLINE_MULTI_GROWTH, default 28); every site
   is expanded and the callee removed, each site with its
   own register/label prefix.  Thresholds were swept over
   the corpus (size + bench); SA_WASM_NO_INLINE_MULTI=1
   restores single-use-only for A/B. *)
let shrink_inline (p : prepared) : prepared =
  (* cluster 30 (lion 98333 #5): clamp every inline cap --
     huge env values stay a bounded performance knob, never
     unbounded compile cost. *)
  let env_int name default hi =
    match Sys.getenv_opt name with
    | Some s -> (match int_of_string_opt s with
        | Some n -> max 0 (min hi n) | None -> default)
    | None -> default in
  let multi_max = env_int "SA_WASM_INLINE_MULTI_MAX" 4 256 in
  let multi_sites = env_int "SA_WASM_INLINE_MULTI_SITES" 8 64 in
  let multi_growth = env_int "SA_WASM_INLINE_MULTI_GROWTH" 28 4096 in
  let no_multi = Sys.getenv_opt "SA_WASM_NO_INLINE_MULTI" <> None in
  let rec loop p rounds =
    if rounds <= 0 then p
    else begin
      let m = p.pmodule in
      let defined = defined_of m in
      let export_targets =
        List.fold_left (fun acc (_, t) ->
            if List.mem t acc then acc else t :: acc) [] p.pexports in
      let call_sites = Hashtbl.create 16 in
      let call_owners = Hashtbl.create 16 in
      List.iter (fun sg ->
          List.iter (fun inst ->
              match inst.body with
              | Call { func; _ } ->
                  let n = match Hashtbl.find_opt call_sites func with
                    | Some n -> n | None -> 0 in
                  Hashtbl.replace call_sites func (n + 1);
                  Hashtbl.replace call_owners func sg.fname
              | _ -> ()) (body_insts m sg)) defined;
      let i64_family = function
        | Sa_types.I64 | Sa_types.U64 | Sa_types.Ptr
        | Sa_types.Blob_handle -> true
        | _ -> false in
      let supported = function
        | Label _ | Assign _ | Op _ | Call _ | Return _ | Jmp _
        | Br _ | Br_null _ | Alloc _ | Load _ | Store _
        | Atomic_load _ | Atomic_store _ | Cmpxchg _ | Atomic_rmw _
        | Fence _ | Ptr_add _ | Memcpy _ | Memmove _ | Memset _
        | Borrow _ | Raw_cast _ | Assume_safe _ | Assume_borrow _
        | Release _ | Move_inst _ | Panic _ | Panic_msg _ -> true
        | _ -> false in
      let vtable_refs =
        List.concat_map (fun c ->
            if c.ckind = VTable then List.map snd c.vtable_slots else [])
          m.consts in
      let body_size sg =
        List.fold_left (fun acc inst ->
            match inst.body with Label _ -> acc | _ -> acc + 1)
          0 (body_insts m sg) in
      (* a call site whose arity disagrees with the callee
         signature cannot be expanded by param assignment *)
      let bad_arity = Hashtbl.create 16 in
      let sig_by_name = Hashtbl.create 16 in
      List.iter (fun sg -> Hashtbl.replace sig_by_name sg.fname sg)
        m.sigs;
      List.iter (fun sg ->
          List.iter (fun inst ->
              match inst.body with
              | Call { func; args; _ } ->
                  (match Hashtbl.find_opt sig_by_name func with
                   | Some callee
                     when List.length args <> List.length callee.params ->
                       Hashtbl.replace bad_arity func ()
                   | _ -> ())
              | _ -> ()) (body_insts m sg)) defined;
      let eligible sg =
        sg.fkind = Normal
        && not (List.mem sg.fname vtable_refs)
        && not (is_wasm_root sg)
        && not (List.mem sg.fname export_targets)
        && not (Hashtbl.mem bad_arity sg.fname)
        && not sg.return_fallible
        && List.for_all (fun pr -> i64_family pr.pty) sg.params
        && (sg.return_ty = Sa_types.Void || i64_family sg.return_ty)
        && List.for_all (fun inst -> supported inst.body)
             (body_insts m sg)
        && not (List.exists (fun inst ->
                    match inst.body with
                    | Call { func; _ } -> func = sg.fname
                    | _ -> false) (body_insts m sg)) in
      let sites_of sg =
        match Hashtbl.find_opt call_sites sg.fname with
        | Some n -> n | None -> 0 in
      (* cluster 28: batch independent single-use candidates
         in one round (callee not a caller of another selected
         candidate and caller not itself selected, so expanded
         bodies never reference a removed function).  One
         candidate per round made shrink O(functions * module)
         on large programs (54571-line shape). *)
      (* cluster 28: single-use inline body cap (default 256
         instructions, SA_WASM_INLINE_MAX_BODY): uncapped
         chain inlining builds one giant function whose
         emit/coalesce cost is superlinear and whose browser
         compile/stack profile is worse than the call it
         removed.  Small callees keep the cluster-4 win. *)
      let inline_max_body = env_int "SA_WASM_INLINE_MAX_BODY" 256 4096 in
      let singles =
        List.filter (fun sg -> eligible sg && sites_of sg = 1
                               && body_size sg <= inline_max_body)
          defined in
      let batch =
        let selected = Hashtbl.create 16 in
        let callers = Hashtbl.create 16 in
        List.filter (fun sg ->
            let owner = Hashtbl.find_opt call_owners sg.fname in
            let ok =
              not (Hashtbl.mem callers sg.fname)
              && (match owner with
                  | Some o -> not (Hashtbl.mem selected o)
                  | None -> false) in
            if ok then begin
              Hashtbl.replace selected sg.fname ();
              (match owner with
               | Some o -> Hashtbl.replace callers o ()
               | None -> ())
            end;
            ok) singles in
      let candidate =
        match batch with
        | _ :: _ -> Some batch
        | [] ->
            if no_multi then None
            else
              (* multi-use: smallest estimated growth first,
                 growth ~ sites*(body+params+2) - body *)
              let multi =
                List.filter (fun sg ->
                    eligible sg
                    && sites_of sg >= 2 && sites_of sg <= multi_sites
                    && body_size sg <= multi_max) defined in
              let growth sg =
                sites_of sg * (body_size sg + List.length sg.params + 2)
                - body_size sg in
              let multi =
                List.filter (fun sg -> growth sg <= multi_growth) multi in
              (match List.sort (fun a b -> compare (growth a) (growth b))
                       multi with
               | sg :: _ -> Some [ sg ]
               | [] -> None)
      in
      match candidate with
      | None -> p
      | Some callees ->
          let callee_by_name = Hashtbl.create 16 in
          List.iter (fun sg ->
              Hashtbl.replace callee_by_name sg.fname sg) callees;
          (* unique per expansion round and per call site:
             multi-use inline expands the same body (labels
             included) at several sites in one caller *)
          let site = ref 0 in
          let prefix = ref "" in
          let rename_reg r = !prefix ^ r in
          let end_label () = !prefix ^ "END" in
          let synth body =
            { body; source_line = 0; expanded_line = 0; upstream = None;
              origin_file = ""; raw_text = ""; from_macro = false } in
          let rename_value = function
            | Reg r -> Reg (rename_reg r)
            | v -> v in
          let rename_inst inst =
            let body =
              match inst.body with
              | Label l -> Label (!prefix ^ l)
              | Assign { dst; src } ->
                  Assign { dst = rename_reg dst; src = rename_value src }
              | Op ({ dst; a; b; c; _ } as o) ->
                  Op { o with dst = rename_reg dst; a = rename_value a;
                              b = Option.map rename_value b;
                              c = Option.map rename_value c }
              | Call ({ dst; args; _ } as c) ->
                  Call { c with dst = Option.map rename_reg dst;
                                args = List.map (fun a ->
                                    { a with aval = rename_value a.aval })
                                    args }
              | Jmp l -> Jmp (!prefix ^ l)
              | Br { cond; then_label; else_label } ->
                  Br { cond = rename_reg cond;
                               then_label = !prefix ^ then_label;
                               else_label = !prefix ^ else_label }
              | Br_null { reg = r; null_label; notnull_label } ->
                  Br_null { reg = rename_reg r;
                                    null_label = !prefix ^ null_label;
                                    notnull_label = !prefix ^ notnull_label }
              | Alloc ({ dst; size; _ } as a) ->
                  Alloc { a with dst = rename_reg dst;
                                 size = rename_value size }
              | Load ({ dst; base; _ } as l) ->
                  Load { l with dst = rename_reg dst;
                                base = rename_reg base }
              | Store ({ base; value = v; _ } as s) ->
                  Store { s with base = rename_reg base;
                                 value = rename_value v }
              | Atomic_load ({ dst; base; _ } as l) ->
                  Atomic_load { l with dst = rename_reg dst;
                                       base = rename_reg base }
              | Atomic_store ({ base; value = v; _ } as s) ->
                  Atomic_store { s with base = rename_reg base;
                                        value = rename_value v }
              | Cmpxchg ({ dst; ok; base; expected; new_value; _ } as c) ->
                  Cmpxchg { c with dst = rename_reg dst;
                                   ok = Option.map rename_reg ok;
                                   base = rename_reg base;
                                   expected = rename_value expected;
                                   new_value = rename_value new_value }
              | Atomic_rmw ({ dst; base; value = v; _ } as r) ->
                  Atomic_rmw { r with dst = rename_reg dst;
                                      base = rename_reg base;
                                      value = rename_value v }
              | Ptr_add { dst; base; off } ->
                  Ptr_add { dst = rename_reg dst;
                                    base = rename_reg base;
                                    off = rename_value off }
              | Memcpy { dst; src; n } ->
                  Memcpy { dst = rename_value dst; src = rename_value src;
                           n = rename_value n }
              | Memmove { dst; src; n } ->
                  Memmove { dst = rename_value dst; src = rename_value src;
                            n = rename_value n }
              | Memset { dst; val_byte; n } ->
                  Memset { dst = rename_value dst;
                           val_byte = rename_value val_byte;
                           n = rename_value n }
              | Borrow ({ dst; src; _ } as b) ->
                  Borrow { b with dst = rename_reg dst;
                                  src = (if List.exists
                                           (fun c -> c.cname = src)
                                           m.consts
                                         then src else rename_reg src) }
              | Raw_cast { dst; src } ->
                  Raw_cast { dst = rename_reg dst; src = rename_reg src }
              | Assume_safe { dst; src } ->
                  Assume_safe { dst = rename_reg dst; src = rename_reg src }
              | Assume_borrow ({ dst; src; _ } as b) ->
                  Assume_borrow { b with dst = rename_reg dst;
                                         src = rename_reg src }
              | Release r -> Release (rename_reg r)
              | Move_inst r -> Move_inst (rename_reg r)
              | Panic v -> Panic (rename_value v)
              | Panic_msg { code; msg; len } ->
                  Panic_msg { code = rename_value code;
                                      msg = Option.map rename_value msg;
                                      len = Option.map rename_value len }
              | other -> other
            in
            { inst with body }
          in
          let inline_at caller_body =
            List.concat_map (fun inst ->
                match inst.body with
                | Call { dst; func; args }
                    when Hashtbl.mem callee_by_name func ->
                    let callee = Hashtbl.find callee_by_name func in
                    incr site;
                    prefix :=
                      "$inl" ^ string_of_int rounds ^ "_"
                      ^ string_of_int
                          (Hashtbl.hash callee.fname land 0xffff)
                      ^ "_" ^ string_of_int !site ^ "_";
                    let param_assigns =
                      List.map2 (fun pr arg ->
                          synth (Assign { dst = rename_reg pr.pname;
                                          src = arg.aval }))
                        callee.params args in
                    let body =
                      List.concat_map (fun ci ->
                          match ci.body with
                          | Return v ->
                              (match dst, v with
                               | Some d, Some value ->
                                   [ synth (Assign
                                              { dst = d;
                                                src = rename_value value });
                                     synth (Jmp (end_label ())) ]
                               | _ -> [ synth (Jmp (end_label ())) ])
                          | _ -> [ rename_inst ci ])
                        (body_insts m callee) in
                    param_assigns @ body @ [ synth (Label (end_label ())) ]
                | _ -> [ inst ]) caller_body
          in
          let items =
            List.filter_map (fun (sg, body) ->
                if Hashtbl.mem callee_by_name sg.fname && has_body sg
                then None
                else if has_body sg && sg.fkind <> Test_func then
                  Some (sg, inline_at body)
                else Some (sg, body)) (items_of m)
          in
          loop { p with pmodule = rebuild m items m.consts } (rounds - 1)
    end
  in
  loop p 64


(* Recheck helper: pure dead-assign elimination.  Only
   Assign and non-trapping Op forms whose destination is
   never read; this can orphan consts for the next
   reachability pass in the recheck loop. *)
let shrink_dead_assigns (p : prepared) : prepared =
  let value_regs acc = function
    | Reg r -> r :: acc
    | _ -> acc in
  let used_regs body =
    List.fold_left (fun acc inst ->
        match inst.body with
        | Assign { src; _ } -> value_regs acc src
        | Op { a; b; c; _ } ->
            let acc = value_regs acc a in
            let acc = match b with Some v -> value_regs acc v | None -> acc in
            (match c with Some v -> value_regs acc v | None -> acc)
        | Call { args; _ } ->
            List.fold_left (fun a arg -> value_regs a arg.aval) acc args
        | Call_indirect { fn; args; _ } ->
            List.fold_left (fun a arg -> value_regs a arg.aval)
              (value_regs acc fn) args
        | Return (Some v) -> value_regs acc v
        | Jmp _ | Label _ | Early_return | Fence _ -> acc
        | Br { cond; _ } -> cond :: acc
        | Br_null { reg = r; _ } -> r :: acc
        | Alloc { size; _ } -> value_regs acc size
        | Load { base; _ } -> base :: acc
        | Store { base; value = v; _ } -> value_regs (base :: acc) v
        | Atomic_load { base; _ } -> base :: acc
        | Atomic_store { base; value = v; _ } -> value_regs (base :: acc) v
        | Cmpxchg { base; expected; new_value; _ } ->
            value_regs (value_regs (base :: acc) expected) new_value
        | Atomic_rmw { base; value = v; _ } -> value_regs (base :: acc) v
        | Ptr_add { base; off; _ } -> value_regs (base :: acc) off
        | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
            value_regs (value_regs (value_regs acc dst) src) n
        | Memset { dst; val_byte; n } ->
            value_regs (value_regs (value_regs acc dst) val_byte) n
        | Borrow { src; _ } -> src :: acc
        | Raw_cast { src; _ } -> src :: acc
        | Assume_safe { src; _ } -> src :: acc
        | Assume_borrow { src; _ } -> src :: acc
        | Release r -> r :: acc
        | Move_inst r -> r :: acc
        | Panic v -> value_regs acc v
        | Panic_msg { code; msg; len } ->
            let acc = value_regs acc code in
            let acc = match msg with Some v -> value_regs acc v | None -> acc in
            (match len with Some v -> value_regs acc v | None -> acc)
        | Try_op { src; _ } -> src :: acc
        | Try_bare src -> src :: acc
        | Assert_pred { reg; bound; _ } ->
            value_regs (reg :: acc) bound
        | Assume_pred { reg; bound; _ } ->
            value_regs (reg :: acc) bound
        | _ -> acc)
      [] body
  in
  let pure_dst = function
    | Assign { dst; _ } -> Some dst
    | Op { dst; op; _ } ->
        (match op with
         | Op_add | Op_sub | Op_mul | Op_and | Op_or | Op_xor
         | Op_shl | Op_ashr | Op_shr | Op_lshr | Op_neg | Op_not
         | Op_eq | Op_ne | Op_slt | Op_sle | Op_sgt | Op_sge
         | Op_ult | Op_ule | Op_ugt | Op_uge | Op_gt | Op_lt ->
             Some dst
         | _ -> None)
    | Borrow { dst; _ } -> Some dst
    | Raw_cast { dst; _ } -> Some dst
    | Assume_safe { dst; _ } -> Some dst
    | _ -> None
  in
  let rec clean body =
    let used = used_regs body in
    let body' =
      List.filter (fun inst ->
          match pure_dst inst.body with
          | Some dst -> List.mem dst used
          | None -> true) body in
    if List.length body' = List.length body then body else clean body'
  in
  let m = p.pmodule in
  let items =
    List.map (fun (sg, body) ->
        if has_body sg && sg.fkind <> Test_func
        then (sg, clean body) else (sg, body)) (items_of m) in
  { p with pmodule = rebuild m items m.consts }

(* Stage 4: recheck -- rerun reachability + dedup + inline
   to a fixed point (inline can orphan consts/externs and
   expose new equivalences), then validate every call target
   and const reference in kept bodies resolves. *)
let shrink_recheck (p : prepared) : prepared =
  let fingerprint p =
    String.concat ","
      (List.map (fun sg -> sg.fname) (defined_of p.pmodule))
    ^ "|" ^ String.concat "," (List.map (fun c -> c.cname) p.pmodule.consts)
    ^ "|" ^ String.concat ","
        (List.map (fun (a, b) -> a ^ ">" ^ b) p.pexports)
    ^ "|" ^ string_of_int (Array.length p.pmodule.insts)
  in
  let rec loop p rounds =
    if rounds <= 0 then p
    else begin
      let p' = p |> shrink_dead_assigns |> shrink_reachable |> shrink_dedup |> shrink_inline in
      if fingerprint p' = fingerprint p then p' else loop p' (rounds - 1)
    end
  in
  let p = loop p 16 in
  let m = p.pmodule in
  let names = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace names s.fname ()) m.sigs;
  let consts = Hashtbl.create 16 in
  List.iter (fun c -> Hashtbl.replace consts c.cname ()) m.consts;
  List.iter (fun sg ->
      List.iter (fun inst ->
          (match inst.body with
           | Call { func; _ } ->
               if not (Hashtbl.mem names func) then
                 err ("shrink recheck: call to missing " ^ func)
           | _ -> ());
          let check_value = function
            | Const_ref c ->
                if not (Hashtbl.mem consts c) then
                  err ("shrink recheck: missing const &" ^ c)
            | _ -> () in
          (match inst.body with
           | Assign { src; _ } -> check_value src
           | Op { a; b; c; _ } ->
               check_value a; Option.iter check_value b;
               Option.iter check_value c
           | Borrow { src; _ } ->
               (* borrow of a const keeps it; borrow of a register
                  is not a const reference *)
               ignore src
           | _ -> ()))
        (body_insts m sg)) (defined_of m);
  p

let prepare (stage : int) (m0 : module_) : prepared =
  let m = inject_thread_runtime m0 in
  let defined = defined_of m in
  (* cluster 9 census: macro-only sa_std files define no
     functions standalone; emit a valid empty module
     (memory/heap/exn globals still exported) instead of
     failing -- no code is not an emission gap *)
  let roots = List.filter is_wasm_root defined in
  let exports =
    if stage >= 1 && roots <> [] then
      List.map (fun sg -> (sg.fname, sg.fname)) roots
    else
      List.map (fun sg -> (sg.fname, sg.fname)) defined
  in
  let p = { pmodule = m; pexports = exports } in
  if stage <= 0 then p
  else if stage = 1 then shrink_reachable p
  else if stage = 2 then p |> shrink_reachable |> shrink_dedup
  else if stage = 3 then
    p |> shrink_reachable |> shrink_dedup |> shrink_inline
  else
    p |> shrink_reachable |> shrink_dedup |> shrink_inline
    |> shrink_recheck

(* JS glue: marshalling only, no hidden semantics.  Grant
   check first (ungranted capability = loud throw before
   instantiation), missing host function = loud throw (no
   silent stub), host throw wrapped as JS throw naming the
   extern (third class, distinct from SA exn flag / trap),
   ptr+len UTF-8 readString over a freshly acquired memory
   view (grow invalidates buffers), i64 BigInt tag/untag
   (tagged int = 2n+1). *)
(* Cluster 16: glue slimming.  The default-host template above
   carries every face (npm/ee/hash/fd/http/signal/dl/sqlite/
   server, ~31KB); a module only needs the faces for externs
   it actually imports.  Filter the generated glue line-wise:
   keep return-object entries whose name is an imported extern,
   drop saSha256 unless hash_digest is imported, and drop
   saDefaultHost entirely when no imported extern has a
   default-host face.  defaultHostExterns then lists exactly
   the faces present.  Entry boundaries are found with a
   string/comment-aware depth scan.
   Cluster 31: segment-level dead-face elimination inside
   saDefaultHost.  The preamble (state maps, helpers, web-fs /
   authorized-fs / http / ws / OCaml-runtime segments) is split
   into top-level const/let/ctx segments; a segment survives
   only if reachable (word-boundary mention, fixpoint) from a
   kept entry or a gated ctx api root (authorized fs roots
   only with an fd/sa_fd/sa_fs face -- mmap alone no longer
   drags the authorized overlay in; httpSendAsync/prefetchHttp
   only with an http client/fetch face; websocketSent only
   with a websocket face; httpServerResponses only with a
   server face).  Comment-only lines are stripped from the
   generated glue (the template above keeps the prose;
   docs/WASM.md is the consumer record).  Capability grant
   check and missing-face loud throws are outside the host
   and untouched. *)
let glue_filter_default_host (extern_names : string list)
    (glue : string) : string * string option =
  let starts pre s =
    String.length s >= String.length pre
    && String.sub s 0 (String.length pre) = pre in
  let lines =
    (* strip comment-only lines, keep the generated header *)
    let trim s =
      let n = String.length s in
      let rec go i = if i < n && s.[i] = ' ' then go (i + 1) else i in
      let i = go 0 in String.sub s i (n - i) in
    match String.split_on_char '\n' glue with
    | [] -> []
    | first :: rest ->
        first :: List.filter
          (fun l -> not (starts "//" (trim l))) rest in
  (* entry name of a "    ident:" line, if any *)
  let entry_name line =
    if not (starts "    " line) || starts "     " line then None
    else
      let n = String.length line in
      let rec scan i =
        if i < n && ((line.[i] >= 'a' && line.[i] <= 'z')
                     || (line.[i] >= 'A' && line.[i] <= 'Z')
                     || (line.[i] >= '0' && line.[i] <= '9')
                     || line.[i] = '_' || line.[i] = '$')
        then scan (i + 1) else i in
      let j = scan 4 in
      if j > 4 && j < n && line.[j] = ':'
      then Some (String.sub line 4 (j - 4)) else None in
  (* net bracket depth change of a JS line, ignoring strings
     and // comments *)
  let depth_delta line =
    let n = String.length line in
    let rec go i d q =
      if i >= n then d
      else match q with
        | Some c ->
            if line.[i] = '\\' then go (i + 2) d q
            else if line.[i] = c then go (i + 1) d None
            else go (i + 1) d q
        | None ->
            if line.[i] = '/' && i + 1 < n && line.[i + 1] = '/'
            then d
            else if line.[i] = '"' || line.[i] = '\''
                    || line.[i] = '`'
            then go (i + 1) d (Some line.[i])
            else if line.[i] = '{' || line.[i] = '('
                    || line.[i] = '['
            then go (i + 1) (d + 1) None
            else if line.[i] = '}' || line.[i] = ')'
                    || line.[i] = ']'
            then go (i + 1) (d - 1) None
            else go (i + 1) d None in
    go 0 0 None in
  (* first pass: which default-host faces does this module use *)
  let rec collect in_ret acc = function
    | [] -> acc
    | line :: rest ->
        if line = "  return {" then collect true acc rest
        else if in_ret && line = "  };" then acc
        else if in_ret then
          (match entry_name line with
           | Some name when List.mem name extern_names ->
               collect true (name :: acc) rest
           | _ -> collect true acc rest)
        else collect false acc rest in
  let kept = collect false [] lines in
  let has name = List.mem name kept in
  let has_prefix pre = List.exists (starts pre) kept in
  let need_http = has_prefix "sa_http_client"
                  || has_prefix "sa_http_websocket"
                  || has "sa_http_fetch_bytes" in
  let need_auth = has_prefix "fd_" || has_prefix "sa_fd_"
                  || has_prefix "sa_fs_" in
  let need_ws = has_prefix "sa_http_websocket"
                || has "sa_http_client_websocket_connect"
                || has "sa_http_client_websocket_connect_v2" in
  let need_server = has_prefix "sa_http_server" in
  let need_sha = has "hash_digest" in
  (* cluster 31: preamble segment reachability *)
  let ident_char c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c = '_' || c = '$' in
  let mentions text name =
    let n = String.length text and m = String.length name in
    let rec go i =
      i + m <= n
      && ((String.sub text i m = name
           && (i = 0 || not (ident_char text.[i - 1]))
           && (i + m = n || not (ident_char text.[i + m])))
          || go (i + 1)) in
    m > 0 && go 0 in
  let ends_comma line =
    String.length line > 0 && line.[String.length line - 1] = ',' in
  let entry_text =
    let buf = Buffer.create 4096 in
    let add line =
      Buffer.add_string buf line; Buffer.add_char buf '\n' in
    let rec scan in_ret depth keep in_entry = function
      | [] -> ()
      | line :: rest ->
          if line = "  return {" then scan true 0 false false rest
          else if in_ret && not in_entry && line = "  };" then ()
          else if in_ret && not in_entry then
            (match entry_name line with
             | Some name ->
                 let keep = has name in
                 if keep then add line;
                 let d = depth_delta line in
                 if d = 0 && ends_comma line
                 then scan true 0 false false rest
                 else scan true d keep true rest
             | None -> scan true 0 false false rest)
          else if in_ret then begin
            if keep then add line;
            let d = depth + depth_delta line in
            if d = 0 && ends_comma line
            then scan true 0 false false rest
            else scan true d keep true rest
          end else scan false 0 false false rest in
    scan false 0 false false lines;
    Buffer.contents buf in
  let seg_name line =
    let ident_at i =
      let n = String.length line in
      let rec go j =
        if j < n && ident_char line.[j] then go (j + 1) else j in
      String.sub line i (go i - i) in
    if starts "  const " line then Some (ident_at 8)
    else if starts "  let " line then Some (ident_at 6)
    else if starts "  ctx." line then Some (ident_at 6)
    else if starts "  function " line then Some (ident_at 11)
    else if starts "  if (" line then Some "\000seed"
    else None in
  let segments =
    let rec split in_host cur acc = function
      | [] ->
          List.rev (match cur with Some s -> s :: acc | None -> acc)
      | line :: rest ->
          if starts "function saDefaultHost" line
          then split true None acc rest
          else if in_host && line = "  return {" then
            List.rev (match cur with Some s -> s :: acc | None -> acc)
          else if in_host then
            (match seg_name line with
             | Some name ->
                 let acc =
                   match cur with Some s -> s :: acc | None -> acc in
                 split true (Some (name, [line])) acc rest
             | None ->
                 (match cur with
                  | Some (name, ls) ->
                      split true (Some (name, line :: ls)) acc rest
                  | None -> split true None acc rest))
          else split false None acc rest in
    split false None [] lines in
  let seg_text (_, ls) = String.concat "\n" (List.rev ls) in
  let root_names =
    (if need_auth then
       ["webFsFiles"; "fsOverlayFiles"; "fsAuthorizeFile"; "fsAuthorizeDirectory";
        "fsFlushAuthorized"; "fsRestoreAuthorized";
        "fsRevokeAuthorized"; "fsClearAuthorized";
        "fsOpfsLoad"; "fsOpfsFlush"; "fsStorageEstimate";
        "fsInstallAutoFlush"; "fsCheckExternal";
        "fsReloadExternal"; "fsInstallCrossTab";
        "fsImportFiles"; "fsExportFile"; "fsStat"; "fsChmod"; "fsWatch";
        "fsSymlink"; "fsReadlink"; "fsLstat";
        "fsDownloadFile"; "fsInstallDropImport";
        "fsExportZip"; "fsDownloadZip"; "fsImportZip";
        "\000seed"]
     else [])
    @ (if need_http then ["httpSendAsync"; "prefetchHttp"] else [])
    @ (if need_ws then ["websocketSent"] else [])
    @ (if need_server then ["httpServerResponses"] else []) in
  let live = ref (List.filter (fun (name, _) ->
      List.mem name root_names || mentions entry_text name)
      segments) in
  let rec fix () =
    let texts = List.map seg_text !live in
    let add = List.filter (fun seg ->
        not (List.memq seg !live)
        && List.exists (fun t -> mentions t (fst seg)) texts)
        segments in
    if add <> [] then (live := !live @ add; fix ()) in
  fix ();
  let live_names = List.map fst !live in
  let lines =
    let rec drop in_host cur_live acc = function
      | [] -> List.rev acc
      | line :: rest ->
          if starts "function saDefaultHost" line
          then drop true true (line :: acc) rest
          else if in_host && line = "  return {"
          then drop false true (line :: acc) rest
          else if in_host then
            (match seg_name line with
             | Some name ->
                 let lv = List.mem name live_names in
                 drop true lv (if lv then line :: acc else acc) rest
             | None ->
                 drop true cur_live
                   (if cur_live then line :: acc else acc) rest)
          else drop false true (line :: acc) rest in
    (* api face methods only when the module imports the face;
       absent face = absent method (cluster 16 precedent for
       no-face modules), not a loud-throw stub *)
    List.filter (fun line ->
        not ((starts "    httpSendAsync(" line
              || starts "    prefetchHttp(" line) && not need_http)
        && not ((starts "    webFsFiles(" line
                 || starts "    fsAuthorize" line
                 || starts "    fsFlush" line
                 || starts "    fsRestore" line
                 || starts "    fsRevoke" line
                 || starts "    fsOpfs" line
                 || starts "    fsStorage" line
                 || starts "    fsInstallAutoFlush" line
                 || starts "    fsInstallCrossTab" line
                 || starts "    fsCheckExternal" line
                 || starts "    fsReloadExternal" line
                 || starts "    fsOverlayFiles" line
                || starts "    fsImportFiles" line
                || starts "    fsExportFile" line
                || starts "    fsStat" line
                || starts "    fsChmod" line
                || starts "    fsWatch" line
                || starts "    fsSymlink" line
                || starts "    fsReadlink" line
                || starts "    fsLstat" line
                || starts "    fsDownloadFile" line
                || starts "    fsInstallDropImport" line
                || starts "    fsExportZip" line
                || starts "    fsDownloadZip" line
                || starts "    fsImportZip" line
                || starts "    fsClear" line) && not need_auth)
        && not (starts "    websocketSent()" line && not need_ws)
        && not (starts "    httpServerResponses()" line
                && not need_server))
      (drop false true [] lines) in
  (* cluster 32: authorized-fs lazy chunk.  The picker/IDB/
     flush/restore/revoke segments (~16KB, the fs glue floor
     after cluster 31) leave the main glue: they are emitted
     as a sibling sa-authfs.mjs chunk exporting
     installAuthFs(env), dynamically imported on first
     fsAuthorize*/fsFlush*/fsRestore*/fsRevoke*/fsClear*
     call (options.authFsModuleUrl overrides the default
     ./sa-authfs.mjs beside the glue; load failure is loud
     and retryable, never a silent simulated fallback).
     The memory overlay state and synchronous faces stay in
     the main glue, so simulated FS / fetch faces and
     already-authorized sync reads/writes never wait on the
     chunk.  Returns (main glue, chunk option). *)
  let auth_seg_names =
    ["idbOpen"; "idbPut"; "idbGetAll"; "idbDelete";
     "authPerm"; "authCaps"; "authExclude"; "foldPathKey";
     "bytesEqual";
     "authPreload"; "authPersist"; "fsAuthorizeFile";
     "fsAuthorizeDirectory"; "opfsPaths"; "opfsLoaded";
     "fsFlushAuthorized";
     "fsRestoreAuthorized"; "fsRevokeAuthorized";
     "fsClearAuthorized"; "fsOpfsLoad"; "fsOpfsFlush";
     "fsStorageEstimate"; "fsInstallAutoFlush";
     "authExternalScan"; "fsCheckExternal";
     "fsReloadExternal"; "fsInstallCrossTab";
     "fsImportFiles"; "exportMime"; "fsExportFile";
     "downloadBlob"; "fsDownloadFile"; "dropSeenEvents";
     "fsInstallDropImport"; "zipKit";
     "fsExportZip"; "fsDownloadZip"; "fsImportZip"] in
  let lines, auth_chunk =
    if not need_auth then (lines, None)
    else begin
      (* cluster 33 (lion): the in-flight promise is stored
         before any user code runs (opts getter / import /
         install), so concurrent first calls share exactly
         one import+install; ANY failure (import or install)
         clears the slot identity-guarded before rejecting,
         so a later call truly retries instead of replaying
         a cached rejection.  Success stays cached.
         Cluster 34 (muse 98592): an opts getter throw is
         just another retryable failure (probe), and a
         partially-side-effecting install (some ctx faces
         overwritten, then throw) has its face writes
         rolled back to the stub wrappers, so no
         half-installed face is callable and the retry
         re-runs install idempotently from a clean slate. *)
      let stub =
        ["  let authFsPromise = null;";
         "  const loadAuthFs = () => {";
         "    if (authFsPromise) return authFsPromise;";
         "    let resolve, reject;";
         "    const p = new Promise((res, rej) => {";
         "      resolve = res; reject = rej; });";
         "    authFsPromise = p;";
         "    (async () => {";
         "      const url = opts.authFsModuleUrl";
         "        || new URL(\"./sa-authfs.mjs\", import.meta.url);";
         "      let mod;";
         "      try { mod = await import(url); }";
         "      catch (e) {";
         "        throw new Error(\"sa-wasm: authorized-fs chunk \" +";
         "          \"failed to load from \" + url + \": \" +";
         "          (e && e.message ? e.message : e) +";
         "          \" (deploy sa-authfs.mjs beside the glue or \" +";
         "          \"set options.authFsModuleUrl)\");";
         "      }";
         "      const faces = [\"fsAuthorizeFile\",";
         "        \"fsAuthorizeDirectory\", \"fsFlushAuthorized\",";
         "        \"fsRestoreAuthorized\", \"fsRevokeAuthorized\",";
         "        \"fsClearAuthorized\", \"fsOpfsLoad\",";
         "        \"fsOpfsFlush\", \"fsStorageEstimate\",";
         "        \"fsInstallAutoFlush\", \"fsCheckExternal\",";
         "        \"fsReloadExternal\", \"fsInstallCrossTab\",";
         "        \"fsImportFiles\", \"fsExportFile\",";
         "        \"fsDownloadFile\", \"fsInstallDropImport\",";
         "        \"fsExportZip\", \"fsDownloadZip\",";
         "        \"fsImportZip\"];";
         "      const prev = {};";
         "      for (const n of faces) prev[n] = ctx[n];";
         "      try {";
         "        return mod.installAuthFs({ opts, ctx, webMode,";
         "          normPath, authOverlay, authHandles, authBase,";
         "          authBaseDirs, authResurrected, authEmptyAdopted,";
         "          authRoots, underAuthRoot, storage, fsPrefix,";
         "          vfsSet, vfsGet, vfsGetRaw, vfsSetRaw, vfsSetLink,\n"
         ^ "          linkTargetPath, isAuthPath, validMtime, validMode,\n"
         ^ "          emitFsWatch });";
         "      } catch (e) {";
         "        for (const n of faces)";
         "          if (ctx[n] !== prev[n]) ctx[n] = prev[n];";
         "        throw e;";
         "      }";
         "    })().then(resolve, (e) => {";
         "      if (authFsPromise === p) authFsPromise = null;";
         "      reject(e);";
         "    });";
         "    return p;";
         "  };"]
        @ List.map (fun n ->
            "  ctx." ^ n ^ " = async (...a) =>\n"
            ^ "    (await loadAuthFs())." ^ n ^ "(...a);")
            ["fsAuthorizeFile"; "fsAuthorizeDirectory";
             "fsFlushAuthorized"; "fsRestoreAuthorized";
             "fsRevokeAuthorized"; "fsClearAuthorized";
             "fsOpfsLoad"; "fsOpfsFlush";
             "fsStorageEstimate"; "fsInstallAutoFlush";
             "fsCheckExternal"; "fsReloadExternal";
             "fsInstallCrossTab"; "fsImportFiles";
             "fsExportFile"; "fsDownloadFile";
             "fsInstallDropImport"; "fsExportZip";
             "fsDownloadZip"; "fsImportZip"] in
      let chunk_lines = ref [] in
      let stub_done = ref false in
      let rec extract in_host cur_auth acc = function
        | [] -> List.rev acc
        | line :: rest ->
            if starts "function saDefaultHost" line
            then extract true false (line :: acc) rest
            else if in_host && line = "  return {"
            then extract false false (line :: acc) rest
            else if in_host then
              (match seg_name line with
               | Some name ->
                   let is_auth = List.mem name auth_seg_names in
                   let acc =
                     if name = "authDirHandle" then acc
                     else if is_auth then begin
                       chunk_lines := line :: !chunk_lines;
                       if !stub_done then acc
                       else begin
                         stub_done := true;
                         List.rev_append stub acc
                       end
                     end else line :: acc in
                   extract true is_auth acc rest
               | None ->
                   if cur_auth then begin
                     chunk_lines := line :: !chunk_lines;
                     extract true true acc rest
                   end else extract true false (line :: acc) rest)
            else extract false false (line :: acc) rest in
      let lines = extract false false [] lines in
      if not !stub_done then
        failwith "sa-wasm: authorized-fs segments not found";
      let chunk =
        "// Generated by sa build-wasm: authorized-fs lazy\n"
        ^ "// chunk (cluster 32).  Dynamically imported by the\n"
        ^ "// main glue on first authorized-fs call; deploy\n"
        ^ "// beside the glue as sa-authfs.mjs or point\n"
        ^ "// options.authFsModuleUrl at it.\n"
        ^ "export function installAuthFs(env) {\n"
        ^ "  const { opts, ctx, webMode, normPath, authOverlay,\n"
        ^ "    authHandles, authBase, authBaseDirs, authRoots,\n"
        ^ "    authResurrected, authEmptyAdopted,\n"
        ^ "    underAuthRoot,\n"
        ^ "    storage, fsPrefix, vfsSet, vfsGet, vfsGetRaw,\n"
        ^ "    vfsSetRaw, vfsSetLink, linkTargetPath, isAuthPath,\n"
        ^ "    validMtime, validMode, emitFsWatch } = env;\n"
        ^ "  let authDirHandle = null;\n"
        ^ String.concat "\n" (List.rev !chunk_lines)
        ^ "\n  return ctx;\n}\n" in
      (lines, Some chunk)
    end in
  (* second pass: rebuild, dropping unused segments *)
  let out = Buffer.create (String.length glue) in
  let emit line = Buffer.add_string out line; Buffer.add_char out '\n' in
  let seen_entries = ref false in
  let rec go mode = function
    | [] -> ()
    | line :: rest ->
        (match mode with
         | `Normal ->
             if starts "export const defaultHostExterns" line then begin
               emit ("export const defaultHostExterns = ["
                     ^ String.concat ","
                         (List.map (Printf.sprintf "%S")
                            (List.rev kept))
                     ^ "];");
               go `Skip_list rest
             end else if starts "function saSha256" line
                         && not need_sha then
               go `Skip_sha rest
             else if starts "function saDefaultHost" line
                     && kept = [] then
               go `Skip_host rest
             else if line = "  return {" && not !seen_entries
                     && kept <> [] then begin
               seen_entries := true;
               emit line; go (`Entries (0, [], false, false)) rest
             end else if starts "    defaults = saDefaultHost" line
                         && kept = [] then begin
               emit "    defaults = {};"; go `Normal rest
             end else begin emit line; go `Normal rest end
         | `Skip_list ->
             if line = "  \"sa_http_client_free\",\"sa_http_fetch_bytes\"];"
                || (String.length line > 0
                    && line.[String.length line - 1] = ';'
                    && starts "  \"" line)
             then go `Normal rest else go `Skip_list rest
         | `Skip_sha ->
             if line = "}" then go `Normal rest
             else go `Skip_sha rest
         | `Skip_host ->
             if line = "}" then go `Normal rest
             else go `Skip_host rest
         | `Entries (depth, pending, keep, in_entry) ->
             let ends_comma =
               String.length line > 0
               && line.[String.length line - 1] = ',' in
             if depth = 0 && not in_entry && line = "  };" then begin
               emit line; go `Normal rest
             end else if depth = 0 && not in_entry then
               (match entry_name line with
                | Some name ->
                    let keep = has name in
                    let pending = if keep then pending else [] in
                    let d = depth_delta line in
                    if d = 0 && ends_comma then begin
                      if keep then begin
                        List.iter emit (List.rev pending);
                        emit line
                      end;
                      go (`Entries (0, [], false, false)) rest
                    end else
                      go (`Entries (d, line :: pending, keep, true))
                        rest
                | None ->
                    (* comment or blank: attach to next entry *)
                    go (`Entries (0, line :: pending, false, false))
                      rest)
             else
               let d = depth + depth_delta line in
               if d = 0 && ends_comma then begin
                 if keep then
                   List.iter emit (List.rev (line :: pending));
                 go (`Entries (0, [], false, false)) rest
               end else
                 go (`Entries (d, line :: pending, keep, true))
                   rest) in
  go `Normal lines;
  (Buffer.contents out, auth_chunk)

let emit_glue_files_stage_exn (stage : int) (try_table_form : bool)
    (m0 : module_) : string * string option =
  let m = (prepare stage m0).pmodule in
  let defined = defined_of m in
  let externs = collect_externs m defined in
  begin
    let required =
      List.fold_left (fun a sg -> a lor extern_cap_mask sg) 0 externs in
    let q s = Printf.sprintf "%S" s in
    let cap_arr mask =
      "[" ^ String.concat "," (List.map q (cap_names_list mask)) ^ "]" in
    let entries =
      List.map (fun sg ->
          Printf.sprintf "{name:%s,module:%s,capability:%s,result:%s}"
            (q sg.fname) (q (cap_module_name (extern_cap_mask sg)))
            (cap_arr (extern_cap_mask sg))
            (q (if sg.return_fallible then "fallible"
                else match wty_of_prim sg.return_ty with
                  | Some I32 -> "i32" | Some I64 -> "i64"
                  | Some F64 -> "f64" | None -> "void"))) externs
    in
    let targets =
      List.mapi (fun i sg -> Printf.sprintf "%s:%d" (q sg.fname) i)
        (externs @ defined) in
    glue_filter_default_host
      (List.map (fun sg -> sg.fname) externs)
      (Printf.sprintf
      {|// Generated by sa build-wasm: extern capability glue.
export const requiredCapabilities = %s;
export const externImports = [%s];
export const closureTargets = {%s};
export function tagInt(v) { return BigInt(v) * 2n + 1n; }
export function untagInt(v) { return (BigInt(v) - 1n) / 2n; }
// Default host (cluster 14/15/25): fills externs the caller
// did not supply, after the grant check.  fd/sa_fd/sa_fs:
// Node fs, or localStorage virtual FS in browser/{webHost:true}
// (prefix-isolated, quota loud).  Http sync: curl or seeded
// prefetch, else error 2; async/api.httpSendAsync: fetch;
// websocket/SSE: async handle tables.  See docs/WASM.md.
export const defaultHostExterns = [
  "npm_totalmem","npm_parallelism","npm_isabs","npm_ns_isabs",
  "npm_iseq","npm_ns_iseq","ee_new","ee_on","ee_emit",
  "ee_max_listeners","os_user_info","ui_username","hash_new",
  "hash_update","hash_digest","buf_length","sa_js_make_callback",
  "sa_js_callback_poll","sa_js_value_release","fd_open","fd_read",
  "fd_write","fd_close","sa_fd_read","sa_fd_write","sa_fd_close",
  "mmap","munmap",
  "sa_fs_file_open","sa_fs_file_create","sa_fs_file_close",
  "sa_fs_file_read","sa_fs_file_read_exact","sa_fs_file_write",
  "sa_fs_file_write_all","sa_fs_file_flush","sa_fs_file_sync",
  "sa_fs_file_sync_data","sa_fs_file_truncate","sa_fs_file_seek",
  "sa_fs_read_file","sa_fs_read_to_string","sa_fs_write_file",
  "sa_fs_read_file_base64","sa_fs_write_file_base64",
  "sa_fs_read_buffer_data","sa_fs_read_buffer_len",
  "sa_fs_read_buffer_free","sa_fs_read_dir_json",
  "sa_fs_dir_buffer_data","sa_fs_dir_buffer_len",
  "sa_fs_dir_buffer_free","sa_fs_remove_file","sa_fs_rename",
  "sa_fs_make_dir","sa_fs_create_dir","sa_fs_mkdir_p",
  "sa_fs_remove_dir","sa_fs_remove_dir_all","sa_fs_remove_path",
  "sa_fs_copy_file","sa_fs_metadata","sa_fs_metadata_json",
  "sa_fs_metadata_len","sa_fs_metadata_is_file",
  "sa_fs_metadata_is_directory","sa_fs_metadata_free",
  "sa_http_client_new","sa_http_client_new_v2",
  "sa_http_client_req_new","sa_http_client_req_new_v2",
  "sa_http_client_req_add_header","sa_http_client_req_add_header_v2",
  "sa_http_client_req_set_body","sa_http_client_req_set_body_v2",
  "sa_http_client_req_set_timeout_v2",
  "sa_http_client_req_set_max_response_bytes_v2",
  "sa_http_client_req_send","sa_http_client_req_send_v2",
  "sa_http_client_req_send_async","sa_http_client_req_send_async_v2",
  "sa_http_client_async_poll","sa_http_client_async_poll_v2",
  "sa_http_client_async_take_response",
  "sa_http_client_async_take_response_v2",
  "sa_http_client_async_cancel_v2","sa_http_client_async_free",
  "sa_http_client_async_free_v2","sa_http_client_resp_status",
  "sa_http_client_resp_body_reader","sa_http_client_resp_read_chunk",
  "sa_http_client_resp_body_len","sa_http_client_resp_free",
  "sa_http_client_body_reader_free","sa_http_client_req_free",
  "sa_http_client_free",
  "sa_http_client_websocket_connect",
  "sa_http_client_websocket_connect_v2","sa_http_websocket_read",
  "sa_http_websocket_read_v2","sa_http_websocket_write",
  "sa_http_websocket_write_v2","sa_http_websocket_poll_v2",
  "sa_http_websocket_close_v2","sa_http_websocket_free",
  "sa_http_websocket_free_v2","sa_http_client_sse_post",
  "sa_http_client_sse_read","sa_http_client_sse_poll",
  "sa_http_client_sse_status","sa_http_client_sse_free",
  "sa_http_fetch_bytes",
  "sa_io_stdin","sa_io_stdout","sa_io_stderr","sa_io_write",
  "sa_io_write_all","sa_io_read","sys_exit","sa_sys_exit",
  "exit","abort","getpid","sys_argc","sys_argv",
  "sa_env_argc","sa_env_args_json","sa_env_get","sa_env_has",
  "sa_env_set_var","sa_env_remove_var","sa_env_buffer_len",
  "sa_env_buffer_data","sa_env_buffer_free",
  "sa_modstate_get_u64","sa_modstate_set_u64",
  "sa_modstate_slot","memset","memmove","memcpy","memcmp",
  "strlen","mprotect","time","sa_time_unix_s",
  "sa_time_unix_ms","sa_time_unix_ns","sa_time_instant_ns",
  "sa_time_cpu_ns","signal"];
function saSha256(bytes) {
  const K = [0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,
    0x59f111f1,0x923f82a4,0xab1c5ed5,0xd807aa98,0x12835b01,0x243185be,
    0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,0xe49b69c1,
    0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,
    0x76f988da,0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,
    0xd5a79147,0x06ca6351,0x14292967,0x27b70a85,0x2e1b2138,0x4d2c6dfc,
    0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,0xa2bfe8a1,
    0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,
    0x106aa070,0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,
    0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,0x748f82ee,0x78a5636f,0x84c87814,
    0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2];
  let h = [0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,0x510e527f,
    0x9b05688c,0x1f83d9ab,0x5be0cd19];
  const bitLen = bytes.length * 8;
  const total = (((bytes.length + 9 + 63) >> 6) << 6);
  const msg = new Uint8Array(total);
  msg.set(bytes); msg[bytes.length] = 0x80;
  const dv = new DataView(msg.buffer);
  dv.setUint32(total - 4, bitLen >>> 0);
  dv.setUint32(total - 8, Math.floor(bitLen / 4294967296));
  const rr = (x, n) => (x >>> n) | (x << (32 - n));
  const w = new Uint32Array(64);
  for (let off = 0; off < total; off += 64) {
    for (let i = 0; i < 16; i++) w[i] = dv.getUint32(off + 4 * i);
    for (let i = 16; i < 64; i++) {
      const s0 = rr(w[i-15],7) ^ rr(w[i-15],18) ^ (w[i-15] >>> 3);
      const s1 = rr(w[i-2],17) ^ rr(w[i-2],19) ^ (w[i-2] >>> 10);
      w[i] = (w[i-16] + s0 + w[i-7] + s1) | 0;
    }
    let [a,b,c,d,e,f,g,hh] = h;
    for (let i = 0; i < 64; i++) {
      const S1 = rr(e,6) ^ rr(e,11) ^ rr(e,25);
      const ch = (e & f) ^ (~e & g);
      const t1 = (hh + S1 + ch + K[i] + w[i]) | 0;
      const S0 = rr(a,2) ^ rr(a,13) ^ rr(a,22);
      const maj = (a & b) ^ (a & c) ^ (b & c);
      const t2 = (S0 + maj) | 0;
      hh = g; g = f; f = e; e = (d + t1) | 0;
      d = c; c = b; b = a; a = (t1 + t2) | 0;
    }
    h = [(h[0]+a)|0,(h[1]+b)|0,(h[2]+c)|0,(h[3]+d)|0,
         (h[4]+e)|0,(h[5]+f)|0,(h[6]+g)|0,(h[7]+hh)|0];
  }
  const out = new Uint8Array(32);
  const odv = new DataView(out.buffer);
  h.forEach((v, i) => odv.setUint32(4 * i, v >>> 0));
  return out;
}
function saDefaultHost(ctx) {
  const opts = ctx.options || {};
  const node = ctx.node || {};
  const handles = new Map();
  let nextHandle = 1;
  const cbQueue = [];
  const fds = new Map();
  let nextFd = 3;
  const httpClients = new Set();
  const httpReqs = new Map();
  const httpResps = new Map();
  const httpReaders = new Map();
  const httpOps = new Map();
  const sigHandlers = new Map();
  const dlLibs = new Map();
  const dlSyms = new Map();
  const sqliteStmts = new Map();
  const httpServers = new Map();
  const httpServerReqs = new Map();
  const httpServerResps = new Map();
  const serverQueue = (opts.httpServerRequests || []).slice();
  ctx.httpServerResponses = [];
  const mem = () => new Uint8Array(ctx.instance.exports.memory.buffer);
  const readBytes = (ptr, len) =>
    mem().slice(Number(ptr), Number(ptr) + Number(len));
  const readStr = (ptr, len) =>
    new TextDecoder("utf-8").decode(readBytes(ptr, len));
  const readCStr = (ptr) => {
    const m = mem(); let end = Number(ptr);
    while (end < m.length && m[end] !== 0) end++;
    return new TextDecoder("utf-8").decode(m.slice(Number(ptr), end));
  };
  const writeBytes = (ptr, buf) => { mem().set(buf, Number(ptr)); };
  const writeU64 = (ptr, v) => {
    new DataView(ctx.instance.exports.memory.buffer)
      .setBigUint64(Number(ptr), BigInt(v), true);
  };
  const newHandle = (v) => { const h = nextHandle++; handles.set(h, v); return BigInt(h); };
  // Bump-allocate bytes in linear memory (same heap pointer the
  // module uses; grow failure throws, never wraps).
  const allocBytes = (bytes) => {
    const heap = ctx.instance.exports.sa_heap_ptr;
    const ptr = heap.value;
    const end = ptr + bytes.length;
    const have = ctx.instance.exports.memory.buffer.byteLength;
    if (end > have) {
      const pages = Math.ceil((end - have) / 65536);
      let grown;
      try { grown = ctx.instance.exports.memory.grow(pages); }
      catch (e) { grown = -1; }
      if (grown === -1)
        throw new Error("sa-wasm: memory grow failed in default host");
    }
    heap.value = (end + 7) & ~7;
    mem().set(bytes, ptr);
    return ptr;
  };
  const writeStrOut = (outPtr, outLen, str) => {
    const bytes = new TextEncoder().encode(str);
    const ptr = allocBytes(bytes);
    writeU64(outPtr, ptr);
    writeU64(outLen, bytes.length);
    return 0;
  };
  const getHandle = (h, kind) => {
    const v = handles.get(Number(h));
    if (!v || (kind && v.kind !== kind))
      throw new Error("sa-wasm: bad JS handle: " + h);
    return v;
  };
  const username = () => opts.username
    || (node.os && node.os.userInfo().username)
    || (typeof process !== "undefined" && process.env
        && (process.env.USER || process.env.USERNAME)) || "user";
  // OCaml-runtime host surface (cluster 27, komodo 98133):
  // the default host fills the extern set an OCaml-frontend
  // SA program imports (io/env/argv/exit/modstate/mem/time/
  // mprotect), mirroring interp semantics.  Options:
  // {env:{K:V}} (default process.env), {argv:[...]}
  // (default [prog, ...args]), {stdin:string|Uint8Array},
  // {onStdout(text,fd)}.  sys_exit records ctx.exitCode and
  // throws (JS cannot unwind the wasm stack otherwise);
  // api.exitCode() reads it back.  mprotect is a disclosed
  // no-op 0 (wasm linear memory is always RW; PROT_NONE
  // reserves are not enforced -- the frontend wasm profile
  // must shrink GC reservations, host cannot fake them).
  const allocZero = (n) => {
    const heap = ctx.instance.exports.sa_heap_ptr;
    const ptr = heap.value;
    const end = ptr + n;
    if (!(n >= 0) || end > 1073741824) return 0;
    const have = ctx.instance.exports.memory.buffer.byteLength;
    if (end > have) {
      const pages = Math.ceil((end - have) / 65536);
      let grown;
      try { grown = ctx.instance.exports.memory.grow(pages); }
      catch (e) { grown = -1; }
      if (grown === -1) return 0;
    }
    heap.value = (end + 7) & ~7;
    mem().fill(0, ptr, end);
    return ptr;
  };
  const stdoutWrite = (bytes, fd) => {
    const text = new TextDecoder("utf-8").decode(bytes);
    if (opts.onStdout) { opts.onStdout(text, fd); return; }
    if (typeof process !== "undefined" && process.stdout
        && fd === 1) { process.stdout.write(text); return; }
    if (typeof process !== "undefined" && process.stderr
        && fd === 2) { process.stderr.write(text); return; }
    if (typeof console !== "undefined") console.log(text);
  };
  const envMap = () => opts.env
    || (typeof process !== "undefined" ? process.env : {})
    || {};
  const argvList = () => opts.argv
    || (typeof process !== "undefined" && process.argv
        ? [process.argv[1] || "sa-wasm",
           ...process.argv.slice(2)]
        : ["sa-wasm"]);
  const argvPtrs = new Map();
  const modstate = new Map();
  let stdinBytes = null;
  let stdinPos = 0;
  const exitWith = (code) => {
    ctx.exitCode = Number(code) | 0;
    const e = new Error("sa-wasm: sys_exit(" + ctx.exitCode + ")");
    e.exitCode = ctx.exitCode;
    throw e;
  };
  // env descriptor (interp shape): [len u64][pad][bytes],
  // data at ptr+16, bump-allocated (free is a no-op).
  const descriptorAlloc = (bytes) => {
    const buf = new Uint8Array(16 + bytes.length);
    new DataView(buf.buffer).setBigUint64(0,
      BigInt(bytes.length), true);
    buf.set(bytes, 16);
    return allocBytes(buf);
  };
  // web-fs (cluster 25): localStorage virtual FS.  Synchronous
  // storage aligns with the synchronous extern faces; Node fs
  // is used instead whenever node:fs was imported (not web
  // mode).  Keys are prefix-isolated per fsRoot, values are
  // "f:"+base64 (file, cluster 25) or, when an mtime is
  // known (cluster 52), "f:"+mtimeMs+":"+base64; "d:"
  // (dir).  When a unix mode is known (cluster 53) the
  // value is "f2:"+mtimeMsOrEmpty+":"+modeOctal+":"
  // +base64 (dir: "d2:"+modeOctal) -- a distinct prefix
  // so old values never misparse.  Old values parse
  // with lastModified/mode null.
  // Quota overflow returns
  // error 6 with hostError() set and the old value untouched
  // (setItem is atomic); nothing is silently truncated.
  const storage = ctx.storage || null;
  const webMode = () => !node.fs;
  const fsPrefix = opts.fsPrefix
    || ("sa-fs:" + (opts.fsRoot || "default") + "|");
  const b64enc = (bytes) => {
    let s = "";
    for (let i = 0; i < bytes.length; i += 32768)
      s += String.fromCharCode.apply(null,
        bytes.subarray(i, i + 32768));
    return btoa(s);
  };
  const b64dec = (s) => {
    const bin = atob(s);
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
    return out;
  };
  const validMtime = (v) =>
    (typeof v === "number" && Number.isFinite(v)
      && v >= 0) ? Math.floor(v) : null;
  // Unix permission bits (cluster 53): 0..0o7777
  // (rwx + setuid/setgid/sticky).  Anything else is
  // not a mode -- ignored on import, loud in fsChmod.
  const validMode = (v) =>
    (Number.isInteger(v) && v >= 0 && v <= 0o7777)
      ? v : null;
  const parseStored = (v) => {
    if (v.startsWith("d2:"))
      return { dir: true, bytes: new Uint8Array(0),
        lastModified: null,
        mode: validMode(parseInt(v.slice(3), 8)) };
    if (v.startsWith("d:"))
      return { dir: true, bytes: new Uint8Array(0),
        lastModified: null, mode: null };
    if (v.startsWith("f2:")) {
      const rest = v.slice(3);
      const c1 = rest.indexOf(":");
      const c2 = c1 < 0 ? -1 : rest.indexOf(":", c1 + 1);
      if (c2 < 0) return null;
      const mt = rest.slice(0, c1);
      return { dir: false,
        bytes: b64dec(rest.slice(c2 + 1)),
        lastModified: /^\d+$/.test(mt) ? Number(mt)
          : null,
        mode: validMode(
          parseInt(rest.slice(c1 + 1, c2), 8)) };
    }
    if (v.startsWith("l2:") || v.startsWith("l:")) {
      // Cluster 55: symlink, simulated layer only.
      // "l:"+b64(target); "l2:"+mtimeOrEmpty+":"
      // +modeOctal+":"+b64(target).
      let mt = null, md = null, body = v.slice(2);
      if (v.startsWith("l2:")) {
        const rest = v.slice(3);
        const c1 = rest.indexOf(":");
        const c2 = c1 < 0 ? -1
          : rest.indexOf(":", c1 + 1);
        if (c2 < 0) return null;
        const mts = rest.slice(0, c1);
        mt = /^\d+$/.test(mts) ? Number(mts) : null;
        md = validMode(parseInt(
          rest.slice(c1 + 1, c2), 8));
        body = rest.slice(c2 + 1);
      }
      const bytes = b64dec(body);
      return { dir: false, symlink: true,
        target: new TextDecoder().decode(bytes),
        bytes, lastModified: mt, mode: md };
    }
    if (!v.startsWith("f:")) return null;
    const rest = v.slice(2);
    const colon = rest.indexOf(":");
    if (colon > 0 && /^\d+$/.test(rest.slice(0, colon)))
      return { dir: false,
        bytes: b64dec(rest.slice(colon + 1)),
        lastModified: Number(rest.slice(0, colon)),
        mode: null };
    return { dir: false, bytes: b64dec(rest),
      lastModified: null, mode: null };
  };
  // Lexical normalization confined to the virtual root: ".."
  // above the root is an escape (null), "" is the root dir.
  const normPath = (p) => {
    const parts = [];
    for (const seg of String(p).split("/")) {
      if (seg === "" || seg === ".") continue;
      if (seg === "..") {
        if (!parts.length) return null;
        parts.pop();
      } else parts.push(seg);
    }
    return parts.join("/");
  };
  // Authorized overlay (cluster 27, komodo 98163/lion
  // 98172): user-authorized real-file content is memory-only.
  // It lives in this overlay Map, never in localStorage
  // (which holds only simulated/test data); handles persist
  // in IndexedDB, content does not.  Writes to an authorized
  // path (handled file, overlay entry, or under an
  // authorized directory root) route to the overlay and
  // purge any stale localStorage residue at that path.
  // authBase is the preload snapshot {size,lastModified,
  // bytes} for dirty + external-conflict detection.
  const authOverlay = new Map();
  const authHandles = new Map();
  const authBase = new Map();
  // Directories known to exist on the authorized/OPFS
  // side at preload (cluster 38): overlay dirs not in
  // this set are local creations to propagate on flush;
  // tombstoned dirs in this set are pending deletes.
  const authBaseDirs = new Set();
  // Tombstone resurrections (cluster 40): a preloaded
  // file/dir deleted locally (tombstone) then recreated
  // before flush.  The pending delete is cancelled by
  // the recreation; the marker makes that visible in
  // dirty() and the flush result instead of silent.
  const authResurrected = new Set();
  // Empty-adoption markers (cluster 42): a created file
  // flushed with pre-write size 0 may have adopted an
  // external empty file from the final TOCTOU instant.
  // The marker survives a later abort in the same flush
  // and is reported by dirty() and by the next
  // SUCCESSFUL flush (flushed.emptyAdoptionPossible),
  // then cleared -- a retry that only sees skippedClean
  // must not lose the attribution warning.
  const authEmptyAdopted = new Set();
  const authRoots = [];
  let authDirHandle = null;
  const underAuthRoot = (norm) => authRoots.some((r) =>
    r.prefix === "" || norm === r.prefix
    || norm.startsWith(r.prefix + "/"));
  const isAuthPath = (norm) => authOverlay.has(norm)
    || authHandles.has(norm) || underAuthRoot(norm);
  // Watch (cluster 54): in-page change events for the
  // web FS faces, closing the watch residual for the
  // simulated + overlay layers.  Every vfsSet/vfsRemove
  // (program writes via fd/sa_fs faces, import, chmod,
  // rename as set+remove, delete) emits synchronously
  // AFTER the write lands; a failed write (quota)
  // emits nothing.  Authorized/OPFS preload, external
  // reload and revoke emit from the lazy chunk with
  // source preload/external/revoke; flush itself does
  // not change overlay content, so it emits nothing.
  // Cross-tab simulated changes arrive via the storage
  // event (source storage; it never fires in the
  // originating tab, so no double delivery).  There is
  // no File System Access watch: real external edits
  // still surface through fsCheckExternal /
  // fsInstallCrossTab onExternal, not here.  A throwing
  // callback is isolated and counted on the handle
  // (errors), never breaking the write or other
  // watchers.
  const fsWatchers = new Set();
  let fsWatchHint = null;
  let fsWatchMute = 0;
  // Cluster 55 (lion 99556): (1) rename emits ONE
  // {type:"rename",path,oldPath} after both sides land
  // -- no transient both-visible window for callbacks;
  // (2) the path filter folds NFC+lowercase like the
  // import duplicate key, so watching "Proj" (or an
  // NFD spelling, or a path that does not exist yet)
  // sees creates under any folded spelling, while
  // ev.path keeps the stored spelling; (3) opt-in
  // {coalesceMs} merges bursts per path (latest state
  // wins; create+delete cancels, delete+create reads
  // modify, create+modify/chmod stays create) and
  // delivers on a timer or handle.flush(); default 0
  // keeps the synchronous contract.  errors is
  // cumulative per subscription, never shared.
  const foldWatch = (p) =>
    p.normalize("NFC").toLowerCase();
  const fsWatchMatch = (w, path) => {
    if (w.path === "") return true;
    const f = foldWatch(path);
    return f === w.fold
      || (w.recursive
          && f.startsWith(w.fold + "/"));
  };
  const fsWatchFire = (w, ev) => {
    try { w.cb(ev); }
    catch (e) { w.errors++; }
  };
  const fsWatchFlush = (w) => {
    if (w.timer !== null) {
      clearTimeout(w.timer); w.timer = null;
    }
    const pending = [...w.pending.values()];
    w.pending.clear();
    for (const ev of pending) fsWatchFire(w, ev);
    return pending.length;
  };
  const fsWatchDeliver = (w, ev) => {
    if (!fsWatchMatch(w, ev.path)
        && !(ev.oldPath
             && fsWatchMatch(w, ev.oldPath)))
      return;
    if (!w.coalesceMs) { fsWatchFire(w, ev); return; }
    const key = foldWatch(ev.path);
    const prev = w.pending.get(key);
    if (prev) {
      w.coalesced++;
      if (prev.type === "create"
          && ev.type === "delete") {
        w.pending.delete(key);
        return;
      }
      const type = prev.type === "create"
          && ev.type !== "delete" ? "create"
        : prev.type === "delete"
          && ev.type === "create" ? "modify"
        : ev.type;
      w.pending.set(key, { ...ev, type,
        oldPath: ev.oldPath ?? prev.oldPath });
    } else w.pending.set(key, ev);
    if (w.timer === null) {
      w.timer = setTimeout(
        () => fsWatchFlush(w), w.coalesceMs);
      if (w.timer && w.timer.unref) w.timer.unref();
    }
  };
  const emitFsWatch = (type, path, got, source,
      oldPath) => {
    if (!fsWatchers.size || fsWatchMute) return;
    const ev = { type, path,
      dir: !!(got && got.dir),
      symlink: !!(got && got.symlink),
      size: got && !got.dir && got.bytes
        ? got.bytes.length : 0,
      lastModified: got ? (got.lastModified ?? null)
        : null,
      mode: got ? (got.mode ?? null) : null,
      source: source || "local" };
    if (oldPath) ev.oldPath = oldPath;
    for (const w of [...fsWatchers])
      fsWatchDeliver(w, ev);
  };
  ctx.fsWatch = (cb, options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsWatch() needs web mode "
        + "(browser localStorage or {webHost:true})");
    if (typeof cb !== "function")
      throw new Error("sa-wasm: fsWatch() needs a "
        + "callback function");
    const coalesceMs = options.coalesceMs ?? 0;
    if (!(Number.isInteger(coalesceMs)
        && coalesceMs >= 0))
      throw new Error("sa-wasm: fsWatch coalesceMs "
        + "must be a non-negative integer, got "
        + coalesceMs);
    const norm0 = normPath(options.path ?? "");
    if (norm0 === null)
      throw new Error("sa-wasm: fsWatch path escapes "
        + "root: " + options.path);
    const w = { cb, path: norm0.normalize("NFC"),
      fold: foldWatch(norm0),
      recursive: options.recursive !== false,
      coalesceMs, pending: new Map(), timer: null,
      coalesced: 0, errors: 0, off: null };
    fsWatchers.add(w);
    const target = options.eventTarget
      || (typeof globalThis !== "undefined"
          ? globalThis : null);
    if (options.storageEvents !== false && storage
        && target
        && typeof target.addEventListener === "function"
        && typeof target.removeEventListener
           === "function") {
      const onStorage = (e) => {
        if (!e || typeof e.key !== "string"
            || !e.key.startsWith(fsPrefix)) return;
        const path = e.key.slice(fsPrefix.length);
        if (!path || authOverlay.has(path)) return;
        const oldV = e.oldValue ?? null;
        const newV = e.newValue ?? null;
        if (oldV === newV) return;
        const got = newV !== null
          ? parseStored(String(newV))
          : oldV !== null
            ? parseStored(String(oldV)) : null;
        fsWatchDeliver(w, { type: oldV === null
            ? "create" : newV === null ? "delete"
            : "modify",
          path, dir: !!(got && got.dir),
          symlink: !!(got && got.symlink),
          size: got && !got.dir && got.bytes
            ? got.bytes.length : 0,
          lastModified: got
            ? (got.lastModified ?? null) : null,
          mode: got ? (got.mode ?? null) : null,
          source: "storage" });
      };
      target.addEventListener("storage", onStorage);
      w.off = () =>
        target.removeEventListener("storage", onStorage);
    }
    let live = true;
    return { path: w.path, recursive: w.recursive,
      coalesceMs,
      get errors() { return w.errors; },
      get coalesced() { return w.coalesced; },
      get pending() { return w.pending.size; },
      flush() { return live ? fsWatchFlush(w) : 0; },
      unsubscribe() {
        if (!live) return false;
        live = false;
        // Pending coalesced events are dropped, not
        // delivered after unsubscribe (flush() first
        // to drain).
        if (w.timer !== null) clearTimeout(w.timer);
        w.timer = null; w.pending.clear();
        fsWatchers.delete(w);
        if (w.off) w.off();
        return true;
      } };
  };
  const vfsGetDirect = (norm) => {
    if (norm === "") return { dir: true,
      bytes: new Uint8Array(0), lastModified: null,
      mode: null };
    const ov = authOverlay.get(norm);
    if (ov) return ov.deleted ? null
      : { dir: ov.dir, bytes: ov.bytes.slice(),
          lastModified: ov.lastModified ?? null,
          mode: ov.mode ?? null };
    if (!storage) return undefined;
    const v = storage.getItem(fsPrefix + norm);
    if (v === null || v === undefined) return null;
    return parseStored(v);
  };
  // Symlinks (cluster 55): simulated layer only --
  // File System Access / OPFS cannot create them, so
  // an authorized-root symlink is refused loudly
  // instead of flushing target bytes as a fake file.
  // Targets are relative and confined: resolution
  // joins the link's parent and must stay under the
  // root; a dangling or looping link reads as absent
  // through vfsGet (follow) but is visible raw
  // (fsLstat/fsReadlink, rename, delete act on the
  // link itself, POSIX-shaped).  Writes through a
  // link land on the target.
  const linkTargetPath = (norm, target) => {
    const parent = norm.includes("/")
      ? norm.slice(0, norm.lastIndexOf("/")) : "";
    return normPath((parent ? parent + "/" : "")
      + target);
  };
  // Intermediate components that are symlinks resolve
  // (link/file reads through); the final component
  // stays raw for lstat/readlink/rename/delete.
  const resolveParent = (norm, depth = 0) => {
    if (!norm || depth >= 40) return norm;
    const parts = norm.split("/");
    for (let i = 1; i < parts.length; i++) {
      const prefix = parts.slice(0, i).join("/");
      const got = vfsGetDirect(prefix);
      if (got && got.symlink) {
        const dest = linkTargetPath(prefix,
          got.target);
        if (!dest) return norm;
        return resolveParent(
          dest + "/" + parts.slice(i).join("/"),
          depth + 1);
      }
    }
    return norm;
  };
  const vfsGetRaw = (norm) =>
    vfsGetDirect(resolveParent(norm));
  const vfsGet = (norm, depth = 0) => {
    const got = vfsGetRaw(norm);
    if (!got || !got.symlink) return got;
    if (depth >= 40) return null;
    const dest = linkTargetPath(norm, got.target);
    if (!dest) return null;
    return vfsGet(dest, depth + 1);
  };
  const vfsSet = (norm, bytes, isDir, mtime, mode,
      depth = 0) => {
    const raw = vfsGetRaw(norm);
    if (raw && raw.symlink && !isDir) {
      if (depth >= 40) {
        ctx.lastError = "sa-wasm: symlink loop at "
          + norm;
        return 6;
      }
      const dest = linkTargetPath(norm, raw.target);
      if (!dest) {
        ctx.lastError = "sa-wasm: symlink target "
          + "escapes root at " + norm;
        return 6;
      }
      return vfsSet(dest, bytes, isDir, mtime, mode,
        depth + 1);
    }
    return vfsSetRaw(norm, bytes, isDir, mtime, mode);
  };
  const vfsSetLink = (normIn, target, mtime,
      mode) => {
    const norm = resolveParent(normIn);
    if (isAuthPath(norm)) {
      ctx.lastError = "sa-wasm: symlinks are "
        + "simulated-layer only (authorized/OPFS "
        + "roots cannot create them): " + norm;
      return 6;
    }
    if (!storage) return 4;
    const bytes = new TextEncoder().encode(target);
    const lastModified = mtime === undefined
      ? Date.now() : validMtime(mtime);
    const keepMode = validMode(mode) ?? 0o777;
    const prevEntry = vfsGetRaw(norm);
    const val = "l2:" + (lastModified ?? "") + ":"
      + keepMode.toString(8) + ":" + b64enc(bytes);
    try { storage.setItem(fsPrefix + norm, val); }
    catch (e) {
      ctx.lastError = "sa-wasm: web fs quota "
        + "exceeded writing symlink " + norm;
      return 6;
    }
    emitFsWatch(prevEntry ? "modify" : "create",
      norm, { dir: false, symlink: true, bytes,
        lastModified, mode: keepMode });
    return 0;
  };
  const vfsSetRaw = (normIn, bytes, isDir, mtime,
      mode) => {
    const norm = resolveParent(normIn);
    // Cluster 52: mtime undefined = a fresh write (now);
    // an explicit number preserves it (import); null
    // stores none.  Dirs carry none.
    // Cluster 53: mode undefined = keep the existing
    // entry's mode (fresh writes / rename do not strip
    // permissions); an explicit number sets it, null
    // clears it.
    const lastModified = isDir ? null
      : mtime === undefined ? Date.now()
      : validMtime(mtime);
    const prevEntry = vfsGetRaw(norm);
    const hint = fsWatchHint; fsWatchHint = null;
    const keepMode = mode === undefined
      ? ((prevEntry || {}).mode ?? null)
      : validMode(mode);
    if (isAuthPath(norm)) {
      const prev = authOverlay.get(norm);
      if (prev && prev.deleted
          && (authHandles.has(norm)
              || authBaseDirs.has(norm)))
        authResurrected.add(norm);
      authOverlay.set(norm,
        { dir: !!isDir, bytes: bytes.slice(),
          deleted: false, lastModified,
          mode: keepMode });
      if (storage) storage.removeItem(fsPrefix + norm);
      emitFsWatch(hint || (prevEntry ? "modify"
          : "create"), norm,
        { dir: !!isDir, bytes, lastModified,
          mode: keepMode });
      return 0;
    }
    if (!storage) {
      ctx.lastError = "sa-wasm: web fs unavailable (no " +
        "localStorage); supply options.localStorage or a host face";
      return 4;
    }
    const key = fsPrefix + norm;
    const val = isDir
      ? (keepMode === null ? "d:"
         : "d2:" + keepMode.toString(8))
      : keepMode !== null
        ? "f2:" + (lastModified ?? "") + ":"
          + keepMode.toString(8) + ":" + b64enc(bytes)
      : lastModified === null ? "f:" + b64enc(bytes)
      : "f:" + lastModified + ":" + b64enc(bytes);
    if (opts.fsQuotaBytes) {
      let total = key.length + val.length;
      for (let i = 0; i < storage.length; i++) {
        const k = storage.key(i);
        if (k && k !== key && k.startsWith(fsPrefix))
          total += k.length + String(storage.getItem(k) || "").length;
      }
      if (total > opts.fsQuotaBytes) {
        ctx.lastError = "sa-wasm: web fs quota exceeded (" + total +
          " > " + opts.fsQuotaBytes + " bytes) writing " + norm +
          "; file unchanged";
        return 6;
      }
    }
    try { storage.setItem(key, val); }
    catch (e) {
      ctx.lastError = "sa-wasm: web fs quota exceeded writing " +
        norm + ": " + (e && e.message ? e.message : String(e)) +
        "; file unchanged";
      return 6;
    }
    emitFsWatch(hint || (prevEntry ? "modify"
        : "create"), norm,
      { dir: !!isDir, bytes, lastModified,
        mode: keepMode });
    return 0;
  };
  const vfsList = () => {
    const out = [];
    if (storage) {
      for (let i = 0; i < storage.length; i++) {
        const k = storage.key(i);
        if (!k || !k.startsWith(fsPrefix)) continue;
        const path = k.slice(fsPrefix.length);
        if (authOverlay.has(path)) continue;
        const parsed = parseStored(
          String(storage.getItem(k) || ""));
        if (!parsed) continue;
        out.push({ path, dir: parsed.dir,
          symlink: !!parsed.symlink,
          target: parsed.symlink ? parsed.target
            : null,
          size: parsed.dir ? 0 : parsed.bytes.length,
          lastModified: parsed.lastModified,
          mode: parsed.mode ?? null });
      }
    }
    for (const [path, ov] of authOverlay) {
      if (ov.deleted) continue;
      out.push({ path, dir: ov.dir, symlink: false,
        target: null,
        size: ov.dir ? 0 : ov.bytes.length,
        lastModified: ov.lastModified ?? null,
        mode: ov.mode ?? null });
    }
    return out.sort((a, b) => a.path < b.path ? -1 : 1);
  };
  // Delete semantics (cluster 27): removing an authorized
  // path tombstones it in the overlay; flush reports it in
  // pendingDeletes and only really deletes on
  // {confirmDeletes:true}.  Simulated paths delete at once.
  const vfsRemove = (normIn) => {
    const norm = resolveParent(normIn);
    const prevEntry = vfsGetRaw(norm);
    authResurrected.delete(norm);
    // Cluster 43: deleting the adopted file locally
    // retires its emptyAdoptionPossible marker -- the
    // attribution warning is moot once the consumer
    // chose to remove the path (no stale attention).
    authEmptyAdopted.delete(norm);
    if (isAuthPath(norm)) {
      const cur = authOverlay.get(norm);
      authOverlay.set(norm, { dir: !!(cur && cur.dir),
        bytes: new Uint8Array(0), deleted: true });
    }
    if (storage) storage.removeItem(fsPrefix + norm);
    if (prevEntry)
      emitFsWatch("delete", norm, prevEntry);
  };
  if (webMode() && storage && opts.webFsFiles) {
    for (const [p, content] of Object.entries(opts.webFsFiles)) {
      const norm = normPath(p);
      if (norm && vfsGet(norm) === null) {
        // Cluster 53: seed values may be {bytes|text,
        // mode, lastModified} to plant an executable /
        // stamped file; plain string/bytes unchanged.
        const obj = content && typeof content === "object"
          && !(content instanceof Uint8Array)
          && !(content instanceof ArrayBuffer)
          && (content.bytes !== undefined
              || content.text !== undefined);
        const raw = obj
          ? (content.text !== undefined ? content.text
             : content.bytes) : content;
        const bytes = typeof raw === "string"
          ? new TextEncoder().encode(raw)
          : new Uint8Array(raw);
        vfsSet(norm, bytes, false,
          obj ? content.lastModified : undefined,
          obj ? content.mode : undefined);
      }
    }
  }
  ctx.webFsFiles = () => {
    if (!webMode())
      throw new Error("sa-wasm: webFsFiles() needs web mode " +
        "(browser localStorage or {webHost:true})");
    const out = {};
    // Simulated snapshot only: authorized overlay content is
    // memory-only and not exported here (cluster 27).
    for (const e of vfsList())
      if (!e.dir && !authOverlay.has(e.path))
        out[e.path] = vfsGet(e.path).bytes;
    return out;
  };
  // Overlay snapshot (cluster 42): copies of live
  // authorized/OPFS overlay file bytes, so a consumer
  // facing a local-folded-duplicate (or any delete
  // choice) can recover the side it is about to drop
  // BEFORE deleting it.  webFsFiles deliberately
  // excludes overlay content; this is the explicit
  // opt-in.  Tombstones/dirs omitted; copies, not views.
  // Cluster 43: {paths:[...]} copies only those paths
  // (bounded recovery of one folded side, not the whole
  // overlay); {includeDeleted:true} reports tombstones
  // as null instead of omitting them; {maxTotalBytes}
  // rejects loud over the cap instead of copying an
  // unbounded overlay into memory.  Values are copies:
  // mutating the snapshot never touches the overlay.
  ctx.fsOverlayFiles = (options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsOverlayFiles() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    const cap = options.maxTotalBytes ?? Infinity;
    if (!(cap === Infinity
        || (Number.isInteger(cap) && cap >= 0)))
      throw new Error("sa-wasm: fsOverlayFiles "
        + "maxTotalBytes must be a non-negative integer, "
        + "got " + cap);
    let want = null;
    if (options.paths !== undefined) {
      want = new Set();
      for (const raw of options.paths) {
        const norm = normPath(raw);
        if (!norm)
          throw new Error("sa-wasm: fsOverlayFiles path "
            + "escapes root: " + raw);
        want.add(norm);
      }
    }
    const out = {};
    let total = 0;
    for (const [path, ov] of authOverlay) {
      if (want && !want.has(path)) continue;
      if (ov.deleted) {
        if (options.includeDeleted === true)
          out[path] = null;
        continue;
      }
      if (ov.dir) continue;
      total += ov.bytes.length;
      if (total > cap)
        throw new Error("sa-wasm: fsOverlayFiles snapshot "
          + "over maxTotalBytes " + cap + " (at least "
          + total + " bytes); pass {paths:[...]} to copy "
          + "only what you need");
      out[path] = ov.bytes.slice();
    }
    return out;
  };
  // Stat/chmod (cluster 53): mode is metadata the web
  // faces can carry (simulated FS + overlay + ZIP
  // external attrs); File System Access / OPFS have no
  // chmod, so on an authorized path fsChmod records the
  // mode in the overlay only and says so
  // (flushApplies:false) instead of pretending the real
  // file changed.  fsStat is the read face.
  ctx.fsStat = (path, options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsStat() needs web mode "
        + "(browser localStorage or {webHost:true})");
    const norm0 = normPath(path ?? "");
    if (norm0 === null)
      throw new Error("sa-wasm: fsStat path escapes "
        + "root: " + path);
    const norm = norm0.normalize("NFC");
    const raw = vfsGetRaw(norm);
    if (!raw) return null;
    const got = options.follow === false ? raw
      : vfsGet(norm);
    if (!got) return null;
    return { path: norm, dir: !!got.dir,
      symlink: !!got.symlink,
      target: got.symlink ? got.target : null,
      size: got.dir ? 0 : got.bytes.length,
      lastModified: got.lastModified ?? null,
      mode: got.mode ?? null,
      executable: got.mode !== null
        && got.mode !== undefined
        && (got.mode & 0o111) !== 0 };
  };
  ctx.fsLstat = (path) =>
    ctx.fsStat(path, { follow: false });
  ctx.fsSymlink = (target, path, options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsSymlink() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    if (typeof target !== "string" || !target
        || target.startsWith("/")
        || /^[a-zA-Z]:/.test(target)
        || target.includes("\\"))
      throw new Error("sa-wasm: fsSymlink target "
        + "must be a relative path, got " + target);
    const norm0 = normPath(path ?? "");
    if (!norm0)
      throw new Error("sa-wasm: fsSymlink path "
        + "escapes root / is the root: " + path);
    const norm = norm0.normalize("NFC");
    if (!linkTargetPath(norm, target))
      throw new Error("sa-wasm: fsSymlink target "
        + target + " escapes root from " + norm);
    if (isAuthPath(norm))
      throw new Error("sa-wasm: fsSymlink is "
        + "simulated-layer only (authorized/OPFS "
        + "roots cannot create symlinks): " + norm);
    const parent = norm.includes("/")
      ? norm.slice(0, norm.lastIndexOf("/")) : "";
    if (parent) {
      const pg = vfsGet(parent);
      if (!pg || !pg.dir)
        throw new Error("sa-wasm: fsSymlink parent "
          + "is not a directory: " + parent);
    }
    if (vfsGetRaw(norm) && options.overwrite !== true)
      throw new Error("sa-wasm: fsSymlink target "
        + "path already exists (pass "
        + "{overwrite:true}): " + norm);
    const rc = vfsSetLink(norm, target,
      options.lastModified, options.mode);
    if (rc !== 0)
      throw new Error("sa-wasm: fsSymlink failed "
        + "(code " + rc + ") at " + norm + ": "
        + (ctx.lastError || "quota"));
    return { path: norm, target,
      appliedTo: "simulated", flushApplies: false };
  };
  ctx.fsReadlink = (path) => {
    if (!webMode())
      throw new Error("sa-wasm: fsReadlink() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    const norm0 = normPath(path ?? "");
    if (!norm0)
      throw new Error("sa-wasm: fsReadlink path "
        + "escapes root / is the root: " + path);
    const norm = norm0.normalize("NFC");
    const raw = vfsGetRaw(norm);
    if (!raw)
      throw new Error("sa-wasm: fsReadlink no such "
        + "path: " + norm);
    if (!raw.symlink)
      throw new Error("sa-wasm: fsReadlink not a "
        + "symlink: " + norm);
    return raw.target;
  };
  ctx.fsChmod = (path, mode) => {
    if (!webMode())
      throw new Error("sa-wasm: fsChmod() needs web mode "
        + "(browser localStorage or {webHost:true})");
    if (mode !== null && validMode(mode) === null)
      throw new Error("sa-wasm: fsChmod mode must be an "
        + "integer 0..0o7777 or null, got " + mode);
    const norm0 = normPath(path ?? "");
    if (!norm0)
      throw new Error("sa-wasm: fsChmod path escapes "
        + "root / is the root: " + path);
    const norm = norm0.normalize("NFC");
    const got = vfsGet(norm);
    if (!got)
      throw new Error("sa-wasm: fsChmod no such path: "
        + norm);
    fsWatchHint = "chmod";
    const rc = vfsSet(norm, got.bytes, got.dir,
      got.lastModified ?? null, mode);
    if (rc !== 0)
      throw new Error("sa-wasm: fsChmod write failed "
        + "(code " + rc + ") at " + norm + ": "
        + (ctx.lastError || "quota"));
    const auth = isAuthPath(norm);
    return { path: norm, dir: !!got.dir, mode,
      appliedTo: auth ? "overlay" : "simulated",
      flushApplies: !auth };
  };
  // Import/export (cluster 45): the picker is not the
  // only real-use entry.  Drag-drop / <input type=file>
  // hand the page File objects the user chose; importing
  // them needs no File System Access support (Safari /
  // Firefox included) and lands in the same faces:
  // under an authorized/OPFS root the bytes go to the
  // memory overlay (dirty, flush writes them back),
  // elsewhere to the simulated FS.  Export is the
  // reverse: bytes + Blob out, download via anchor.
  // Import is preflighted whole-batch (caps, escapes,
  // duplicates, folded duplicates, existing targets)
  // before any byte is read or written, so a refused
  // batch imports nothing; a quota failure mid-write
  // throws with error.imported naming the partial part.
  ctx.fsImportFiles = async (files, options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsImportFiles() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    const capOf = (name, dflt) => {
      const v = options[name] ?? dflt;
      if (!(v === Infinity
          || (Number.isInteger(v) && v >= 0)))
        throw new Error("sa-wasm: fsImportFiles " + name
          + " must be a non-negative integer, got " + v);
      return v;
    };
    const maxFiles = capOf("maxFiles", 1000);
    const maxFileBytes = capOf("maxFileBytes", 33554432);
    const maxTotalBytes = capOf("maxTotalBytes", 67108864);
    const maxEntries = capOf("maxEntries", 10000);
    const maxDepth = capOf("maxDepth", 32);
    // Cluster 47: directory drops arrive as
    // DataTransferItem.webkitGetAsEntry() entries, not
    // Files -- a dropped folder's files are invisible in
    // dt.files on some browsers and empty dirs nowhere.
    // Traverse entries recursively (readEntries until an
    // empty batch, per spec) into the same whole-batch
    // preflight below: entry count and depth are capped
    // before any byte is read, traversal errors refuse
    // the batch with nothing imported, and empty
    // directories are preserved.  When items carry
    // entries they win over dt.files (same files, plus
    // structure); without entries the FileList /
    // getAsFile faces are unchanged.
    const entryDirs = [];
    const entryDirModes = new Map();
    let entryCount = 0;
    const walkEntry = async (entry, out) => {
      if (!entry || (!entry.isFile && !entry.isDirectory))
        throw new Error("sa-wasm: fsImportFiles entry "
          + "is neither file nor directory; "
          + "nothing imported");
      entryCount++;
      if (entryCount > maxEntries)
        throw new Error("sa-wasm: fsImportFiles over "
          + "maxEntries " + maxEntries
          + "; nothing imported");
      const full = String(entry.fullPath || entry.name
        || "").replace(/^\/+/, "");
      if (full.split("/").length > maxDepth)
        throw new Error("sa-wasm: fsImportFiles entry "
          + full + " deeper than maxDepth " + maxDepth
          + "; nothing imported");
      if (entry.isFile) {
        const f = await new Promise((resolve, reject) => {
          try {
            entry.file(resolve, (e) => reject(new Error(
              "sa-wasm: fsImportFiles entry file() "
              + "failed at " + full + ": "
              + (e && e.message ? e.message : String(e))
              + "; nothing imported")));
          } catch (e) { reject(e); }
        });
        out.push({ name: entry.name || f.name,
          symlinkTarget: f.symlinkTarget ?? null,
          webkitRelativePath: full, size: f.size,
          lastModified: f.lastModified,
          mode: f.mode ?? entry.mode,
          arrayBuffer: () => f.arrayBuffer() });
        return;
      }
      if (full) {
        entryDirs.push(full);
        // Cluster 53: first-seen dir mode wins on merge.
        if (!entryDirModes.has(full)
            && validMode(entry.mode) !== null)
          entryDirModes.set(full, entry.mode);
      }
      const reader = entry.createReader();
      for (;;) {
        const batchEntries = await new Promise(
          (resolve, reject) => {
            try {
              reader.readEntries(resolve, (e) =>
                reject(new Error(
                  "sa-wasm: fsImportFiles readEntries "
                  + "failed at " + full + ": "
                  + (e && e.message ? e.message
                     : String(e))
                  + "; nothing imported")));
            } catch (e) { reject(e); }
          });
        if (!batchEntries || !batchEntries.length) break;
        for (const child of batchEntries)
          await walkEntry(child, out);
      }
    };
    let list = null;
    const items = files && files.items
      ? Array.from(files.items) : null;
    // Cluster 48 (lion 99225): items are mixed in the
    // wild -- some carry entries, some return null from
    // webkitGetAsEntry() yet still hand over a File via
    // getAsFile().  Entries winning batch-wide silently
    // dropped those files.  Decide per item instead:
    // entry when present, getAsFile fallback otherwise
    // (reported in fallbackFiles), and a file item that
    // yields neither refuses the batch loudly rather
    // than vanishing.  Same-name root directories in
    // one drop merge (disjoint files land together,
    // reported in mergedDirectories); a duplicate file
    // target inside them still refuses whole-batch in
    // the preflight below, nothing imported.
    const fallbackFiles = [];
    let mergedDirectories = [];
    const rootSeen = new Map();
    const noteRoot = (entry) => {
      if (!entry.isDirectory) return;
      const root = String(entry.fullPath || entry.name
        || "").replace(/^\/+/, "").normalize("NFC");
      if (!root) return;
      const key = root.toLowerCase();
      if (rootSeen.has(key)
          && !mergedDirectories.includes(rootSeen.get(key)))
        mergedDirectories.push(rootSeen.get(key));
      else rootSeen.set(key, root);
    };
    if (items) {
      list = [];
      let sawFileItem = false;
      for (const it of items) {
        if (!it || it.kind !== "file") continue;
        sawFileItem = true;
        let e = null;
        if (typeof it.webkitGetAsEntry === "function") {
          try { e = it.webkitGetAsEntry(); }
          catch (_) { e = null; }
        }
        if (e) { noteRoot(e); await walkEntry(e, list); }
        else if (it.getAsFile) {
          const f = it.getAsFile();
          if (!f)
            throw new Error("sa-wasm: fsImportFiles "
              + "file item yields neither entry nor "
              + "File; nothing imported");
          list.push(f);
          fallbackFiles.push(
            f.webkitRelativePath || f.name);
        } else
          throw new Error("sa-wasm: fsImportFiles "
            + "file item yields neither entry nor "
            + "File; nothing imported");
      }
      // Cluster 49 (lion 99311 B): an empty items list
      // (or one with no file kind) must not silently
      // swallow dt.files -- fall back to it.
      if (!sawFileItem && files.files
          && files.files.length)
        list = Array.from(files.files);
    } else if (files && (files.isFile || files.isDirectory)) {
      list = [];
      noteRoot(files);
      await walkEntry(files, list);
    } else if (files && files.files)
      list = Array.from(files.files);
    else if (files && typeof files[Symbol.iterator]
        === "function") {
      const arr = Array.from(files);
      if (arr.length && arr.every((x) => x
          && (x.isFile || x.isDirectory))) {
        list = [];
        for (const e of arr) {
          noteRoot(e); await walkEntry(e, list);
        }
      } else list = arr;
    } else if (files && typeof files.length === "number")
      list = Array.from(files);
    if (!list)
      throw new Error("sa-wasm: fsImportFiles needs a "
        + "FileList, DataTransfer, or iterable of File");
    if (list.length > maxFiles)
      throw new Error("sa-wasm: fsImportFiles batch of "
        + list.length + " over maxFiles " + maxFiles
        + "; nothing imported");
    const intoRaw = normPath(options.into ?? "");
    if (intoRaw === null)
      throw new Error("sa-wasm: fsImportFiles into "
        + "escapes root: " + options.into);
    // Cluster 46: stored names are NFC-canonical, so the
    // folded-duplicate key and the stored key agree; an
    // NFD webkitRelativePath and its NFC twin are one
    // target, stored under the NFC spelling.
    const into = intoRaw.normalize("NFC");
    const fold = (p) => p.normalize("NFC").toLowerCase();
    // Cluster 49 (lion 99311 C): folded directory
    // spellings canonicalize -- existing spelling wins,
    // else first-seen in the batch -- so proj/ and Proj/
    // truly merge instead of coexisting as two dirs in
    // the case-sensitive vfs (and colliding on a
    // case-insensitive authorized flush).  Batch-internal
    // file-vs-directory and parent-is-batch-file
    // conflicts refuse whole-batch in preflight, like
    // pre-existing ones already did.
    const existing = new Map();
    if (storage) {
      for (let i = 0; i < storage.length; i++) {
        const k = storage.key(i);
        if (!k || !k.startsWith(fsPrefix)) continue;
        const pth = k.slice(fsPrefix.length);
        if (authOverlay.has(pth)) continue;
        const v = String(storage.getItem(k) || "");
        existing.set(fold(pth),
          { path: pth, dir: v.startsWith("d:") || v.startsWith("d2:") });
      }
    }
    for (const [pth, ov] of authOverlay) {
      if (ov.deleted) { existing.delete(fold(pth)); continue; }
      existing.set(fold(pth), { path: pth, dir: ov.dir });
    }
    const dirCanon = new Map();
    const canonDir = (dirPath) => {
      if (!dirPath) return "";
      let built = "";
      for (const seg of dirPath.split("/")) {
        const cand = built ? built + "/" + seg : seg;
        const known = dirCanon.get(fold(cand));
        if (known) built = known;
        else { built = cand; dirCanon.set(fold(cand), cand); }
      }
      return built;
    };
    for (const e of existing.values()) {
      const parts = e.path.split("/");
      const upto = e.dir ? parts.length : parts.length - 1;
      for (let i = 1; i <= upto; i++) {
        const prefix = parts.slice(0, i).join("/");
        if (!dirCanon.has(fold(prefix)))
          dirCanon.set(fold(prefix), prefix);
      }
    }
    const batchDirFolds = new Set();
    const dirModeByCanon = new Map();
    const directories = [];
    mergedDirectories = [];
    const seenEntryDirs = new Set();
    for (const d of entryDirs) {
      const dSlash = String(d).replace(/\\/g, "/");
      if (dSlash.startsWith("/")
          || dSlash.split("/").includes(".."))
        throw new Error("sa-wasm: fsImportFiles "
          + "directory path escapes root: " + d
          + "; nothing imported");
      const dn0 = normPath((into ? into + "/" : "")
        + dSlash);
      if (!dn0) continue;
      const dnRaw = dn0.normalize("NFC");
      const ex = existing.get(fold(dnRaw));
      if (ex && !ex.dir)
        throw new Error("sa-wasm: fsImportFiles "
          + "directory " + dnRaw + " is a file; "
          + "nothing imported");
      const dn = canonDir(dnRaw);
      if (!dirModeByCanon.has(dn)) {
        const dm = entryDirModes.get(dSlash);
        if (validMode(dm) !== null)
          dirModeByCanon.set(dn, dm);
      }
      if (seenEntryDirs.has(fold(dn))
          && !mergedDirectories.includes(dn))
        mergedDirectories.push(dn);
      seenEntryDirs.add(fold(dn));
      const dparts = dn.split("/");
      for (let i = 1; i <= dparts.length; i++)
        batchDirFolds.add(
          fold(dparts.slice(0, i).join("/")));
      if (!directories.includes(dn))
        directories.push(dn);
    }
    directories.sort();
    const batch = [];
    const seen = new Map();
    let total = 0;
    for (const f of list) {
      const rel = f && (f.webkitRelativePath || f.name);
      if (!rel || typeof f.arrayBuffer !== "function")
        throw new Error("sa-wasm: fsImportFiles entry "
          + "is not a File (name + arrayBuffer needed)");
      // Cluster 46: import names are relative file paths,
      // never traversals.  Absolute spellings, any ".."
      // segment (even one that stays inside), and a
      // trailing slash (zero-byte directory item from a
      // directory drop) refuse the whole batch instead
      // of being silently normalized into a file.
      const relSlash = String(rel).replace(/\\/g, "/");
      if (relSlash.startsWith("/")
          || relSlash.split("/").includes("..")
          || relSlash.endsWith("/"))
        throw new Error("sa-wasm: fsImportFiles path "
          + "escapes root / is not a relative file "
          + "path: " + rel
          + "; nothing imported");
      // Cluster 49 (lion 99311 D): depth cap applies
      // to every relative path (fallback/FileList/zip
      // included), not only entry fullPaths; into is
      // not counted, matching the entry rule.
      if (relSlash.split("/").filter((x) => x
          && x !== ".").length > maxDepth)
        throw new Error("sa-wasm: fsImportFiles path "
          + rel + " deeper than maxDepth " + maxDepth
          + "; nothing imported");
      const norm0 = normPath((into ? into + "/" : "")
        + relSlash);
      if (!norm0)
        throw new Error("sa-wasm: fsImportFiles path "
          + "escapes root: " + rel + "; nothing imported");
      const normRaw = norm0.normalize("NFC");
      const rawParts = normRaw.split("/");
      const parentCanon = canonDir(
        rawParts.slice(0, -1).join("/"));
      let norm = parentCanon
        ? parentCanon + "/" + rawParts[rawParts.length - 1]
        : rawParts[rawParts.length - 1];
      if (batchDirFolds.has(fold(norm)))
        throw new Error("sa-wasm: fsImportFiles target "
          + norm + " is a directory in this batch; "
          + "nothing imported");
      const exTarget = existing.get(fold(norm));
      if (exTarget && exTarget.dir)
        throw new Error("sa-wasm: fsImportFiles target "
          + norm + " is a directory; nothing imported");
      if (exTarget && !exTarget.dir)
        norm = exTarget.path;
      const size = f.size;
      if (size !== undefined && size !== null
          && !(typeof size === "number"
               && Number.isFinite(size) && size >= 0))
        throw new Error("sa-wasm: fsImportFiles " + norm
          + " has invalid size " + size
          + "; nothing imported");
      if (typeof size === "number" && size > maxFileBytes)
        throw new Error("sa-wasm: fsImportFiles " + norm
          + " is " + size + " bytes, over maxFileBytes "
          + maxFileBytes + "; nothing imported");
      if (typeof size === "number") total += size;
      if (total > maxTotalBytes)
        throw new Error("sa-wasm: fsImportFiles batch "
          + "over maxTotalBytes " + maxTotalBytes
          + "; nothing imported");
      const key = fold(norm);
      if (seen.has(key))
        throw new Error("sa-wasm: fsImportFiles duplicate "
          + "target " + norm + " (folds with "
          + seen.get(key) + "); nothing imported");
      seen.set(key, norm);
      const cur = vfsGet(norm);
      if (cur && cur.dir)
        throw new Error("sa-wasm: fsImportFiles target "
          + norm + " is a directory; nothing imported");
      if ((cur || vfsGetRaw(norm))
          && options.overwrite !== true
          && options.resume !== true)
        throw new Error("sa-wasm: fsImportFiles target "
          + norm + " already exists (pass "
          + "{overwrite:true}, or {resume:true} to skip "
          + "identical already-imported files); "
          + "nothing imported");
      const parts = norm.split("/");
      for (let i = 1; i < parts.length; i++) {
        const parent = parts.slice(0, i).join("/");
        if (seen.has(fold(parent)))
          throw new Error("sa-wasm: fsImportFiles parent "
            + parent + " of " + norm
            + " is a file in this batch; "
            + "nothing imported");
        const pex = existing.get(fold(parent));
        if (pex && !pex.dir)
          throw new Error("sa-wasm: fsImportFiles parent "
            + parent + " of " + norm + " is a file; "
            + "nothing imported");
        batchDirFolds.add(fold(parent));
      }
      const symlinkTarget = typeof f.symlinkTarget
          === "string" ? f.symlinkTarget : null;
      if (symlinkTarget !== null) {
        if (!symlinkTarget
            || symlinkTarget.startsWith("/")
            || /^[a-zA-Z]:/.test(symlinkTarget)
            || !linkTargetPath(norm, symlinkTarget))
          throw new Error("sa-wasm: fsImportFiles "
            + "symlink target " + symlinkTarget
            + " escapes root from " + norm
            + "; nothing imported");
        if (isAuthPath(norm))
          throw new Error("sa-wasm: fsImportFiles "
            + "symlink " + norm + " is under an "
            + "authorized/OPFS root (simulated-layer "
            + "only); nothing imported");
      }
      batch.push({ file: f, norm, symlinkTarget,
        existed: !!vfsGetRaw(norm),
        curBytes: cur && !cur.dir ? cur.bytes : null });
    }
    // Cluster 46 (lion 99121 #1): an authorized-root
    // target can exist externally without being in the
    // overlay (added after preload, or excluded from
    // it).  Preflight against the external scan before
    // reading or writing: an external-added exact/folded
    // target refuses the batch unless overwrite, and
    // even then it is reported in externalConflicts --
    // import overwrite never silently covers external
    // content, because the later flush still conflicts
    // (external-added / external-modified) unless the
    // consumer flushes {force:true} explicitly.
    const externalConflicts = [];
    if (batch.some((b) => isAuthPath(b.norm))
        && (authHandles.size || authRoots.length)
        && typeof ctx.fsCheckExternal === "function") {
      const check = await ctx.fsCheckExternal(
        options.maxScanEntries !== undefined
          ? { maxScanEntries: options.maxScanEntries }
          : {});
      const addedByFold = new Map();
      for (const a of check.addedExternal || [])
        addedByFold.set(fold(a.path), a);
      const conflictByPath = new Map();
      for (const c of (check.conflicts || [])
          .concat(check.externalChanges || []))
        conflictByPath.set(c.path, c);
      for (const b of batch) {
        if (!isAuthPath(b.norm)) continue;
        const added = addedByFold.get(fold(b.norm));
        if (added && !b.existed) {
          if (options.overwrite !== true)
            throw new Error("sa-wasm: fsImportFiles "
              + "target " + b.norm + " already exists "
              + "externally (" + added.path + ", "
              + added.reason + "; pass {overwrite:true} "
              + "to import over it, flush still conflicts "
              + "unless {force:true}); nothing imported");
          externalConflicts.push({ path: b.norm,
            reason: added.reason,
            externalPath: added.path });
          b.existed = true;
        }
        const conf = conflictByPath.get(b.norm);
        if (conf && conf.reason === "external-modified")
          externalConflicts.push({ path: b.norm,
            reason: conf.reason,
            externalSize: conf.externalSize });
      }
    }
    // Cluster 46 (lion 99121 #2/#3): files are read and
    // written serially, one at a time -- peak import
    // memory is one file (plus its overlay copy), not
    // the whole batch.  Caps are rechecked on the
    // ACTUAL bytes read before that file is written, so
    // a lying File.size cannot smuggle an over-cap file
    // in; the offending file is not written.  A failure
    // mid-batch (read error, actual-cap, quota) throws
    // with error.imported / error.remaining /
    // error.failed / error.createdDirs naming exactly
    // what landed -- partial import is never dressed as
    // atomic, and a simulated-FS quota failure leaves
    // the target file unchanged (no truncated file
    // visible).  Retry converges with {resume:true}:
    // already-imported identical targets are skipped
    // (reported in skipped), differing ones refuse.
    // Cluster 47/49: preserved directories were
    // canonicalized and preflighted before the batch
    // loop above (directories, sorted).
    const imported = [];
    const overwritten = [];
    const skipped = [];
    const mtimes = {};
    const mtimeUpdated = [];
    const modes = {};
    const modeUpdated = [];
    const createdDirs = [];
    let readTotal = 0;
    const fail = (b, idx, msg) => {
      const err = new Error(msg + "; imported so far: "
        + (imported.join(", ") || "none")
        + "; retry with {resume:true} to converge");
      err.imported = imported.slice();
      err.remaining = batch.slice(idx)
        .map((x) => x.norm);
      err.failed = b.norm;
      err.createdDirs = createdDirs.slice();
      err.externalConflicts = externalConflicts.slice();
      throw err;
    };
    for (const dn of directories) {
      const dparts = dn.split("/");
      for (let i = 1; i <= dparts.length; i++) {
        const parent = dparts.slice(0, i).join("/");
        if (!vfsGet(parent)) {
          vfsSet(parent, new Uint8Array(0), true);
          createdDirs.push(parent);
        }
      }
      // Cluster 53: preserved directory mode (zip
      // external attrs); {preserveMode:false} skips.
      const dm = options.preserveMode === false
        ? null : validMode(dirModeByCanon.get(dn));
      const curDir = vfsGet(dn);
      if (dm !== null && curDir && curDir.dir
          && curDir.mode !== dm
          && vfsSet(dn, new Uint8Array(0), true,
               null, dm) === 0) {
        modes[dn] = dm;
        if (!createdDirs.includes(dn))
          modeUpdated.push(dn);
      }
    }
    for (let idx = 0; idx < batch.length; idx++) {
      const b = batch[idx];
      let bytes;
      try {
        bytes = new Uint8Array(await b.file.arrayBuffer());
      } catch (e) {
        fail(b, idx, "sa-wasm: fsImportFiles read failed "
          + "at " + b.norm + ": "
          + (e && e.message ? e.message : String(e)));
      }
      if (bytes.length > maxFileBytes)
        fail(b, idx, "sa-wasm: fsImportFiles " + b.norm
          + " read " + bytes.length + " bytes, over "
          + "maxFileBytes " + maxFileBytes
          + " (actual bytes, File.size not trusted); "
          + "file not written");
      readTotal += bytes.length;
      if (readTotal > maxTotalBytes)
        fail(b, idx, "sa-wasm: fsImportFiles batch read "
          + "over maxTotalBytes " + maxTotalBytes
          + " at " + b.norm + " (actual bytes); "
          + "file not written");
      if (b.symlinkTarget !== null) {
        const rawCur = vfsGetRaw(b.norm);
        if (b.existed && options.resume === true
            && options.overwrite !== true) {
          if (rawCur && rawCur.symlink
              && rawCur.target === b.symlinkTarget) {
            skipped.push(b.norm);
            continue;
          }
          fail(b, idx, "sa-wasm: fsImportFiles "
            + "resume target " + b.norm + " already "
            + "exists with different content (pass "
            + "{overwrite:true} to replace it); "
            + "file not written");
        }
        const lparts = b.norm.split("/");
        for (let i = 1; i < lparts.length; i++) {
          const parent = lparts.slice(0, i).join("/");
          if (!vfsGet(parent)) {
            vfsSet(parent, new Uint8Array(0), true);
            createdDirs.push(parent);
          }
        }
        const keepMtime = options.preserveMtime
            === false ? null
          : validMtime(b.file.lastModified);
        const keepMode = options.preserveMode
            === false ? null : validMode(b.file.mode);
        const rc = vfsSetLink(b.norm,
          b.symlinkTarget,
          keepMtime === null ? undefined : keepMtime,
          keepMode === null ? undefined : keepMode);
        if (rc !== 0)
          fail(b, idx, "sa-wasm: fsImportFiles "
            + "symlink write failed (code " + rc
            + ") at " + b.norm + ": "
            + (ctx.lastError || "quota")
            + "; target unchanged");
        imported.push(b.norm);
        if (keepMtime !== null)
          mtimes[b.norm] = keepMtime;
        if (keepMode !== null)
          modes[b.norm] = keepMode;
        if (b.existed) overwritten.push(b.norm);
        continue;
      }
      if (b.existed && options.resume === true
          && options.overwrite !== true) {
        const same = b.curBytes
          && b.curBytes.length === bytes.length
          && b.curBytes.every((v, i) => v === bytes[i]);
        if (same) {
          skipped.push(b.norm);
          // Cluster 52/53: identical bytes, differing
          // source mtime/mode -- converge metadata too
          // on resume, in one write preserving the
          // other field.
          const want = options.preserveMtime === false
            ? null : validMtime(b.file.lastModified);
          const wantMode = options.preserveMode === false
            ? null : validMode(b.file.mode);
          const cur = vfsGet(b.norm);
          const mtDiff = want !== null && cur
            && cur.lastModified !== want;
          const mdDiff = wantMode !== null && cur
            && cur.mode !== wantMode;
          if ((mtDiff || mdDiff) && cur
              && vfsSet(b.norm, bytes, false,
                   mtDiff ? want : cur.lastModified,
                   mdDiff ? wantMode : cur.mode) === 0) {
            if (mtDiff) {
              mtimes[b.norm] = want;
              mtimeUpdated.push(b.norm);
            }
            if (mdDiff) {
              modes[b.norm] = wantMode;
              modeUpdated.push(b.norm);
            }
          }
          continue;
        }
        fail(b, idx, "sa-wasm: fsImportFiles resume "
          + "target " + b.norm + " already exists with "
          + "different content (pass {overwrite:true} "
          + "to replace it); file not written");
      }
      const parts = b.norm.split("/");
      for (let i = 1; i < parts.length; i++) {
        const parent = parts.slice(0, i).join("/");
        if (!vfsGet(parent)) {
          vfsSet(parent, new Uint8Array(0), true);
          createdDirs.push(parent);
        }
      }
      const keepMtime = options.preserveMtime === false
        ? null : validMtime(b.file.lastModified);
      const keepMode = options.preserveMode === false
        ? null : validMode(b.file.mode);
      const rc = (vfsGetRaw(b.norm) || {}).symlink
        ? vfsSetRaw(b.norm, bytes, false,
            keepMtime === null ? undefined : keepMtime,
            keepMode === null ? undefined : keepMode)
        : vfsSet(b.norm, bytes, false,
        keepMtime === null ? undefined : keepMtime,
        // No source mode: keep any existing mode
        // rather than stripping it (cluster 53).
        keepMode === null ? undefined : keepMode);
      if (rc !== 0)
        fail(b, idx, "sa-wasm: fsImportFiles write "
          + "failed (code " + rc + ") at " + b.norm
          + ": " + (ctx.lastError || "quota")
          + "; target unchanged");
      imported.push(b.norm);
      if (keepMtime !== null) mtimes[b.norm] = keepMtime;
      if (keepMode !== null) modes[b.norm] = keepMode;
      if (b.existed) overwritten.push(b.norm);
    }
    return { imported, overwritten, skipped,
      mtimes, mtimeUpdated, modes, modeUpdated,
      directories, externalConflicts,
      fallbackFiles, mergedDirectories,
      totalBytes: readTotal };
  };
  // Cluster 46 (lion 99121 #5): export bytes are a copy
  // (mutating them touches neither the overlay nor the
  // Blob, which snapshots its parts); type is the
  // caller's, else guessed from a small extension map
  // and flagged typeGuessed so a wrong guess is never
  // presented as stored metadata (no mime is stored).
  const exportMime = { txt: "text/plain",
    md: "text/markdown", json: "application/json",
    html: "text/html", css: "text/css",
    js: "text/javascript", mjs: "text/javascript",
    png: "image/png", jpg: "image/jpeg",
    jpeg: "image/jpeg", gif: "image/gif",
    svg: "image/svg+xml", pdf: "application/pdf",
    wasm: "application/wasm" };
  ctx.fsExportFile = (path, options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsExportFile() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    const norm0 = normPath(path);
    if (!norm0)
      throw new Error("sa-wasm: fsExportFile path "
        + "escapes root: " + path);
    const norm = norm0.normalize("NFC");
    const got = vfsGet(norm);
    if (!got)
      throw new Error("sa-wasm: fsExportFile no such "
        + "file: " + norm);
    if (got.dir)
      throw new Error("sa-wasm: fsExportFile " + norm
        + " is a directory");
    const name = options.name
      || norm.split("/").pop();
    const ext = name.includes(".")
      ? name.split(".").pop().toLowerCase() : "";
    const guessed = !options.type
      && Object.prototype.hasOwnProperty.call(
        exportMime, ext);
    const type = options.type
      || (guessed ? exportMime[ext]
                  : "application/octet-stream");
    const bytes = got.bytes.slice();
    const lastModified = got.lastModified ?? null;
    const rawExp = vfsGetRaw(norm);
    const out = { path: norm, name, type,
      typeGuessed: guessed, lastModified,
      mode: got.mode ?? null,
      symlink: !!(rawExp && rawExp.symlink),
      target: rawExp && rawExp.symlink
        ? rawExp.target : null,
      size: bytes.length, bytes };
    if (typeof Blob !== "undefined")
      out.blob = new Blob([bytes.slice()], { type });
    if (typeof File !== "undefined")
      out.file = new File([bytes.slice()], name,
        { type, lastModified: lastModified ?? undefined });
    return out;
  };
  const downloadBlob = (blob, name, options,
      face, bytesFace) => {
    const doc = options.document
      || (typeof document !== "undefined"
        ? document : null);
    const urlApi = options.URL
      || (typeof URL !== "undefined" ? URL : null);
    if (!doc || !doc.createElement || !urlApi
        || !urlApi.createObjectURL || !blob)
      throw new Error("sa-wasm: " + face + " needs a "
        + "browser document + URL.createObjectURL "
        + "(use " + bytesFace
        + " for bytes/Blob elsewhere)");
    // Cluster 46 (lion 99121 #6): the download name is a
    // bare filename -- path separators and shell/hostile
    // characters are stripped, never passed through;
    // the object URL is revoked on a delay (immediate
    // revoke can cancel the download in some browsers),
    // and the anchor is removed even if click throws.
    const rawName = String(name).replace(/\\/g, "/");
    let dlName = rawName.split("/").pop()
      .replace(/[\u0000-\u001f\u007f\/:*?"<>|]/g, "_")
      .trim();
    if (!dlName || dlName === "." || dlName === "..")
      dlName = "download";
    const url = urlApi.createObjectURL(blob);
    let anchor = null;
    try {
      anchor = doc.createElement("a");
      anchor.href = url;
      anchor.download = dlName;
      if (doc.body && doc.body.appendChild)
        doc.body.appendChild(anchor);
      anchor.click();
    } finally {
      if (anchor && anchor.remove) {
        try { anchor.remove(); } catch (e) {}
      }
      if (urlApi.revokeObjectURL) {
        const delay = options.revokeDelayMs ?? 1000;
        const timer = options.setTimeout
          || (typeof setTimeout !== "undefined"
              ? setTimeout : null);
        if (timer && delay > 0) {
          const t = timer(
            () => urlApi.revokeObjectURL(url), delay);
          if (t && t.unref) t.unref();
        } else urlApi.revokeObjectURL(url);
      }
    }
    return dlName;
  };
  ctx.fsDownloadFile = (path, options = {}) => {
    const exp = ctx.fsExportFile(path, options);
    const dlName = downloadBlob(exp.blob, exp.name,
      options, "fsDownloadFile", "fsExportFile");
    return { path: exp.path, name: dlName,
      size: exp.size };
  };
  // Cluster 46 (lion 99121 #7): drop import only claims
  // file drags (a text/link dragover is not
  // preventDefaulted), a drop event is imported once
  // even through nested/double installs (stopPropagation
  // plus a seen-event guard), non-file drops are counted
  // ignored not errors, and uninstall really detaches.
  const dropSeenEvents = new WeakSet();
  ctx.fsInstallDropImport = (target, options = {}) => {
    if (!target || !target.addEventListener)
      throw new Error("sa-wasm: fsInstallDropImport "
        + "needs an EventTarget (element/window)");
    const stats = { drops: 0, imported: 0, errors: 0,
      ignored: 0, lastError: null };
    const hasFiles = (e) => {
      const dt = e && e.dataTransfer;
      if (!dt) return false;
      if (dt.types
          && typeof dt.types.includes === "function")
        return dt.types.includes("Files");
      if (dt.files && dt.files.length) return true;
      if (dt.items && dt.items.length)
        return Array.from(dt.items)
          .some((it) => it && it.kind === "file");
      return false;
    };
    const onOver = (e) => {
      if (!hasFiles(e)) return;
      if (e.preventDefault) e.preventDefault();
      if (e.dataTransfer) e.dataTransfer.dropEffect = "copy";
    };
    const onDrop = (e) => {
      if (e && typeof e === "object") {
        if (dropSeenEvents.has(e)) return;
        dropSeenEvents.add(e);
      }
      if (e.stopPropagation) e.stopPropagation();
      if (!hasFiles(e)) { stats.ignored++; return; }
      if (e.preventDefault) e.preventDefault();
      stats.drops++;
      const dt = e.dataTransfer;
      ctx.fsImportFiles(dt, options).then((res) => {
        stats.imported += res.imported.length;
        if (options.onImport) options.onImport(res);
      }, (err) => {
        stats.errors++;
        stats.lastError = String(err && err.message
          ? err.message : err);
        if (options.onError) options.onError(err);
        else if (typeof console !== "undefined")
          console.error(stats.lastError);
      });
    };
    target.addEventListener("dragover", onOver);
    target.addEventListener("drop", onDrop);
    return { stats: () => ({ ...stats }),
      uninstall() {
        if (target.removeEventListener) {
          target.removeEventListener("dragover", onOver);
          target.removeEventListener("drop", onDrop);
        }
      } };
  };
  // ZIP export/import (cluster 49): whole-directory
  // carry in/out for the web face -- download a folder
  // as one .zip, import a .zip back through the same
  // fsImportFiles whole-batch preflight (caps, folded
  // duplicates, existing/external conflicts, resume).
  // Export writes stored entries with CRC-32 and
  // UTF-8 names ({compress:true} deflates via
  // CompressionStream and returns a Promise, stored
  // kept when deflate is not smaller); import reads
  // stored and deflate entries (DecompressionStream
  // deflate-raw), verifies size + CRC of every entry
  // BEFORE anything is imported, and refuses zip-slip
  // (absolute / ".." / drive-letter) and other
  // non-regular entries, encrypted and
  // multi-disk archives, and zip64 (loud, not
  // truncated).  Deflate entries inflate streaming,
  // counting as they read: the stream is cancelled
  // the moment actual bytes pass the declared size
  // (itself cap-checked pre-decompress), so a
  // declared-small / actual-huge entry never
  // materializes past declared + one engine chunk
  // (komodo 99372).  Per-file mtime is stored since
  // cluster 52: export stamps each entry with its
  // stored mtime (fixed 1980-01-01 when none, {date}
  // overrides all); import reads the DOS date back
  // into the imported mtime (2-second granularity,
  // local time -- the DOS format's own limits).
  // Import peak memory is
  // the archive plus the capped uncompressed total
  // (whole-archive verify before write is the trade).
  const zipKit = (() => {
    const table = new Uint32Array(256);
    for (let n = 0; n < 256; n++) {
      let c = n;
      for (let k = 0; k < 8; k++)
        c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1;
      table[n] = c >>> 0;
    }
    const crc32Update = (c, bytes) => {
      for (let i = 0; i < bytes.length; i++)
        c = table[(c ^ bytes[i]) & 0xff] ^ (c >>> 8);
      return c;
    };
    const crc32 = (bytes) =>
      (crc32Update(0xffffffff, bytes)
        ^ 0xffffffff) >>> 0;
    const dosDateTime = (date) => {
      if (!date) return { time: 0, date: 0x21 };
      const d = date instanceof Date ? date
        : new Date(date);
      if (isNaN(d.getTime()) || d.getFullYear() < 1980)
        throw new Error("sa-wasm: fsExportZip date "
          + "must be a valid date >= 1980");
      return {
        time: (d.getHours() << 11)
          | (d.getMinutes() << 5)
          | (d.getSeconds() >> 1),
        date: ((d.getFullYear() - 1980) << 9)
          | ((d.getMonth() + 1) << 5) | d.getDate() };
    };
    const writeZip = (entries, date) => {
      // entries: [{name, dir, bytes, mode?}]
      const enc = new TextEncoder();
      const dtAll = date ? dosDateTime(date) : null;
      const chunks = [];
      const central = [];
      let offset = 0;
      for (const e of entries) {
        const dt = dtAll
          || (e.lastModified ? dosDateTime(
               Math.max(e.lastModified,
                 Date.UTC(1980, 0, 1) + 86400000))
             : dosDateTime(null));
        const nameBytes = enc.encode(e.name);
        const crc = e.dir ? 0 : crc32(e.bytes);
        const size = e.dir ? 0 : e.bytes.length;
        const method = e.dir ? 0 : (e.method || 0);
        const comp = e.dir ? null : (e.comp || null);
        const compSize = comp ? comp.length : size;
        const local = new DataView(new ArrayBuffer(30));
        local.setUint32(0, 0x04034b50, true);
        local.setUint16(4, 20, true);
        local.setUint16(6, 0x0800, true);
        local.setUint16(8, method, true);
        local.setUint16(10, dt.time, true);
        local.setUint16(12, dt.date, true);
        local.setUint32(14, crc, true);
        local.setUint32(18, compSize, true);
        local.setUint32(22, size, true);
        local.setUint16(26, nameBytes.length, true);
        local.setUint16(28, 0, true);
        chunks.push(new Uint8Array(local.buffer),
          nameBytes);
        if (!e.dir && compSize)
          chunks.push(comp || e.bytes);
        const cen = new DataView(new ArrayBuffer(46));
        cen.setUint32(0, 0x02014b50, true);
        cen.setUint16(4, 0x0314, true);
        cen.setUint16(6, 20, true);
        cen.setUint16(8, 0x0800, true);
        cen.setUint16(10, method, true);
        cen.setUint16(12, dt.time, true);
        cen.setUint16(14, dt.date, true);
        cen.setUint32(16, crc, true);
        cen.setUint32(20, compSize, true);
        cen.setUint32(24, size, true);
        cen.setUint16(28, nameBytes.length, true);
        cen.setUint32(38,
          (((e.dir ? 0o040000
              : e.symlink ? 0o120000 : 0o100000)
            | (validMode(e.mode)
               ?? (e.dir ? 0o775
                   : e.symlink ? 0o777 : 0o644))) << 16)
          | (e.dir ? 0x10 : 0), true);
        cen.setUint32(42, offset, true);
        central.push(new Uint8Array(cen.buffer),
          nameBytes);
        offset += 30 + nameBytes.length + compSize;
      }
      let centralSize = 0;
      for (const c of central) centralSize += c.length;
      const end = new DataView(new ArrayBuffer(22));
      end.setUint32(0, 0x06054b50, true);
      end.setUint16(8, entries.length, true);
      end.setUint16(10, entries.length, true);
      end.setUint32(12, centralSize, true);
      end.setUint32(16, offset, true);
      const out = new Uint8Array(
        offset + centralSize + 22);
      let at = 0;
      for (const c of chunks.concat(central)) {
        out.set(c, at); at += c.length;
      }
      out.set(new Uint8Array(end.buffer), at);
      return out;
    };
    const parseZip = (bytes) => {
      const bad = (msg) => {
        throw new Error("sa-wasm: fsImportZip " + msg
          + "; nothing imported");
      };
      if (bytes.length < 22) bad("archive too small");
      const view = new DataView(bytes.buffer,
        bytes.byteOffset, bytes.byteLength);
      let eocd = -1;
      const scanFrom = Math.max(0,
        bytes.length - 22 - 65536);
      for (let i = bytes.length - 22; i >= scanFrom;
           i--) {
        if (view.getUint32(i, true) === 0x06054b50
            && i + 22 + view.getUint16(i + 20, true)
               === bytes.length) { eocd = i; break; }
      }
      if (eocd < 0)
        bad("no end-of-central-directory record "
          + "(not a zip, or trailing garbage)");
      if (view.getUint16(eocd + 4, true) !== 0
          || view.getUint16(eocd + 6, true) !== 0)
        bad("multi-disk archives are not supported");
      const count = view.getUint16(eocd + 10, true);
      const centralSize = view.getUint32(eocd + 12,
        true);
      const centralOff = view.getUint32(eocd + 16,
        true);
      if (count === 0xffff
          || centralSize === 0xffffffff
          || centralOff === 0xffffffff)
        bad("zip64 archives are not supported");
      if (centralOff + centralSize !== eocd)
        bad("central directory does not end at the "
          + "end record (corrupt archive)");
      const dec = new TextDecoder("utf-8");
      const entries = [];
      let at = centralOff;
      for (let n = 0; n < count; n++) {
        if (at + 46 > eocd
            || view.getUint32(at, true) !== 0x02014b50)
          bad("corrupt central directory at entry "
            + n);
        const flags = view.getUint16(at + 8, true);
        const dosTime = view.getUint16(at + 12, true);
        const dosDate = view.getUint16(at + 14, true);
        const lastModified = dosDate === 0
            || ((dosDate >> 5) & 0xf) < 1
            || ((dosDate >> 5) & 0xf) > 12
            || (dosDate & 0x1f) < 1 ? null
          : new Date(1980 + (dosDate >> 9),
              ((dosDate >> 5) & 0xf) - 1, dosDate & 0x1f,
              dosTime >> 11, (dosTime >> 5) & 0x3f,
              (dosTime & 0x1f) * 2).getTime();
        const method = view.getUint16(at + 10, true);
        const crc = view.getUint32(at + 16, true);
        const compSize = view.getUint32(at + 20, true);
        const size = view.getUint32(at + 24, true);
        const nameLen = view.getUint16(at + 28, true);
        const extraLen = view.getUint16(at + 30, true);
        const commentLen = view.getUint16(at + 32,
          true);
        const extAttrs = view.getUint32(at + 38, true);
        const localOff = view.getUint32(at + 42, true);
        if (compSize === 0xffffffff
            || size === 0xffffffff
            || localOff === 0xffffffff)
          bad("zip64 archives are not supported");
        if (flags & 1)
          bad("encrypted entries are not supported");
        if (method !== 0 && method !== 8)
          bad("compression method " + method
            + " is not supported (stored/deflate only)");
        const nameBytes = bytes.subarray(at + 46,
          at + 46 + nameLen);
        if (nameBytes.length !== nameLen)
          bad("truncated entry name");
        const name = dec.decode(nameBytes);
        const unixMode = extAttrs >>> 16;
        const fileType = unixMode & 0o170000;
        const isDir = name.endsWith("/");
        const isSymlink = fileType === 0o120000;
        if (fileType !== 0 && fileType !== 0o100000
            && fileType !== 0o040000 && !isSymlink)
          bad("non-regular entry " + name
            + " (unix type " + fileType.toString(8)
            + ") refused");
        if (localOff + 30 > centralOff
            || view.getUint32(localOff, true)
               !== 0x04034b50)
          bad("corrupt local header for " + name);
        const lNameLen = view.getUint16(localOff + 26,
          true);
        const lExtraLen = view.getUint16(localOff + 28,
          true);
        const dataOff = localOff + 30 + lNameLen
          + lExtraLen;
        if (dataOff + compSize > centralOff)
          bad("entry data overruns the archive at "
            + name);
        entries.push({ name, dir: isDir,
          symlink: isSymlink, method, crc,
          size, compSize, lastModified,
          // Cluster 53: unix permission bits from the
          // external attrs; a DOS-only archive (high
          // half zero) carries none -> null, not 0.
          mode: unixMode === 0 ? null
            : validMode(unixMode & 0o7777),
          comp: bytes.subarray(dataOff,
            dataOff + compSize) });
        at += 46 + nameLen + extraLen + commentLen;
      }
      if (at !== eocd)
        bad("central directory size mismatch "
          + "(corrupt archive)");
      return entries;
    };
    // Streaming inflate with count-as-you-read
    // (cluster 51, komodo 99372): limit is the
    // declared size (cap-checked before decompress),
    // so actual output past it is a lying header --
    // cancel the reader at the first chunk that
    // crosses, never materializing the huge actual.
    // Peak retained is limit + one engine chunk.
    // CRC is folded in per chunk (no second pass).
    const inflateEntry = async (e, limit) => {
      if (e.method === 0) {
        if (e.comp.length > limit)
          throw new Error("sa-wasm: fsImportZip entry "
            + e.name + " stored data is "
            + e.comp.length + " bytes, past declared "
            + e.size + " (cap " + limit
            + "); nothing imported");
        const data = e.comp.slice();
        return { data, crc: crc32(data) };
      }
      if (typeof DecompressionStream === "undefined")
        throw new Error("sa-wasm: fsImportZip deflate "
          + "entry " + e.name + " needs "
          + "DecompressionStream (unavailable here); "
          + "nothing imported");
      const stream = new Blob([e.comp]).stream()
        .pipeThrough(
          new DecompressionStream("deflate-raw"));
      const reader = stream.getReader();
      const chunks = [];
      let seen = 0;
      let crcState = 0xffffffff;
      for (;;) {
        const { done, value } = await reader.read();
        if (done) break;
        seen += value.length;
        if (seen > limit) {
          try { await reader.cancel(); } catch (_) {}
          throw new Error("sa-wasm: fsImportZip entry "
            + e.name + " decompressed past declared "
            + e.size + " bytes (streaming abort at "
            + seen + " bytes seen, cap " + limit
            + "); nothing imported");
        }
        crcState = crc32Update(crcState, value);
        chunks.push(value);
      }
      let data;
      if (chunks.length === 1) data = chunks[0];
      else {
        data = new Uint8Array(seen);
        let at = 0;
        for (const c of chunks) {
          data.set(c, at); at += c.length;
        }
      }
      return { data,
        crc: (crcState ^ 0xffffffff) >>> 0 };
    };
    return { crc32, writeZip, parseZip, inflateEntry };
  })();
  ctx.fsExportZip = (path = "", options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsExportZip() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    const capOf = (name, dflt) => {
      const v = options[name] ?? dflt;
      if (!(v === Infinity
          || (Number.isInteger(v) && v >= 0)))
        throw new Error("sa-wasm: fsExportZip " + name
          + " must be a non-negative integer, got " + v);
      return v;
    };
    const maxFiles = capOf("maxFiles", 1000);
    const maxTotalBytes = capOf("maxTotalBytes",
      67108864);
    const root0 = normPath(path ?? "");
    if (root0 === null)
      throw new Error("sa-wasm: fsExportZip path "
        + "escapes root: " + path);
    const root = root0.normalize("NFC");
    const rootEntry = root === "" ? { dir: true }
      : vfsGet(root);
    if (!rootEntry)
      throw new Error("sa-wasm: fsExportZip no such "
        + "path: " + root);
    // Enumerate simulated + overlay (overlay wins,
    // tombstones hide), same view as vfsList.
    const live = new Map();
    const symlinkPaths = new Set();
    if (storage) {
      for (let i = 0; i < storage.length; i++) {
        const k = storage.key(i);
        if (!k || !k.startsWith(fsPrefix)) continue;
        const p = k.slice(fsPrefix.length);
        if (authOverlay.has(p)) continue;
        const v = String(storage.getItem(k) || "");
        live.set(p, v.startsWith("d:") || v.startsWith("d2:"));
        if (v.startsWith("l:") || v.startsWith("l2:"))
          symlinkPaths.add(p);
      }
    }
    for (const [p, ov] of authOverlay) {
      if (ov.deleted) { live.delete(p); continue; }
      live.set(p, ov.dir);
    }
    const inScope = (p) => root === "" || p === root
      || p.startsWith(root + "/");
    const includeRoot = options.includeRoot !== false
      && root !== "";
    const entryName = (p) => {
      if (!rootEntry.dir) return p.split("/").pop();
      if (includeRoot) {
        const parent = root.includes("/")
          ? root.slice(0, root.lastIndexOf("/") + 1)
          : "";
        return p.slice(parent.length);
      }
      return p === root ? "" : p.slice(root.length + 1);
    };
    const dirs = new Set();
    const dirModes = new Map();
    const files = [];
    let totalBytes = 0;
    const noteDirs = (name) => {
      const parts = name.split("/");
      for (let i = 1; i < parts.length; i++)
        dirs.add(parts.slice(0, i).join("/"));
    };
    if (!rootEntry.dir) {
      const rawRoot = vfsGetRaw(root);
      const got = rawRoot && rawRoot.symlink
        ? rawRoot : vfsGet(root);
      files.push({ name: entryName(root),
        bytes: got.bytes, symlink: !!got.symlink,
        lastModified: got.lastModified ?? null,
        mode: got.mode ?? null });
      totalBytes = got.bytes.length;
    } else {
      for (const [p, isDir] of live) {
        if (!inScope(p)) continue;
        const name = entryName(p);
        if (!name) continue;
        if (isDir) {
          dirs.add(name); noteDirs(name);
          const dg = vfsGet(p);
          if (dg && validMode(dg.mode) !== null)
            dirModes.set(name, dg.mode);
        }
        else {
          const got = symlinkPaths.has(p)
            ? vfsGetRaw(p) : vfsGet(p);
          if (!got || got.dir) continue;
          files.push({ name, bytes: got.bytes,
            symlink: !!got.symlink,
            lastModified: got.lastModified ?? null,
            mode: got.mode ?? null });
          totalBytes += got.bytes.length;
          noteDirs(name);
        }
      }
      if (includeRoot) {
        dirs.add(entryName(root));
        if (validMode(rootEntry.mode) !== null)
          dirModes.set(entryName(root), rootEntry.mode);
      }
    }
    if (files.length > maxFiles)
      throw new Error("sa-wasm: fsExportZip "
        + files.length + " files over maxFiles "
        + maxFiles);
    if (totalBytes > maxTotalBytes)
      throw new Error("sa-wasm: fsExportZip "
        + totalBytes + " bytes over maxTotalBytes "
        + maxTotalBytes);
    if (files.length + dirs.size > 65535
        || totalBytes > 0xffffffff)
      throw new Error("sa-wasm: fsExportZip archive "
        + "needs zip64 (over 65535 entries or 4GiB); "
        + "not supported");
    const entries = [];
    for (const d of Array.from(dirs).sort())
      entries.push({ name: d + "/", dir: true,
        mode: dirModes.get(d) ?? null });
    files.sort((a, b) => a.name < b.name ? -1 : 1);
    for (const f of files) {
      if (/[\\\u0000-\u001f\u007f]/.test(f.name))
        throw new Error("sa-wasm: fsExportZip name "
          + f.name + " contains backslash/control "
          + "characters; rename before zipping");
      entries.push({ name: f.name, dir: false,
        symlink: !!f.symlink,
        bytes: f.bytes, lastModified: f.lastModified,
        mode: f.mode ?? null });
    }
    for (const d of dirs)
      if (/[\\\u0000-\u001f\u007f]/.test(d))
        throw new Error("sa-wasm: fsExportZip name "
          + d + " contains backslash/control "
          + "characters; rename before zipping");
    const finish = (compressedFiles) => {
      const bytes = zipKit.writeZip(entries,
        options.date);
      const name = options.name
        || (root ? root.split("/").pop() + ".zip"
                 : "sa-fs.zip");
      const out = { path: root, name,
        type: "application/zip", size: bytes.length,
        bytes, files: files.map((f) => f.name),
        modes: Object.fromEntries(files
          .filter((f) => f.mode !== null
            && f.mode !== undefined)
          .map((f) => [f.name, f.mode])),
        directories: Array.from(dirs).sort(),
        totalBytes, compressedFiles };
      if (typeof Blob !== "undefined")
        out.blob = new Blob([bytes.slice()],
          { type: "application/zip" });
      return out;
    };
    if (!options.compress) return finish(0);
    // {compress:true} (cluster 51): deflate each file
    // via CompressionStream, keep stored when deflate
    // is not smaller; returns a Promise (await works
    // for both shapes).  Unavailable stream is loud.
    return (async () => {
      if (typeof CompressionStream === "undefined")
        throw new Error("sa-wasm: fsExportZip "
          + "{compress:true} needs CompressionStream "
          + "(unavailable here)");
      let compressedFiles = 0;
      for (const e of entries) {
        if (e.dir || e.symlink || !e.bytes.length)
          continue;
        const stream = new Blob([e.bytes]).stream()
          .pipeThrough(
            new CompressionStream("deflate-raw"));
        const comp = new Uint8Array(
          await new Response(stream).arrayBuffer());
        if (comp.length < e.bytes.length) {
          e.method = 8; e.comp = comp;
          compressedFiles++;
        }
      }
      return finish(compressedFiles);
    })();
  };
  ctx.fsDownloadZip = (path = "", options = {}) => {
    const done = (exp) => {
      const dlName = downloadBlob(exp.blob, exp.name,
        options, "fsDownloadZip", "fsExportZip");
      return { path: exp.path, name: dlName,
        size: exp.size, files: exp.files.length,
        compressedFiles: exp.compressedFiles };
    };
    const exp = ctx.fsExportZip(path, options);
    // {compress:true} export is a Promise; download
    // then is too (sync shape otherwise unchanged).
    return exp && typeof exp.then === "function"
      ? exp.then(done) : done(exp);
  };
  ctx.fsImportZip = async (input, options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsImportZip() needs "
        + "web mode (browser localStorage or "
        + "{webHost:true})");
    let bytes;
    if (input instanceof Uint8Array) bytes = input;
    else if (input instanceof ArrayBuffer)
      bytes = new Uint8Array(input);
    else if (input && typeof input.arrayBuffer
        === "function")
      bytes = new Uint8Array(await input.arrayBuffer());
    else if (input && input.bytes instanceof Uint8Array)
      bytes = input.bytes;
    else
      throw new Error("sa-wasm: fsImportZip needs a "
        + "File/Blob, ArrayBuffer, Uint8Array, or "
        + "{bytes}");
    const entries = zipKit.parseZip(bytes);
    const capOf = (name, dflt) => {
      const v = options[name] ?? dflt;
      if (!(v === Infinity
          || (Number.isInteger(v) && v >= 0)))
        throw new Error("sa-wasm: fsImportZip " + name
          + " must be a non-negative integer, got " + v
          + "; nothing imported");
      return v;
    };
    const maxFiles = capOf("maxFiles", 1000);
    const maxFileBytes = capOf("maxFileBytes",
      33554432);
    const maxTotalBytes = capOf("maxTotalBytes",
      67108864);
    // Caps on central-directory sizes before any
    // decompression; fsImportFiles rechecks actuals.
    let declared = 0;
    let fileCount = 0;
    for (const e of entries) {
      const slash = e.name.replace(/\\/g, "/");
      if (slash.startsWith("/")
          || slash.split("/").includes("..")
          || /^[a-zA-Z]:/.test(slash))
        throw new Error("sa-wasm: fsImportZip entry "
          + e.name + " escapes the root (zip-slip); "
          + "nothing imported");
      if (e.dir) continue;
      fileCount++;
      if (e.size > maxFileBytes)
        throw new Error("sa-wasm: fsImportZip entry "
          + e.name + " is " + e.size
          + " bytes, over maxFileBytes "
          + maxFileBytes + "; nothing imported");
      declared += e.size;
      if (declared > maxTotalBytes)
        throw new Error("sa-wasm: fsImportZip "
          + "uncompressed total over maxTotalBytes "
          + maxTotalBytes + "; nothing imported");
    }
    if (fileCount > maxFiles)
      throw new Error("sa-wasm: fsImportZip "
        + fileCount + " files over maxFiles "
        + maxFiles + "; nothing imported");
    // Decompress + CRC-verify everything before the
    // import preflight, so a corrupt entry refuses
    // the whole archive with nothing imported.
    const fakeEntries = [];
    for (const e of entries) {
      const slash = e.name.replace(/\\/g, "/");
      if (e.dir) {
        const dirName = slash.replace(/\/+$/, "");
        if (!dirName) continue;
        fakeEntries.push({ isFile: false,
          isDirectory: true, mode: e.mode,
          name: dirName.split("/").pop(),
          fullPath: "/" + dirName,
          createReader: () => ({
            readEntries: (ok) => ok([]) }) });
        continue;
      }
      let inflated;
      try {
        inflated = await zipKit.inflateEntry(e,
          Math.min(e.size, maxFileBytes));
      } catch (err) {
        if (String(err && err.message)
            .includes("nothing imported")) throw err;
        throw new Error("sa-wasm: fsImportZip entry "
          + e.name + " failed to decompress: "
          + (err && err.message ? err.message : err)
          + "; nothing imported");
      }
      const data = inflated.data;
      if (data.length !== e.size)
        throw new Error("sa-wasm: fsImportZip entry "
          + e.name + " decompressed to "
          + data.length + " bytes, central directory "
          + "says " + e.size + "; nothing imported");
      if (inflated.crc !== e.crc)
        throw new Error("sa-wasm: fsImportZip entry "
          + e.name + " CRC-32 mismatch (corrupt "
          + "archive); nothing imported");
      fakeEntries.push({ isFile: true,
        isDirectory: false,
        name: slash.split("/").pop(),
        fullPath: "/" + slash,
        file: (ok) => ok({
          name: slash.split("/").pop(),
          symlinkTarget: e.symlink
            ? new TextDecoder().decode(data) : null,
          size: data.length, mode: e.mode,
          lastModified: e.lastModified,
          arrayBuffer: async () =>
            data.slice().buffer }) });
    }
    const res = await ctx.fsImportFiles(fakeEntries,
      options);
    return { ...res, zipEntries: entries.length };
  };
  // authorized fs (cluster 26, hardened cluster 27):
  // real-use face.  Testing and the default face are the
  // simulated localStorage FS above; real use goes through
  // user-authorized File System Access handles
  // (showOpenFilePicker/showDirectoryPicker, Chromium
  // class; elsewhere loud).  Handles (not content) persist
  // in IndexedDB, permission is re-confirmed on restore,
  // files preload into the memory overlay so the
  // synchronous extern faces run unchanged, and
  // fsFlushAuthorized writes dirty files back through
  // createWritable (truncating write, not atomic -- a crash
  // mid-flush can leave a partial file; no temp+rename in
  // the File System Access surface).  Directory preload is
  // capped + exclusion-listed (see fsAuthorizeDirectory);
  // flush is dirty-only with size/mtime conflict detection;
  // deletes are report-only unless confirmed; revoke/clear
  // drops handles, overlay and IDB entries together.
  // Unflushed changes are lost on crash/page close: flush
  // on exit, explicitly, or on a checkpoint timer (host
  // beforeunload can only start, not await, the flush).
  // options.picker / options.indexedDB are injectable for
  // probes (headless cannot show the picker).
  const idbOpen = () => new Promise((resolve, reject) => {
    const idb = opts.indexedDB || globalThis.indexedDB;
    if (!idb) {
      reject(new Error("sa-wasm: IndexedDB unavailable; " +
        "authorized handles cannot persist"));
      return;
    }
    const req = idb.open("sa-fs-handles", 1);
    req.onupgradeneeded = () =>
      req.result.createObjectStore("handles");
    req.onsuccess = () => resolve(req.result);
    req.onerror = () => reject(req.error);
  });
  const idbPut = async (key, val) => {
    const db = await idbOpen();
    return new Promise((resolve, reject) => {
      const tx = db.transaction("handles", "readwrite");
      tx.oncomplete = () => resolve();
      tx.onerror = () => reject(tx.error);
      tx.onabort = () => reject(tx.error ||
        new Error("sa-wasm: IndexedDB transaction aborted"));
      try { tx.objectStore("handles").put(val, key); }
      catch (e) { reject(e); }
    });
  };
  const idbGetAll = async () => {
    const db = await idbOpen();
    return new Promise((resolve, reject) => {
      const out = [];
      const cur = db.transaction("handles")
        .objectStore("handles").openCursor();
      cur.onsuccess = () => {
        const c = cur.result;
        if (c) { out.push([c.key, c.value]); c.continue(); }
        else resolve(out);
      };
      cur.onerror = () => reject(cur.error);
    });
  };
  const idbDelete = async (key) => {
    const db = await idbOpen();
    return new Promise((resolve, reject) => {
      const tx = db.transaction("handles", "readwrite");
      tx.oncomplete = () => resolve();
      tx.onerror = () => reject(tx.error);
      tx.onabort = () => reject(tx.error ||
        new Error("sa-wasm: IndexedDB transaction aborted"));
      try { tx.objectStore("handles").delete(key); }
      catch (e) { reject(e); }
    });
  };
  const authPerm = async (handle, request) => {
    if (!handle.queryPermission) return true;
    let p = await handle.queryPermission({ mode: "readwrite" });
    if (p !== "granted" && request && handle.requestPermission)
      p = await handle.requestPermission({ mode: "readwrite" });
    return p === "granted";
  };
  // Preload caps (cluster 27): defaults bound the memory
  // overlay; per-call options or instantiate options
  // (fsMaxFiles/fsMaxTotalBytes/fsMaxFileBytes) override.
  const authCaps = (options = {}) => {
    const caps = {
      maxFiles: options.maxFiles ?? opts.fsMaxFiles ?? 1000,
      maxTotalBytes: options.maxTotalBytes
        ?? opts.fsMaxTotalBytes ?? 33554432,
      maxFileBytes: options.maxFileBytes
        ?? opts.fsMaxFileBytes ?? 8388608,
    };
    for (const [k, v] of Object.entries(caps))
      if (!(v > 0))
        throw new Error("sa-wasm: preload cap " + k +
          " must be positive, got " + v);
    return caps;
  };
  // Exclusion matches the entry NAME at any depth
  // (cluster 41): nested sub/.git, sub/node_modules
  // etc. are excluded in preload, OPFS load and the
  // external scan alike; {excludeNames} replaces the
  // name set, {includeExcluded:true} disables it.
  // Cluster 42 (komodo): exclusion name matching is
  // folded (NFC + lowercase, so .GIT / Node_Modules are
  // excluded too, file or directory alike), and
  // {allowPaths:[...]} is a path allowlist: an exact
  // path or directory prefix that bypasses exclusion.
  // Ancestors of an allowlisted path are traversed, but
  // non-allowlisted siblings inside an excluded ancestor
  // stay excluded (walks thread `insideExcluded`).
  const authExclude = (options = {}) => {
    const names = new Set((options.includeExcluded ? []
      : (options.excludeNames
         || [".git", "node_modules", "_build", "target",
             "dist", ".next", "__pycache__", ".cache"]))
      .map((n) => foldPathKey(n)));
    // Cluster 43: allowPaths entries are normalized
    // (backslashes, "." / ".." segments, trailing slash,
    // leading slash = root-relative) and matched folded
    // like exclusion names, so allow ".git/config"
    // reaches a ".GIT/config" entry and vice versa (on a
    // case-sensitive volume with both spellings present
    // both are allowed -- folded semantics, disclosed).
    // An entry escaping the root or naming the root
    // itself rejects loud instead of being silently
    // dropped.  Prefix matching keeps the "/" boundary:
    // allow "node_modules" never allows "node_modules2".
    const allow = (options.allowPaths
      || options.includePaths || []).map((a) => {
        const norm = normPath(
          String(a).replace(/\\/g, "/"));
        if (!norm)
          throw new Error("sa-wasm: allowPaths entry "
            + "escapes root or is empty: " + a);
        return foldPathKey(norm);
      });
    const allowed = (path) => {
      const fk = foldPathKey(path);
      return allow.some((a) =>
        fk === a || fk.startsWith(a + "/"));
    };
    const ancestorOfAllow = (path) => {
      const fk = foldPathKey(path);
      return allow.some((a) => a.startsWith(fk + "/"));
    };
    return {
      allowed, ancestorOfAllow,
      has: (name, path) => {
        if (path && allowed(path)) return false;
        if (!names.has(foldPathKey(name))) return false;
        return !(path && ancestorOfAllow(path));
      },
      isExcludedName: (name) =>
        names.has(foldPathKey(name)),
      // Inside an excluded ancestor (entered only to
      // reach an allowlisted path): everything not
      // allowlisted / ancestor-of-allow stays excluded.
      inside: (path) => !allowed(path)
        && !ancestorOfAllow(path),
    };
  };
  // Folded path key (cluster 40): case-insensitive /
  // normalization-insensitive filesystems (macOS APFS,
  // Windows) treat "Collide.txt" and "collide.txt" --
  // and NFC vs NFD spellings -- as the same file, so
  // exact-key collision checks missed them.  Collision
  // detection folds NFC + lowercase (not full Unicode
  // case folding: sharp-s / dotted-I style foldings
  // stay distinct, disclosed).
  const foldPathKey = (p) =>
    String(p).normalize("NFC").toLowerCase();
  const bytesEqual = (a, b) => a.length === b.length
    && a.every((v, i) => v === b[i]);
  const authPreload = async (path, handle, file) => {
    const norm = normPath(path);
    if (!norm)
      throw new Error("sa-wasm: authorized path escapes root: " +
        path);
    const f = file || await handle.getFile();
    const bytes = new Uint8Array(await f.arrayBuffer());
    authHandles.set(norm, handle);
    authResurrected.delete(norm);
    authEmptyAdopted.delete(norm);
    authOverlay.set(norm,
      { dir: false, bytes: bytes.slice(), deleted: false,
        lastModified: validMtime(f.lastModified),
        mode: validMode(f.mode) });
    authBase.set(norm, { size: f.size ?? bytes.length,
      lastModified: f.lastModified ?? null,
      bytes: bytes.slice() });
    if (storage) storage.removeItem(fsPrefix + norm);
    emitFsWatch("create", norm,
      { dir: false, bytes,
        lastModified: validMtime(f.lastModified),
        mode: validMode(f.mode) }, "preload");
    return { path: norm, size: bytes.length };
  };
  const authPersist = async (key, handle, info) => {
    try { await idbPut(key, handle); info.persisted = true; }
    catch (e) {
      info.persisted = false;
      info.persistError = String(e && e.message ? e.message : e);
    }
    return info;
  };
  ctx.fsAuthorizeFile = async (options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsAuthorizeFile needs web mode " +
        "(browser or {webHost:true}); Node uses real fs");
    const picker = options.picker || opts.fsFilePicker
      || globalThis.showOpenFilePicker;
    if (!picker)
      throw new Error("sa-wasm: File System Access unavailable " +
        "(showOpenFilePicker missing; Chromium-class browser " +
        "or inject options.picker)");
    const picked = await picker.call(globalThis,
      options.pickerOptions || {});
    const handle = Array.isArray(picked) ? picked[0] : picked;
    if (!handle)
      throw new Error("sa-wasm: no file authorized");
    if (!await authPerm(handle, true))
      throw new Error("sa-wasm: readwrite permission denied " +
        "for " + handle.name);
    const caps = authCaps(options);
    const file = await handle.getFile();
    const size = file.size ?? 0;
    if (size > caps.maxFileBytes)
      throw new Error("sa-wasm: authorized file " + handle.name +
        " is " + size + " bytes, over maxFileBytes " +
        caps.maxFileBytes + "; not preloaded (raise the cap " +
        "explicitly to accept it)");
    const info = await authPreload(options.path || handle.name,
      handle, file);
    return authPersist(fsPrefix + "file|" + info.path, handle,
      info);
  };
  ctx.fsAuthorizeDirectory = async (options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsAuthorizeDirectory needs " +
        "web mode (browser or {webHost:true})");
    const picker = options.picker || opts.fsDirectoryPicker
      || globalThis.showDirectoryPicker;
    if (!picker)
      throw new Error("sa-wasm: File System Access unavailable " +
        "(showDirectoryPicker missing; Chromium-class browser " +
        "or inject options.picker)");
    const dir = await picker.call(globalThis,
      options.pickerOptions || {});
    if (!dir)
      throw new Error("sa-wasm: no directory authorized");
    if (!await authPerm(dir, true))
      throw new Error("sa-wasm: readwrite permission denied " +
        "for " + dir.name);
    const caps = authCaps(options);
    const exclude = authExclude(options);
    // Scan first (count + total + skipped), preload only
    // after caps pass and the optional confirm hook accepts:
    // over-cap rejects loudly with nothing preloaded, never
    // a silent truncation.  Excluded dirs and single files
    // over maxFileBytes are skipped and listed in the
    // result (not silent either).
    const found = [];
    const foundDirs = [];
    const skipped = [];
    let totalBytes = 0;
    // Cluster 43 type contract: skippedTruncated /
    // excludedTruncated are COUNTS of omitted entries
    // (number, 0 = nothing omitted), never booleans;
    // hasSkippedTruncated / hasExcludedTruncated carry
    // the boolean form.  Caps are non-negative integers
    // (0 = list nothing, count everything; Infinity =
    // unbounded); negative / fractional / NaN reject.
    const maxSkipped = options.maxSkippedPaths ?? 1000;
    if (!(maxSkipped === Infinity
        || (Number.isInteger(maxSkipped)
            && maxSkipped >= 0)))
      throw new Error("sa-wasm: maxSkippedPaths must be "
        + "a non-negative integer, got " + maxSkipped);
    let skippedTruncated = 0;
    const noteSkipped = (item) => {
      if (skipped.length < maxSkipped) skipped.push(item);
      else skippedTruncated++;
    };
    const walk = async (handle, rel, insideExcluded) => {
      for await (const entry of handle.values()) {
        const p = rel ? rel + "/" + entry.name : entry.name;
        const normP = normPath(p) || p;
        if (exclude.has(entry.name, normP)
            || (insideExcluded && exclude.inside(normP))) {
          noteSkipped({ path: p, reason: "excluded" });
          continue;
        }
        if (entry.kind === "directory") {
          foundDirs.push(p);
          // Descending into an excluded-name dir happens
          // only as an allowlist ancestor: children stay
          // excluded unless allowlisted.  An allowlisted
          // dir itself fully includes its subtree.
          const childInside = !exclude.allowed(normP)
            && (insideExcluded
                || exclude.isExcludedName(entry.name));
          await walk(entry, p, childInside);
        } else {
          const file = await entry.getFile();
          const size = file.size ?? 0;
          if (size > caps.maxFileBytes) {
            noteSkipped({ path: p,
              reason: "file-too-large", size });
            continue;
          }
          totalBytes += size;
          found.push({ path: p, handle: entry, file, size });
        }
      }
    };
    await walk(dir, options.path || "");
    if (found.length > caps.maxFiles
        || totalBytes > caps.maxTotalBytes) {
      const e = new Error("sa-wasm: authorized directory " +
        dir.name + " preload over cap: " + found.length +
        " files / " + totalBytes + " bytes (caps " +
        caps.maxFiles + " files / " + caps.maxTotalBytes +
        " bytes); nothing preloaded, " + skipped.length +
        " skipped -- raise caps explicitly or authorize a " +
        "subdirectory");
      e.skipped = skipped;
      e.skippedTruncated = skippedTruncated;
      e.hasSkippedTruncated = skippedTruncated > 0;
      throw e;
    }
    if (options.confirmPreload) {
      const ok = await options.confirmPreload(
        { name: dir.name, files: found.length,
          totalBytes, skipped, skippedTruncated });
      if (!ok)
        throw new Error("sa-wasm: authorized directory " +
          "preload cancelled by confirmPreload; nothing " +
          "preloaded");
    }
    const prefix = normPath(options.path || "") || "";
    authDirHandle = dir;
    authRoots.push({ prefix, handle: dir });
    for (const d of foundDirs) {
      const norm = normPath(d);
      if (norm) {
        authOverlay.set(norm, { dir: true,
          bytes: new Uint8Array(0), deleted: false });
        authBaseDirs.add(norm);
        emitFsWatch("create", norm,
          { dir: true, bytes: new Uint8Array(0),
            lastModified: null, mode: null },
          "preload");
      }
    }
    const files = [];
    for (const f of found)
      files.push(await authPreload(f.path, f.handle, f.file));
    const info = { name: dir.name, files, skipped,
      skippedTruncated,
      hasSkippedTruncated: skippedTruncated > 0,
      totalBytes };
    await authPersist(fsPrefix + "dir|", dir, info);
    for (const f of files)
      await authPersist(fsPrefix + "file|" + f.path,
        authHandles.get(f.path), f);
    return info;
  };
  // OPFS scope (cluster 34): paths preloaded from the
  // origin-private file system; fsOpfsFlush restricts the
  // shared flush machinery to these (plus creations under
  // an OPFS root) so it never writes authorized files.
  const opfsPaths = new Set();
  let opfsLoaded = false;
  // Flush (cluster 27): dirty-only writeback with external
  // conflict detection.  A file changed externally since
  // preload (size or lastModified differs from the base
  // snapshot) is never silently overwritten: flush throws
  // listing conflicts (error.conflicts) and writes nothing,
  // unless {force:true}.  Clean files are skipped
  // (result.skippedClean); clean-but-externally-changed
  // files are reported (result.externalChanges) and left
  // alone.  Files created under an authorized directory
  // root are created on disk (result.created).  Deleted
  // authorized files are report-only (result.pendingDeletes)
  // unless {confirmDeletes:true} really removes them via
  // the parent directory handle.  Rename = created-at-new
  // + pending-delete-at-old.  Directory create/delete
  // propagates through the parent handle too (cluster
  // 38): local mkdir/mkdir_p dirs flush as
  // getDirectoryHandle(name,{create:true}) shallow-first
  // before created files (result.createdDirs); rmdir /
  // remove_dir_all of a preloaded dir is a pending delete
  // like files, confirmed deletes run deepest-first
  // non-recursive removeEntry after file deletes, so a
  // dir with external files left fails loud.  A dir
  // created and removed before flush never existed on
  // disk: its tombstone is dropped, not reported.
  // Accepts a path string or
  // {path, force, confirmDeletes}.
  ctx.fsFlushAuthorized = async (arg) => {
    const options = typeof arg === "string"
      ? { path: arg } : (arg || {});
    const only = options.path ? normPath(options.path) : null;
    if (options.path && !only)
      throw new Error("sa-wasm: authorized path escapes " +
        "root: " + options.path);
    if (!authHandles.size && !authRoots.length)
      throw new Error("sa-wasm: no authorized handles; call " +
        "fsAuthorizeFile/fsAuthorizeDirectory or " +
        "fsRestoreAuthorized first");
    if (only && !authHandles.has(only)
        && !authOverlay.has(only))
      throw new Error("sa-wasm: no authorized handles for " +
        only + "; call fsAuthorizeFile/" +
        "fsAuthorizeDirectory or fsRestoreAuthorized first");
    const opfsOnly = options.opfsOnly === true;
    const inScope = (p) => (!only || p === only)
      && (!opfsOnly || opfsPaths.has(p));
    const plan = [];
    const conflicts = [];
    const skippedClean = [];
    const externalChanges = [];
    const pendingDeletes = [];
    for (const [norm, handle] of authHandles) {
      if (!inScope(norm)) continue;
      const cur = authOverlay.get(norm);
      const base = authBase.get(norm);
      if (!cur || cur.deleted) {
        pendingDeletes.push(norm);
        continue;
      }
      if (cur.dir) continue;
      const dirty = !base || !bytesEqual(cur.bytes, base.bytes);
      let external = false;
      let extSize = null;
      try {
        const f = await handle.getFile();
        extSize = f.size ?? null;
        external = !!base && (extSize !== base.size
          || (base.lastModified !== null
              && (f.lastModified ?? null) !== base.lastModified));
      } catch (e) {
        external = true;
      }
      if (dirty && external && !options.force)
        conflicts.push({ path: norm,
          reason: extSize === null ? "missing-external"
            : "external-modified",
          baseSize: base ? base.size : null,
          externalSize: extSize });
      else if (dirty)
        plan.push({ path: norm, handle, bytes: cur.bytes });
      else if (external) externalChanges.push(norm);
      else skippedClean.push(norm);
    }
    const created = [];
    for (const [norm, ov] of authOverlay) {
      if (only && norm !== only) continue;
      if (ov.deleted || ov.dir) continue;
      if (authHandles.has(norm) || !underAuthRoot(norm))
        continue;
      if (opfsOnly && !authRoots.some((r) => r.opfs
          && (r.prefix === "" || norm === r.prefix
              || norm.startsWith(r.prefix + "/"))))
        continue;
      created.push({ path: norm, bytes: ov.bytes });
    }
    // Directory plan (cluster 38), scope mirrors created
    // files: opfsOnly restricts to OPFS roots.
    const dirInScope = (norm) => underAuthRoot(norm)
      && (!opfsOnly || authRoots.some((r) => r.opfs
        && (r.prefix === "" || norm === r.prefix
            || norm.startsWith(r.prefix + "/"))));
    const createdDirs = [];
    const deletedDirs = [];
    const droppedDirTombstones = [];
    for (const [norm, ov] of authOverlay) {
      if (only && norm !== only) continue;
      if (!ov.dir || !dirInScope(norm)) continue;
      if (!ov.deleted && !authBaseDirs.has(norm))
        createdDirs.push(norm);
      else if (ov.deleted && authBaseDirs.has(norm)) {
        deletedDirs.push(norm);
        pendingDeletes.push(norm);
      } else if (ov.deleted)
        droppedDirTombstones.push(norm);
    }
    const depth = (p) => p.split("/").length;
    createdDirs.sort((a, b) => depth(a) - depth(b)
      || (a < b ? -1 : 1));
    deletedDirs.sort((a, b) => depth(b) - depth(a)
      || (a < b ? -1 : 1));
    const rootFor = (norm) => authRoots.find((r) =>
      (!opfsOnly || r.opfs)
      && (r.prefix === "" || norm.startsWith(r.prefix + "/")));
    const parentHandle = async (norm, create) => {
      const root = rootFor(norm);
      if (!root) return null;
      const rel = root.prefix
        ? norm.slice(root.prefix.length + 1) : norm;
      const segs = rel.split("/");
      let dir = root.handle;
      for (const seg of segs.slice(0, -1)) {
        if (!dir.getDirectoryHandle) return null;
        dir = await dir.getDirectoryHandle(seg,
          create ? { create: true } : undefined);
      }
      return { dir, name: segs[segs.length - 1] };
    };
    // Cluster 40 (lion 98792): the preflight probe alone
    // left a TOCTOU window -- an external file appearing
    // between probe and getFileHandle(create) was still
    // truncated.  Creation now re-probes immediately
    // before create and checks the created handle's size
    // before writing (a pre-existing non-empty file
    // aborts loud, external bytes untouched); the
    // residual window is an external EMPTY file created
    // in the final instant, indistinguishable from a
    // fresh create.  Folded (case/Unicode-normalization)
    // name collisions conflict even under force: writing
    // the exact name would overwrite the folded sibling
    // on case-insensitive filesystems and create an
    // ambiguous pair on case-sensitive ones.
    // Cluster 39: created-path collision preflight.  A file
    // created locally under an authorized/OPFS root used to
    // flush via getFileHandle(create)+truncate, silently
    // overwriting a same-path file added externally since
    // preload.  Probe the parent handle before ANY write:
    // an external file at a locally-created path is a
    // conflict (nothing written) unless {force:true}; a
    // type mismatch (external dir vs local file, external
    // file vs local dir, file blocking a parent segment)
    // conflicts even under force -- it cannot be
    // overwritten into the other kind.
    const isNotFound = (e) => !!e
      && (e.name === "NotFoundError"
        || /notfound/i.test(String(e.message || e)));
    const probeExternal = async (norm) => {
      let parent;
      try { parent = await parentHandle(norm, false); }
      catch (e) {
        return isNotFound(e) ? null
          : { type: "blocked",
              error: String(e && e.message ? e.message : e) };
      }
      if (!parent) return null;
      let blocked = null;
      for (const kind of ["file", "directory"]) {
        const get = kind === "file"
          ? parent.dir.getFileHandle
          : parent.dir.getDirectoryHandle;
        if (!get) continue;
        try {
          const h = await get.call(parent.dir, parent.name);
          return { type: h.kind || kind, handle: h };
        } catch (e) {
          if (!isNotFound(e))
            blocked = String(e && e.message ? e.message : e);
        }
      }
      if (blocked) return { type: "blocked", error: blocked };
      if (parent.dir.values) {
        try {
          for await (const entry of parent.dir.values()) {
            if (entry.name !== parent.name
                && foldPathKey(entry.name)
                   === foldPathKey(parent.name))
              return { type: "folded",
                kind: entry.kind || "file",
                name: entry.name };
          }
        } catch (e) {}
      }
      return null;
    };
    // Cluster 42 (komodo double-dirty): folded pairs
    // among locally-created AND dirty preloaded files
    // conflict zero-write -- flushing both would let
    // the second silently overwrite the first on a
    // case-insensitive volume.  The conflict carries
    // both sizes and contentsDiffer so the consumer
    // can tell the user which side to keep; deleting
    // one side (its bytes remain readable in the
    // overlay snapshot until then) converges.
    const createdFold = new Map();
    for (const c of plan.concat(created).concat(
        createdDirs.map((path) => ({ path })))) {
      const fk = foldPathKey(c.path);
      const prev = createdFold.get(fk);
      if (prev && prev.path !== c.path)
        conflicts.push({ path: c.path,
          reason: "local-folded-duplicate",
          baseSize: null,
          localSize: c.bytes ? c.bytes.length : null,
          collidesSize: prev.bytes
            ? prev.bytes.length : null,
          contentsDiffer: c.bytes && prev.bytes
            ? !bytesEqual(c.bytes, prev.bytes) : null,
          // Cluster 43: identical contents still conflict
          // zero-write -- neither side is written or
          // retained on disk; writing both would create
          // the ambiguous folded pair the guard exists
          // to prevent.  Delete one side (snapshot via
          // fsOverlayFiles first) and retry.
          identicalContents: c.bytes && prev.bytes
            ? bytesEqual(c.bytes, prev.bytes) : null,
          resolution: "delete-one-side",
          externalSize: null,
          collidesWith: prev.path });
      else if (!prev) createdFold.set(fk, c);
    }
    for (const c of created) {
      const ext = await probeExternal(c.path);
      if (!ext) continue;
      if (ext.type === "file" && options.force) continue;
      let externalSize = null;
      if (ext.type === "file" && ext.handle.getFile) {
        try {
          externalSize = (await ext.handle.getFile()).size
            ?? null;
        } catch (e) {}
      }
      conflicts.push({ path: c.path,
        reason: ext.type === "file" ? "external-added"
          : ext.type === "folded" ? "external-added-folded"
          : "external-added-" + ext.type,
        baseSize: null, localSize: c.bytes.length,
        externalSize,
        foldedName: ext.type === "folded" ? ext.name : null });
    }
    for (const norm of createdDirs) {
      const ext = await probeExternal(norm);
      if (!ext || ext.type === "directory") continue;
      conflicts.push({ path: norm,
        reason: ext.type === "folded"
          ? "external-added-folded"
          : "external-added-" + ext.type,
        baseSize: null, localSize: null,
        externalSize: null,
        foldedName: ext.type === "folded" ? ext.name : null });
    }
    // Cluster 41 (lion 98834): a tombstone whose folded
    // sibling appeared externally must not confirm-delete:
    // removeEntry(exact) on a case-insensitive volume
    // could remove the folded file instead.  Preflight
    // before any write; force does not override -- rename
    // or remove the folded sibling first.
    if (options.confirmDeletes) {
      const pendingSet = new Set(pendingDeletes);
      for (const norm of pendingDeletes) {
        let parent = null;
        try { parent = await parentHandle(norm, false); }
        catch (e) {}
        if (!parent || !parent.dir.values) continue;
        try {
          const dirPrefix = norm.includes("/")
            ? norm.slice(0, norm.lastIndexOf("/") + 1) : "";
          for await (const entry of parent.dir.values()) {
            // Cluster 42: both folded siblings pending
            // delete is not a guard hit -- the consumer
            // asked to remove both exact names.
            if (entry.name !== parent.name
                && foldPathKey(entry.name)
                   === foldPathKey(parent.name)
                && !pendingSet.has(dirPrefix + entry.name))
              conflicts.push({ path: norm,
                reason: "delete-folded-sibling",
                baseSize: null, localSize: null,
                externalSize: null,
                foldedName: entry.name });
          }
        } catch (e) {}
      }
    }
    if (conflicts.length) {
      const e = new Error("sa-wasm: authorized flush " +
        "conflict: " + conflicts.map((c) => c.path + " (" +
          c.reason + ")").join(", ") +
        "; nothing written -- fsCheckExternal() to " +
        "inspect, fsReloadExternal() to take the " +
        "external version, or flush {force:true} to " +
        "overwrite");
      e.conflicts = conflicts;
      throw e;
    }
    const flushed = [];
    const resurrectedPaths = [];
    const writeBack = async (norm, handle, bytes, isNew,
        emptyAdoptionPossible) => {
      if (!await authPerm(handle, true))
        throw new Error("sa-wasm: readwrite permission " +
          "denied flushing " + norm);
      const writable = await handle.createWritable();
      await writable.write(bytes);
      await writable.close();
      let size = bytes.length, lastModified = null;
      try {
        const f = await handle.getFile();
        size = f.size ?? size;
        lastModified = f.lastModified ?? null;
      } catch (e) {}
      authHandles.set(norm, handle);
      authBase.set(norm,
        { size, lastModified, bytes: bytes.slice() });
      const entry = isNew
        ? { path: norm, size: bytes.length, created: true }
        : { path: norm, size: bytes.length };
      // Cluster 41: a created file whose pre-write size
      // was 0 may have adopted an external empty file
      // from the final TOCTOU instant; attribution is
      // unknowable, so say so on the entry instead of
      // silently claiming a fresh create.
      if (emptyAdoptionPossible) {
        entry.emptyAdoptionPossible = true;
        authEmptyAdopted.add(norm);
      }
      if (authResurrected.has(norm)) {
        entry.resurrected = true;
        // Cluster 42: marker retained until the flush
        // SUCCEEDS (cleared in the final sweep); an
        // abort later in this flush must not consume
        // it, or dirty()/retry would never report the
        // resurrection.
        if (!resurrectedPaths.includes(norm))
          resurrectedPaths.push(norm);
      }
      flushed.push(entry);
    };
    for (const w of plan)
      await writeBack(w.path, w.handle, w.bytes, false);
    for (const norm of droppedDirTombstones)
      authOverlay.delete(norm);
    const createdDirPaths = [];
    for (const norm of createdDirs) {
      const ext = await probeExternal(norm);
      if (ext && ext.type !== "directory") {
        const e = new Error("sa-wasm: authorized flush "
          + "conflict: " + norm + " (external-added"
          + (ext.type === "folded" ? "-folded" : "-" + ext.type)
          + " appeared during flush); directory not "
          + "created -- fsCheckExternal() to inspect");
        e.conflicts = [{ path: norm,
          reason: ext.type === "folded"
            ? "external-added-folded"
            : "external-added-" + ext.type,
          foldedName: ext.type === "folded" ? ext.name : null }];
        e.flushed = flushed;
        e.createdDirs = createdDirPaths.slice();
        e.resurrected = [...new Set(resurrectedPaths
          .concat([...authResurrected].filter(inScope)))];
        e.emptyAdoptionPossible =
          [...authEmptyAdopted].filter(inScope);
        throw e;
      }
      const parent = await parentHandle(norm, true);
      if (!parent || !parent.dir.getDirectoryHandle)
        throw new Error("sa-wasm: cannot create directory "
          + norm + " under authorized directory (no "
          + "getDirectoryHandle on parent)");
      await parent.dir.getDirectoryHandle(parent.name,
        { create: true });
      authBaseDirs.add(norm);
      createdDirPaths.push(norm);
    }
    const createdPaths = [];
    for (const c of created) {
      const ext = await probeExternal(c.path);
      if (ext && !(ext.type === "file" && options.force)) {
        const e = new Error("sa-wasm: authorized flush "
          + "conflict: " + c.path + " (external-added"
          + (ext.type === "folded" ? "-folded"
             : ext.type === "file" ? "" : "-" + ext.type)
          + " appeared during flush); not written -- "
          + "fsCheckExternal() to inspect, or flush "
          + "{force:true} to overwrite an exact-name file");
        e.conflicts = [{ path: c.path,
          reason: ext.type === "folded"
            ? "external-added-folded"
            : ext.type === "file" ? "external-added"
            : "external-added-" + ext.type,
          foldedName: ext.type === "folded" ? ext.name : null }];
        e.flushed = flushed;
        e.createdDirs = createdDirPaths.slice();
        e.created = createdPaths.slice();
        e.resurrected = [...new Set(resurrectedPaths
          .concat([...authResurrected].filter(inScope)))];
        e.emptyAdoptionPossible =
          [...authEmptyAdopted].filter(inScope);
        throw e;
      }
      const parent = await parentHandle(c.path, true);
      if (!parent || !parent.dir.getFileHandle)
        throw new Error("sa-wasm: cannot create " + c.path +
          " under authorized directory (no " +
          "getFileHandle on parent)");
      const handle = await parent.dir.getFileHandle(
        parent.name, { create: true });
      let preSize = null;
      if (!options.force && handle.getFile) {
        try {
          preSize = (await handle.getFile()).size ?? null;
        } catch (e) {}
        if (preSize !== null && preSize > 0) {
          const e = new Error("sa-wasm: authorized flush "
            + "conflict: " + c.path + " (external-added "
            + "appeared during flush, " + preSize
            + " bytes); not written -- fsCheckExternal() "
            + "to inspect, or flush {force:true} to "
            + "overwrite");
          e.conflicts = [{ path: c.path,
            reason: "external-added", baseSize: null,
            localSize: c.bytes.length,
            externalSize: preSize }];
          e.flushed = flushed;
          e.createdDirs = createdDirPaths.slice();
          e.created = createdPaths.slice();
          e.resurrected = [...new Set(resurrectedPaths
          .concat([...authResurrected].filter(inScope)))];
        e.emptyAdoptionPossible =
          [...authEmptyAdopted].filter(inScope);
          throw e;
        }
      }
      await writeBack(c.path, handle, c.bytes, true,
        !options.force && preSize === 0);
      if (opfsOnly) opfsPaths.add(c.path);
      createdPaths.push(c.path);
      await authPersist(fsPrefix + "file|" + c.path, handle,
        {});
    }
    const deleted = [];
    const alreadyMissing = [];
    if (options.confirmDeletes) {
      // Cluster 43: re-probe immediately before each
      // removeEntry.  The preflight alone left a window
      // where a folded sibling recreated externally
      // mid-delete (e.g. between the two halves of a
      // folded double-delete) or external edits to the
      // exact file would be removed unseen.  A recheck
      // hit aborts with error.deleted (already removed,
      // markers retired) + error.pendingDeletes (the
      // rest, tombstones retained) so a retry after
      // resolving converges instead of re-deleting or
      // being guard-blocked by its own first half.  An
      // exact file already gone externally converges as
      // alreadyMissing instead of a NotFound abort.
      // {force:true} overrides the external-modified
      // recheck, never the folded-sibling one.
      const remaining = new Set(pendingDeletes);
      const deleteAbort = (norm, reason, foldedName) => {
        const e = new Error("sa-wasm: authorized flush "
          + "delete aborted: " + norm + " (" + reason
          + "); already deleted: "
          + (deleted.join(", ") || "none")
          + "; still pending: "
          + [...remaining].join(", ")
          + " -- resolve and retry confirmDeletes");
        e.conflicts = [{ path: norm, reason,
          foldedName: foldedName || null }];
        e.deleted = deleted.slice();
        e.alreadyMissing = alreadyMissing.slice();
        e.pendingDeletes = [...remaining];
        e.flushed = flushed;
        e.created = createdPaths.slice();
        e.createdDirs = createdDirPaths.slice();
        return e;
      };
      const retireDeleted = (norm) => {
        remaining.delete(norm);
        opfsPaths.delete(norm);
        authHandles.delete(norm);
        authBase.delete(norm);
        authOverlay.delete(norm);
        authResurrected.delete(norm);
        authEmptyAdopted.delete(norm);
      };
      for (const norm of pendingDeletes) {
        if (deletedDirs.includes(norm)) continue;
        const parent = await parentHandle(norm, false);
        if (!parent || !parent.dir.removeEntry)
          throw deleteAbort(norm, "delete-no-parent-handle");
        if (parent.dir.values) {
          const dirPrefix = norm.includes("/")
            ? norm.slice(0, norm.lastIndexOf("/") + 1) : "";
          try {
            for await (const entry of parent.dir.values())
              if (entry.name !== parent.name
                  && foldPathKey(entry.name)
                     === foldPathKey(parent.name)
                  && !remaining.has(dirPrefix + entry.name))
                throw deleteAbort(norm,
                  "delete-folded-sibling", entry.name);
          } catch (e) {
            if (e && e.conflicts) throw e;
          }
        }
        const handle = authHandles.get(norm);
        const base = authBase.get(norm);
        let missingExternal = false;
        if (handle && base && handle.getFile) {
          try {
            const f = await handle.getFile();
            if (!options.force
                && ((f.size ?? null) !== base.size
                    || (base.lastModified !== null
                        && (f.lastModified ?? null)
                           !== base.lastModified)))
              throw deleteAbort(norm,
                "delete-external-modified");
          } catch (e) {
            if (e && e.conflicts) throw e;
            missingExternal = true;
          }
        }
        if (missingExternal) {
          retireDeleted(norm);
          try {
            await idbDelete(fsPrefix + "file|" + norm);
          } catch (e) {}
          alreadyMissing.push(norm);
          deleted.push(norm);
          continue;
        }
        try {
          await parent.dir.removeEntry(parent.name);
        } catch (e) {
          if (isNotFound(e)) {
            retireDeleted(norm);
            alreadyMissing.push(norm);
            deleted.push(norm);
            continue;
          }
          throw deleteAbort(norm,
            "delete-failed: "
            + String(e && e.message ? e.message : e));
        }
        retireDeleted(norm);
        try {
          await idbDelete(fsPrefix + "file|" + norm);
        } catch (e) {}
        deleted.push(norm);
      }
      for (const norm of deletedDirs) {
        const parent = await parentHandle(norm, false);
        if (!parent || !parent.dir.removeEntry)
          throw deleteAbort(norm, "delete-no-parent-handle");
        // Non-recursive: external files left inside make
        // removeEntry reject loud, dir stays pending.
        try {
          await parent.dir.removeEntry(parent.name);
        } catch (e) {
          if (isNotFound(e)) {
            remaining.delete(norm);
            authBaseDirs.delete(norm);
            authOverlay.delete(norm);
            authResurrected.delete(norm);
            alreadyMissing.push(norm);
            deleted.push(norm);
            continue;
          }
          throw deleteAbort(norm,
            "delete-failed: "
            + String(e && e.message ? e.message : e));
        }
        remaining.delete(norm);
        authBaseDirs.delete(norm);
        authOverlay.delete(norm);
        authResurrected.delete(norm);
        deleted.push(norm);
      }
    }
    for (const norm of [...authResurrected]) {
      if (!inScope(norm)) continue;
      const ov = authOverlay.get(norm);
      if (!ov || ov.deleted) {
        authResurrected.delete(norm);
        continue;
      }
      if (resurrectedPaths.includes(norm)) {
        authResurrected.delete(norm);
        continue;
      }
      // Clean resurrection: recreation cancelled the
      // pending delete and content matches base (file)
      // or the dir simply exists again; nothing to
      // write, but report it instead of staying silent.
      resurrectedPaths.push(norm);
      authResurrected.delete(norm);
    }
    flushed.resurrected = resurrectedPaths;
    flushed.emptyAdoptionPossible =
      [...authEmptyAdopted].filter(inScope);
    for (const norm of flushed.emptyAdoptionPossible)
      authEmptyAdopted.delete(norm);
    flushed.skippedClean = skippedClean;
    flushed.externalChanges = externalChanges;
    flushed.pendingDeletes = options.confirmDeletes
      ? [] : pendingDeletes;
    flushed.deleted = deleted;
    flushed.alreadyMissing = alreadyMissing;
    flushed.created = createdPaths;
    flushed.createdDirs = createdDirPaths;
    flushed.deletedDirs = options.confirmDeletes
      ? deletedDirs : [];
    flushed.pendingDeleteDirs = options.confirmDeletes
      ? [] : deletedDirs;
    return flushed;
  };
  // Cluster 37: external-change inspection + reload.
  // Flush conflict (cluster 27) previously left only
  // force-overwrite or re-authorize/restore -- and
  // re-preload silently discards local dirty edits.
  // fsCheckExternal scans authorized/OPFS handles
  // (size/mtime vs base snapshot, same detection as
  // flush) with no writes and no overlay mutation:
  // conflicts = dirty+external, externalChanges =
  // clean+external, missing = getFile failed,
  // pendingDeletes, dirty = local-only edits.
  // fsReloadExternal takes the external version into
  // overlay+base: clean files reload freely; dirty or
  // pending-delete files are refused (listed, local
  // version kept) unless {discardDirty:true} -- the
  // explicit user choice to drop local edits.  Missing
  // external files are listed and never delete the
  // overlay.  Over-cap reload candidates reject loud
  // before anything is reloaded.  Arg: path string or
  // {path, opfsOnly, discardDirty, maxFileBytes}.
  // Cluster 39: externally ADDED files/dirs under an
  // authorized/OPFS root were invisible (check/reload
  // only knew preloaded handles) and a locally-created
  // file flushing onto an external same-path addition
  // silently overwrote it.  The scan now also walks the
  // roots (same exclusion list as preload;
  // {maxScanEntries} bounds the walk, default 10000,
  // over-bound rejects loud instead of a silent partial
  // scan): unknown external files/dirs are
  // addedExternal/addedExternalDirs, colliding with a
  // local creation/tombstone/simulated entry is a
  // conflict, reload loads clean additions into
  // overlay+base (dirs shallow-first) and refuses
  // collisions unless discardDirty.
  const authExternalScan = async (options) => {
    const only = options.path ? normPath(options.path)
      : null;
    if (options.path && !only)
      throw new Error("sa-wasm: authorized path escapes " +
        "root: " + options.path);
    if (!authHandles.size && !authRoots.length)
      throw new Error("sa-wasm: no authorized handles; " +
        "call fsAuthorizeFile/fsAuthorizeDirectory, " +
        "fsRestoreAuthorized or fsOpfsLoad first");
    const opfsOnly = options.opfsOnly === true;
    const rows = [];
    for (const [norm, handle] of authHandles) {
      if (only && norm !== only) continue;
      if (opfsOnly && !opfsPaths.has(norm)) continue;
      const cur = authOverlay.get(norm);
      const base = authBase.get(norm);
      const deleted = !cur || cur.deleted === true;
      const dirty = !deleted && !cur.dir
        && (!base || !bytesEqual(cur.bytes, base.bytes));
      let file = null, missing = false, error = null;
      try { file = await handle.getFile(); }
      catch (e) {
        missing = true;
        error = String(e && e.message ? e.message : e);
      }
      const externalSize = file ? (file.size ?? null)
        : null;
      const external = missing || (!!base && !!file
        && (externalSize !== base.size
          || (base.lastModified !== null
            && (file.lastModified ?? null)
              !== base.lastModified)));
      rows.push({ path: norm, handle, cur, base, dirty,
        deleted, dir: !!(cur && cur.dir), external,
        missing, error, externalSize,
        localSize: cur && !cur.dir ? cur.bytes.length
          : null,
        baseSize: base ? base.size : null,
        opfs: opfsPaths.has(norm) });
    }
    const added = [], addedDirs = [];
    const seenAdded = new Set();
    const exclude = authExclude(options);
    const maxScan = options.maxScanEntries ?? 10000;
    if (!(maxScan > 0))
      throw new Error("sa-wasm: maxScanEntries must be " +
        "positive, got " + maxScan);
    let scanned = 0;
    let excluded = 0;
    const maxExcludedPaths =
      options.maxExcludedPaths ?? 100;
    if (!(maxExcludedPaths === Infinity
        || (Number.isInteger(maxExcludedPaths)
            && maxExcludedPaths >= 0)))
      throw new Error("sa-wasm: maxExcludedPaths must "
        + "be a non-negative integer, got "
        + maxExcludedPaths);
    const excludedPaths = [];
    let excludedTruncated = 0;
    const noteExcluded = (path) => {
      excluded++;
      if (excludedPaths.length < maxExcludedPaths)
        excludedPaths.push(path);
      else excludedTruncated++;
    };
    const inOnly = (norm) => !only || norm === only
      || norm.startsWith(only + "/");
    // Cluster 40: collision is folded (case/Unicode
    // normalization) and ancestor-aware -- an external
    // addition under a locally tombstoned or
    // file-blocked ancestor collides too, so reload
    // never loads children into a deleted parent.
    const localFold = new Map();
    const noteLocal = (path) => {
      const fk = foldPathKey(path);
      if (!localFold.has(fk)) localFold.set(fk, path);
    };
    for (const path of authOverlay.keys()) noteLocal(path);
    for (const path of authHandles.keys()) noteLocal(path);
    for (const path of authBaseDirs) noteLocal(path);
    if (storage) {
      for (let i = 0; i < storage.length; i++) {
        const k = storage.key(i);
        if (k && k.startsWith(fsPrefix))
          noteLocal(k.slice(fsPrefix.length));
      }
    }
    const collides = (norm) => {
      const ov = authOverlay.get(norm);
      if (ov) return true;
      if (storage
          && storage.getItem(fsPrefix + norm) !== null
          && storage.getItem(fsPrefix + norm) !== undefined)
        return true;
      const segs = norm.split("/");
      for (let i = 1; i < segs.length; i++) {
        const anc = authOverlay.get(
          segs.slice(0, i).join("/"));
        if (anc && (anc.deleted || !anc.dir)) return true;
      }
      return false;
    };
    const ancestorBlocked = (norm) => {
      const segs = norm.split("/");
      for (let i = 1; i < segs.length; i++) {
        const anc = authOverlay.get(
          segs.slice(0, i).join("/"));
        if (anc && anc.deleted) return "deleted";
        if (anc && !anc.dir) return "file";
      }
      return null;
    };
    const foldedCollides = (norm) => {
      const hit = localFold.get(foldPathKey(norm));
      return hit !== undefined && hit !== norm ? hit : null;
    };
    const walk = async (handle, rel, opfs,
        insideExcluded) => {
      if (!handle.values) return;
      for await (const entry of handle.values()) {
        const entryNorm = rel
          ? rel + "/" + entry.name : entry.name;
        // Excluded entries are neither descended nor
        // counted in scanned (cluster 40): a huge .git
        // must not eat the scan bound for real entries.
        // Matching is by entry NAME at any depth
        // (cluster 41): a nested sub/.git or
        // sub/node_modules is excluded too, not only
        // top-level ones.  Excluded entries still cost
        // one values() step each at their parent level
        // (unbounded excluded siblings = linear parent
        // walk), tallied in `excluded` for visibility.
        if (exclude.has(entry.name, entryNorm)
            || (insideExcluded
                && exclude.inside(entryNorm))) {
          noteExcluded(entryNorm); continue;
        }
        if (++scanned > maxScan)
          throw new Error("sa-wasm: external scan over " +
            "maxScanEntries " + maxScan + " under " +
            (rel || "(root)") + "; nothing scanned " +
            "partially -- raise maxScanEntries or scan " +
            "a subdirectory {path}");
        const norm = rel ? rel + "/" + entry.name
          : entry.name;
        if (entry.kind === "directory") {
          const ov = authOverlay.get(norm);
          const known = authBaseDirs.has(norm)
            || (ov && ov.dir && !ov.deleted);
          if (!known && inOnly(norm)
              && !seenAdded.has(norm)) {
            seenAdded.add(norm);
            const folded = foldedCollides(norm);
            addedDirs.push({ path: norm, opfs,
              collidesLocal: collides(norm) || !!folded,
              foldedWith: folded,
              parentBlocked: ancestorBlocked(norm) });
            noteLocal(norm);
          }
          const childInside =
            !exclude.allowed(norm)
            && (insideExcluded
                || exclude.isExcludedName(entry.name));
          await walk(entry, norm, opfs, childInside);
        } else if (!authHandles.has(norm) && inOnly(norm)
            && !seenAdded.has(norm)) {
          seenAdded.add(norm);
          const ov = authOverlay.get(norm);
          let file = null, error = null;
          try { file = await entry.getFile(); }
          catch (e) {
            error = String(e && e.message ? e.message : e);
          }
          const folded = foldedCollides(norm);
          added.push({ path: norm, handle: entry, opfs,
            externalSize: file ? (file.size ?? null) : null,
            error,
            collidesLocal: collides(norm) || !!folded,
            foldedWith: folded,
            parentBlocked: ancestorBlocked(norm),
            deleted: !!(ov && ov.deleted),
            dirCollision: !!(ov && ov.dir && !ov.deleted),
            localSize: ov && !ov.dir && !ov.deleted
              ? ov.bytes.length : null });
          noteLocal(norm);
        }
      }
    };
    for (const root of authRoots) {
      if (opfsOnly && !root.opfs) continue;
      await walk(root.handle, root.prefix || "",
        root.opfs === true);
    }
    added.sort((a, b) => a.path < b.path ? -1 : 1);
    addedDirs.sort((a, b) => a.path < b.path ? -1 : 1);
    if (only && !authHandles.has(only)
        && !added.some((a) => a.path === only)
        && !addedDirs.some((a) => a.path === only)
        && !rows.length)
      throw new Error("sa-wasm: no authorized handles " +
        "for " + only);
    return { rows, added, addedDirs, scanned, excluded,
      excludedPaths, excludedTruncated };
  };
  ctx.fsCheckExternal = async (arg) => {
    const options = typeof arg === "string"
      ? { path: arg } : (arg || {});
    const { rows, added, addedDirs, scanned, excluded,
      excludedPaths, excludedTruncated } =
      await authExternalScan(options);
    const view = (r) => ({ path: r.path, opfs: r.opfs,
      dirty: r.dirty, deleted: r.deleted,
      reason: r.missing ? "missing-external"
        : "external-modified",
      baseSize: r.baseSize, localSize: r.localSize,
      externalSize: r.externalSize, error: r.error });
    const addedView = (a) => ({ path: a.path,
      opfs: a.opfs, collidesLocal: a.collidesLocal,
      reason: a.foldedWith ? "external-added-folded"
        : "external-added",
      foldedWith: a.foldedWith || null, baseSize: null,
      localSize: a.localSize,
      externalSize: a.externalSize, error: a.error });
    return {
      checked: rows.length,
      scanned,
      excluded,
      excludedPaths,
      excludedTruncated,
      hasExcludedTruncated: excludedTruncated > 0,
      conflicts: rows.filter((r) => r.external
        && (r.dirty || r.deleted)).map(view)
        .concat(added.filter((a) => a.collidesLocal)
          .map(addedView)),
      externalChanges: rows.filter((r) => r.external
        && !r.dirty && !r.deleted && !r.missing)
        .map(view),
      missing: rows.filter((r) => r.missing).map(view),
      pendingDeletes: rows.filter((r) => r.deleted)
        .map((r) => r.path),
      dirty: rows.filter((r) => r.dirty && !r.external)
        .map((r) => r.path),
      addedExternal: added.map(addedView),
      addedExternalDirs: addedDirs.map((a) => a.path),
    };
  };
  ctx.fsReloadExternal = async (arg) => {
    const options = typeof arg === "string"
      ? { path: arg } : (arg || {});
    const caps = authCaps(options);
    const { rows, added, addedDirs } =
      await authExternalScan(options);
    const discard = options.discardDirty === true;
    const plan = [], refused = [], missing = [];
    const overCap = (path, size, opfs) => {
      const limit = options.maxFileBytes
        ?? (opfs ? 67108864 : caps.maxFileBytes);
      if (size !== null && size > limit)
        throw new Error("sa-wasm: external file " + path
          + " is " + size + " bytes, over "
          + "maxFileBytes " + limit
          + "; nothing reloaded");
    };
    for (const r of rows) {
      if (r.missing) { missing.push(r.path); continue; }
      if (!r.external || r.dir) continue;
      if ((r.dirty || r.deleted) && !discard) {
        refused.push({ path: r.path,
          reason: r.deleted ? "pending-delete"
            : "dirty-local" });
        continue;
      }
      overCap(r.path, r.externalSize, r.opfs);
      plan.push(r);
    }
    // Cluster 40: a refused parent dir refuses its
    // children too (never load into a colliding /
    // tombstoned parent), and folded collisions refuse
    // even under discardDirty -- loading them would
    // create an ambiguous folded pair (and a later
    // confirmDeletes of the exact-name tombstone could
    // remove the folded file on case-insensitive
    // filesystems).  Rename one side to resolve.
    const addedPlan = [], addedDirPlan = [];
    addedDirs.sort((x, y) =>
      x.path.split("/").length - y.path.split("/").length
      || (x.path < y.path ? -1 : 1));
    const refusedDirs = [];
    const underRefused = (path) => refusedDirs.some(
      (d) => path.startsWith(d + "/"));
    for (const a of addedDirs) {
      if (underRefused(a.path)) {
        refused.push({ path: a.path,
          reason: "external-added-parent-refused" });
        refusedDirs.push(a.path);
        continue;
      }
      if (a.parentBlocked
          && !addedDirPlan.some((d) =>
               a.path.startsWith(d.path + "/"))) {
        refused.push({ path: a.path,
          reason: "external-added-parent-"
            + a.parentBlocked });
        refusedDirs.push(a.path);
        continue;
      }
      if (a.foldedWith) {
        refused.push({ path: a.path,
          reason: "external-added-folded",
          foldedWith: a.foldedWith });
        refusedDirs.push(a.path);
        continue;
      }
      if (a.collidesLocal && !discard) {
        refused.push({ path: a.path,
          reason: "external-added-collides-local" });
        refusedDirs.push(a.path);
        continue;
      }
      addedDirPlan.push(a);
    }
    const plannedDirs = new Set(
      addedDirPlan.map((a) => a.path));
    const parentPlanned = (path) => {
      const segs = path.split("/");
      for (let i = 1; i < segs.length; i++)
        if (plannedDirs.has(segs.slice(0, i).join("/")))
          return true;
      return false;
    };
    for (const a of added) {
      if (a.error) { missing.push(a.path); continue; }
      if (underRefused(a.path)) {
        refused.push({ path: a.path,
          reason: "external-added-parent-refused" });
        continue;
      }
      if (a.parentBlocked && !parentPlanned(a.path)) {
        refused.push({ path: a.path,
          reason: "external-added-parent-"
            + a.parentBlocked });
        continue;
      }
      if (a.foldedWith) {
        refused.push({ path: a.path,
          reason: "external-added-folded",
          foldedWith: a.foldedWith });
        continue;
      }
      if (a.collidesLocal && !discard
          && !parentPlanned(a.path)) {
        refused.push({ path: a.path,
          reason: "external-added-collides-local" });
        continue;
      }
      overCap(a.path, a.externalSize, a.opfs);
      addedPlan.push(a);
    }
    const depth = (path) => path.split("/").length;
    addedDirPlan.sort((a, b) => depth(a.path)
      - depth(b.path) || (a.path < b.path ? -1 : 1));
    const loadedDirs = [];
    for (const a of addedDirPlan) {
      authResurrected.delete(a.path);
      authOverlay.set(a.path, { dir: true,
        bytes: new Uint8Array(0), deleted: false });
      authBaseDirs.add(a.path);
      if (storage) storage.removeItem(fsPrefix + a.path);
      emitFsWatch("create", a.path,
        { dir: true, bytes: new Uint8Array(0),
          lastModified: null, mode: null },
        "external");
      loadedDirs.push(a.path);
    }
    const reloaded = [];
    for (const r of plan) {
      // Cluster 43: taking the external version retires
      // resurrected / emptyAdoptionPossible markers for
      // the path (discardDirty included) -- no stale
      // attention after the consumer chose external.
      authResurrected.delete(r.path);
      authEmptyAdopted.delete(r.path);
      const f = await r.handle.getFile();
      const bytes = new Uint8Array(await f.arrayBuffer());
      authOverlay.set(r.path, { dir: false,
        bytes: bytes.slice(), deleted: false,
        lastModified: validMtime(f.lastModified),
        mode: validMode(f.mode) });
      authBase.set(r.path, { size: f.size ?? bytes.length,
        lastModified: f.lastModified ?? null,
        bytes: bytes.slice() });
      if (storage) storage.removeItem(fsPrefix + r.path);
      emitFsWatch(r.deleted ? "create" : "modify",
        r.path,
        { dir: false, bytes,
          lastModified: validMtime(f.lastModified),
          mode: validMode(f.mode) }, "external");
      reloaded.push({ path: r.path, size: bytes.length,
        discardedDirty: r.dirty || r.deleted });
    }
    for (const a of addedPlan) {
      const info = await authPreload(a.path, a.handle);
      if (a.opfs) opfsPaths.add(a.path);
      else await authPersist(fsPrefix + "file|" + a.path,
        a.handle, {});
      reloaded.push({ path: a.path, size: info.size,
        added: true, discardedDirty: a.collidesLocal });
    }
    return { reloaded, refused, missing,
      addedDirs: loadedDirs, checked: rows.length };
  };
  ctx.fsRestoreAuthorized = async (options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsRestoreAuthorized needs " +
        "web mode (browser or {webHost:true})");
    const caps = authCaps(options);
    const restored = [];
    const skipped = [];
    for (const [key, handle] of await idbGetAll()) {
      if (!String(key).startsWith(fsPrefix)) continue;
      const rest = String(key).slice(fsPrefix.length);
      if (rest === "dir|") {
        if (await authPerm(handle,
            options.requestPermission === true)) {
          authDirHandle = handle;
          const prefix = normPath(options.path || "") || "";
          if (!authRoots.some((r) => r.handle === handle))
            authRoots.push({ prefix, handle });
        } else skipped.push("(directory)");
        continue;
      }
      if (!rest.startsWith("file|")) continue;
      const path = rest.slice(5);
      if (!await authPerm(handle,
          options.requestPermission === true)) {
        skipped.push(path);
        continue;
      }
      const file = await handle.getFile();
      if ((file.size ?? 0) > caps.maxFileBytes) {
        skipped.push(path + " (over maxFileBytes)");
        continue;
      }
      restored.push(await authPreload(path, handle, file));
    }
    return { restored, skipped,
      directory: authDirHandle ? authDirHandle.name : null };
  };
  // Revoke/clear (cluster 27): drop handles, memory overlay
  // and IndexedDB entries together (plus any localStorage
  // residue at those paths).  With a path, only that file;
  // without, everything including the directory root.
  // Memory is cleared even if IndexedDB delete fails
  // (reported as idbError, not silently kept).
  ctx.fsRevokeAuthorized = async (path) => {
    if (!webMode())
      throw new Error("sa-wasm: fsRevokeAuthorized needs " +
        "web mode (browser or {webHost:true})");
    const only = path ? normPath(path) : null;
    if (path && !only)
      throw new Error("sa-wasm: authorized path escapes " +
        "root: " + path);
    const targets = only ? [only]
      : [...new Set([...authHandles.keys(),
                      ...authOverlay.keys()])];
    const revoked = [];
    let idbError = null;
    for (const norm of targets) {
      authResurrected.delete(norm);
      authEmptyAdopted.delete(norm);
      opfsPaths.delete(norm);
      const prevOv = authOverlay.get(norm);
      const had = authHandles.delete(norm)
        || authOverlay.delete(norm);
      authBase.delete(norm);
      authBaseDirs.delete(norm);
      authOverlay.delete(norm);
      if (storage) storage.removeItem(fsPrefix + norm);
      try {
        await idbDelete(fsPrefix + "file|" + norm);
      } catch (e) {
        idbError = String(e && e.message ? e.message : e);
      }
      if (prevOv && !prevOv.deleted)
        emitFsWatch("delete", norm, prevOv, "revoke");
      if (had || only) revoked.push(norm);
    }
    let directoryCleared = false;
    if (!only) {
      authResurrected.clear();
      authEmptyAdopted.clear();
      authBaseDirs.clear();
      opfsPaths.clear();
      opfsLoaded = false;
      directoryCleared = authRoots.length > 0
        || !!authDirHandle;
      authRoots.length = 0;
      authDirHandle = null;
      try { await idbDelete(fsPrefix + "dir|"); }
      catch (e) {
        idbError = String(e && e.message ? e.message : e);
      }
    }
    return { revoked, directoryCleared, idbError };
  };
  ctx.fsClearAuthorized = () => ctx.fsRevokeAuthorized();
  // OPFS large-file layer (cluster 34): the simulated
  // localStorage FS caps out around 5MB/origin and the
  // authorized face needs a user gesture; OPFS
  // (navigator.storage.getDirectory) is origin-private,
  // quota is GB-class (see fsStorageEstimate), no gesture.
  // Async like the authorized face: fsOpfsLoad preloads
  // into the same memory overlay (never localStorage),
  // sync extern faces run unchanged, fsOpfsFlush writes
  // dirty files back through the shared dirty/conflict/
  // delete machinery restricted to OPFS scope.  Caps
  // default larger than authorized preload (64MiB/file,
  // 256MiB total, 1000 files) because the overlay is
  // memory-bound; over-cap rejects loudly, nothing
  // preloaded, skipped listed.  options.opfsRoot /
  // options.storageManager injectable for probes.
  // Revoke/clear drops the overlay only; OPFS content
  // persists on disk and reloads on the next fsOpfsLoad.
  ctx.fsOpfsLoad = async (options = {}) => {
    if (!webMode())
      throw new Error("sa-wasm: fsOpfsLoad needs web mode " +
        "(browser or {webHost:true}); Node uses real fs");
    let root = options.opfsRoot || opts.opfsRoot || null;
    if (!root) {
      const sm = options.storageManager || opts.storageManager
        || (globalThis.navigator && navigator.storage);
      if (!sm || !sm.getDirectory)
        throw new Error("sa-wasm: OPFS unavailable " +
          "(navigator.storage.getDirectory missing; " +
          "inject options.opfsRoot)");
      root = await sm.getDirectory();
    }
    let dir = root;
    if (options.subdir) {
      for (const seg of String(options.subdir).split("/")) {
        if (!seg || seg === ".") continue;
        if (seg === "..")
          throw new Error("sa-wasm: OPFS subdir escapes " +
            "root: " + options.subdir);
        dir = await dir.getDirectoryHandle(seg,
          options.createSubdir ? { create: true } : undefined);
      }
    }
    const caps = authCaps({
      maxFiles: options.maxFiles,
      maxTotalBytes: options.maxTotalBytes
        ?? opts.fsMaxTotalBytes ?? 268435456,
      maxFileBytes: options.maxFileBytes
        ?? opts.fsMaxFileBytes ?? 67108864,
    });
    const exclude = authExclude(options);
    const found = [];
    const foundDirs = [];
    const skipped = [];
    let totalBytes = 0;
    // Cluster 43 type contract: skippedTruncated /
    // excludedTruncated are COUNTS of omitted entries
    // (number, 0 = nothing omitted), never booleans;
    // hasSkippedTruncated / hasExcludedTruncated carry
    // the boolean form.  Caps are non-negative integers
    // (0 = list nothing, count everything; Infinity =
    // unbounded); negative / fractional / NaN reject.
    const maxSkipped = options.maxSkippedPaths ?? 1000;
    if (!(maxSkipped === Infinity
        || (Number.isInteger(maxSkipped)
            && maxSkipped >= 0)))
      throw new Error("sa-wasm: maxSkippedPaths must be "
        + "a non-negative integer, got " + maxSkipped);
    let skippedTruncated = 0;
    const noteSkipped = (item) => {
      if (skipped.length < maxSkipped) skipped.push(item);
      else skippedTruncated++;
    };
    const walk = async (handle, rel, insideExcluded) => {
      for await (const entry of handle.values()) {
        const p = rel ? rel + "/" + entry.name : entry.name;
        const normP = normPath(p) || p;
        if (exclude.has(entry.name, normP)
            || (insideExcluded && exclude.inside(normP))) {
          noteSkipped({ path: p, reason: "excluded" });
          continue;
        }
        if (entry.kind === "directory") {
          foundDirs.push(p);
          // Descending into an excluded-name dir happens
          // only as an allowlist ancestor: children stay
          // excluded unless allowlisted.  An allowlisted
          // dir itself fully includes its subtree.
          const childInside = !exclude.allowed(normP)
            && (insideExcluded
                || exclude.isExcludedName(entry.name));
          await walk(entry, p, childInside);
        } else {
          const file = await entry.getFile();
          const size = file.size ?? 0;
          if (size > caps.maxFileBytes) {
            noteSkipped({ path: p,
              reason: "file-too-large", size });
            continue;
          }
          totalBytes += size;
          found.push({ path: p, handle: entry, file, size });
        }
      }
    };
    await walk(dir, options.path || "");
    if (found.length > caps.maxFiles
        || totalBytes > caps.maxTotalBytes) {
      const e = new Error("sa-wasm: OPFS preload over cap: "
        + found.length + " files / " + totalBytes
        + " bytes (caps " + caps.maxFiles + " files / "
        + caps.maxTotalBytes + " bytes); nothing preloaded, "
        + skipped.length + " skipped -- raise caps "
        + "explicitly or load a subdirectory");
      e.skipped = skipped;
      e.skippedTruncated = skippedTruncated;
      e.hasSkippedTruncated = skippedTruncated > 0;
      throw e;
    }
    if (options.confirmPreload) {
      const ok = await options.confirmPreload(
        { name: dir.name || "opfs", files: found.length,
          totalBytes, skipped, skippedTruncated });
      if (!ok)
        throw new Error("sa-wasm: OPFS preload cancelled "
          + "by confirmPreload; nothing preloaded");
    }
    const prefix = normPath(options.path || "") || "";
    if (!authRoots.some((r) => r.opfs
        && r.handle === dir && r.prefix === prefix))
      authRoots.push({ prefix, handle: dir, opfs: true });
    for (const d of foundDirs) {
      const norm = normPath(d);
      if (norm) {
        authOverlay.set(norm, { dir: true,
          bytes: new Uint8Array(0), deleted: false });
        authBaseDirs.add(norm);
        emitFsWatch("create", norm,
          { dir: true, bytes: new Uint8Array(0),
            lastModified: null, mode: null },
          "preload");
      }
    }
    const files = [];
    for (const f of found) {
      files.push(await authPreload(f.path, f.handle, f.file));
      opfsPaths.add(normPath(f.path));
    }
    opfsLoaded = true;
    return { name: dir.name || "opfs", files, skipped,
      skippedTruncated,
      hasSkippedTruncated: skippedTruncated > 0,
      totalBytes };
  };
  ctx.fsOpfsFlush = async (arg) => {
    if (!opfsLoaded)
      throw new Error("sa-wasm: no OPFS loaded; call " +
        "fsOpfsLoad first");
    const options = typeof arg === "string"
      ? { path: arg } : (arg || {});
    return ctx.fsFlushAuthorized(
      { ...options, opfsOnly: true });
  };
  ctx.fsStorageEstimate = async (options = {}) => {
    const sm = options.storageManager || opts.storageManager
      || (globalThis.navigator && navigator.storage);
    if (!sm || !sm.estimate)
      throw new Error("sa-wasm: storage estimate " +
        "unavailable (navigator.storage.estimate missing; " +
        "inject options.storageManager)");
    const est = await sm.estimate();
    let persisted = null;
    if (sm.persisted) persisted = await sm.persisted();
    if (options.persist && sm.persist)
      persisted = await sm.persist();
    return { usage: est.usage ?? null,
      quota: est.quota ?? null, persisted };
  };
  // Cluster 35: web auto-flush.  Dirty authorized/OPFS
  // overlay data lives in memory until an explicit flush;
  // closing or hiding the page would lose it.  Install
  // pagehide + visibilitychange(hidden) listeners that
  // flush both scopes (dirty-only/conflict/delete semantics
  // unchanged; unloaded scopes skipped, not errors).
  // Concurrent triggers coalesce into one in-flight flush;
  // a trigger during a flush queues exactly one more pass.
  // Event-path errors go to options.onError (or
  // ctx.lastError + console.error), never swallowed;
  // flushNow() rejects loud.  Async flush on pagehide is
  // best-effort (browser may kill the page first) --
  // disclosed, not a durability guarantee.
  // Cluster 36: options.intervalMs adds a periodic flush
  // (bounds loss on crash/kill to one interval; timer
  // injectable via options.setInterval/clearInterval,
  // unref'd when the host supports it so Node can exit);
  // the returned handle gains dirty() -- a synchronous
  // summary of unflushed authorized/OPFS overlay paths
  // (dirty/created/pendingDeletes per scope, no IO) --
  // and options.warnOnUnload installs a beforeunload
  // guard that asks the browser to confirm leaving while
  // dirty() is non-empty (clean state never warns).
  ctx.fsInstallAutoFlush = async (options = {}) => {
    const target = options.target || globalThis;
    const doc = options.document !== undefined
      ? options.document : globalThis.document;
    if (!target || !target.addEventListener
        || !target.removeEventListener)
      throw new Error("sa-wasm: fsInstallAutoFlush needs " +
        "an EventTarget (options.target in non-browser)");
    const intervalMs = options.intervalMs;
    if (intervalMs !== undefined
        && !(Number.isFinite(intervalMs) && intervalMs > 0))
      throw new Error("sa-wasm: fsInstallAutoFlush " +
        "intervalMs must be a positive finite number, got "
        + intervalMs);
    const stats = { triggers: 0, flushes: 0, errors: 0,
      intervalTicks: 0, lastError: null };
    const dirtySummary = (options = {}) => {
      const scope = () => ({ dirty: [], created: [],
        pendingDeletes: [], createdDirs: [],
        pendingDeleteDirs: [], resurrected: [],
        emptyAdoptionPossible: [] });
      const authorized = scope(), opfs = scope();
      const bucket = (norm) => opfsPaths.has(norm)
        ? opfs : authorized;
      for (const [norm] of authHandles) {
        const cur = authOverlay.get(norm);
        const base = authBase.get(norm);
        if (!cur || cur.deleted)
          bucket(norm).pendingDeletes.push(norm);
        else if (!cur.dir
            && (!base || !bytesEqual(cur.bytes, base.bytes)))
          bucket(norm).dirty.push(norm);
      }
      for (const [norm, ov] of authOverlay) {
        if (authHandles.has(norm) || !underAuthRoot(norm))
          continue;
        const inOpfs = authRoots.some((r) => r.opfs
          && (r.prefix === "" || norm === r.prefix
              || norm.startsWith(r.prefix + "/")));
        const bucket2 = inOpfs ? opfs : authorized;
        if (ov.dir && !ov.deleted
            && !authBaseDirs.has(norm))
          bucket2.createdDirs.push(norm);
        else if (ov.dir && ov.deleted
            && authBaseDirs.has(norm))
          bucket2.pendingDeleteDirs.push(norm);
        else if (!ov.deleted && !ov.dir)
          bucket2.created.push(norm);
      }
      // Cluster 43: markers bucket by opfsPaths (the
      // authoritative scope of a preloaded/flushed file),
      // not by root prefix -- with authorized and OPFS
      // roots both at "", prefix matching filed every
      // authorized marker under OPFS.  Stale markers
      // (overlay gone or tombstoned) are pruned here so
      // attention never reports a path the consumer
      // already removed.
      for (const norm of [...authResurrected]) {
        const ov = authOverlay.get(norm);
        if (!ov || ov.deleted) {
          authResurrected.delete(norm); continue;
        }
        (opfsPaths.has(norm) ? opfs : authorized)
          .resurrected.push(norm);
      }
      for (const norm of [...authEmptyAdopted]) {
        const ov = authOverlay.get(norm);
        if (!ov || ov.deleted) {
          authEmptyAdopted.delete(norm); continue;
        }
        (opfsPaths.has(norm) ? opfs : authorized)
          .emptyAdoptionPossible.push(norm);
      }
      const n = (s) => s.dirty.length + s.created.length
        + s.pendingDeletes.length + s.createdDirs.length
        + s.pendingDeleteDirs.length;
      // Cluster 42: total counts only unflushed work;
      // resurrected / emptyAdoptionPossible are
      // attention markers a dirty-only consumer would
      // miss at total 0.  attentionPaths is the union
      // of every list; check it (or attentionTotal),
      // not total alone, before claiming clean.
      const attentionAll = [...new Set(
        [authorized, opfs].flatMap((s) =>
          s.dirty.concat(s.created, s.pendingDeletes,
            s.createdDirs, s.pendingDeleteDirs,
            s.resurrected, s.emptyAdoptionPossible)))];
      // Cluster 43: attentionPaths is the deduplicated
      // union (a path in several categories counts once;
      // attentionTotal is its full length).
      // dirty({maxAttentionPaths}) caps the returned
      // list for huge trees: attentionTruncated counts
      // the omitted paths, attentionTotal stays the
      // full union size (>= attentionPaths.length, with
      // equality iff nothing was truncated).  Per-scope
      // lists are never capped.
      const maxAttention =
        options.maxAttentionPaths ?? Infinity;
      if (!(maxAttention === Infinity
          || (Number.isInteger(maxAttention)
              && maxAttention >= 0)))
        throw new Error("sa-wasm: maxAttentionPaths must "
          + "be a non-negative integer, got "
          + maxAttention);
      const attentionPaths = maxAttention === Infinity
        ? attentionAll
        : attentionAll.slice(0, maxAttention);
      return { authorized, opfs,
        total: n(authorized) + n(opfs),
        attentionPaths,
        attentionTruncated:
          attentionAll.length - attentionPaths.length,
        attentionTotal: attentionAll.length };
    };
    let inFlight = null;
    let queued = false;
    let installed = true;
    const runOnce = async () => {
      const results = {};
      const errs = [];
      if (options.authorized !== false
          && (authHandles.size || authRoots.length)) {
        try {
          results.authorized = await ctx.fsFlushAuthorized(
            { force: options.force === true,
              confirmDeletes:
                options.confirmDeletes === true });
        } catch (e) { errs.push(e); }
      }
      if (options.opfs !== false && opfsLoaded) {
        try {
          results.opfs = await ctx.fsOpfsFlush(
            { force: options.force === true,
              confirmDeletes:
                options.confirmDeletes === true });
        } catch (e) { errs.push(e); }
      }
      stats.flushes++;
      if (errs.length) {
        stats.errors += errs.length;
        stats.lastError = String(errs[0] && errs[0].message
          ? errs[0].message : errs[0]);
        ctx.lastError = stats.lastError;
        const err = new Error("sa-wasm: auto-flush failed: "
          + errs.map((e) => String(e && e.message
              ? e.message : e)).join("; "));
        err.results = results;
        throw err;
      }
      return results;
    };
    const flushNow = () => {
      if (inFlight) { queued = true; return inFlight; }
      inFlight = (async () => {
        let out;
        do {
          queued = false;
          out = await runOnce();
        } while (queued);
        return out;
      })().finally(() => { inFlight = null; });
      return inFlight;
    };
    const onEvent = () => {
      if (!installed) return;
      stats.triggers++;
      flushNow().catch((e) => {
        if (options.onError) options.onError(e);
        else if (globalThis.console)
          console.error(e && e.message ? e.message : e);
      });
    };
    const onVis = () => {
      if (!doc || doc.visibilityState === undefined
          || doc.visibilityState === "hidden") onEvent();
    };
    const onBeforeUnload = (e) => {
      if (!installed || !dirtySummary().total) return;
      if (e && e.preventDefault) e.preventDefault();
      if (e) e.returnValue = "";
      return "";
    };
    target.addEventListener("pagehide", onEvent);
    if (doc && doc.addEventListener)
      doc.addEventListener("visibilitychange", onVis);
    if (options.warnOnUnload === true)
      target.addEventListener("beforeunload",
        onBeforeUnload);
    let timer = null;
    const clearTimer = options.clearInterval
      || globalThis.clearInterval;
    if (intervalMs !== undefined) {
      const setTimer = options.setInterval
        || globalThis.setInterval;
      if (!setTimer)
        throw new Error("sa-wasm: fsInstallAutoFlush " +
          "intervalMs needs setInterval (options.setInterval)");
      timer = setTimer(() => {
        if (!installed) return;
        stats.intervalTicks++;
        onEvent();
      }, intervalMs);
      if (timer && timer.unref) timer.unref();
    }
    return {
      flushNow,
      dirty: dirtySummary,
      stats: () => ({ ...stats }),
      uninstall() {
        installed = false;
        if (timer !== null && clearTimer)
          clearTimer(timer);
        timer = null;
        target.removeEventListener("pagehide", onEvent);
        if (options.warnOnUnload === true)
          target.removeEventListener("beforeunload",
            onBeforeUnload);
        if (doc && doc.removeEventListener)
          doc.removeEventListener("visibilitychange", onVis);
      },
    };
  };
  // Cluster 44: cross-tab coordination (web-first).  Two
  // tabs on the same authorized dir / OPFS root each hold
  // a private overlay; without coordination tab B only
  // learns of tab A's flush as a surprise conflict.
  // fsInstallCrossTab joins a BroadcastChannel
  // (options.channel instance/name, options.channelName,
  // default "sa-wasm-fs"; missing BroadcastChannel is a
  // loud throw, inject options.channel/BroadcastChannel
  // in non-browser hosts).  flushExclusive() flushes
  // authorized+OPFS scopes under a Web Lock
  // (options.locks / navigator.locks, lockName default
  // "sa-wasm-fs-flush") so concurrent tabs serialize
  // instead of racing writes, then announces each
  // flushed scope {type,id,scope,paths} on the channel;
  // announce(scope,result|paths) posts manually for
  // flushes done outside flushExclusive.  Receivers
  // ignore their own id and foreign/malformed messages,
  // run fsCheckExternal (unless autoCheck:false) and
  // hand (message, check) to options.onExternal -- the
  // consumer then decides fsReloadExternal (dirty-safe)
  // vs keeping local edits; nothing is auto-reloaded or
  // overwritten here.  No Web Locks: requireLock:true
  // throws loud, otherwise flushExclusive runs unlocked
  // and stats().unlockedFlushes counts it (disclosed,
  // never silently claimed exclusive).  Receiver errors
  // go to options.onError / stats, never crash the tab.
  ctx.fsInstallCrossTab = async (options = {}) => {
    if (options.onExternal !== undefined
        && typeof options.onExternal !== "function")
      throw new Error("sa-wasm: fsInstallCrossTab " +
        "onExternal must be a function");
    const id = options.id !== undefined
      ? String(options.id)
      : "tab-" + Date.now().toString(36) + "-"
        + Math.random().toString(36).slice(2, 10);
    let channel = null, ownChannel = false;
    if (options.channel && typeof options.channel === "object")
      channel = options.channel;
    else {
      const name = typeof options.channel === "string"
        ? options.channel
        : (options.channelName || "sa-wasm-fs");
      const BC = options.BroadcastChannel !== undefined
        ? options.BroadcastChannel
        : globalThis.BroadcastChannel;
      if (!BC)
        throw new Error("sa-wasm: fsInstallCrossTab needs " +
          "BroadcastChannel (inject options.channel or " +
          "options.BroadcastChannel)");
      channel = new BC(name);
      ownChannel = true;
    }
    if (!channel || !channel.postMessage
        || (!channel.addEventListener
            && !("onmessage" in channel)))
      throw new Error("sa-wasm: fsInstallCrossTab channel " +
        "needs postMessage + addEventListener/onmessage");
    const locks = options.locks !== undefined
      ? options.locks
      : (globalThis.navigator && navigator.locks);
    const lockName = options.lockName || "sa-wasm-fs-flush";
    const stats = { sent: 0, received: 0, ignored: 0,
      checks: 0, errors: 0, lockedFlushes: 0,
      unlockedFlushes: 0, lastError: null };
    let installed = true;
    const pathsOf = (result) => {
      // fsFlushAuthorized/fsOpfsFlush return an array of
      // {path,size,created?} entries carrying created /
      // deleted / createdDirs / deletedDirs / resurrected
      // path lists as properties; a plain string array
      // (manual announce) is taken as-is.
      if (!result || typeof result !== "object") return [];
      const out = [];
      if (Array.isArray(result))
        for (const e of result)
          out.push(typeof e === "string" ? e : e && e.path);
      for (const k of ["flushed", "created", "deleted",
          "createdDirs", "deletedDirs", "resurrected"])
        if (Array.isArray(result[k])) out.push(...result[k]);
      return [...new Set(out.filter(
        (x) => typeof x === "string"))];
    };
    const announce = (scope, result) => {
      const msg = { type: "sa-wasm-fs-flushed", id,
        scope: scope || "authorized",
        paths: pathsOf(result), at: Date.now() };
      channel.postMessage(msg);
      stats.sent++;
      return msg;
    };
    const onMessage = async (e) => {
      if (!installed) return;
      const msg = e && e.data !== undefined ? e.data : e;
      if (!msg || msg.type !== "sa-wasm-fs-flushed"
          || msg.id === id) { stats.ignored++; return; }
      stats.received++;
      try {
        let check = null;
        if (options.autoCheck !== false
            && ctx.fsCheckExternal) {
          check = await ctx.fsCheckExternal(
            msg.scope === "opfs" ? { opfsOnly: true } : {});
          stats.checks++;
        }
        if (options.onExternal)
          await options.onExternal(msg, check);
      } catch (err) {
        stats.errors++;
        stats.lastError = String(err && err.message
          ? err.message : err);
        ctx.lastError = stats.lastError;
        if (options.onError) options.onError(err);
        else if (globalThis.console)
          console.error(stats.lastError);
      }
    };
    if (channel.unref) channel.unref();
    if (channel.addEventListener)
      channel.addEventListener("message", onMessage);
    else channel.onmessage = onMessage;
    const flushExclusive = async (fopts = {}) => {
      const run = async () => {
        // OPFS first: the authorized flush otherwise
        // writes OPFS handles too (its scope is
        // everything), leaving the OPFS pass empty and
        // mislabeling paths.  Partitioned this way each
        // announce carries its own scope's paths; empty
        // scopes announce nothing.
        const results = {};
        if (fopts.opfs !== false && opfsLoaded) {
          results.opfs = await ctx.fsOpfsFlush(
            { force: fopts.force === true,
              confirmDeletes: fopts.confirmDeletes === true });
          if (pathsOf(results.opfs).length)
            announce("opfs", results.opfs);
        }
        if (fopts.authorized !== false
            && (authHandles.size || authRoots.length)) {
          results.authorized = await ctx.fsFlushAuthorized(
            { force: fopts.force === true,
              confirmDeletes: fopts.confirmDeletes === true });
          if (pathsOf(results.authorized).length)
            announce("authorized", results.authorized);
        }
        return results;
      };
      try {
        if (locks && locks.request) {
          stats.lockedFlushes++;
          return await locks.request(lockName, run);
        }
        if (options.requireLock === true
            || fopts.requireLock === true)
          throw new Error("sa-wasm: fsInstallCrossTab " +
            "requireLock but Web Locks unavailable " +
            "(inject options.locks)");
        stats.unlockedFlushes++;
        return await run();
      } catch (err) {
        stats.errors++;
        stats.lastError = String(err && err.message
          ? err.message : err);
        ctx.lastError = stats.lastError;
        throw err;
      }
    };
    return {
      id, announce, flushExclusive,
      stats: () => ({ ...stats }),
      uninstall() {
        installed = false;
        if (channel.removeEventListener)
          channel.removeEventListener("message", onMessage);
        else if (channel.onmessage === onMessage)
          channel.onmessage = null;
        if (ownChannel && channel.close) channel.close();
      },
    };
  };
  const fsErr = (e) => {
    ctx.lastError = String(e && e.message ? e.message : e);
    const code = e && e.code;
    return code === "ENOENT" ? 3
      : (code === "EACCES" || code === "EPERM") ? 4
      : code === "EINVAL" ? 1 : code === "EBADF" ? 2
      : code === "EEXIST" ? 6 : 6;
  };
  const nodePath = (path) => {
    if (!opts.fsRoot) return path;
    const root = node.path.resolve(opts.fsRoot);
    const full = node.path.resolve(root, "." +
      (path.startsWith("/") ? path : "/" + path));
    return (full === root || full.startsWith(root + node.path.sep))
      ? full : null;
  };
  const readBuffers = new Map();
  const newBufferHandle = (bytes) => {
    const h = nextHandle++;
    readBuffers.set(h, bytes);
    return BigInt(h);
  };
  // Whole-file read/write shared by sa_fs_* faces.  Returns
  // {bytes} / {err} (interp fs_err_code numbering).
  const wholeRead = (path) => {
    if (path === "/dev/null") return { bytes: new Uint8Array(0) };
    if (webMode()) {
      const norm = normPath(path);
      if (norm === null) return { err: 4 };
      const got = vfsGet(norm);
      if (got === undefined) { vfsSet(norm, new Uint8Array(0), false); return { err: 4 }; }
      if (got === null) return { err: 3 };
      if (got.dir) return { err: 6 };
      return { bytes: got.bytes };
    }
    const full = nodePath(path);
    if (full === null) return { err: 4 };
    try { return { bytes: new Uint8Array(node.fs.readFileSync(full)) }; }
    catch (e) { return { err: fsErr(e) }; }
  };
  const wholeWrite = (path, bytes) => {
    if (webMode()) {
      const norm = normPath(path);
      if (norm === null || norm === "") return 4;
      const got = vfsGet(norm);
      if (got && got.dir) return 6;
      return vfsSet(norm, bytes, false);
    }
    const full = nodePath(path);
    if (full === null) return 4;
    try { node.fs.writeFileSync(full, Buffer.from(bytes)); return 0; }
    catch (e) { return fsErr(e); }
  };
  // Open-file entries in the shared fds table: {kind:"web",
  // path,pos,readable,writable,append} | {kind:"node",real} |
  // {kind:"null"}.  flags: read 1, write 2, create 4, trunc 8,
  // append 16 (interp fs_open_flags); no bits = read-only.
  const openEntry = (path, flags) => {
    const readable = (flags & 1) !== 0 || !(flags & 18);
    const writable = (flags & 18) !== 0;
    const append = (flags & 16) !== 0;
    if (path === "/dev/null") {
      const fd = nextFd++;
      fds.set(fd, { kind: "null", pos: 0, readable, writable, append });
      return { fd };
    }
    if (webMode()) {
      const norm = normPath(path);
      if (norm === null || norm === "") return { err: 4 };
      let got = vfsGet(norm);
      if (got === undefined) { vfsSet(norm, new Uint8Array(0), false); return { err: 4 }; }
      if (got && got.dir) return { err: 6 };
      if ((flags & 8) || (!got && (flags & 4))) {
        const st = vfsSet(norm, new Uint8Array(0), false);
        if (st) return { err: st };
        got = vfsGet(norm);
      }
      if (!got) return { err: 3 };
      const fd = nextFd++;
      fds.set(fd, { kind: "web", path: norm,
        pos: append ? got.bytes.length : 0,
        readable, writable, append });
      return { fd };
    }
    const full = nodePath(path);
    if (full === null) return { err: 4 };
    const mode = append ? (readable && (flags & 1) ? "a+" : "a")
      : writable ? (readable && (flags & 1)
          ? ((flags & 8) ? "w+" : "r+") : "w")
      : "r";
    try {
      const real = node.fs.openSync(full, mode);
      const fd = nextFd++;
      fds.set(fd, { kind: "node", real,
        pos: append ? node.fs.fstatSync(real).size : 0,
        readable, writable, append });
      return { fd };
    } catch (e) { return { err: fsErr(e) }; }
  };
  const entryRead = (entry, cap) => {
    if (cap <= 0) return new Uint8Array(0);
    if (entry.kind === "null") return new Uint8Array(0);
    if (entry.kind === "web") {
      const got = vfsGet(entry.path);
      if (!got || got.dir) return null;
      const slice = got.bytes.slice(entry.pos, entry.pos + cap);
      entry.pos += slice.length;
      return slice;
    }
    const scratch = Buffer.alloc(cap);
    const n = node.fs.readSync(entry.real, scratch, 0, cap,
      entry.pos);
    entry.pos += n;
    return new Uint8Array(scratch.slice(0, n));
  };
  const entryWrite = (entry, bytes) => {
    if (!entry.writable) return { err: 2 };
    if (entry.kind === "null") return { n: bytes.length };
    if (entry.kind === "web") {
      const got = vfsGet(entry.path);
      if (!got || got.dir) return { err: 2 };
      if (entry.append) entry.pos = got.bytes.length;
      const end = entry.pos + bytes.length;
      const merged = new Uint8Array(Math.max(got.bytes.length, end));
      merged.set(got.bytes);
      merged.set(bytes, entry.pos);
      const st = vfsSet(entry.path, merged, false);
      if (st) return { err: st };
      entry.pos = end;
      return { n: bytes.length };
    }
    try {
      const n = node.fs.writeSync(entry.real, Buffer.from(bytes),
        0, bytes.length, entry.append ? null : entry.pos);
      entry.pos += n;
      return { n };
    } catch (e) { return { err: fsErr(e) }; }
  };
  const entryClose = (fd) => {
    const entry = fds.get(Number(fd));
    if (!entry) return -1;
    fds.delete(Number(fd));
    if (entry.kind === "node") {
      try { node.fs.closeSync(entry.real); }
      catch (e) { ctx.lastError = String(e && e.message || e); return -1; }
    }
    return 0;
  };
  const METHODS = {1:"GET",2:"POST",3:"PUT",4:"DELETE",5:"HEAD",
    6:"PATCH",7:"OPTIONS",8:"TRACE",9:"CONNECT"};
  // Seeded prefetch queue (cluster 25): sync send first
  // consumes a matching {url,method,status,headers,body} seed
  // from options.httpPrefetch / api.prefetchHttp(), symmetric
  // with the http server seeded queue.  Unseeded sync send in
  // the browser stays a loud error (no sync fetch; deprecated
  // sync XHR is not used).
  const prefetchQueue = (opts.httpPrefetch || []).slice();
  const seedResp = (seed, req) => {
    let body = seed.body === undefined ? new Uint8Array(0)
      : typeof seed.body === "string"
        ? new TextEncoder().encode(seed.body)
        : new Uint8Array(seed.body);
    if (req.maxBytes && body.length > req.maxBytes)
      body = body.slice(0, req.maxBytes);
    const headers = Array.isArray(seed.headers) ? seed.headers
      : Object.entries(seed.headers || {})
          .map(([k, v]) => [k.toLowerCase(), String(v)]);
    return { status: seed.status || 200, headers, body };
  };
  const takeSeed = (req) => {
    const i = prefetchQueue.findIndex((s) => s.url === req.url
      && (s.method === undefined
          || String(s.method).toUpperCase()
             === (METHODS[req.method] || "GET")));
    if (i < 0) return null;
    return seedResp(prefetchQueue.splice(i, 1)[0], req);
  };
  function httpSend(req) {
    const seeded = takeSeed(req);
    if (seeded) return seeded;
    if (!node.cp) {
      ctx.lastError = "sa-wasm: sync http client unavailable " +
        "outside Node (no sync fetch) for " + req.url +
        "; seed options.httpPrefetch / api.prefetchHttp(), " +
        "use the async faces, or supply host " +
        "sa_http_client_req_send";
      return null;
    }
    const args = ["-sS", "-i", "-X", METHODS[req.method] || "GET",
      "--max-time", String(Math.max(1,
        Math.ceil((req.timeoutMs || opts.httpTimeoutMs || 10000) / 1000)))];
    for (const [k, v] of req.headers) args.push("-H", k + ": " + v);
    if (req.body && req.body.length)
      args.push("--data-binary", "@-");
    args.push(req.url);
    const r = node.cp.spawnSync("curl", args,
      { input: req.body && req.body.length ? Buffer.from(req.body) : undefined,
        maxBuffer: 64 * 1024 * 1024 });
    if (r.error || r.status !== 0) {
      ctx.lastError = "sa-wasm: http send failed: " +
        (r.error ? r.error.message
          : (r.stderr ? r.stderr.toString() : "curl " + r.status));
      return null;
    }
    let raw = new Uint8Array(r.stdout);
    // Skip any 1xx header blocks curl -i prints.
    for (;;) {
      const head = new TextDecoder("latin1").decode(raw.slice(0, 4096));
      const split = head.indexOf("\r\n\r\n");
      if (split < 0) break;
      const status = parseInt(head.split(" ")[1], 10);
      if (status >= 100 && status < 200) { raw = raw.slice(split + 4); continue; }
      const headers = head.slice(0, split).split("\r\n").slice(1)
        .map((line) => { const i = line.indexOf(":");
          return [line.slice(0, i).trim().toLowerCase(),
                  line.slice(i + 1).trim()]; });
      let body = raw.slice(split + 4);
      if (req.maxBytes && body.length > req.maxBytes)
        body = body.slice(0, req.maxBytes);
      return { status, headers, body };
    }
    ctx.lastError = "sa-wasm: http response unparsable";
    return null;
  }
  const httpNew = (outPtr) => {
    if (!outPtr) return 2;
    const h = nextHandle++; httpClients.add(h);
    writeU64(outPtr, h); return 0;
  };
  const httpReqNew = (client, method, urlPtr, urlLen, outPtr) => {
    if (!httpClients.has(Number(client)) || method < 1 || method > 9
        || !outPtr) return 2;
    const h = nextHandle++;
    httpReqs.set(h, { method: Number(method),
      url: readStr(urlPtr, urlLen), headers: [], body: null,
      timeoutMs: 0, maxBytes: 16 * 1024 * 1024 });
    writeU64(outPtr, h); return 0;
  };
  const httpAddHeader = (req, kPtr, kLen, vPtr, vLen) => {
    const r = httpReqs.get(Number(req)); if (!r) return 2;
    r.headers.push([readStr(kPtr, kLen), readStr(vPtr, vLen)]);
    return 0;
  };
  const httpSetBody = (req, bPtr, bLen) => {
    const r = httpReqs.get(Number(req)); if (!r) return 2;
    r.body = readBytes(bPtr, bLen); return 0;
  };
  const httpDoSend = (req, outPtr) => {
    const r = httpReqs.get(Number(req));
    if (!r || !outPtr) return 2;
    const resp = httpSend(r);
    if (!resp) return 2;
    const h = nextHandle++; httpResps.set(h, resp);
    writeU64(outPtr, h); return 0;
  };
  // Async fetch face (cluster 25): real fetch where available
  // (browser, Node 18+); the op completes on the JS event loop,
  // so SA code must poll across event-loop turns (return to JS
  // between poll calls -- a tight SA poll loop starves fetch).
  const fetchResp = async (req) => {
    if (typeof fetch !== "function")
      throw new Error("sa-wasm: fetch unavailable in this host");
    const ctl = typeof AbortController === "function"
      ? new AbortController() : null;
    const timer = ctl ? setTimeout(() => ctl.abort(),
      req.timeoutMs || opts.httpTimeoutMs || 10000) : null;
    try {
      const init = { method: METHODS[req.method] || "GET",
        headers: req.headers };
      if (ctl) init.signal = ctl.signal;
      if (req.body && req.body.length
          && init.method !== "GET" && init.method !== "HEAD")
        init.body = req.body;
      const r = await fetch(req.url, init);
      let body = new Uint8Array(await r.arrayBuffer());
      if (req.maxBytes && body.length > req.maxBytes)
        body = body.slice(0, req.maxBytes);
      const headers = [];
      r.headers.forEach((v, k) => headers.push([k, v]));
      return { status: r.status, headers, body };
    } finally { if (timer) clearTimeout(timer); }
  };
  const normHttpInput = (input) => {
    const o = typeof input === "string" ? { url: input } : input;
    const method = typeof o.method === "number" ? o.method
      : Object.keys(METHODS).find(
          (k) => METHODS[k] === String(o.method || "GET").toUpperCase());
    return { method: Number(method || 1), url: o.url,
      headers: Array.isArray(o.headers) ? o.headers
        : Object.entries(o.headers || {}),
      body: o.body === undefined || o.body === null ? null
        : typeof o.body === "string"
          ? new TextEncoder().encode(o.body) : new Uint8Array(o.body),
      timeoutMs: o.timeoutMs || 0, maxBytes: o.maxBytes || 0 };
  };
  ctx.httpSendAsync = async (input) => {
    const resp = await fetchResp(normHttpInput(input));
    return { status: resp.status, headers: resp.headers,
      body: resp.body,
      text: () => new TextDecoder("utf-8").decode(resp.body) };
  };
  ctx.prefetchHttp = async (input) => {
    const req = normHttpInput(input);
    const resp = await fetchResp(req);
    prefetchQueue.push({ url: req.url,
      method: METHODS[req.method] || "GET", status: resp.status,
      headers: resp.headers, body: resp.body });
    return { status: resp.status, headers: resp.headers,
      body: resp.body,
      text: () => new TextDecoder("utf-8").decode(resp.body) };
  };
  const httpSendAsync = (req, outPtr) => {
    const r = httpReqs.get(Number(req));
    if (!r || !outPtr) return 2;
    const op = nextHandle++;
    const state = { done: false, rh: null, error: null,
      cancelled: false };
    httpOps.set(op, state);
    const seeded = takeSeed(r);
    if (seeded || node.cp) {
      const resp = seeded || httpSend(r);
      if (resp) {
        state.rh = nextHandle++;
        httpResps.set(state.rh, resp);
      } else state.error = ctx.lastError;
      state.done = true;
    } else {
      fetchResp(r).then((resp) => {
        if (state.cancelled) return;
        state.rh = nextHandle++;
        httpResps.set(state.rh, resp);
        state.done = true;
      }).catch((e) => {
        if (state.cancelled) return;
        state.error = "sa-wasm: async http send failed for " +
          r.url + ": " + (e && e.message ? e.message : String(e));
        ctx.lastError = state.error;
        state.done = true;
      });
    }
    writeU64(outPtr, op); return 0;
  };
  const httpPoll = (op, outPtr) => {
    const state = httpOps.get(Number(op));
    if (!outPtr || !state) return 2;
    mem()[Number(outPtr)] = state.done ? 1 : 0; return 0;
  };
  const httpTake = (op, outPtr) => {
    const state = httpOps.get(Number(op));
    if (!state || !outPtr) return 2;
    if (!state.done) {
      ctx.lastError = "sa-wasm: async http take before done; " +
        "poll across event-loop turns first";
      return 2;
    }
    if (!state.rh) {
      if (state.error) ctx.lastError = state.error;
      return 2;
    }
    const rh = state.rh;
    state.rh = null;
    writeU64(outPtr, rh); return 0;
  };
  // WebSocket / SSE async handle tables (cluster 25): live
  // WebSocket / fetch-stream where available, seeded message
  // queues ({websocketMessages:[...]}, {sseChunks:[...]})
  // otherwise or on request.  Reads are non-blocking: empty
  // websocket queue returns 3, SSE read returns 0 bytes while
  // running; poll faces report readiness/done.  Sent websocket
  // frames are captured for api.websocketSent().
  const wsHandles = new Map();
  const sseHandles = new Map();
  ctx.websocketSent = [];
  const wsConnect = (url, outPtr) => {
    if (!outPtr) return 2;
    const h = nextHandle++;
    const entry = { queue: [], sent: [], socket: null,
      closed: false, error: null };
    wsHandles.set(h, entry);
    if (opts.websocketMessages) {
      for (const m of opts.websocketMessages)
        entry.queue.push(typeof m === "string"
          ? { opcode: 1, data: new TextEncoder().encode(m) }
          : { opcode: m.opcode || 2,
              data: new Uint8Array(m.data || m.body || []) });
    } else if (typeof WebSocket === "function") {
      try {
        const socket = new WebSocket(url);
        socket.binaryType = "arraybuffer";
        entry.socket = socket;
        socket.onmessage = (ev) => {
          entry.queue.push(typeof ev.data === "string"
            ? { opcode: 1, data: new TextEncoder().encode(ev.data) }
            : { opcode: 2, data: new Uint8Array(ev.data) });
        };
        socket.onerror = () => {
          entry.error = "sa-wasm: websocket error for " + url;
          ctx.lastError = entry.error;
        };
        socket.onclose = () => { entry.closed = true; };
      } catch (e) {
        entry.error = "sa-wasm: websocket connect failed for " +
          url + ": " + (e && e.message ? e.message : String(e));
        ctx.lastError = entry.error;
        return 2;
      }
    } else {
      ctx.lastError = "sa-wasm: websocket unavailable (no " +
        "WebSocket global); seed options.websocketMessages " +
        "or supply a host face";
      return 2;
    }
    writeU64(outPtr, h); return 0;
  };
  const wsRead = (ws, maxLen, outOpcode, outPtr, outLen) => {
    const entry = wsHandles.get(Number(ws));
    if (!entry || !outOpcode || !outPtr || !outLen) return 2;
    const msg = entry.queue[0];
    if (!msg) {
      ctx.lastError = entry.error || ("sa-wasm: websocket read " +
        "with empty queue (non-blocking; poll first)");
      return 3;
    }
    if (Number(maxLen) > 0 && msg.data.length > Number(maxLen)) {
      ctx.lastError = "sa-wasm: websocket message " +
        msg.data.length + " bytes exceeds max_len " + maxLen;
      return 2;
    }
    entry.queue.shift();
    writeU64(outOpcode, msg.opcode);
    writeU64(outPtr, allocBytes(msg.data));
    writeU64(outLen, msg.data.length);
    return 0;
  };
  const wsWrite = (ws, opcode, dataPtr, dataLen, outWritten) => {
    const entry = wsHandles.get(Number(ws));
    if (!entry) return 2;
    const data = readBytes(dataPtr, dataLen);
    entry.sent.push({ opcode: Number(opcode), data });
    ctx.websocketSent.push({ opcode: Number(opcode), data });
    if (entry.socket) {
      if (entry.socket.readyState !== 1) {
        ctx.lastError = "sa-wasm: websocket write before open " +
          "(readyState " + entry.socket.readyState + ")";
        return 3;
      }
      entry.socket.send(Number(opcode) === 1
        ? new TextDecoder("utf-8").decode(data) : data);
    }
    if (outWritten) writeU64(outWritten, data.length);
    return 0;
  };
  const ssePost = (url, body, key, outPtr) => {
    if (!outPtr) return 2;
    const h = nextHandle++;
    const entry = { chunks: [], status: 0, done: 0, error: null };
    sseHandles.set(h, entry);
    if (opts.sseChunks) {
      for (const c of opts.sseChunks)
        entry.chunks.push(typeof c === "string"
          ? new TextEncoder().encode(c) : new Uint8Array(c));
      entry.status = opts.sseStatus || 200;
      entry.done = 1;
    } else if (typeof fetch === "function") {
      const headers = [["content-type", "application/json"],
        ["accept", "text/event-stream"]];
      if (key) headers.push(["authorization", "Bearer " + key]);
      fetch(url, { method: "POST", headers, body })
        .then(async (r) => {
          entry.status = r.status;
          if (!r.body || !r.body.getReader) {
            entry.chunks.push(new Uint8Array(await r.arrayBuffer()));
            entry.done = r.ok ? 1 : 2;
            return;
          }
          const reader = r.body.getReader();
          for (;;) {
            const { done, value } = await reader.read();
            if (done) break;
            if (value && value.length) entry.chunks.push(value);
          }
          entry.done = r.ok ? 1 : 2;
        })
        .catch((e) => {
          entry.error = "sa-wasm: sse post failed for " + url +
            ": " + (e && e.message ? e.message : String(e));
          ctx.lastError = entry.error;
          entry.done = 2;
        });
    } else {
      ctx.lastError = "sa-wasm: sse unavailable (no fetch); " +
        "seed options.sseChunks or supply a host face";
      return 2;
    }
    writeU64(outPtr, h); return 0;
  };
  const freeFrom = (map) => (h) =>
    map.delete(Number(h)) ? 0 : 2;
  return {
    npm_totalmem: () => BigInt(node.os ? node.os.totalmem()
      : (typeof navigator !== "undefined" && navigator.deviceMemory
         ? navigator.deviceMemory * 1073741824 : 1073741824)),
    npm_parallelism: () => (node.os
      ? (node.os.availableParallelism
         ? node.os.availableParallelism() : node.os.cpus().length)
      : ((typeof navigator !== "undefined"
          && navigator.hardwareConcurrency) || 1)),
    npm_isabs: (p, len) => (Number(len) > 0 && readBytes(p, 1)[0] === 47) ? 1 : 0,
    npm_ns_isabs: (p, len) => (Number(len) > 0 && readBytes(p, 1)[0] === 47) ? 1 : 0,
    npm_iseq: (a, alen, b, blen) => {
      if (Number(alen) !== Number(blen)) return 0;
      const x = readBytes(a, alen), y = readBytes(b, blen);
      return x.every((v, i) => v === y[i]) ? 1 : 0;
    },
    npm_ns_iseq: (a, alen, b, blen) => {
      if (Number(alen) !== Number(blen)) return 0;
      const x = readBytes(a, alen), y = readBytes(b, blen);
      return x.every((v, i) => v === y[i]) ? 1 : 0;
    },
    ee_new: () => newHandle({ kind: "ee", listeners: new Map() }),
    ee_max_listeners: (self) => { getHandle(self, "ee"); return 10; },
    ee_on: (self, evPtr, evLen, cb) => {
      const ee = getHandle(self, "ee");
      const ev = readStr(evPtr, evLen);
      if (!ee.listeners.has(ev)) ee.listeners.set(ev, []);
      ee.listeners.get(ev).push(Number(cb));
      return BigInt(self);
    },
    ee_emit: (self, evPtr, evLen, arg) => {
      const ee = getHandle(self, "ee");
      const cbs = ee.listeners.get(readStr(evPtr, evLen)) || [];
      let fired = 0;
      for (const cb of cbs) {
        const v = handles.get(cb);
        if (v && v.kind === "callback") {
          cbQueue.push({ fn: v.fn, arg }); fired++;
        }
      }
      return fired;
    },
    sa_js_make_callback: (fn) => newHandle({ kind: "callback", fn: BigInt(fn) }),
    sa_js_callback_poll: (fnOut, argcOut, argsOut) => {
      if (!cbQueue.length) return 0n;
      const { fn, arg } = cbQueue.shift();
      writeU64(fnOut, fn);
      writeU64(argcOut, 1);
      new DataView(ctx.instance.exports.memory.buffer)
        .setFloat64(Number(argsOut), arg, true);
      return 1n;
    },
    sa_js_value_release: (h) => { handles.delete(Number(h)); return 0; },
    os_user_info: () => newHandle({ kind: "userinfo", username: username() }),
    ui_username: (self, buf, cap, lenPtr) => {
      const u = getHandle(self, "userinfo").username;
      const bytes = new TextEncoder().encode(u);
      writeU64(lenPtr, bytes.length);
      if (Number(cap) < bytes.length) return 1;
      writeBytes(buf, bytes);
      return 0;
    },
    hash_new: (algPtr, algLen) => {
      const alg = readStr(algPtr, algLen);
      if (alg !== "sha256")
        throw new Error("sa-wasm: default host hash alg unsupported: " + alg);
      return newHandle({ kind: "hash", chunks: [] });
    },
    hash_update: (self, dataPtr, dataLen) => {
      const h = getHandle(self, "hash");
      return newHandle({ kind: "hash",
        chunks: [...h.chunks, readBytes(dataPtr, dataLen)] });
    },
    hash_digest: (self) => {
      const h = getHandle(self, "hash");
      const total = h.chunks.reduce((a, c) => a + c.length, 0);
      const all = new Uint8Array(total);
      let off = 0;
      for (const c of h.chunks) { all.set(c, off); off += c.length; }
      return newHandle({ kind: "buffer", bytes: saSha256(all) });
    },
    buf_length: (self) => {
      const v = handles.get(Number(self));
      if (!v) return 0;
      if (v.kind === "buffer") return v.bytes.length;
      if (v.kind === "userinfo") return v.username.length;
      return 0;
    },
    fd_open: (pathPtr) => {
      const r = openEntry(readCStr(pathPtr), 1);
      if (r.err) {
        if (!ctx.lastError)
          ctx.lastError = "sa-wasm: fd_open failed (error " + r.err + ")";
        return -1;
      }
      return r.fd;
    },
    // ABI has no buffer: reads up to 4096 scratch bytes and
    // returns the count (interp stub always returned 3).
    fd_read: (fd) => {
      const entry = fds.get(Number(fd));
      if (!entry) return -1;
      try {
        const got = entryRead(entry, 4096);
        return got === null ? -1 : got.length;
      } catch (e) { ctx.lastError = String(e && e.message || e); return -1; }
    },
    fd_write: (fd, buf, len) => {
      const entry = fds.get(Number(fd));
      if (!entry || Number(len) < 0) return -1;
      const r = entryWrite(entry, readBytes(buf, len));
      return r.err ? -1 : r.n;
    },
    fd_close: (fd) => entryClose(fd),
    // mmap, two shapes (cluster 27): demo ABI mmap(fd, len)
    // bump-allocates len bytes and preads the fd content
    // (snapshot, not a live mapping; munmap no-op 0).  The
    // 6-arg POSIX form (canonical signature is a builtin
    // runtime face; a deviating declaration lands here):
    // anonymous (fd=-1, addr=0) zeroed bump allocation,
    // MAP_FAILED (-1) on fixed addr / file-backed / over
    // the 1GiB wasm32 linear-memory cap / grow failure --
    // never a lying success (komodo 98133 GC reserves must
    // shrink in the frontend profile, not be faked here).
    mmap: (...args) => {
      if (args.length >= 6) {
        const [addr, len, prot, flags, fd] = args;
        const n = Number(len);
        if (Number(addr) !== 0 || Number(fd) !== -1
            || !(n > 0)
            || n > Math.min(960, Math.max(1,
                 Number(opts.gcReserveMiB) || 512)) * 1048576) {
          ctx.lastError = "sa-wasm: mmap fixed-addr/" +
            "file-backed unsupported in default host";
          return -1n;
        }
        const ptr = allocZero(n);
        if (!ptr) {
          ctx.lastError = "sa-wasm: mmap of " + n +
            " bytes exceeds wasm32 linear memory";
          return -1n;
        }
        return BigInt(ptr);
      }
      const [fd, len] = args;
      const entry = fds.get(Number(fd));
      const n = Number(len);
      if (!entry || !(n > 0)) return 0n;
      const ptr = allocZero(n);
      if (!ptr) return 0n;
      try {
        const got = entryRead(entry, n);
        if (got) writeBytes(ptr, got);
      } catch (e) { ctx.lastError = String(e && e.message || e); }
      return BigInt(ptr);
    },
    munmap: (map, len) => 0,
    sa_fd_read: (fd, buf, cap) => {
      if (Number(cap) < 0) return -1n;
      const entry = fds.get(Number(fd));
      if (entry) {
        try {
          const got = entryRead(entry, Number(cap));
          if (got === null) return -1n;
          if (got.length) writeBytes(buf, got);
          return BigInt(got.length);
        } catch (e) {
          ctx.lastError = String(e && e.message || e); return -1n;
        }
      }
      if (webMode()) {
        ctx.lastError = "sa-wasm: sa_fd_read on unknown fd " + fd +
          " in web mode (no raw fds; stdin is not seeded)";
        return -1n;
      }
      try {
        const scratch = Buffer.alloc(Number(cap));
        const n = node.fs.readSync(Number(fd), scratch, 0, Number(cap), null);
        writeBytes(buf, scratch.slice(0, n));
        return BigInt(n);
      } catch (e) { ctx.lastError = String(e && e.message || e); return -1n; }
    },
    sa_fd_write: (fd, buf, len) => {
      if (Number(len) < 0) return -1n;
      const entry = fds.get(Number(fd));
      if (entry) {
        const r = entryWrite(entry, readBytes(buf, len));
        return r.err ? -1n : BigInt(r.n);
      }
      if (webMode()) {
        if (Number(fd) === 1 || Number(fd) === 2) {
          const text = new TextDecoder("utf-8")
            .decode(readBytes(buf, len));
          if (opts.onStdout) opts.onStdout(text, Number(fd));
          else if (typeof console !== "undefined") console.log(text);
          return BigInt(Number(len));
        }
        ctx.lastError = "sa-wasm: sa_fd_write on unknown fd " + fd +
          " in web mode (no raw fds)";
        return -1n;
      }
      try {
        return BigInt(node.fs.writeSync(Number(fd),
          Buffer.from(readBytes(buf, len))));
      } catch (e) { ctx.lastError = String(e && e.message || e); return -1n; }
    },
    sa_fd_close: (fd) => {
      if (fds.has(Number(fd)))
        return entryClose(fd) === 0 ? 0n : -1n;
      if (webMode()) {
        ctx.lastError = "sa-wasm: sa_fd_close on unknown fd " + fd +
          " in web mode (no raw fds)";
        return -1n;
      }
      try { node.fs.closeSync(Number(fd)); return 0n; }
      catch (e) { ctx.lastError = String(e && e.message || e); return -1n; }
    },
    // sa_fs_* core faces (cluster 25): same shapes as interp
    // (fs_err_code numbering, fallible [status, handle] for
    // whole-file reads), backed by Node fs or the localStorage
    // virtual FS.  Chown/symlink/link faces stay
    // host-supply territory (missing face = loud throw).
    sa_fs_file_open: (pathPtr, pathLen, flags) => {
      const r = openEntry(readStr(pathPtr, pathLen), Number(flags));
      return r.err ? r.err : r.fd;
    },
    sa_fs_file_create: (pathPtr, pathLen) =>
      wholeWrite(readStr(pathPtr, pathLen), new Uint8Array(0)),
    sa_fs_file_close: (file) => entryClose(file) === 0 ? 0 : 2,
    sa_fs_file_read: (file, buf, cap) => {
      const entry = fds.get(Number(file));
      if (!entry) return 2;
      try {
        const got = entryRead(entry, Number(cap));
        if (got === null) return 2;
        if (got.length) writeBytes(buf, got);
        return 0;
      } catch (e) { return fsErr(e); }
    },
    sa_fs_file_read_exact: (file, buf, len) => {
      const entry = fds.get(Number(file));
      if (!entry) return 2;
      try {
        const got = entryRead(entry, Number(len));
        if (!got || got.length < Number(len)) return 6;
        if (got.length) writeBytes(buf, got);
        return 0;
      } catch (e) { return fsErr(e); }
    },
    sa_fs_file_write: (file, buf, len) => {
      const entry = fds.get(Number(file));
      if (!entry) return 2;
      const r = entryWrite(entry, readBytes(buf, len));
      return r.err ? r.err : 0;
    },
    sa_fs_file_write_all: (file, buf, len) => {
      const entry = fds.get(Number(file));
      if (!entry) return 2;
      const r = entryWrite(entry, readBytes(buf, len));
      return r.err ? r.err : 0;
    },
    sa_fs_file_flush: (file) => fds.has(Number(file)) ? 0 : 2,
    sa_fs_file_sync: (file) => fds.has(Number(file)) ? 0 : 2,
    sa_fs_file_sync_data: (file) => fds.has(Number(file)) ? 0 : 2,
    sa_fs_file_truncate: (file, newSize) => {
      const entry = fds.get(Number(file));
      if (!entry) return 2;
      if (entry.kind === "web") {
        const got = vfsGet(entry.path);
        if (!got || got.dir) return 2;
        const next = new Uint8Array(Number(newSize));
        next.set(got.bytes.slice(0, Number(newSize)));
        return vfsSet(entry.path, next, false);
      }
      if (entry.kind === "node") {
        try { node.fs.ftruncateSync(entry.real, Number(newSize)); return 0; }
        catch (e) { return fsErr(e); }
      }
      return 6;
    },
    sa_fs_file_seek: (file, whence, offset) => {
      const entry = fds.get(Number(file));
      if (!entry) return 2;
      const off = Number(offset);
      if (entry.kind === "node") {
        let size;
        try { size = node.fs.fstatSync(entry.real).size; }
        catch (e) { return fsErr(e); }
        const pos = Number(whence) === 0 ? off
          : Number(whence) === 1 ? entry.pos + off
          : Number(whence) === 2 ? size + off : -1;
        if (pos < 0) return 1;
        entry.pos = pos;
        return 0;
      }
      let size = 0;
      if (entry.kind === "web") {
        const got = vfsGet(entry.path);
        size = got && !got.dir ? got.bytes.length : 0;
      }
      const pos = Number(whence) === 0 ? off
        : Number(whence) === 1 ? entry.pos + off
        : Number(whence) === 2 ? size + off : -1;
      if (pos < 0) return 1;
      entry.pos = pos;
      return 0;
    },
    sa_fs_read_file: (pathPtr, pathLen, maxBytes) => {
      const r = wholeRead(readStr(pathPtr, pathLen));
      if (r.err) return [BigInt(r.err), 0n];
      if (r.bytes.length > Number(maxBytes)) return [6n, 0n];
      return [0n, newBufferHandle(r.bytes)];
    },
    sa_fs_read_to_string: (pathPtr, pathLen, maxBytes) => {
      const r = wholeRead(readStr(pathPtr, pathLen));
      if (r.err) return [BigInt(r.err), 0n];
      if (r.bytes.length > Number(maxBytes)) return [6n, 0n];
      try {
        new TextDecoder("utf-8", { fatal: true }).decode(r.bytes);
      } catch (e) { return [1n, 0n]; }
      return [0n, newBufferHandle(r.bytes)];
    },
    sa_fs_write_file: (pathPtr, pathLen, buf, len) =>
      wholeWrite(readStr(pathPtr, pathLen), readBytes(buf, len)),
    sa_fs_read_file_base64: (pathPtr, pathLen, maxBytes) => {
      const r = wholeRead(readStr(pathPtr, pathLen));
      if (r.err) return [BigInt(r.err), 0n];
      if (r.bytes.length > Number(maxBytes)) return [6n, 0n];
      return [0n, newBufferHandle(
        new TextEncoder().encode(b64enc(r.bytes)))];
    },
    sa_fs_write_file_base64: (pathPtr, pathLen, buf, len) => {
      let bytes;
      try { bytes = b64dec(readStr(buf, len)); }
      catch (e) { return 1; }
      return wholeWrite(readStr(pathPtr, pathLen), bytes);
    },
    sa_fs_read_buffer_data: (buffer) => {
      const bytes = readBuffers.get(Number(buffer));
      return bytes ? BigInt(allocBytes(bytes)) : 0n;
    },
    sa_fs_read_buffer_len: (buffer) => {
      const bytes = readBuffers.get(Number(buffer));
      return BigInt(bytes ? bytes.length : 0);
    },
    sa_fs_read_buffer_free: (buffer) => {
      readBuffers.delete(Number(buffer)); return 0;
    },
    sa_fs_read_dir_json: (pathPtr, pathLen, maxEntries) => {
      const path = readStr(pathPtr, pathLen);
      let entries;
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null) return [4n, 0n];
        const self = vfsGet(norm);
        if (self === null) return [3n, 0n];
        const prefix = norm === "" ? "" : norm + "/";
        const seen = new Map();
        for (const e of vfsList()) {
          if (prefix && !e.path.startsWith(prefix)) continue;
          const rest = e.path.slice(prefix.length);
          if (!rest) continue;
          const name = rest.split("/")[0];
          const isDir = e.dir || rest.includes("/");
          if (!seen.has(name))
            seen.set(name, { name, isDirectory: isDir,
              isFile: !isDir });
          else if (isDir) {
            seen.get(name).isDirectory = true;
            seen.get(name).isFile = false;
          }
        }
        entries = [...seen.values()];
      } else {
        const full = nodePath(path);
        if (full === null) return [4n, 0n];
        try {
          entries = node.fs.readdirSync(full,
            { withFileTypes: true }).map((d) => ({
              name: d.name, isDirectory: d.isDirectory(),
              isFile: d.isFile() }));
        } catch (e) { return [BigInt(fsErr(e)), 0n]; }
      }
      entries = entries.slice(0, Number(maxEntries));
      return [0n, newBufferHandle(new TextEncoder().encode(
        JSON.stringify({ entries })))];
    },
    sa_fs_dir_buffer_data: (buffer) => {
      const bytes = readBuffers.get(Number(buffer));
      return bytes ? BigInt(allocBytes(bytes)) : 0n;
    },
    sa_fs_dir_buffer_len: (buffer) => {
      const bytes = readBuffers.get(Number(buffer));
      return BigInt(bytes ? bytes.length : 0);
    },
    sa_fs_dir_buffer_free: (buffer) => {
      readBuffers.delete(Number(buffer)); return 0;
    },
    sa_fs_remove_file: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null || norm === "") return 4;
        const got = vfsGet(norm);
        if (!got) return 3;
        if (got.dir) return 6;
        vfsRemove(norm);
        return 0;
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try { node.fs.unlinkSync(full); return 0; }
      catch (e) { return fsErr(e); }
    },
    sa_fs_rename: (fromPtr, fromLen, toPtr, toLen) => {
      const from = readStr(fromPtr, fromLen);
      const to = readStr(toPtr, toLen);
      if (webMode()) {
        const a = normPath(from), b = normPath(to);
        if (a === null || b === null || a === "" || b === "")
          return 4;
        if (a === b) return vfsGetRaw(a) ? 0 : 3;
        const got = vfsGetRaw(a);
        if (!got) return 3;
        // Cluster 55 (lion 99556 #1): mute the
        // set+remove pair, emit one rename after both
        // sides land -- callbacks never observe the
        // transient both-visible state.
        fsWatchMute++;
        let st;
        try {
          st = got.symlink
            ? vfsSetLink(b, got.target,
                got.lastModified ?? null,
                got.mode ?? null)
            : vfsSetRaw(b, got.bytes, got.dir,
                got.lastModified ?? null,
                got.mode ?? null);
          if (!st) vfsRemove(a);
        } finally { fsWatchMute--; }
        if (st) return st;
        emitFsWatch("rename", b, got, "local", a);
        return 0;
      }
      const fa = nodePath(from), fb = nodePath(to);
      if (fa === null || fb === null) return 4;
      try { node.fs.renameSync(fa, fb); return 0; }
      catch (e) { return fsErr(e); }
    },
    sa_fs_make_dir: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null || norm === "") return 4;
        if (vfsGet(norm)) return 6;
        return vfsSet(norm, new Uint8Array(0), true);
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try { node.fs.mkdirSync(full); return 0; }
      catch (e) { return fsErr(e); }
    },
    sa_fs_create_dir: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null || norm === "") return 4;
        if (vfsGet(norm)) return 6;
        return vfsSet(norm, new Uint8Array(0), true);
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try { node.fs.mkdirSync(full); return 0; }
      catch (e) { return fsErr(e); }
    },
    sa_fs_mkdir_p: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null) return 4;
        if (norm === "") return 0;
        let cur = "";
        for (const seg of norm.split("/")) {
          cur = cur ? cur + "/" + seg : seg;
          const got = vfsGet(cur);
          if (got && !got.dir) return 6;
          if (!got) {
            const st = vfsSet(cur, new Uint8Array(0), true);
            if (st) return st;
          }
        }
        return 0;
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try { node.fs.mkdirSync(full, { recursive: true }); return 0; }
      catch (e) { return fsErr(e); }
    },
    sa_fs_remove_dir: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null || norm === "") return 4;
        const got = vfsGet(norm);
        if (!got) return 3;
        if (!got.dir) return 6;
        if (vfsList().some((e) => e.path.startsWith(norm + "/")))
          return 6;
        vfsRemove(norm);
        return 0;
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try { node.fs.rmdirSync(full); return 0; }
      catch (e) { return fsErr(e); }
    },
    sa_fs_remove_dir_all: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null || norm === "") return 4;
        if (!vfsGet(norm)) return 3;
        for (const e of vfsList())
          if (e.path === norm || e.path.startsWith(norm + "/"))
            vfsRemove(e.path);
        return 0;
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try {
        node.fs.rmSync(full, { recursive: true, force: false });
        return 0;
      } catch (e) { return fsErr(e); }
    },
    sa_fs_remove_path: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      if (webMode()) {
        const norm = normPath(path);
        if (norm === null || norm === "") return 4;
        if (!vfsGet(norm)) return 3;
        for (const e of vfsList())
          if (e.path === norm || e.path.startsWith(norm + "/"))
            vfsRemove(e.path);
        return 0;
      }
      const full = nodePath(path);
      if (full === null) return 4;
      try {
        node.fs.rmSync(full, { recursive: true, force: false });
        return 0;
      } catch (e) { return fsErr(e); }
    },
    sa_fs_copy_file: (fromPtr, fromLen, toPtr, toLen) => {
      const r = wholeRead(readStr(fromPtr, fromLen));
      if (r.err) return r.err;
      return wholeWrite(readStr(toPtr, toLen), r.bytes);
    },
    sa_fs_metadata: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      let meta = null;
      if (path === "/dev/null")
        meta = { isFile: false, isDirectory: false, len: 0 };
      else if (webMode()) {
        const norm = normPath(path);
        if (norm === null) return [4n, 0n];
        const got = vfsGet(norm);
        if (!got) return [3n, 0n];
        meta = { isFile: !got.dir, isDirectory: got.dir,
          len: got.dir ? 0 : got.bytes.length };
      } else {
        const full = nodePath(path);
        if (full === null) return [4n, 0n];
        try {
          const st = node.fs.statSync(full);
          meta = { isFile: st.isFile(),
            isDirectory: st.isDirectory(), len: st.size };
        } catch (e) { return [BigInt(fsErr(e)), 0n]; }
      }
      const h = nextHandle++;
      readBuffers.set(h, meta);
      return [0n, BigInt(h)];
    },
    sa_fs_metadata_json: (pathPtr, pathLen) => {
      const path = readStr(pathPtr, pathLen);
      const r = wholeRead(path);
      let meta;
      if (r.err) {
        // Directory shape has no whole-file read; report dir.
        if (webMode()) {
          const norm = normPath(path);
          const got = norm === null ? null : vfsGet(norm);
          if (!got || !got.dir) return [BigInt(r.err), 0n];
          meta = { isFile: false, isDirectory: true, len: 0 };
        } else return [BigInt(r.err), 0n];
      } else meta = { isFile: true, isDirectory: false,
        len: r.bytes.length };
      return [0n, newBufferHandle(new TextEncoder().encode(
        JSON.stringify(meta)))];
    },
    sa_fs_metadata_len: (metadata) => {
      const m = readBuffers.get(Number(metadata));
      return BigInt(m && typeof m.len === "number" ? m.len : 0);
    },
    sa_fs_metadata_is_file: (metadata) => {
      const m = readBuffers.get(Number(metadata));
      return m && m.isFile ? 1 : 0;
    },
    sa_fs_metadata_is_directory: (metadata) => {
      const m = readBuffers.get(Number(metadata));
      return m && m.isDirectory ? 1 : 0;
    },
    // sai declares i32! (fallible): [status, value].
    sa_fs_metadata_free: (metadata) => {
      readBuffers.delete(Number(metadata)); return [0n, 0];
    },
    sa_http_client_new: (useTls, outPtr) => httpNew(outPtr),
    sa_http_client_new_v2: (useTls, caPtr, caLen, outPtr) => httpNew(outPtr),
    sa_http_client_req_new: httpReqNew,
    sa_http_client_req_new_v2: httpReqNew,
    sa_http_client_req_add_header: httpAddHeader,
    sa_http_client_req_add_header_v2: httpAddHeader,
    sa_http_client_req_set_body: httpSetBody,
    sa_http_client_req_set_body_v2: httpSetBody,
    sa_http_client_req_set_timeout_v2: (req, ms) => {
      const r = httpReqs.get(Number(req)); if (!r) return 5;
      r.timeoutMs = Number(ms); return 0;
    },
    sa_http_client_req_set_max_response_bytes_v2: (req, max) => {
      const r = httpReqs.get(Number(req));
      if (!r || !Number(max)) return 5;
      r.maxBytes = Number(max); return 0;
    },
    sa_http_client_req_send: httpDoSend,
    sa_http_client_req_send_v2: httpDoSend,
    sa_http_client_req_send_async: httpSendAsync,
    sa_http_client_req_send_async_v2: httpSendAsync,
    sa_http_client_async_poll: httpPoll,
    sa_http_client_async_poll_v2: (op, timeoutMs, outPtr) => httpPoll(op, outPtr),
    sa_http_client_async_take_response: httpTake,
    sa_http_client_async_take_response_v2: httpTake,
    sa_http_client_async_cancel_v2: (op) => {
      const state = httpOps.get(Number(op));
      if (!state) return 5;
      state.cancelled = true;
      state.done = true;
      state.error = "sa-wasm: async http op cancelled";
      return 0;
    },
    sa_http_client_async_free: freeFrom(httpOps),
    sa_http_client_async_free_v2: (op) => httpOps.delete(Number(op)) ? 0 : 5,
    sa_http_client_resp_status: (resp) => {
      const r = httpResps.get(Number(resp));
      return r ? r.status : 0;
    },
    sa_http_client_resp_body_reader: (resp, outPtr) => {
      const r = httpResps.get(Number(resp));
      if (!r || !outPtr) return 2;
      const h = nextHandle++;
      httpReaders.set(h, { resp: r, pos: 0 });
      writeU64(outPtr, h); return 0;
    },
    sa_http_client_resp_read_chunk: (reader, buf, cap, outLen) => {
      const rd = httpReaders.get(Number(reader));
      if (!rd) return 2;
      const n = Math.min(Number(cap), rd.resp.body.length - rd.pos);
      if (n > 0) {
        writeBytes(buf, rd.resp.body.slice(rd.pos, rd.pos + n));
        rd.pos += n;
      }
      writeU64(outLen, Math.max(0, n));
      return 0;
    },
    sa_http_client_resp_body_len: (resp) => {
      const r = httpResps.get(Number(resp));
      return BigInt(r ? r.body.length : 0);
    },
    sa_http_client_resp_free: freeFrom(httpResps),
    sa_http_client_body_reader_free: freeFrom(httpReaders),
    sa_http_client_req_free: freeFrom(httpReqs),
    sa_http_client_free: (client) => httpClients.delete(Number(client)) ? 0 : 2,
    sa_http_fetch_bytes: (urlPtr, urlLen, buf, cap, outLen) => {
      if (!outLen) return 1;
      writeU64(outLen, 0);
      const url = readStr(urlPtr, urlLen);
      if (!url.startsWith("http://") && !url.startsWith("https://")
          && !url.startsWith("data:"))
        return 1;
      const resp = httpSend({ method: 1, url, headers: [],
        body: null, timeoutMs: 0, maxBytes: 0 });
      if (!resp) return 6;
      writeU64(outLen, resp.body.length);
      if (resp.body.length > Number(cap)) return 9;
      if (resp.body.length > 0) writeBytes(buf, resp.body);
      return 0;
    },
    sa_http_client_websocket_connect: (client, urlPtr, urlLen, outWs) =>
      httpClients.has(Number(client))
        ? wsConnect(readStr(urlPtr, urlLen), outWs) : 2,
    sa_http_client_websocket_connect_v2:
      (client, urlPtr, urlLen, timeoutMs, outWs) =>
        httpClients.has(Number(client))
          ? wsConnect(readStr(urlPtr, urlLen), outWs) : 2,
    sa_http_websocket_read: wsRead,
    sa_http_websocket_read_v2: wsRead,
    sa_http_websocket_write: (ws, opcode, dataPtr, dataLen) =>
      wsWrite(ws, opcode, dataPtr, dataLen, 0),
    sa_http_websocket_write_v2: (ws, opcode, dataPtr, dataLen, outWritten) =>
      wsWrite(ws, opcode, dataPtr, dataLen, outWritten),
    sa_http_websocket_poll_v2: (ws, interests, timeoutMs, outEvents) => {
      const entry = wsHandles.get(Number(ws));
      if (!entry || !outEvents) return 2;
      writeU64(outEvents, entry.queue.length ? 1 : 0);
      return 0;
    },
    sa_http_websocket_close_v2: (ws, code, reasonPtr, reasonLen) => {
      const entry = wsHandles.get(Number(ws));
      if (!entry) return 2;
      if (entry.socket) {
        try { entry.socket.close(Number(code) || 1000,
          readStr(reasonPtr, reasonLen)); } catch (e) { /* closed */ }
      }
      entry.closed = true;
      return 0;
    },
    sa_http_websocket_free: (ws) => {
      const entry = wsHandles.get(Number(ws));
      if (entry && entry.socket) {
        try { entry.socket.close(); } catch (e) { /* closed */ }
      }
      return wsHandles.delete(Number(ws)) ? 0 : 2;
    },
    sa_http_websocket_free_v2: (ws) => {
      const entry = wsHandles.get(Number(ws));
      if (entry && entry.socket) {
        try { entry.socket.close(); } catch (e) { /* closed */ }
      }
      return wsHandles.delete(Number(ws)) ? 0 : 2;
    },
    sa_http_client_sse_post: (urlPtr, urlLen, bodyPtr, bodyLen,
        keyPtr, keyLen, outHandle) =>
      ssePost(readStr(urlPtr, urlLen), readBytes(bodyPtr, bodyLen),
        keyLen && Number(keyLen) > 0 ? readStr(keyPtr, keyLen) : "",
        outHandle),
    sa_http_client_sse_read: (handle, buf, cap, outLen) => {
      const entry = sseHandles.get(Number(handle));
      if (!entry || !outLen) return 1;
      writeU64(outLen, 0);
      if (Number(cap) <= 0) return 0;
      let n = 0;
      while (n < Number(cap) && entry.chunks.length) {
        const chunk = entry.chunks[0];
        const take = Math.min(chunk.length, Number(cap) - n);
        writeBytes(Number(buf) + n, chunk.slice(0, take));
        if (take === chunk.length) entry.chunks.shift();
        else entry.chunks[0] = chunk.slice(take);
        n += take;
      }
      writeU64(outLen, n);
      return 0;
    },
    sa_http_client_sse_poll: (handle, outDone) => {
      const entry = sseHandles.get(Number(handle));
      if (!entry || !outDone) return 1;
      mem()[Number(outDone)] = entry.done;
      return 0;
    },
    sa_http_client_sse_status: (handle) => {
      const entry = sseHandles.get(Number(handle));
      return entry ? entry.status : 0;
    },
    sa_http_client_sse_free: (handle) =>
      sseHandles.delete(Number(handle)) ? 0 : 1,
    // OCaml-runtime externs (cluster 27): interp shapes.
    // sa_io handles: stdin 1, stdout 2, stderr 3; status 0
    // ok / 2 bad handle.  sa_io_write's 4th arg (optional
    // out-written ptr) mirrors interp.
    sa_io_stdin: () => 1,
    sa_io_stdout: () => 2,
    sa_io_stderr: () => 3,
    sa_io_write_all: (h, ptr, len) => {
      const n = Number(len);
      if (Number(h) === 2) stdoutWrite(readBytes(ptr, n), 1);
      else if (Number(h) === 3) stdoutWrite(readBytes(ptr, n), 2);
      else return 2;
      return 0;
    },
    sa_io_write: (h, ptr, len, outWritten) => {
      const n = Number(len);
      if (Number(h) === 2) stdoutWrite(readBytes(ptr, n), 1);
      else if (Number(h) === 3) stdoutWrite(readBytes(ptr, n), 2);
      else return 2;
      if (outWritten) writeU64(outWritten, n);
      return 0;
    },
    sa_io_read: (h, ptr, cap, outRead) => {
      if (Number(h) !== 1) return 2;
      const n = Math.max(0, Number(cap));
      let got = new Uint8Array(0);
      if (opts.stdin !== undefined) {
        if (stdinBytes === null)
          stdinBytes = typeof opts.stdin === "string"
            ? new TextEncoder().encode(opts.stdin)
            : new Uint8Array(opts.stdin);
        got = stdinBytes.slice(stdinPos, stdinPos + n);
        stdinPos += got.length;
      } else if (node.fs) {
        try {
          const scratch = Buffer.alloc(n);
          const r = node.fs.readSync(0, scratch, 0, n, null);
          got = new Uint8Array(scratch.slice(0, r));
        } catch (e) {
          ctx.lastError = String(e && e.message || e);
          return 2;
        }
      }
      if (got.length) writeBytes(ptr, got);
      if (outRead) writeU64(outRead, got.length);
      return 0;
    },
    sys_exit: (code) => exitWith(code),
    sa_sys_exit: (code) => exitWith(code),
    exit: (code) => exitWith(code),
    abort: () => exitWith(134),
    getpid: () => (typeof process !== "undefined"
      && process.pid) || 1,
    sys_argc: () => argvList().length,
    sys_argv: (idx) => {
      const argv = argvList();
      const i = Number(idx);
      if (!(i >= 0) || i >= argv.length) return 0n;
      if (!argvPtrs.has(i)) {
        const bytes = new TextEncoder().encode(
          String(argv[i]) + "\0");
        argvPtrs.set(i, allocBytes(bytes));
      }
      return BigInt(argvPtrs.get(i));
    },
    sa_env_argc: () => BigInt(argvList().length),
    sa_env_args_json: () => BigInt(descriptorAlloc(
      new TextEncoder().encode(JSON.stringify(argvList())))),
    sa_env_get: (keyPtr, keyLen) => {
      const key = readStr(keyPtr, keyLen);
      if (!key || key.includes("\0") || key.includes("="))
        return 0n;
      const v = envMap()[key];
      if (v === undefined) return 0n;
      return BigInt(descriptorAlloc(
        new TextEncoder().encode(String(v))));
    },
    sa_env_has: (keyPtr, keyLen) => {
      const key = readStr(keyPtr, keyLen);
      if (!key || key.includes("\0") || key.includes("="))
        return 1;
      return envMap()[key] === undefined ? 3 : 0;
    },
    sa_env_set_var: (keyPtr, keyLen, valPtr, valLen) => {
      const key = readStr(keyPtr, keyLen);
      if (!key || key.includes("\0") || key.includes("="))
        return 1;
      if (!opts.env) opts.env = { ...envMap() };
      opts.env[key] = readStr(valPtr, valLen);
      return 0;
    },
    sa_env_remove_var: (keyPtr, keyLen) => {
      const key = readStr(keyPtr, keyLen);
      if (!key || key.includes("\0") || key.includes("="))
        return 1;
      if (!opts.env) opts.env = { ...envMap() };
      delete opts.env[key];
      return 0;
    },
    sa_env_buffer_len: (buf) => !buf ? 0n
      : new DataView(ctx.instance.exports.memory.buffer)
          .getBigUint64(Number(buf), true),
    sa_env_buffer_data: (buf) => !buf ? 0n
      : BigInt(Number(buf) + 16),
    sa_env_buffer_free: (buf) => 0,
    sa_modstate_get_u64: (key) => {
      const cell = modstate.get(BigInt(key).toString());
      if (cell === undefined) return 0n;
      return new DataView(ctx.instance.exports.memory.buffer)
        .getBigUint64(cell, true);
    },
    sa_modstate_set_u64: (key, value) => {
      const k = BigInt(key).toString();
      let cell = modstate.get(k);
      if (cell === undefined) {
        if (modstate.size >= 64) return 5;
        cell = allocZero(8);
        if (!cell) return 5;
        modstate.set(k, cell);
      }
      writeU64(cell, BigInt(value));
      return 0;
    },
    sa_modstate_slot: (key) => {
      const k = BigInt(key).toString();
      let cell = modstate.get(k);
      if (cell === undefined) {
        if (modstate.size >= 64) return 0n;
        cell = allocZero(8);
        if (!cell) return 0n;
        modstate.set(k, cell);
      }
      return BigInt(cell);
    },
    memset: (dst, val, n) => {
      mem().fill(Number(val) & 0xff, Number(dst),
        Number(dst) + Number(n));
      return BigInt(dst);
    },
    memmove: (dst, src, n) => {
      mem().copyWithin(Number(dst), Number(src),
        Number(src) + Number(n));
      return BigInt(dst);
    },
    memcpy: (dst, src, n) => {
      mem().copyWithin(Number(dst), Number(src),
        Number(src) + Number(n));
      return BigInt(dst);
    },
    memcmp: (a, b, n) => {
      const x = readBytes(a, n), y = readBytes(b, n);
      for (let i = 0; i < x.length; i++)
        if (x[i] !== y[i]) return x[i] - y[i];
      return 0;
    },
    strlen: (ptr) => {
      const m = mem(); let end = Number(ptr);
      while (end < m.length && m[end] !== 0) end++;
      return BigInt(end - Number(ptr));
    },
    mprotect: (addr, len, prot) => 0,
    time: (tloc) => {
      const sec = Math.floor(Date.now() / 1000);
      if (tloc) writeU64(tloc, sec);
      return BigInt(sec);
    },
    sa_time_unix_s: () => BigInt(Math.floor(Date.now() / 1000)),
    sa_time_unix_ms: () => BigInt(Date.now()),
    sa_time_unix_ns: () => BigInt(Date.now()) * 1000000n,
    sa_time_instant_ns: () => BigInt(Math.round(
      (typeof performance !== "undefined"
        ? performance.now() : Date.now()) * 1e6)),
    sa_time_cpu_ns: () => BigInt(Math.round(
      (typeof process !== "undefined" && process.cpuUsage
        ? (() => { const u = process.cpuUsage();
            return (u.user + u.system) * 1000; })()
        : Date.now() * 1e6))),
    // signal/dl/sqlite (cluster 15): synthetic handle tables
    // mirroring the interp stubs.  No OS signal is delivered, no
    // native library is loaded, no database file is touched --
    // registration/lookup/step shapes only, disclosed in docs.
    signal: (sig, handler) => {
      const n = Number(sig);
      if (!Number.isInteger(n) || n < 1 || n > 64) return -1;
      sigHandlers.set(n, handler);
      return n;
    },
    dlopen: (pathPtr, flags) => {
      const h = nextHandle++;
      dlLibs.set(h, { path: readCStr(pathPtr), flags: Number(flags) });
      return BigInt(h);
    },
    dlsym: (handle, symPtr) => {
      if (!dlLibs.has(Number(handle))) return 0n;
      const name = readCStr(symPtr);
      const key = Number(handle) + ":" + name;
      if (!dlSyms.has(key)) dlSyms.set(key, nextHandle++);
      return BigInt(dlSyms.get(key));
    },
    dlclose: (handle) => dlLibs.delete(Number(handle)) ? 0 : -1,
    sqlite3_prepare: (db, sqlPtr, len, stmtOut) => {
      const h = nextHandle++;
      sqliteStmts.set(h, { sql: readStr(sqlPtr, Math.max(0, Number(len))),
        stepped: false });
      return 0;
    },
    sqlite3_step: (stmt) => {
      const st = sqliteStmts.get(Number(stmt));
      if (st) st.stepped = true;
      return 101;
    },
    sqlite3_finalize: (stmt) => {
      sqliteStmts.delete(Number(stmt));
      return 0;
    },
    // http server (cluster 15): accept cannot block synchronously,
    // so the default host serves caller-seeded requests from
    // options.httpServerRequests = [{path, headers, body}, ...]
    // and collects responses for api.httpServerResponses().  No
    // socket is opened; an empty queue throws loudly at accept.
    sa_http_server_new: (outPtr) => {
      if (!outPtr) return 2;
      const h = nextHandle++;
      httpServers.set(h, { started: false });
      writeU64(outPtr, h); return 0;
    },
    sa_http_server_start: (server, hostPtr, hostLen, port) => {
      const srv = httpServers.get(Number(server));
      if (!srv) return 2;
      srv.started = true;
      srv.host = readStr(hostPtr, hostLen);
      srv.port = Number(port);
      return 0;
    },
    sa_http_server_accept: (server, outReq) => {
      if (!httpServers.has(Number(server)) || !outReq) return 2;
      const seed = serverQueue.shift();
      if (!seed)
        throw new Error("sa-wasm: http server accept with empty " +
          "seeded queue (options.httpServerRequests); sync accept " +
          "cannot block -- seed a request or supply host " +
          "sa_http_server_accept");
      const h = nextHandle++;
      httpServerReqs.set(h, {
        path: seed.path || "/",
        headers: seed.headers || {},
        body: seed.body || "" });
      writeU64(outReq, h); return 0;
    },
    sa_http_server_req_get_path: (req, outPtr, outLen) => {
      const r = httpServerReqs.get(Number(req));
      if (!r || !outPtr || !outLen) return 2;
      return writeStrOut(outPtr, outLen, r.path);
    },
    sa_http_server_req_get_header: (req, kPtr, kLen, outPtr, outLen) => {
      const r = httpServerReqs.get(Number(req));
      if (!r || !outPtr || !outLen) return 2;
      const key = readStr(kPtr, kLen).toLowerCase();
      for (const [k, v] of Object.entries(r.headers))
        if (k.toLowerCase() === key)
          return writeStrOut(outPtr, outLen, String(v));
      return 1;
    },
    sa_http_server_req_get_body: (req, outPtr, outLen) => {
      const r = httpServerReqs.get(Number(req));
      if (!r || !outPtr || !outLen) return 2;
      return writeStrOut(outPtr, outLen, r.body);
    },
    sa_http_server_resp_stream_new: (req, status, outResp) => {
      if (!httpServerReqs.has(Number(req)) || !outResp) return 2;
      const h = nextHandle++;
      httpServerResps.set(h, { status: Number(status), chunks: [] });
      writeU64(outResp, h); return 0;
    },
    sa_http_server_resp_stream_write: (resp, bodyPtr, bodyLen) => {
      const r = httpServerResps.get(Number(resp));
      if (!r) return 2;
      r.chunks.push(readBytes(bodyPtr, bodyLen));
      return 0;
    },
    sa_http_server_resp_stream_flush: (resp) =>
      httpServerResps.has(Number(resp)) ? 0 : 2,
    sa_http_server_resp_stream_end: (resp) => {
      const r = httpServerResps.get(Number(resp));
      if (!r) return 2;
      const total = r.chunks.reduce((a, c) => a + c.length, 0);
      const body = new Uint8Array(total);
      let pos = 0;
      for (const c of r.chunks) { body.set(c, pos); pos += c.length; }
      ctx.httpServerResponses.push({ status: r.status,
        body: new TextDecoder("utf-8").decode(body) });
      return 0;
    },
    sa_http_server_resp_stream_free: freeFrom(httpServerResps),
    sa_http_server_req_free: freeFrom(httpServerReqs),
    sa_http_server_free: freeFrom(httpServers),
  };
}
export async function instantiateSaWasm(bytes, host = {}, grants = [],
    options = {}) {
  for (const cap of requiredCapabilities) {
    if (!grants.includes(cap))
      throw new Error("sa-wasm: capability not granted: " + cap);
  }
  let storage = options.localStorage || null;
  if (!storage) try { storage = globalThis.localStorage; } catch (e) {}
  const ctx = { instance: null, node: {}, options, storage, lastError: null };
  const missing = externImports.filter(
    (ext) => typeof host[ext.name] !== "function");
  let defaults = {};
  if (missing.length && options.defaultHost !== false) {
    const names = missing.map((ext) => ext.name);
    const server = names.find((n) => n.startsWith("sa_http_server"));
    if (server && !(options.httpServerRequests
        && options.httpServerRequests.length))
      throw new Error("sa-wasm: sync http server unavailable in " +
        "glue default host (accept cannot block): " + server +
        "; seed options.httpServerRequests or supply host." + server);
    const needFs = names.some((n) => /^(fd_|sa_fd_|sa_fs_)/.test(n)
      || n === "mmap" || n === "munmap");
    const needHttp = names.some((n) => n.startsWith("sa_http_client")
      || n.startsWith("sa_http_websocket") || n === "sa_http_fetch_bytes");
    const needOs = names.some((n) => n.startsWith("npm_") || n === "os_user_info");
    // Web mode: forced, or localStorage fallback; neither = loud.
    const webHost = options.webHost === true || !!options.localStorage;
    const fsName = names.find((n) => n.startsWith("fd_")
      || n.startsWith("sa_fd_") || n.startsWith("sa_fs_") || n === "mmap");
    if ((needFs || needHttp || needOs) && !webHost) {
      try {
        if (needFs) {
          ctx.node.fs = await import("node:fs");
          ctx.node.path = await import("node:path");
        }
        if (needHttp) ctx.node.cp = await import("node:child_process");
        if (needOs) ctx.node.os = await import("node:os");
      } catch (e) {
        if (needFs && !storage)
          throw new Error("sa-wasm: fd host unavailable: no node:fs " +
            "and no localStorage for " + fsName);
      }
    } else if (needFs && webHost && !storage) {
      throw new Error("sa-wasm: web fs unavailable: no localStorage for " + fsName);
    }
    defaults = saDefaultHost(ctx);
  }
  const imports = {};
  for (const ext of externImports) {
    let fn = typeof host[ext.name] === "function"
      ? host[ext.name] : defaults[ext.name];
    if (typeof host[ext.name] !== "function"
        && typeof fn === "function"
        && (ext.result === "i32" || ext.result === "i64")) {
      const raw = fn;
      fn = (...args) => {
        const r = raw(...args);
        return ext.result === "i32"
          ? (typeof r === "bigint" ? Number(r) : r)
          : (typeof r === "number" ? BigInt(r) : r);
      };
    }
    if (typeof fn !== "function")
      throw new Error("sa-wasm: missing host extern: " + ext.name);
    (imports[ext.module] ??= {})[ext.name] = (...args) => {
      try { return fn(...args); }
      catch (e) {
        throw new Error("sa extern " + ext.name + " threw: " +
          (e && e.message ? e.message : String(e)), { cause: e });
      }
    };
  }
  const { instance } = await WebAssembly.instantiate(bytes, imports);
  ctx.instance = instance;
  const decoder = new TextDecoder("utf-8");
  return {
    instance,
    readString(ptr, len) {
      const view = new Uint8Array(instance.exports.memory.buffer,
        Number(ptr), Number(len));
      return decoder.decode(view.slice());
    },
    tagInt, untagInt,
    // Closure layout {code_index, ncaptures, captures...}:
    // bump-allocate via exported sa_heap_ptr, growing memory
    // on demand (grow failure throws, never wraps).
    makeClosure(target, captures = []) {
      const idx = typeof target === "string"
        ? closureTargets[target] : target;
      if (!Number.isInteger(idx) || idx < 0)
        throw new Error("sa-wasm: unknown closure target: " + target);
      const size = 16 + 8 * captures.length;
      const heap = instance.exports.sa_heap_ptr;
      const ptr = heap.value;
      const end = ptr + size;
      const have = instance.exports.memory.buffer.byteLength;
      if (end > have) {
        const pages = Math.ceil((end - have) / 65536);
        let grown;
        try { grown = instance.exports.memory.grow(pages); }
        catch (e) { grown = -1; }
        if (grown === -1)
          throw new Error("sa-wasm: memory grow failed in makeClosure");
      }
      heap.value = (end + 7) & ~7;
      const view = new DataView(instance.exports.memory.buffer);
      view.setBigInt64(ptr, BigInt(idx), true);
      view.setBigInt64(ptr + 8, BigInt(captures.length), true);
      captures.forEach((c, i) =>
        view.setBigInt64(ptr + 16 + 8 * i, BigInt(c), true));
      return BigInt(ptr);
    },
    // Minimal arena checkpoint: save/restore the bump heap
    // pointer.  Caller guarantees no live references into
    // the rewound region (SA Release stays a no-op).
    arenaCheckpoint() { return instance.exports.sa_heap_ptr.value; },
    arenaRestore(ptr) { instance.exports.sa_heap_ptr.value = ptr; },
    hostError() { return ctx.lastError; },
    httpServerResponses() { return ctx.httpServerResponses || []; },
    // Web host (cluster 25); needs matching default-host faces.
    httpSendAsync(input) { if (!ctx.httpSendAsync) throw new Error("sa-wasm: httpSendAsync needs an sa_http_client_*/sa_http_fetch_bytes face"); return ctx.httpSendAsync(input); },
    prefetchHttp(input) { if (!ctx.prefetchHttp) throw new Error("sa-wasm: prefetchHttp needs an sa_http_client_*/sa_http_fetch_bytes face"); return ctx.prefetchHttp(input); },
    webFsFiles() { if (!ctx.webFsFiles) throw new Error("sa-wasm: webFsFiles needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.webFsFiles(); },
    fsOverlayFiles(options) { if (!ctx.fsOverlayFiles) throw new Error("sa-wasm: fsOverlayFiles needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsOverlayFiles(options); },
    // Authorized fs (cluster 26): simulated FS is the test/
    // default face; real use authorizes local files/dirs.
    fsAuthorizeFile(options) { if (!ctx.fsAuthorizeFile) throw new Error("sa-wasm: fsAuthorizeFile needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsAuthorizeFile(options); },
    fsAuthorizeDirectory(options) { if (!ctx.fsAuthorizeDirectory) throw new Error("sa-wasm: fsAuthorizeDirectory needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsAuthorizeDirectory(options); },
    fsFlushAuthorized(path) { if (!ctx.fsFlushAuthorized) throw new Error("sa-wasm: fsFlushAuthorized needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsFlushAuthorized(path); },
    fsRestoreAuthorized(options) { if (!ctx.fsRestoreAuthorized) throw new Error("sa-wasm: fsRestoreAuthorized needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsRestoreAuthorized(options); },
    fsRevokeAuthorized(path) { if (!ctx.fsRevokeAuthorized) throw new Error("sa-wasm: fsRevokeAuthorized needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsRevokeAuthorized(path); },
    fsClearAuthorized() { if (!ctx.fsClearAuthorized) throw new Error("sa-wasm: fsClearAuthorized needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsClearAuthorized(); },
    fsOpfsLoad(options) { if (!ctx.fsOpfsLoad) throw new Error("sa-wasm: fsOpfsLoad needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsOpfsLoad(options); },
    fsOpfsFlush(path) { if (!ctx.fsOpfsFlush) throw new Error("sa-wasm: fsOpfsFlush needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsOpfsFlush(path); },
    fsStorageEstimate(options) { if (!ctx.fsStorageEstimate) throw new Error("sa-wasm: fsStorageEstimate needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsStorageEstimate(options); },
    fsInstallAutoFlush(options) { if (!ctx.fsInstallAutoFlush) throw new Error("sa-wasm: fsInstallAutoFlush needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsInstallAutoFlush(options); },
    fsCheckExternal(options) { if (!ctx.fsCheckExternal) throw new Error("sa-wasm: fsCheckExternal needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsCheckExternal(options); },
    fsReloadExternal(options) { if (!ctx.fsReloadExternal) throw new Error("sa-wasm: fsReloadExternal needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsReloadExternal(options); },
    fsInstallCrossTab(options) { if (!ctx.fsInstallCrossTab) throw new Error("sa-wasm: fsInstallCrossTab needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsInstallCrossTab(options); },
    fsImportFiles(files, options) { if (!ctx.fsImportFiles) throw new Error("sa-wasm: fsImportFiles needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsImportFiles(files, options); },
    fsExportFile(path, options) { if (!ctx.fsExportFile) throw new Error("sa-wasm: fsExportFile needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsExportFile(path, options); },
    fsStat(path, options) { if (!ctx.fsStat) throw new Error("sa-wasm: fsStat needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsStat(path, options); },
    fsLstat(path) { if (!ctx.fsLstat) throw new Error("sa-wasm: fsLstat needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsLstat(path); },
    fsSymlink(target, path, options) { if (!ctx.fsSymlink) throw new Error("sa-wasm: fsSymlink needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsSymlink(target, path, options); },
    fsReadlink(path) { if (!ctx.fsReadlink) throw new Error("sa-wasm: fsReadlink needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsReadlink(path); },
    fsChmod(path, mode) { if (!ctx.fsChmod) throw new Error("sa-wasm: fsChmod needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsChmod(path, mode); },
    fsWatch(cb, options) { if (!ctx.fsWatch) throw new Error("sa-wasm: fsWatch needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsWatch(cb, options); },
    fsDownloadFile(path, options) { if (!ctx.fsDownloadFile) throw new Error("sa-wasm: fsDownloadFile needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsDownloadFile(path, options); },
    fsInstallDropImport(target, options) { if (!ctx.fsInstallDropImport) throw new Error("sa-wasm: fsInstallDropImport needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsInstallDropImport(target, options); },
    fsExportZip(path, options) { if (!ctx.fsExportZip) throw new Error("sa-wasm: fsExportZip needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsExportZip(path, options); },
    fsDownloadZip(path, options) { if (!ctx.fsDownloadZip) throw new Error("sa-wasm: fsDownloadZip needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsDownloadZip(path, options); },
    fsImportZip(input, options) { if (!ctx.fsImportZip) throw new Error("sa-wasm: fsImportZip needs an fd_*/sa_fd_*/sa_fs_* face"); return ctx.fsImportZip(input, options); },
    websocketSent() { return ctx.websocketSent || []; },
    exitCode() { return ctx.exitCode ?? null; },
    memoryPages() {
      return instance.exports.memory.buffer.byteLength / 65536;
    },
    gcReserveMiB() {
      return Math.min(960, Math.max(1,
        Number(options.gcReserveMiB) || 512));
    },
%s  };
}
|} (cap_arr required) (String.concat "," entries)
      (String.concat "," targets)
      (if try_table_form then
         "    // try_table form: SA panic throws sa_exn_tag\n"
         ^ "    // (code, msg_ptr, msg_len) -- distinct from a\n"
         ^ "    // wasm trap and from a JS host throw.\n"
         ^ "    isSaExn(err) {\n"
         ^ "      const tag = instance.exports.sa_exn_tag;\n"
         ^ "      return !!(tag && err instanceof WebAssembly.Exception\n"
         ^ "        && err.is(tag));\n"
         ^ "    },\n"
         ^ "    saExnArgs(err) {\n"
         ^ "      const tag = instance.exports.sa_exn_tag;\n"
         ^ "      return [err.getArg(tag, 0), err.getArg(tag, 1),\n"
         ^ "        err.getArg(tag, 2)];\n"
         ^ "    },\n"
       else ""))
  end

let emit_glue_stage_exn (stage : int) (try_table_form : bool)
    (m0 : module_) : string =
  fst (emit_glue_files_stage_exn stage try_table_form m0)

(* cluster 32: authorized-fs lazy chunk (sa-authfs.mjs),
   present only when the module imports an fd/sa_fd/sa_fs
   face; deploy beside the main glue. *)
let emit_authfs_chunk_stage_exn (stage : int)
    (try_table_form : bool) (m0 : module_) : string option =
  snd (emit_glue_files_stage_exn stage try_table_form m0)

let emit_glue_stage (stage : int) (m0 : module_) : string =
  emit_glue_stage_exn stage false m0

let emit_wasm_stage_exn (stage : int) (try_table_form : bool)
    (m0 : module_) : string =
  let cf_structured0 = !structured_funcs in
  let cf_dispatch0 = !dispatch_funcs in
  let cf_locals_before0 = !locals_before in
  let cf_locals_after0 = !locals_after in
  let cf_peephole0 = !peephole_rewrites in
  let prepared = prepare stage m0 in
  let m = prepared.pmodule in
  let defined = defined_of m in
  let externs = collect_externs m defined in
  let n_imports = List.length externs in
  let sigs = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace sigs s.fname s) (externs @ defined);
  let index_of = Hashtbl.create 16 in
  List.iteri (fun i s -> Hashtbl.replace index_of s.fname i)
    (externs @ defined);
  let types = ref [] in
  let type_index sg =
    let key =
      (List.map (fun p -> wty_of_prim_exn sg.fname p.pty) sg.params,
       (if sg.return_fallible then [ I64 ] else [])
       @ (if sg.return_ty = Sa_types.Void then []
          else [ wty_of_prim_exn sg.fname sg.return_ty ]))
    in
    let rec find i = function
      | [] -> types := !types @ [ key ]; List.length !types - 1
      | k :: _ when k = key -> i
      | _ :: rest -> find (i + 1) rest
    in find 0 !types
  in
  let import_type_idxs = List.map type_index externs in
  let func_type_idxs = List.map type_index defined in
  (* call_indirect signature resolution (cluster 6): a carried
     signature narrows first -- syntax after the call parens,
     e.g. [call_indirect p(&p) : (ptr) -> i64], fallible with a
     trailing [!] on the result ([-> i64!]), void result allowed,
     [fn(...)] wrapper and [name: ty] params accepted.  The
     carried key must match a same-arity extern/defined
     candidate when candidates exist (a mismatch is loud, never
     a silent reinterpretation); with no candidate the carried
     type stands alone (host-supplied closure target).  Without
     a carried sig, the unique same-arity wasm type is inferred
     and ambiguity stays loud. *)
  let sig_wasm_key sg =
    (List.map (fun p -> wty_of_prim_exn sg.fname p.pty) sg.params,
     (if sg.return_fallible then [ I64 ] else [])
     @ (if sg.return_ty = Sa_types.Void then []
        else [ wty_of_prim_exn sg.fname sg.return_ty ]))
  in
  let parse_carried s =
    let trim = String.trim in
    let strip_prefix pfx s =
      let n = String.length pfx in
      if String.length s >= n && String.sub s 0 n = pfx
      then trim (String.sub s n (String.length s - n)) else s in
    let s = strip_prefix ":" (trim s) in
    let s = strip_prefix "fn" s in
    let (params_text, result_text) =
      let rec find_arrow i =
        if i + 1 >= String.length s then None
        else if s.[i] = '-' && s.[i + 1] = '>' then Some i
        else find_arrow (i + 1) in
      match find_arrow 0 with
      | Some i ->
          (trim (String.sub s 0 i),
           trim (String.sub s (i + 2) (String.length s - i - 2)))
      | None -> err ("call_indirect carried_sig lacks '->': " ^ s) in
    let params_text =
      let t = params_text in
      if String.length t >= 2 && t.[0] = '('
         && t.[String.length t - 1] = ')'
      then trim (String.sub t 1 (String.length t - 2)) else t in
    let wty_of_name tok =
      let tok = trim tok in
      let tok =
        match String.rindex_opt tok ':' with
        | Some i -> trim (String.sub tok (i + 1)
                            (String.length tok - i - 1))
        | None -> tok in
      let tok =
        if tok <> "" && (tok.[0] = '&' || tok.[0] = '^'
                         || tok.[0] = '*')
        then "ptr" else tok in
      match Sa_types.parse_nominal_type tok with
      | Ok (ty, _) -> wty_of_prim_exn "call_indirect carried_sig" ty
      | Error _ -> err ("call_indirect carried_sig bad type: " ^ tok) in
    let params =
      if params_text = "" then []
      else List.map wty_of_name
             (String.split_on_char ',' params_text) in
    let (fallible, result_text) =
      let n = String.length result_text in
      if n > 0 && result_text.[n - 1] = '!'
      then (true, trim (String.sub result_text 0 (n - 1)))
      else (false, result_text) in
    let results =
      (if fallible then [ I64 ] else [])
      @ (if result_text = "void" || result_text = "" then []
         else [ wty_of_name result_text ]) in
    (params, results, fallible)
  in
  (* Cluster 12: without a carried sig, narrow same-arity
     candidates by (a) address-taken set (vtable slot targets
     are the only in-module closure code_index sources besides
     host makeClosure), (b) call-site arg prim types (float
     arg only fits float param, ptr/i64 arg only i64, narrow
     int fits i32/i64, immediate fits any int), (c) dst shape
     (dst present needs a result).  A unique surviving wasm
     type wins; anything else stays loud. *)
  let address_taken =
    List.concat_map (fun c -> List.map snd c.vtable_slots) m.consts in
  let indirect has_dst arg_hints prov_target carried =
    let nargs = List.length arg_hints in
    let candidates =
      List.filter (fun sg -> List.length sg.params = nargs)
        (externs @ defined) in
    let keys_of cands =
      List.fold_left (fun acc sg ->
          let k = sig_wasm_key sg in
          if List.mem k acc then acc else k :: acc) [] cands in
    let keys = keys_of candidates in
    let finish (params, results) fallible prim =
      let rec find i = function
        | [] -> types := !types @ [ (params, results) ];
                List.length !types - 1
        | k :: _ when k = (params, results) -> i
        | _ :: rest -> find (i + 1) rest
      in (find 0 !types, params, results, fallible, prim) in
    match carried with
    | Some s ->
        let (params, results, fallible) = parse_carried s in
        if List.length params <> nargs then
          err (Printf.sprintf
                 "call_indirect carried_sig arity %d <> call arity %d"
                 (List.length params) nargs);
        if keys <> [] && not (List.mem (params, results) keys) then
          err ("call_indirect carried_sig matches no candidate \
                signature: " ^ s);
        let prim =
          match List.filter (fun sg ->
              sig_wasm_key sg = (params, results)) candidates with
          | sg :: rest
            when List.for_all (fun x -> x.return_ty = sg.return_ty) rest ->
              Some sg.return_ty
          | _ -> None in
        finish (params, results) fallible prim
    | None ->
        let hint_ok sg =
          List.for_all2 (fun hint p ->
              match hint, wty_of_prim p.pty with
              | None, Some (I32 | I64) -> true
              | None, _ -> false
              | Some F64, Some F64 -> true
              | Some I64, Some I64 -> true
              | Some I32, Some (I32 | I64) -> true
              | _ -> false) arg_hints sg.params in
        let dst_ok sg =
          if has_dst then sg.return_ty <> Sa_types.Void
                          || sg.return_fallible
          else true in
        let taken =
          List.filter (fun sg -> List.mem sg.fname address_taken)
            candidates in
        let proven =
          match prov_target with
          | Some name ->
              List.filter (fun sg -> sg.fname = name) candidates
          | None -> [] in
        let narrowings =
          [ proven;
            List.filter (fun sg -> hint_ok sg && dst_ok sg) taken;
            List.filter (fun sg -> hint_ok sg && dst_ok sg) candidates;
            List.filter dst_ok taken;
            List.filter dst_ok candidates ] in
        let rec pick = function
          | [] -> None
          | cands :: rest ->
              (match keys_of cands with
               | [ key ] -> Some (key, cands)
               | _ -> pick rest) in
        (match pick narrowings with
         | Some ((params, results), cands) ->
             let fallible =
               List.for_all (fun sg ->
                   sig_wasm_key sg <> (params, results)
                   || sg.return_fallible) cands
               && List.exists (fun sg ->
                      sig_wasm_key sg = (params, results)
                      && sg.return_fallible) cands in
             let prim =
               match List.filter (fun sg ->
                   sig_wasm_key sg = (params, results)) cands with
               | sg :: rest
                 when List.for_all (fun x -> x.return_ty = sg.return_ty)
                        rest -> Some sg.return_ty
               | _ -> None in
             finish (params, results) fallible prim
         | None ->
             if keys = [] then
               err (Printf.sprintf
                      "call_indirect arity %d has no candidate \
                       signature" nargs)
             else
               err (Printf.sprintf
                      "call_indirect arity %d signature ambiguous \
                       (%d types); add a carried_sig"
                      nargs (List.length keys)))
  in
  let table_size = n_imports + List.length defined in
  (* Static consts: packed data from 1024, 8-aligned each;
     heap start = max(1024, align8(static end)) so heap never
     overlaps statics (BEAR layout nail).  String literal
     pool is compile-time packed (MoonBit pool idea, linear
     memory form: zero runtime materialisation). *)
  let const_addr = Hashtbl.create 16 in
  let static_buf = Buffer.create 256 in
  let static_cursor = ref 1024 in
  let put_i64 buf v =
    for i = 0 to 7 do
      Buffer.add_char buf
        (Char.chr (Int64.to_int
                     (Int64.logand (Int64.shift_right_logical v (8 * i))
                        0xffL)))
    done
  in
  (* Cluster 20: const pool dedup (MoonBit literal-pool idea,
     clean-room).  Consts are .rodata in ASM, so identical
     byte consts share one static copy; a Utf8 literal that
     is a suffix of an already-placed const shares its tail
     (byte data, no alignment need).  VTable consts keep
     distinct identity.  SA_WASM_NO_CONST_DEDUP=1 = A/B off. *)
  let const_dedup = Sys.getenv_opt "SA_WASM_NO_CONST_DEDUP" = None in
  let placed : (string * int) list ref = ref [] in
  let const_bytes_before = ref 0 in
  let const_bytes_after = ref 0 in
  let is_suffix small big =
    let ls = String.length small and lb = String.length big in
    ls > 0 && ls <= lb
    && String.sub big (lb - ls) ls = small in
  List.iter (fun c ->
      if Hashtbl.mem const_addr c.cname then
        err ("duplicate const " ^ c.cname);
      let shared =
        if not const_dedup || c.ckind = VTable then None
        else
          match List.find_opt (fun (b, _) -> b = c.cbytes) !placed with
          | Some (_, addr) -> Some addr
          | None when c.ckind = Utf8 ->
              (match List.find_opt
                       (fun (b, _) -> is_suffix c.cbytes b) !placed with
               | Some (b, addr) ->
                   Some (addr + String.length b - String.length c.cbytes)
               | None -> None)
          | None -> None in
      (match c.ckind with
       | Utf8 | Hex | Repeat | Struct_ ->
           const_bytes_before :=
             !const_bytes_before + String.length c.cbytes
       | VTable -> ());
      (match shared with
       | Some addr -> Hashtbl.replace const_addr c.cname addr
       | None ->
      (* byte consts pack tight (wasm loads never trap on
         alignment); Struct_/VTable keep 8-alignment for the
         layout contract.  SA_WASM_NO_CONST_DEDUP=1 also
         restores 8-alignment for A/B. *)
      let aligned =
        if const_dedup
           && (match c.ckind with
               | Utf8 | Hex | Repeat -> true
               | Struct_ | VTable -> false)
        then !static_cursor
        else (!static_cursor + 7) land (-8) in
      for _ = !static_cursor to aligned - 1 do
        Buffer.add_char static_buf '\x00' done;
      static_cursor := aligned;
      Hashtbl.replace const_addr c.cname aligned;
      (match c.ckind with
       | Utf8 | Hex | Repeat | Struct_ ->
           Buffer.add_string static_buf c.cbytes;
           placed := (c.cbytes, aligned) :: !placed;
           const_bytes_after :=
             !const_bytes_after + String.length c.cbytes;
           static_cursor := aligned + String.length c.cbytes
       | VTable ->
           (* slot array of ptrs to static closure objects
              {code_index, ncaptures=0} laid out after it *)
           let n = List.length c.vtable_slots in
           List.iteri (fun i (_slot, fname) ->
               (match Hashtbl.find_opt index_of fname with
                | Some _ -> ()
                | None -> err ("vtable " ^ c.cname
                               ^ " slot target undefined: " ^ fname));
               put_i64 static_buf
                 (Int64.of_int (aligned + 8 * n + 16 * i)))
             c.vtable_slots;
           List.iter (fun (_slot, fname) ->
               put_i64 static_buf
                 (Int64.of_int (Hashtbl.find index_of fname));
               put_i64 static_buf 0L) c.vtable_slots;
           static_cursor := aligned + 8 * n + 16 * n)))
    m.consts;
  let heap_start = max 1024 ((!static_cursor + 7) land (-8)) in
  (* try_table form: sa_exn_tag type (i64,i64,i64)->() must
     exist before the type section is written; bodies throw
     tag index 0. *)
  let tag_type_idx =
    if not try_table_form then -1
    else begin
      let key = ([ I64; I64; I64 ], []) in
      let rec find i = function
        | [] -> types := !types @ [ key ]; List.length !types - 1
        | k :: _ when k = key -> i
        | _ :: rest -> find (i + 1) rest
      in find 0 !types
    end
  in
  let bodies =
    List.map
      (emit_func m sigs index_of const_addr indirect table_size
         try_table_form)
      defined in
  let out = Buffer.create 1024 in
  Buffer.add_string out "\x00asm\x01\x00\x00\x00";
  let sec = Buffer.create 64 in
  vec sec !types (fun buf (params, results) ->
      Buffer.add_char buf '\x60';
      vec buf params (fun b w -> Buffer.add_char b (wty_byte w));
      vec buf results (fun b w -> Buffer.add_char b (wty_byte w)));
  section out 1 sec;
  if externs <> [] then begin
    let sec = Buffer.create 64 in
    uleb sec n_imports;
    List.iter2 (fun sg ti ->
        name sec (cap_module_name (extern_cap_mask sg));
        name sec sg.fname;
        Buffer.add_char sec '\x00'; uleb sec ti)
      externs import_type_idxs;
    section out 2 sec
  end;
  let sec = Buffer.create 64 in
  vec sec func_type_idxs (fun buf i -> uleb buf i);
  section out 3 sec;
  (* table: every extern/defined function, index = func index
     (closure code_index space) *)
  let sec = Buffer.create 16 in
  uleb sec 1;
  Buffer.add_char sec '\x70'; Buffer.add_char sec '\x00';
  uleb sec table_size;
  section out 4 sec;
  let sec = Buffer.create 16 in
  vec sec [ () ] (fun buf () ->
      Buffer.add_char buf '\x01';
      uleb buf (max 1 ((heap_start + 65535) / 65536));
      uleb buf 16384 (* memory maximum: 16384 pages = 1 GiB *));
  section out 5 sec;
  if try_table_form then begin
    (* tag section (13) sits between memory and global *)
    let sec = Buffer.create 8 in
    uleb sec 1;
    Buffer.add_char sec '\x00'; uleb sec tag_type_idx;
    section out 13 sec
  end;
  (* globals: 0 heap ptr i32, 1 exn_flag i32, 2 exn_code i64,
     3 exn_msg_ptr i64, 4 exn_msg_len i64 *)
  let sec = Buffer.create 32 in
  uleb sec 5;
  Buffer.add_char sec '\x7f'; Buffer.add_char sec '\x01';
  Buffer.add_char sec '\x41'; sleb64 sec (Int64.of_int heap_start);
  Buffer.add_char sec '\x0b';
  Buffer.add_char sec '\x7f'; Buffer.add_char sec '\x01';
  Buffer.add_char sec '\x41'; sleb64 sec 0L; Buffer.add_char sec '\x0b';
  for _ = 1 to 3 do
    Buffer.add_char sec '\x7e'; Buffer.add_char sec '\x01';
    Buffer.add_char sec '\x42'; sleb64 sec 0L; Buffer.add_char sec '\x0b'
  done;
  section out 6 sec;
  let sec = Buffer.create 64 in
  uleb sec (List.length prepared.pexports + 6
            + (if try_table_form then 1 else 0));
  name sec "memory"; Buffer.add_char sec '\x02'; uleb sec 0;
  if try_table_form then begin
    name sec "sa_exn_tag"; Buffer.add_char sec '\x04'; uleb sec 0
  end;
  name sec "sa_heap_ptr"; Buffer.add_char sec '\x03'; uleb sec 0;
  name sec "sa_exn_flag"; Buffer.add_char sec '\x03'; uleb sec 1;
  name sec "sa_exn_code"; Buffer.add_char sec '\x03'; uleb sec 2;
  name sec "sa_exn_msg_ptr"; Buffer.add_char sec '\x03'; uleb sec 3;
  name sec "sa_exn_msg_len"; Buffer.add_char sec '\x03'; uleb sec 4;
  List.iter (fun (export_name, target) ->
      name sec export_name; Buffer.add_char sec '\x00';
      uleb sec (Hashtbl.find index_of target)) prepared.pexports;
  section out 7 sec;
  let sec = Buffer.create 64 in
  uleb sec 1;
  uleb sec 0;
  Buffer.add_char sec '\x41'; sleb64 sec 0L; Buffer.add_char sec '\x0b';
  uleb sec table_size;
  for i = 0 to table_size - 1 do uleb sec i done;
  section out 9 sec;
  let sec = Buffer.create 8 in
  uleb sec (if Buffer.length static_buf > 0 then 1 else 0);
  section out 12 sec;
  let sec = Buffer.create 256 in
  vec sec bodies (fun buf b -> uleb buf (Buffer.length b); Buffer.add_buffer buf b);
  section out 10 sec;
  if Buffer.length static_buf > 0 then begin
    let sec = Buffer.create (Buffer.length static_buf + 16) in
    uleb sec 1;
    uleb sec 0;
    Buffer.add_char sec '\x41'; sleb64 sec 1024L; Buffer.add_char sec '\x0b';
    uleb sec (Buffer.length static_buf);
    Buffer.add_buffer sec static_buf;
    section out 11 sec
  end;
  (* Cluster 24: metadata custom sections are compact by
     default.  The verbose layout/controlflow text cost
     ~245B in every module -- 44% of a hello-sized module
     and ~13% of the 1936-sample corpus -- while docs/WASM.md
     carries the full declaration.  Compact payloads keep the
     section names and a version tag; SA_WASM_METADATA=full
     restores the verbose form for audit. *)
  let metadata_full =
    Sys.getenv_opt "SA_WASM_METADATA" = Some "full" in
  if externs <> [] then begin
    let required =
      List.fold_left (fun a sg -> a lor extern_cap_mask sg) 0 externs in
    let payload = Buffer.create 128 in
    name payload "sa.capability";
    List.iter (fun sg ->
        Buffer.add_string payload
          (if metadata_full then
             Printf.sprintf "extern %s capability=%s module=%s\n"
               sg.fname (cap_mask_names (extern_cap_mask sg))
               (cap_module_name (extern_cap_mask sg))
           else
             Printf.sprintf "%s %s %s\n"
               sg.fname (cap_mask_names (extern_cap_mask sg))
               (cap_module_name (extern_cap_mask sg)))) externs;
    Buffer.add_string payload
      (Printf.sprintf "required=%s\n" (cap_mask_names required));
    section out 0 payload
  end;
  let payload = Buffer.create 256 in
  name payload "sa.layout";
  Buffer.add_string payload
    (if metadata_full then
       ("adt {tag=kind<<56|ctor_tag, payload words @8}\n"
        ^ "kind 0=int 1=bool 2=char 3=byte 4=tag 5=option-char 6=unit 7=ptr\n"
        ^ "array {len, cap, elems @16}\n"
        ^ "closure {code_index, ncaptures, captures @16}\n"
        ^ "memory maximum=16384 pages\n")
     else "v1 adt8 arr16 clo16 mem16384 heap1024 kind<<56\n");
  section out 0 payload;
  (* Cluster 18: structured vs dispatch-fallback counts for
     this module, in the artifact -- fallback is never silent *)
  let payload = Buffer.create 64 in
  name payload "sa.controlflow";
  Buffer.add_string payload
    (if metadata_full then
       Printf.sprintf
         "structured_funcs=%d dispatch_funcs=%d locals=%d>%d\n"
         (!structured_funcs - cf_structured0)
         (!dispatch_funcs - cf_dispatch0)
         (!locals_before - cf_locals_before0)
         (!locals_after - cf_locals_after0)
     else
       Printf.sprintf "s=%d d=%d l=%d>%d\n"
         (!structured_funcs - cf_structured0)
         (!dispatch_funcs - cf_dispatch0)
         (!locals_before - cf_locals_before0)
         (!locals_after - cf_locals_after0));
  section out 0 payload;
  if Sys.getenv_opt "SA_WASM_STRUCTURED_STATS" <> None then
    Printf.eprintf
      "sa-wasm controlflow structured=%d dispatch=%d consts=%d>%d peephole=%d\n%!"
      (!structured_funcs - cf_structured0)
      (!dispatch_funcs - cf_dispatch0)
      !const_bytes_before !const_bytes_after
      (!peephole_rewrites - cf_peephole0);
  Buffer.contents out

let emit_wasm_stage (stage : int) (m0 : module_) : string =
  emit_wasm_stage_exn stage false m0

let emit_wasm (m : module_) : string = emit_wasm_stage 4 m

(* Cluster 7 second exception form (opt-in): panic throws
   the exported sa_exn_tag instead of trapping; exn globals
   are still set.  Default [emit_wasm] is unchanged. *)
let emit_wasm_try_table (m : module_) : string =
  emit_wasm_stage_exn 4 true m

let emit_glue (m : module_) : string = emit_glue_stage 4 m

let emit_authfs_chunk (m : module_) : string option =
  emit_authfs_chunk_stage_exn 4 false m

let emit_glue_try_table (m : module_) : string =
  emit_glue_stage_exn 4 true m
