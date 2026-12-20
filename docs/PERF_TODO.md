# Performance TODO (BEAR backend)

Owner: BEAR (SA backend / ASM). Help object: komodo (ococ startup/dialogue).
User priority 2026-12-20: startup is slowest and most painful; progress so far
is small. Every item below is judged by komodo same-posture listening A/B,
not by synthetic microbenchmarks. Noise-band results are not claimed as gains.

## Attribution (estimate, 2026-12-20)

- BEAR backend: about 60-70% of the startup gap.
  No real register allocation, stack-slot round trips, expensive alloc/GC.
  Startup leaves: alloc about 25%, GC about 16%, shadow_push about 8.5%.
- komodo frontend: about 30-40%.
  Allocation volume, catalogue decode weight, startup-path work.

Baseline: SA listening about 9.1s vs official about 1.5s; RSS about 310MiB
vs 85MiB. Dialogue provider segment about 5.5-6.6s vs official 0.4s
(TLS handshake is a separate account from startup).

## Done (landed, awaiting pin A/B)

- [x] Alloc nozero form (`alloc_nozero` / `arena_alloc_nozero`), skip
      whole-class zeroing when frontend proves full store. Synthetic -27% (pricing only, no listening claim).
- [x] Small-size alloc fast path (<=64B unrolled zero, heap_free meta reuse).
      Synthetic -16% (pricing only, no listening claim).
- [x] Word-level GHASH (dialogue/TLS account).
- [x] Register allocation tier 1: hot vars pinned to callee-saved
      rbx/r12-r14, rhs folding, flush/reload around calls.
- [x] Lazy pin reload with next-use hint.
- [x] Cache tag includes SA_NO_REGALLOC (A/B correctness).
- [x] u8 narrow-type miscompile fix (correctness, blocks pin trust).
- [x] fmt/tls baseline reds cleared (713/0 at that point).
- [x] Wide memcmp/strlen (6f1259f, synthetic about 5.1x, pricing only).

## TODO: muse order (2026-12-20)

Each item: komodo same-posture listening A/B before any claim or next item.

1. [ ] Startup cache off the startup path (with komodo): cache write and
       other startup-path work removal first; marshal already landed
       frontend-side (isolated read about 14x, write about 21x;
       whole-startup unmeasured).
2. [ ] Catalogue batch primitives in sa_std: batch scan/compare
       (wide memcmp/strlen done), key hash residency, number parse,
       UTF-8 batch validation, catalogue decode staging.
       Whole JSON decode builtin: rejected.
3. [ ] Register allocation tiers 2-3: tier 2 leaf/small-function
       residency, r10/r11 extra pins, pin cost model, SA-defined
       callee reload exemption after Native clobber census; tier 3
       full linear scan only after tier 2 listening A/B readings.
       Target: kill stack-slot round trips in alloc_st / gc_collect /
       shadow_push (together about 44% of startup leaves).

After the three above, no queue-jumping:

- [ ] Alloc/GC cost: bump fast path at call sites, GC headroom A/B,
      internal-site nozero census (json_parse_string first).
- [ ] Dialogue/TLS: word-level crypto follow-through; split handshake
      CPU from network RTT/429 before claiming gains.
- [ ] Volume: rel8 relaxation for direct .o, after compile-time
      account is settled with komodo.

## Measurement rules

- Same ococ version, same posture, interleaved A/B, median of three.
- Report listening wall, settle, RSS together; noise band = no claim.
- Synthetic microbenchmarks are pricing only, never startup gains.
- Pin candidates queue in order; spawn switch stays disabled until
  pin + muse G7.
