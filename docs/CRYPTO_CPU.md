# Crypto CPU census and hardware dispatch (2026-12-21, muse 77493)

## Census: where the hot crypto paths are

- `.Laes_block` (AES forward block) is shared by `sa_aes_gcm_encrypt` /
  `sa_aes_gcm_decrypt` (via `.Laes_gcm_core`), the TLS 1.3 / DTLS record
  paths, and the SSH CTR path. It was a byte-at-a-time software S-box
  implementation.
- `.Laes_gmul` (GHASH multiply) is called per 16-byte block from
  `.Laes_ghash`. It was a 128-iteration word-level loop.
- `.Laes_expand` (key schedule) runs once per `.Laes_gcm_core` call and
  is still software; it is not per-block.
- SHA-256 (`.Lsha256_block`) is still software. SHA-NI
  (CPUID.7.0:EBX.29) is not probed or wired yet; that is the next
  census item, not claimed here.
- The CTR xor loop in `.Laes_gcm_core` and the segment xor loop in
  `.Laes_ghash` are still byte-at-a-time and now bound throughput.

## Dispatch

`.Laes_features` probes CPUID leaf 1 once and caches the mask
(mask+1 in `.bss`, 0 = unknown; concurrent first probes write the
same value). Caching is load-bearing: CPUID is a VM exit on some
hypervisors, and per-block probing measured the same ~12s as the
software path on the local bench below.

Mask bits: bit0 AES-NI (ECX.25), bit1 PCLMULQDQ (ECX.1),
bit2 SSSE3 (ECX.9, for `pshufb`), bit3 SSE4.1 (ECX.19, census only).

- AES-NI set: `.Laes_block` uses `aesenc`/`aesenclast` with round
  keys loaded via `movdqu` (round-key buffers are not guaranteed
  16-byte aligned, and SSE memory operands other than `movdqu`
  fault on unaligned addresses).
- PCLMULQDQ+SSSE3 set: `.Laes_gmul` bit-reverses each byte of both
  operands (`pshufb` nibble tables; in xmm integer order this is
  exactly the GHASH-to-polynomial representation change), does a
  carry-less 128x128 multiply, reduces modulo
  x^128+x^7+x^2+x+1 by folding the high half with 0x87 twice, and
  bit-reverses back. PCLMULQDQ imm8 bit0 selects the dest qword,
  bit4 the src qword (verified on hardware).
- Otherwise the previous software paths run unchanged
  (`.Laes_block_sw`, `.Laes_gm_sw`).

## Evidence

- Standalone prototype of the PCLMUL multiply: 67/67 random and edge
  vectors matched the software GHASH loop.
- Local bench (this machine has aes+pclmulqdq+ssse3): 200 rounds of
  64KiB AES-256-GCM encrypt+decrypt with 3-byte AAD, roundtrip
  byte-identical: software 12.2s, hardware dispatch 0.19s
  (~63x, ~133MB/s; remaining bound is the byte xor loops above).
  Synthetic pricing only; dialogue/startup gain is for the
  consumers (sqrequest/komodo) to measure, not claimed here.
- Existing AES-GCM known-answer vectors in `test/test_sci.ml`
  (`aesgcm_src`, interp + asm) cover the absolute values; a new
  asm-text test pins the dispatch and fallback labels.
