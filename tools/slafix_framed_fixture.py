#!/usr/bin/env python3
"""Protocol-only fixture, NOT an SA backend or executable-object oracle.

Used exclusively to check frontend duplicate-export rejection before
linking. Object payloads are intentionally invalid and must never link.
"""
import sys

source = sys.stdin.buffer
while header := source.readline():
    magic, version, crate_len, name_len, sa_len = header.decode("ascii").split()
    assert magic == "SAUNIT1"
    crate = source.read(int(crate_len))
    name = source.read(int(name_len))
    sa = source.read(int(sa_len))
    assert len(sa) == int(sa_len)
    obj = b"INVALID-OBJECT-FIXTURE"
    sys.stdout.buffer.write(
        f"SAOBJ1 {version} {len(crate)} {len(name)} {len(obj)} 0\n".encode("ascii")
        + crate + name + obj)
sys.stdout.buffer.flush()
