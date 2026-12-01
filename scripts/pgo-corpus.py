#!/usr/bin/env python3
"""Select PGO training tests by a stable hash of each tracked path."""

import argparse
import hashlib
import sys


def selected(path: bytes, step: int) -> bool:
    digest = hashlib.sha256(path).digest()
    return int.from_bytes(digest[:8], "big") % step == 0


def self_test() -> None:
    paths = [f"t/example/test-{i}.t".encode() for i in range(100)]
    before = {path for path in paths if selected(path, 8)}
    inserted = b"t/example/test-15a.t"
    after = {path for path in [*paths, inserted] if selected(path, 8)}
    assert after - {inserted} == before
    assert all(selected(path, 1) for path in paths)
    assert before == {path for path in reversed(paths) if selected(path, 8)}
    assert 5 <= len(before) <= 20, len(before)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", nargs="?", type=int, default=8)
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    if args.self_test:
        self_test()
        return
    if args.step <= 0:
        parser.error("sampling step must be positive")
    for path in sys.stdin.buffer.read().split(b"\0"):
        if path and selected(path, args.step):
            sys.stdout.buffer.write(path + b"\n")


if __name__ == "__main__":
    main()
