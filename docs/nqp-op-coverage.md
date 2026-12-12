# `nqp::` op coverage

Which of the `nqp::` ops a Raku program can call does mutsu implement? This is
the inventory the `nqp::` coverage campaign
([#11488](https://github.com/tokuhirom/mutsu/issues/11488)) is tracked against.
The campaign replaces the 2026-07 "add `nqp::` ops on demand only" rule
(`news/2026-07/nqp-op-layer-measured-and-rejected.md`): per distribution the
op set is a threshold function, so the whole documented set is closed category
by category instead of one op per failing dist.

**Measured 2026-12-12** with

```sh
scripts/nqp-op-coverage.py --mutsu target/debug/mutsu > table.md
```

- **Universe**: NQP's op reference
  ([`docs/ops.markdown`](https://github.com/Raku/nqp/blob/main/docs/ops.markdown))
  plus the Rakudo-only ops registered in Rakudo's
  [`src/vm/moar/Raku/Ops.nqp`](https://github.com/rakudo/rakudo/blob/main/src/vm/moar/Raku/Ops.nqp).
- **Implemented** means `use nqp; nqp::<op>(1, ...)` with some arity from 0 to
  5 does not die with `Unsupported nqp:: op`. This is a coverage probe, not a
  correctness test: an implemented op can still give a wrong answer.
- **Out of scope**: JS/JVM-only ops (mutsu emulates the MoarVM backend), and
  ops Rakudo itself rejects ("No registered operation handler" / "Unknown
  constant") — no Raku program can reach them.

When a PR lands ops, re-run the script and replace the table below in the same
PR. An op that turns out to have no meaning in mutsu (for example a
serialization-context op, with no precompiled object graph to serialize) is
recorded under "Not applicable" with its reason, never stubbed.

## Coverage

| Category | Implemented | Missing | Tracking |
| --- | ---: | ---: | --- |
| Arithmetic | 26 / 26 | 0 | #11490 |
| Array | 60 / 60 | 0 | #11493 |
| Asynchronous | 11 / 11 | 0 | #11502 |
| Atomic | 11 / 11 | 0 | #11502 |
| Binary Data | 6 / 6 | 0 |  |
| Bit | 15 / 15 | 0 | #11491 |
| Captures | 5 / 5 | 0 | #11496 |
| Coercion | 10 / 10 | 0 | #11553 |
| Conditional | 5 / 5 | 0 | #11500 |
| Context Introspection | 24 / 24 | 0 | #11498 |
| Loop/Control | 6 / 6 | 0 | #11500 |
| Exception Handling | 15 / 15 | 0 | #11497 |
| Processes | 4 / 4 | 0 | #11501 |
| File / Directory / Network | 25 / 25 | 0 | #11501 |
| Hash | 8 / 8 | 0 | #11494 |
| HLL-Specific | 13 / 13 | 0 | #11504 |
| Input/Output | 14 / 14 | 0 | #11501 |
| Relational / Logic | 40 / 40 | 0 | #11491 |
| NativeCall | 7 / 7 | 0 | #11504 |
| Numeric | 17 / 17 | 0 | #11490 |
| Objects | 31 / 31 | 0 | #11499 |
| Parametric Extensions | 5 / 5 | 0 | #11499 |
| Profiling | 1 / 1 | 0 | #11504 |
| Serialization context | 15 / 16 | 1 | #11504 |
| Stream Decoding | 10 / 10 | 0 | #11503 |
| String | 48 / 48 | 0 | #11495 |
| System Introspection | 29 / 29 | 0 | #11501 |
| Threads | 7 / 7 | 0 | #11502 |
| Timish | 3 / 3 | 0 | #11501 |
| Trigonometric | 10 / 10 | 0 | #11490 |
| Type / Conversion | 53 / 53 | 0 | #11553 |
| Unicode Properties | 8 / 8 | 0 | #11495 |
| Miscellaneous | 4 / 4 | 0 | #11499 |
| Rakudo p6* (HLL) | 25 / 27 | 2 | #11505 |
| **Total** | **571 / 574** | **3** | |

## Missing ops by category

- **Serialization context** (#11504): `forceouterctx`
- **Rakudo p6* (HLL)** (#11505): `p6capturelexwhere`, `p6staticouter`

Out of scope (JS/JVM-only, `const` as a call, or rejected by Rakudo itself): `push_o`, `shift_o`, `captureamedshash`, `coerce_sn`, `stringify`, `bindkey_o`, `falsey`, `heap`, `instrumented`, `rindexfromend`, `substr2`, `substr3`, `RUSAGE_MSGRCVA`, `jvmclasspaths`, `jvmgetproperties`, `jvmgetunicodeversion`, `const`, `debugnoop`, `p6invokehandler`

## Not applicable

- `atkey_i`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `atkey_n`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `atkey_s`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `atkey_u`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `bindkey_i`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `bindkey_n`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `bindkey_s`: Rakudo dies on every reachable REPR: VMHash "does not support native type storage", CStruct "does not support associative access".
- `deserialize`: Writes / reads MoarVM's binary precompilation format (its REPR and bytecode layouts); mutsu does not precompile to a serialized object graph. No ecosystem distribution calls it at run time (ledger 2026-10-04).
- `for`: Rakudo rejects every Raku call at compile time ("The 'for' op expects a block as its second operand, got QAST::Op"): a Raku block literal compiles to a closure op, never the bare QAST::Block the op requires (NQP's own `nqp::for` fails the same way).
- `list_b`: Rakudo rejects every Raku call at compile time ("The 'list_b' op needs a list of blocks, got QAST::Op"): a Raku block literal never compiles to the bare QAST::Block the op requires.
- `mvmendprofile`: Starts / ends MoarVM's own profiler and returns its call-graph and allocation records, a format keyed by MoarVM static frames and REPRs that mutsu has no equivalent of; mutsu's profiler is `--profile` (ADR-0106). No ecosystem distribution calls it (ADR-11504 §2.2).
- `mvmstartprofile`: Starts / ends MoarVM's own profiler and returns its call-graph and allocation records, a format keyed by MoarVM static frames and REPRs that mutsu has no equivalent of; mutsu's profiler is `--profile` (ADR-0106). No ecosystem distribution calls it (ADR-11504 §2.2).
- `serialize`: Writes / reads MoarVM's binary precompilation format (its REPR and bytecode layouts); mutsu does not precompile to a serialized object graph. No ecosystem distribution calls it at run time (ledger 2026-10-04).
