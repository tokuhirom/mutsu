# `nqp::mvmstartprofile` / `nqp::mvmendprofile` are recorded as not applicable

ADR-11504 §2.2 (option A) settles the nqp profiler pair: both ops start and end
MoarVM's own profiler and hand back its call-graph and allocation records, a
format keyed by MoarVM static frames and REPRs that mutsu has no equivalent of.
mutsu's profiler is `--profile` (ADR-0106), and no vendored module or ecosystem
distribution calls either op. `scripts/nqp-op-coverage.py` now lists them under
"Not applicable", and they keep their loud `Unsupported nqp:: op` error.

The re-measured coverage table (2026-12-12) has 571 of 574 reachable ops: the
universe moved upstream, and Rakudo 2026.11 now accepts
`nqp::p6capturelexwhere`, which earlier probes counted as rejected, so it joins
`p6staticouter` (#11505) and `forceouterctx` (#11504) as the remaining ops.
