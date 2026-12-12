# `nqp::p6capturelexwhere`, the last missing `nqp::` op

Rakudo 2026.11 accepts `nqp::p6capturelexwhere($code)`, which earlier probes
counted as rejected, so it had become the last op `docs/nqp-op-coverage.md`
listed as missing. It attaches a code object to the nearest running frame of
its static outer and answers it. A mutsu closure captures its creating frame
when it is made, so, like `nqp::p6capturelex`, the op answers its operand
unchanged (#11505). The coverage table now has every reachable op either
implemented or recorded as not applicable (574 / 574 with the profiler pair
excluded).

`t/vm/nqp-unimplemented-op-errors.t` now probes `nqp::mvmstartprofile`, which
is recorded as not applicable and so stays unsupported for good. Rakudo hands
both capture ops a `Scalar` without decontainerizing it; mutsu does not copy
that (`docs/rakudo-divergences.md` D9).
