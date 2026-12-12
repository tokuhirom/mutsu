# `lane:nqp` is retired

The `nqp::` coverage campaign (#11488) closed on 2026-12-12 with all 574
`nqp::` ops implemented. The maintainer decided the lane is no longer needed.

`lane:nqp` is no longer in the lane table in `docs/lanes.md`, and the ranks
below it moved up by one. The `lane-session-fanout` skill no longer lists it as
a campaign lane. An `nqp::` issue now takes the lane of the code it touches.
`lane:core` notes that it covers `nqp::` representation fidelity. The open
issues that carried `lane:nqp` were relabelled. The label stays on closed
issues for history.
