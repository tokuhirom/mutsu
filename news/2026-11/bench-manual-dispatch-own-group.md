# A manual bench run is no longer replaced by the next merge's run

`bench.yml` used to put a `workflow_dispatch` run in the same concurrency group as the
per-merge deterministic runs. While the dispatched run was still pending, the next merge's
push run replaced it. Under steady merge traffic, a requested wall-clock measurement with
the rakudo and rakupp ratios was cancelled before it started: on 2026-11-29 the 01:42Z
dispatch was cancelled about a minute later.

Manual dispatches now have their own `manual` group, as the hourly `wall` series already
does. The append step's retry loop still resolves concurrent pushes to `bench-data`.
