# The slow-path ratchet's call sites are ranked by real traffic

`MUTSU_VM_STATS=1` now prints a `slow-path-sites` line. It names every call
site that entered the by-name method dispatcher (`call_method_with_values`)
as `file:line/method=calls`. The site is the caller's `Location`
(`#[track_caller]`). `vm_call_method_with_values` relays its own caller, so
the line names the code that chose the slow path rather than the wrapper.

`scripts/slow-path-survey.sh --sites` sums that line over `t/` and the roast
whitelist, or over the files given. It prints one row per site: the calls, the
files that reached it, and its methods, busiest first. The existing
`slow-path-shapes` count measures `run_instance_method` entries, and its top
shape (a user `BUILD`) comes from the constructor plan rather than from any of
the ratchet's `src/vm` sites. This ranking is what orders the ratchet's
retirement in #20195.

The first run, on 2026-12-04, found 10 of the 56 `src/vm` sites reached more
than a few dozen times. The widest is the general tail of
`try_compiled_method_or_interpret`, which 4,803 files reach. The busiest is the
array `push` fallback, with 291,600 calls from 106 files.
