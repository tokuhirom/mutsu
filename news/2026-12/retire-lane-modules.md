# `lane:modules` is retired

Following the maintainer's 2026-12-12 rule that a lane down to a handful of
open issues is worked down and then retired, `lane:modules` is gone from the
lane table in `docs/lanes.md` once its queue was worked down, and the ranks
below it moved up. Module-loading bugs (`use`/`need`/`import`, `EXPORT`,
`CompUnit::*`, packages and stashes) now go to `lane:core`, which notes it.
The compile-time `use` campaign issue #17558 moves to `lane:begin`, which
covers compile-time execution. The retired label stays on closed issues for
history.
