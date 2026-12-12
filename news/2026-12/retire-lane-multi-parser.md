# `lane:multi` and `lane:parser` are retired

The maintainer decided on 2026-12-12 that a lane down to a handful of open
issues is worked down and then retired, as `lane:nqp` was. `lane:multi` had no
open issue left, and `lane:parser`'s last one (#21332) was fixed.

Both rows are gone from the lane table in `docs/lanes.md`, and the ranks below
them moved up. `lane:core` now notes that it covers multi dispatch. Parser issues
carry `lane:rakuast`, which already absorbed parser fixes during RakuAST Stage 2;
the "Parser changes during RakuAST Stage 2" section says so. The retired labels
stay on closed issues for history.
