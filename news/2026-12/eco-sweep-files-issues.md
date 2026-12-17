# Ecosystem sweeps file an issue for every failing distribution

The fez and REA-only sweeps listed only what got worse since the previous run,
and only for a distribution measured at the same version both times. A failure
that lasted more than one run, a new release that failed, a new distribution or
one whose rakudo baseline had just appeared never showed up anywhere a person
would look; on 2026-12-17 eight such distributions were failing with no issue.

Both sweeps now end with a `file-issues` job (`scripts/ecosystem-sweep-issues.py`).
Every in-scope distribution that is `partial`, `red` or `blocked_load` gets one
open issue labelled `eco-sweep` and `todo:ticket`, a comment when what fails
changes, and is closed when the distribution is green again or recorded out of
scope. The rollup's "Regressed since the previous ledger" list now also names a
green distribution whose new release is not green.
