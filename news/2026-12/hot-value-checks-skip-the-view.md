# Hot value checks skip the general view

ADR-22594 slice 3, part 1. The functions that asked for the most out-of-line `view_kind` decodes in
Anton's Grid-graph run now answer from the NaN-box tag or the instance header first: the
multi-dispatch cache keys, `aggregate_current_view`, the `self` attribute and accessor lanes,
truthiness of a `Bool`, `$` itemization of scalar leaves, definedness and concreteness checks, the
Failure test, the type-accept memo's receiver key, method result sharing, `<=>`/`cmp` ordering, and
the NaN and range probes of the comparison operators.

On the reduced Grid-graph run (70x70 grid) this is 16.43G -> 16.20G instructions (-1.4%; tag decode
13.2% -> 12.5% by `scripts/nanbox-cost-split.py`), and on 1D-integrals 40.79G -> 40.56G (-0.6%),
with identical output.
