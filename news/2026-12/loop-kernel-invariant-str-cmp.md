# Loop-invariant string comparisons run once per loop

A loop kernel now computes an `eq` / `ne` / `lt` / `gt` / `le` / `ge`
between strings that the loop never assigns once per run and reuses the
result, instead of calling the comparison helper every iteration. The
rakupp suite's `streq` kernel drops from about 352M to 51M instructions.
