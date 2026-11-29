# A plain variable's store and readonly check skip their wrapper frames

Every whole-variable assignment runs a readonly check before its store, and
`$checksum += $x.chars` in a hot loop paid about 500 instructions for the
pair: ~380 in `SetLocal`, of which ~60 were the prologues of two wrapper
functions that only answer for a declaration, and ~125 in
`CheckReadOnlyModify`, of which ~50 were a hash probe of the readonly set for a
name that was never marked and ~40 were the frames of a check that had nothing
to refuse.

Now:

- `ReadonlySet` keeps an exact count of its keys per cache bucket beside the
  existing positive cache. A zero count proves the name is unmarked, so the
  common lookup answers with one load instead of a SwissTable probe. Insert and
  remove are the only paths that change the map, and each count-based answer is
  re-derived from the map under `debug_assert`.
- `CheckReadOnly` and `CheckReadOnlyModify` answer the plain variable's case
  (no readonly binding cell anywhere, no readonly term in the chunk, no mark on
  the name, no sigilless marker possible) from a small inline front, and only
  call the full check when one of those gates is open.
- `SetLocal` asks its scalar-store lane before the two wrapper levels, which
  only act on a pending declaration (the lane declines whenever one is pending),
  and a store with no env mirror moves the value into the slot instead of
  cloning it and dropping the clone.

Measured with callgrind on a profiling build: one `$checksum += $d.chars`
statement in a JIT'd loop went from 1,734 to 1,513 instructions (-13%), and
`benchmarks/bench-class.raku` under `BENCH_DET=1` from 184.5M to 180.6M
instructions (-2.1%).
