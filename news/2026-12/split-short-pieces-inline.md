# Short split pieces cost one allocation, and regex split no longer buffers its pieces

A `Str` piece cut out of a split used to cost two heap allocations whenever it
was copied rather than shared: the `Arc` around its payload and the `String`
buffer inside it. Short pieces of a large subject are always copied (sharing
would keep the whole subject alive), so a `split(/ \s+ /)` over 256 KB paid
both for every one of its ~46,000 words. `StrBody` now has an `Inline` form
that stores up to 30 bytes inside the payload itself, the way MoarVM keeps
short strings in situ, and `StrBody::slice_of` uses it for every short piece.
The payload does not grow: the inline buffer fits in the space the `Flat` and
`Slice` forms already take.

A regex split also collected every `(piece, separator)` pair into a vector
that grew by doubling (4.7 MB for that subject) before turning them into
values. Its pieces now go straight into a `SplitSink`, which builds the
result values as each separator is found.

`bench-regex-split-subst` (JIT on, `BENCH_DET=1`): 190.8M to 179.3M
instructions (-6.0%) and 130,686 to 84,694 allocations (-35%).
`bench-regex-long-subject`: -4.7% instructions, -29% allocations (#19685).
