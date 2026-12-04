# `nqp::radix`'s linear-scan guarantee is tested without a clock

`t/vm/nqp-radix-scan-from-pos.t` pinned the #9131 fix by timing a tokenizer at
two input sizes. A scan of each number starting at `$pos` costs the digits it
reads, not the whole string. The check was that the time ratio between the two
sizes stayed under 9. On a busy shared CI runner, that wall-clock ratio
occasionally went over 9 (#18501, and again in #20231), even though nothing in
`nqp::radix` had changed.

The same property is now checked by counting the work instead of timing it:

- The radix scanner records how many graphemes it read from `$pos` on. A Rust
  test checks that this count is the same at every string size and position,
  on both a plain ASCII string and a non-ASCII one.
- A second Rust test checks that scanning every number of a long string builds
  that string's grapheme index once, not once per scan.

Together they pin the linear cost exactly. The `.t` file keeps its functional
checks; its timed loop became a check that every number of a long string scans
correctly from its own position.
