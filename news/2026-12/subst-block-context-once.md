# A `:g` substitution sets up its replacement block's match context more cheaply

`$text.subst(/ 'user' (\d+) /, { 'u' ~ $0 }, :g)` runs its block once per match. Before each
call it published `$/`, `$0`.. and `$<name>` into the environment. After the call it put
every old value back. For each match it also turned the capture names (`"0"`, `"1"`, …) into
symbols again.

Two changes:

- The capture names are fixed symbols, and the context is published and saved by symbol.
- A `:g` substitution saves each name's original value the first time it publishes the name,
  and restores all of them once, after the last match. A name an earlier match published but
  the current one does not (an optional group) is put back before the block runs, so each
  block sees what it saw before.

Callgrind Ir, `BENCH_DET=1`, warm: `bench-regex-global` −3.19%. Thirteen other rows measured;
none moved by more than 0.65%. Most of the remaining per-match cost is the closure call
itself.
