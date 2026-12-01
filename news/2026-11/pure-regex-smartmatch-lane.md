# `$str ~~ /literal/` takes a lane of its own

A smartmatch against a plain regex literal used to run the full `~~` machinery
built for every right-hand side: the readonly override of `$_` that only a
destructive `s///` against an aliased variable needs, the topic-modification
writeback, the Proxy / lazy-thunk / IO::Path / native-type probes, three
dispatch layers (`eval_smartmatch_with_junctions_ex` → `smart_match_op` →
`vm_smart_match_into`), and a second topic install inside the matcher. On the
short-subject regex bench rows that wrapper cost more instructions than the
matcher (#19683).

`SmartMatchExpr` now sends a `Str` subject against a `rhs_pure_regex` literal
through `vm_smartmatch_pure_regex.rs`:

- the topic is set once, to the left-hand side itself, as rakudo's `~~`
  does, and not at all when the literal can run no user code
  (`RegexTree::runs_no_user_code`: no code block, subrule or interpolation);
- a literal that captures nothing is matched as its constant: the fresh code
  object it would evaluate to is never observable;
- one that captures set locals (`/ $needle /`, `/ <$rx> /`) installs them
  into the env straight from their slots, by symbol, instead of building a
  scope `ValueMap` that was re-interned on install and again on restore;
- the single-match regex arm of `smart_match_inner` is shared
  (`smart_match_regex_single.rs`), as are the LHS writeback and the end of
  the op (`vm_smartmatch_shared.rs`).

`bench-regex-match` (callgrind, `BENCH_DET=1`): the instructions spent outside
the matcher per match fell from ~6.96k to ~3.33k, and the whole run from
190.7M to 134.3M instructions. `bench-regex-capture` −8.1% and
`bench-regex-assertion` −12.8% instructions. Warm sections (JIT on, medians of
9 alternating runs on a 4-core container): match −33%, capture −23% (1.39x →
1.07x Raku++ v5.9.0), assertion −20%, global −10%.
