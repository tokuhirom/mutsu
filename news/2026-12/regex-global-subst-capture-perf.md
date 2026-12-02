# A closure substitution's capture stays lazy again

Two correctness fixes of the same afternoon cost `bench-regex-global` about 29% (130.1M → 168.3M
deterministic instructions in CI). Its hot statement, `$text.subst(/ 'user' (\d+) /, { 'u' ~ $0 },
:g)`, regressed in two ways:

- #19908 made a substitution block's `$0` the lazy Match that `$/[0]` holds. Each closure call's
  capture walk asks every env value whether it is a container (`Tier::container_ref_keys`). It
  asked through `view()`, which materializes a lazy Match, so every occurrence built the Match's
  whole attribute map. The walk now uses the tag probe `is_container_ref()`.
- #19896 made `$0` after `:g` the List's first Match by publishing one `$N` env entry per match.
  With 40 matches per call, every later closure call walked 40 more names, and every regex match
  probed 40 more capture keys when it reset them. Now a `:g` match clears the old capture
  variables and publishes nothing. A `$N` read that finds no entry reads `$/[N]` when `$/` is a
  List.

The closure-substitution statement alone, under callgrind on a release build, went 54.3M (before
#19908) → 72.2M → 55.0M. The whole benchmark (`BENCH_DET=1`) is 139.5M. Both fixes keep their
semantics: `t/regex/subst/subst-closure-match-stays-lazy.t` now also checks repeated passes, and
`t/regex/subst/subst-global-match-list-numbered-vars.t` checks `$N` after a closure substitution.
