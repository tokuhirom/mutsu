# `chown`, `uniprops`, `unpolar` and `sleep-until` are setting subs; `&getc`, `&shell` and `&signal` are code references

Seven of the routines rakudo's setting has were missing from mutsu's `CORE::`
(#20164). Four had no sub form at all, and three could be called but not taken
as `&name` values.

```raku
say uniprops("ab", "Script");      # (Latin Latin)
say unpolar(2, 0);                 # 2+0i
say sleep-until(now - 1);          # False
say chown($file, :uid(+$*USER));   # ($file) -- the files whose owner changed
say &shell("echo hi", :out).out.slurp;
```

Each sub reuses the implementation of its method: `uniprops` and `unpolar` the
`Str.uniprops` and `Real.unpolar` rows, and `chown` the one `chown(2)` that
`IO::Path.chown` makes. The `unpolar` slow-path fallback is gone.
`sleep-until` was spelled `sleep-till`, which rakudo does not have. All seven
are now listed in `CORE::`.
