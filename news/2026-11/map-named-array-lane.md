# `@a.map(&f)` on a plain Array skips the mutable dispatch chain

`.map` on a named array (`@a.map(...)`, `@!resources.map(*.flat)`) compiles to `CallMethodMut`, because the receiver is a variable. Every such call walked the whole mutable dispatch chain:

- about thirty receiver probes;
- the native-method skip for `map`/`grep`/`first` on an `@` target (a callback may write `$_` back into the array);
- the interpreter's `call_method_mut_with_values`, whose map-rw arm finally built the deferred `MapGrep` Seq.

The answer depends only on the receiver and the callback. bench-ctor's `Dist::TWEAK` makes this call on every construction (`@!resources = @!resources.map(*.flat)`).

The map-rw arm is now one routine, `map_rw_writeback_seq` (`src/runtime/map_rw_seq.rs`). A new VM lane (`vm_map_rw_lane`) calls it in front of the chain, for a call the chain would hand to that arm unchanged:

- `.map` with one code-object argument on an `@` variable holding a plain `Array`;
- no user override of `Array.map`;
- no wrap chain and no user `^find_method`.

The Seq stays deferred, so the callback still runs at consumption and still writes `$_` back into the array.

`validate_map_callable` also stopped rendering the callback's `.raku` on every call. It now builds that text only for its error message.

Callgrind, profiling build, against `main` at 2360f5e0:

| input | before | after |
| --- | ---: | ---: |
| a construction whose TWEAK maps an attribute array (per construction) | 65,257 Ir | 54,824 Ir (-16%) |
| `bench-ctor` (BENCH_DET) | 347.4M Ir | 327.0M Ir (-5.9%) |
| its allocations | 238,206 | 229,209 (-3.8%) |
