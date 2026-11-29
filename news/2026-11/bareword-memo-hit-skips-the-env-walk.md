# A bareword type name no env ever shadowed skips the env walk

`Dog.new(...)` reads `Dog` through the `GetBareWord` site memo (ADR-0121 D3). Before this change,
every memo hit re-proved that no env shadowed the name, with two full `Env::get_sym` chain walks:
one for `Dog` itself and one for its `&term:<Dog>` key. On `bench-class` that was about 300 of the
~690 instructions a hit cost.

ADR-19638 (Proposed) adds a per-name runtime latch to the symbol flag table, `FOREIGN_BINDING`.
It is set the first time any env tier or base tier holds the name bound to something other than
the name's own type object. Every value a tier stores passes `env_tier::note_entry`, and the
`&mut` hand-outs (`get_mut`, `retain`, `values_mut`) latch unconditionally. While the bit is
clear, every env lookup of the name, on any chain and in any thread, answers nothing or the type
object, so `env_leaves_type_name_as` answers without walking. Its term-key probe now asks the
never-an-env-key filter first. A debug assertion cross-checks the latch against the walk on
every debug-build run.

Measured with callgrind on a profiling build, per workload, as (NW=2 − NW=0) / 2, warm:

| benchmark | before | after |
|---|---:|---:|
| bench-class | 134.44M Ir | 131.87M Ir (−1.9%) |
| bench-json-fast-encode | 315.65M Ir | 316.21M Ir (+0.18%: `Tier::insert` +0.10M, the rest allocator noise) |

The same count found that every `GetGlobal` in `bench-json-fast-encode` is a `$_` read: 36.7k
inside `with`, which ADR-19613 makes a slot read, and 7.8k from the implicit topic of `for`
loops. A general env write-generation memo for `GetGlobal` would therefore be dead code once
those land, so it was not built.
