# A topic handed to a sigilless parameter takes the light call path

`f($_)` into a sigilless (`\v`) parameter always took the general binder. The positional-light path's sigilless bind refused every `$_` source and left the topic's rules to the general binder. JSON::Fast's encoder makes this call for almost every value it writes: `jsonify($_)` in its `for` loops, and `pretty-associative($_)` / `pretty-positional($_)` inside `with obj { ... }`.

The light bind now serves an env-held topic (#19455):

- **A cell** (an element of a `for` over an Array, a `with` over a variable) is bound as that cell, as the general binder's shared-cell rule does.
- **A plain value in a read-only `$_`** (a `for` over a Range or a List's values) is a read-only term.
- **A plain value in a writable `$_`** (mainline `$_ = 'b'`, JSON::Fast's topics) is bound as the value itself, not boxed. So `v =:= v."name"()` still holds, as DB::Xoos needs (`t/control/sigilless-topic-container-identity.t`). If the parameter no longer holds that value when the call returns, the new value is written to the caller's `$_`. That is what the general binder's exit flush does through its `__mutsu_sigilless_alias::` chain.

A topic in a local slot, a Proxy, and a topic that is itself a by-name alias keep the general binder.

Marking the bound parameter also stopped writing env marks nobody could see. A writable sigilless parameter used to remove a by-name alias and write a "not read-only" mark into the callee's fresh overlay on every call. That write was what made the overlay allocate. Both are now written only when an outer frame's alias or read-only mark is actually visible.

Callgrind, profiling build, against `main` at c6f18b6d:

| input | before | after |
| --- | ---: | ---: |
| `sub inner(\obj --> Nil)`, `inner($_) for ^n` (per call) | 47,792 Ir | 9,215 Ir |
| the same with a `$obj` parameter (for reference) | 5,194 Ir | 5,194 Ir |
| `bench-json-fast-encode` (BENCH_DET) | 759.7M Ir | 690.8M Ir (-9.1%) |
| its allocations | 349,627 | 266,823 (-23.7%) |

The read-only case still costs ~4k more than a `$obj` parameter. Its read-only mark is an env key, and writing it allocates the callee's overlay.
