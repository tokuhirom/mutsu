# Calling a routine with a `state` variable no longer re-interns its name

Every call of a routine that declares a `state` variable resolves the
routine's registration clone id, which scopes the state store. The fast call
path built that lookup key from the routine's package and name *text*,
re-interning both strings on every call, although the routine's package
symbol is cached on its `CompiledFunction` and the call site already holds
the name's symbol. `enter_routine_state_scope` now builds the key from the
two symbols.

`StateVarInit`'s steady state (the variable already initialized, the env
already holding its cell) also got cheaper: a bit comparison recognizes the
same cell in the env without building two views, and the slot takes the
value by move, so the cell is cloned and released once per execution instead
of twice.

callgrind, `profiling` build (line tables), slope between 20,000 and 100,000
iterations, against `main` built the same way:

| loop | `main` Ir/iter | after | change |
| --- | ---: | ---: | ---: |
| `sub foo () {$ = 42}; for ^N { $ = foo }` (roast `S04-declarations/state.t`) | 14,348 | 13,741 | -4.2% |
| `sub c () { state $n = 0; $n = $n + 1 }; for ^N { c() }` | 11,734 | 11,401 | -2.8% |

Part of [#7573](https://github.com/tokuhirom/mutsu/issues/7573).
