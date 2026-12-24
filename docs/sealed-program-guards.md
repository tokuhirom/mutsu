# What knowing that a program never redefines anything would save

**Decision: no-go** (2026-12-24, [#23487](https://github.com/tokuhirom/mutsu/issues/23487)).
Most programs qualify, but the run-time guards such knowledge would remove cost at most 2.2% of the
instructions of any application benchmark. The bar was 10% on two or more of them.

A program is called *sealed* here when nothing in it can change names, classes or methods after it
is compiled. Raku++ decides that once per program. mutsu checks at run time instead: latches
("has anything been wrapped"), registry generations, and the spec gate epoch
([ADR-19537](adr/19537-jit-specialized-method-calls-and-construction.md) §D2a). The question was
what the run-time checks cost.

Measured on main at b1bab1c061.

## 1. How many programs are sealed

Each file was parsed on its own and its AST searched for:

- `EVAL` and `EVALFILE`
- symbolic lookup (`::($name)`) and a `require` of a computed name
- `augment`
- `.wrap` and `.unwrap`
- metamodel calls that change a type (`.^add_method`, `.^compose`, `.^add_role`, ...)

| files | parsed | sealed |
|---|---:|---:|
| `benchmarks/` programs | 52 | 52 (100%) |
| `t/` programs (`.t`, `.raku`) | 13,996 | 11,694 (83.6%) |
| `t/` modules | 1,628 | 1,526 (93.7%) |
| application benchmarks of [#21074](https://github.com/tokuhirom/mutsu/issues/21074) | 14 | 13 |
| installed sources of the modules they use | 344 | 334 (97.1%) |

- `EVAL` is the reason in 1,686 of the 2,302 unsealed `t/` programs. The tests exist to exercise
  such features, so `t/` understates ordinary programs.
- Of the 14 application benchmarks, Brute-force-expressions-search calls `EVAL` itself. Four more
  load an unsealed module: 1D-integrals, nD-integrals, File-imports and
  Balance-chemical-equations. **9 of 14** are sealed as a whole.
- Not counted as unsealing: a string given to a `Test` routine that compiles it (`throws-like
  'code'`, 401 programs), stash access such as `GLOBAL::` (264) and `require` of a literal name
  (38). Counting those too leaves 11,252 (80.4%) of the `t/` programs.
- Left out: 84 `t/` programs, 13 `t/` modules and 2 installed sources that do not parse on their
  own.

## 2. What the guards cost

A throwaway build moved every guard found into a function of its own that is never inlined, about
45 of them, and changed nothing else. Callgrind then gives the number of calls and the
instructions of each guard directly, in one run, so neither run-to-run differences nor the work
behind a guard gets into the number.

- **Guards**: the instructions of the guard functions, plus 4 per call for the call, the
  comparison and the branch. An inlined guard costs less, so this is an upper bound for the guards
  covered.
- **Guards and their helpers**: also everything inside about 25 helper functions that mostly answer
  "could something user-defined apply here", such as `env_free_name_checks` and
  `class_may_declare_method`. Much of that is real work a sealed program would still need, so this
  is deliberately too high.
- **JIT code**: all instructions in generated code. Guards emitted there were not separated, so
  this column is their ceiling.

| benchmark | instructions | guards | guards and their helpers | JIT code |
|---|---:|---:|---:|---:|
| Classification | 57.34 G | 2.19% | 6.33% | 0.26% |
| File-imports | 7.81 G | 1.71% | 3.90% | 0.24% |
| Find-clusters (500 points) | 11.14 G | 1.59% | 4.10% | 0.13% |
| Trie-creation (up to 5,011 words) | 7.12 G | 1.51% | 4.12% | 0.06% |
| 1D-integrals | 21.68 G | 1.44% | 4.03% | 0.15% |
| Quantile-regression-fittings | 46.15 G | 1.43% | 3.85% | 0.97% |
| Grid-graph-shortest-path | 75.80 G | 1.39% | 3.69% | 0.30% |
| Trie-creation-native (up to 10,000 words) | 3.00 G | 1.22% | 3.53% | 0.55% |
| Frequent-sets | 12.08 G | 1.19% | 3.57% | 0.12% |
| nD-integrals | 7.64 G | 1.08% | 2.79% | 0.10% |
| Armenian-number-parsing | 2.66 G | 0.93% | 2.48% | 0.02% |
| Geographic-names | 3.47 G | 0.74% | 1.83% | 0.01% |
| Brute-force-expressions-search | 3.68 G | 0.49% | 1.15% | 0.00% |
| Balance-chemical-equations | 1.09 G | 0.46% | 1.57% | 0.00% |

The highest sum of the last two columns is 6.6%, on Classification. No benchmark reaches 10% even
on the reading that is too generous.

No single guard stands out. The most frequent is the read of the registry's world generation, at
3 instructions a call.

## 3. What this does not say

- **Name lookups are not in these numbers.** Finding a routine or a method by name is work, not a
  guard. If it shows up in a profile, a cache at the call site removes it without a whole-program
  answer.
- **The guards were found by reading the code** (latches, generations, epochs). One that was missed
  would add to the total. It would take guards several times as costly as all those found to change
  the decision.
- These are instruction counts, not times.
- Three benchmarks ran on reduced input, as the table notes. For Grid-graph and Classification,
  reduced and full input were both run and differ by at most 0.4 points in either guard column.

Reopen the question if the guards' share grows, for example once more of the run time is spent in
specialized code.
