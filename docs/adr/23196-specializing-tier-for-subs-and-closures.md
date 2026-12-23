# ADR-23196: Subs, multi candidates and closures enter the specializing tier

- **Status**: Accepted (tokuhirom, 2026-12-23)
- Date: 2026-12-23
- Issue: [#23196](https://github.com/tokuhirom/mutsu/issues/23196), from the bare-metal
  measurement in [#23053](https://github.com/tokuhirom/mutsu/issues/23053)
- Extends: [ADR-22739](22739-method-level-specializing-tier.md), whose D1 already names "method,
  sub, pointy block or closure" as the unit but whose stages built the method entry only, and
  [ADR-22989](22989-specialized-bodies-to-native-code.md), whose native lowering takes any
  `SpecBody`. Their feedback, deoptimization, invalidation and testing decisions are unchanged.
- Related: [#17497](https://github.com/tokuhirom/mutsu/issues/17497) (sub bodies with a `for` loop
  or a code-value call have no light frame),
  [ADR-0110](0110-typed-resolved-ir-for-statically-typed-routines.md) (TRIR).

## Decision question

The tier compiles a body only when a `MethodCallPlan` calls it. How do bodies that are not methods
get in: what is the entry, how does a closure's captured state reach the body, which frame
continues a body that stops, and which part is worth building first?

## 1. Context

Measured on an i7-1355U, one P-core, PGO builds. Unless a table says otherwise the numbers are from
`main` at `c9facbe3c1` (2026-12-23), and the rakupp column is Raku++ 5.12.0 without its JIT.

### 1.1 Who runs in the tier today

Share of cycle samples on Anton's benchmarks, from #23053's profiles of `5643697b3a`. *Direct*: the
innermost body runner on the stack is the tier. *Inclusive*: the tier is anywhere on the stack. The
Quantile and Trie-native rows were taken again at `c9facbe3c1`: the tier is still never entered.

| bench | direct | inclusive | wall vs rakupp |
|---|---:|---:|---|
| Trie-creation | 71% | 80% | faster |
| Grid-graph | 56% | 60% | faster |
| Frequent-sets | 38% | 51% | faster |
| 1D-integrals | 3.5% | 21% | 1.65x |
| File-imports | 1.2% | 2.1% | 1.42x |
| nD-integrals | 0.7% | 1.7% | 1.25x |
| Quantile | 0 | 0 | 1.27x |
| Trie-native | 0 | 0 | 1.50x |

On Quantile and Trie-native `MUTSU_VM_STATS` reports 22 and 2 bodies with settled feedback and no
specialization: the feedback exists, and nothing asks for a compile.

### 1.2 What a call costs by the kind of its callee

One body, `my $c = $a + $b; $c > 10 ?? $c - $b !! $c * 2`, called 1M times from a loop
(medians of 3; rakudo 2026.11, one run, for reference):

| callee | mutsu ns/call | rakudo |
|---|---:|---:|
| `sub`, untyped (a kernel serves it) | 66 | 137 |
| method, tier on / off | 151 / 556 | 140 |
| `sub`, typed parameters and `return` | 328 | |
| `sub`, named parameters | 363 | |
| `.map` block, per element | 312 | 84 |
| `multi sub` | 607 | |
| pointy block with a capture | 1,079 | 143 |

The pointy block's cost is its frame. The same call with the body `$a + $b` takes 215 ns, because
`LightClosureShape::of` admits it; one `my` makes the shape decline, and the call pays the full
closure frame (`call_compiled_closure_in_unit` alone is 36% of the cycles).

### 1.3 Where the target rows spend their time

The innermost of {frame, resolution, body op} on each sample's stack:

| bench | sub frame | closure frame | sub resolution | body ops | rest |
|---|---:|---:|---:|---:|---:|
| Quantile | 7.3% | 13.9% | 10.2% | 49.2% | 19.4% |
| Trie-native | 30.5% | 6.5% | 6.1% | 40.7% | 16.2% |

The `multi` work merged between the two commits (#23157, #23188, #23194, #23209) left Quantile where
it was: 3.97 s at both, with resolution at 11.6% before and 10.2% now. Trie-native went from 3.12 s
to 2.79 s (1.68x to 1.50x rakupp; medians of 4 interleaved runs).

### 1.4 What the hot bodies contain

The op kinds in each settled hot body that no rule of the body compiler mentions. (A kind that is
mentioned may still be refused in the form a body uses it.)

| body | calls | ops without a rule |
|---|---:|---|
| `b-spline-basis` (multi) | 54k | `CallFuncNamed`, `DoGivenExpr`, `Die` |
| `b-spline-basis-value` (multi, 5 named) | 54k | `Div`, `MakeArray`, `Sequence`, `ListRepeat`, slips |
| `b-spline-basis-value-core` | 54k | none |
| `b-spline-knot-span` | up to 54k | `WhileLoop`, `IntDiv` |
| `b-spline-active-basis-values` | 14k | `IndexAssignLocal`, `JumpIfNotNil`, `MakeAnonSub`; nested `for` |
| `-> $x { ...; b-spline-basis(...) }` | 54k | `GetUpvalue`, `Div` |
| `chebyshev-t` (multi) | 36k | `CallFuncNamed` |
| `native-trie-insert` | 111k | `GetShadowableTerm` |
| `word-array` | 111k | `IndexAssignLocal`, `ConsumeReifiedSeq`, `GetGlobal` |

So an entry alone admits one of these nine bodies. Entry and op coverage have to land together,
and the list of ops is short.

Classification is not a target. Its time is in loops inside methods entered about 200 times
(`CSR::dot`), which never settle. That is ADR-22739 D8's on-stack replacement, still out of scope.

## 2. Decision

### D1. The body compiler takes a target, not a method plan

`SpecBody::compile` and `SpecRun` read the slot layout, the parameters, the return spec and the
package through a `SpecTarget` that a method plan, a sub plan and a closure each provide. The
receiver becomes optional. `SelfValue`, `Attr`, `AttrStore` and the other receiver ops compile
only for a target that has one. There is one op list, one executor and one native lowering for all
targets. No op is copied per callee kind.

### D2. The compiled body belongs to the code, not to the closure value

The entry tuple and the compiled body are keyed on the `CompiledCode`, because a closure is
created many times (Quantile creates its basis closures in a `.map`). Values that differ per
closure object are not guards:

- `GetUpvalue` compiles to an op that reads the running `SubData`'s upvalue by index, passed in
  `SpecRun`. A missing upvalue (one the frame would read by name) stops the body before any
  effect.
- **An upvalue read is boxed, as an attribute read (`SOp::Attr`) is.** Closures over one code
  object may have captured different kinds (an `Int` in one, a `Num` in another), and a captured
  variable may change kind between calls, so the read itself assumes no kind. The op that uses the
  value checks it. Native code unboxes the value only behind a tag test at that read, and a failed
  test is an ordinary guard failure (ADR-22989 D3).
- **One closure's kinds must not retire the shared body.** A read whose feedback has seen two
  kinds is never unboxed. If a second kind first appears after the body was compiled, the failed
  tag test marks that read as boxed and the body is lowered again without the assumption. Such a
  failure does not count toward the 8 stops that disable a body, and it can happen at most once
  per read.
- A write to a captured variable declines in this ADR's stages.
- A routine context other than the caller's (`routine_ctx`, #18135) declines.

### D3. Entry points

- **Sub and multi candidate**: after resolution has chosen the `CompiledFunction`, before a frame
  is built. A `multi` is entered at its winner; the dispatch itself stays as it is. A body a kernel
  or TRIR already serves stays there: both are cheaper than the tier (66 ns against 151 ns).
- **Closure**: at the two doors of the light closure call (`try_value_call_closure_light`,
  `try_call_closure_light`), under that call's admission checks, which already list what a
  frameless closure must not observe.
- **`.map` / `.grep` block**: at the per-element call of the inline loop, once per loop for the
  checks that cannot change between elements.

### D4. A stopped body continues on a frame that can start at any op

A method continues on its slot or lean frame. A sub continues on the positional light frame, given
the same resume state. A closure has no such frame today when its body declares a `my`, so stage C0
builds it: the light closure call admits `my` scalars, which live in slots, and becomes the frame a
closure's body resumes on. A target with no such frame is compiled only if its body has no effect
before a stop, so a stop reruns the call.

### D5. Named arguments, defaults and `is copy`

The entry tuple includes the set of named arguments present (ADR-22739 D1). Named arguments are
bound by position in the signature at the call site and reach the body as values; no `Pair` is
built between compiled caller and callee. `is copy` on a scalar is an ordinary body local seeded
from the argument.

An omitted parameter takes its default at body entry, in signature order, for two forms: a
constant, and a plain earlier parameter (`:$bottom-value = $value` in `native-trie-insert`). Any
other default expression declines.

A coercion type (`Real() :$value`) is accepted when the argument's kind in the entry tuple already
satisfies the target type, so the coercion is the identity. The default goes through the same
test. Any other argument takes the frame, which runs the coercion.

### D6. Ops that read by name

Two ops in the hot bodies read a name, and compile only in these forms:

- `GetShadowableTerm` (`return False` in a unit that imported through a run-time `sub EXPORT`)
  is its folded constant while no import binds the name.
- `GetGlobal` compiles only for a name without a sigil that resolves to a type object (`CArray` in
  `word-array`). A variable read by name declines.

The answer is remembered in the body under the function-table and lexical-import generations, as
`make` already is (`spec_make_is_builtin`). When either has moved, the op asks again; a different
answer stops the body.

### D7. Invalidation

Subs add two facts to the spec gate epoch: the function table's version and a routine being
wrapped. Both already move `registry_write_generation()`, which the sub entry checks along with
the epoch.

## 3. Stages

Each stage lands alone. The bodies of §1.4 each stage newly admits:

| stage | content | bodies newly admitted | exit target |
|---|---|---|---|
| C0 | Light closure call admits `my` scalars; sub bodies with `for` take the light frame (#17497). No tier change | none | pointy block of §1.2 ≤ 300 ns (from 1,079) |
| C1 | `SpecTarget` (D1), sub and multi entry (D3), resume on the light frame (D4), `Div`, `IntDiv`, `Pow`, `WhileLoop` | `b-spline-basis-value-core`, `b-spline-knot-span` | typed `sub` of §1.2 ≤ 150 ns (from 328); method benches unchanged within noise |
| C2 | Closure and `.map` entry, upvalue reads (D2) | `-> $x { ... }` | pointy block and `.map` block of §1.2 ≤ 150 ns |
| C3 | Named arguments, defaults and coercions (D5), by-name reads (D6), `CallFuncNamed`, `DoGivenExpr`, `Die`, `IndexAssignLocal`, `ConsumeReifiedSeq` | `b-spline-basis`, `chebyshev-t`, `native-trie-insert`, `word-array` | those four, seven of the nine in all, run compiled on the benchmarks |

`Die` compiles to a stop before the op: the frame raises the exception. The two bodies left out are
`b-spline-basis-value` (its default knots are built with `Sequence` and slips) and
`b-spline-active-basis-values` (nested loops and an inner closure).

**How a stage is judged.** C0, C1 and C2 are judged on their own exit targets in §1.2's table. C1
and C2 admit three of the nine bodies between them, so they may hardly move the benchmarks even
when they work, and that is not a reason to drop them. Quantile and Trie-native are reported at
every stage, and decide only after C3: if they have not moved by then, the campaign stops and
records its numbers instead of adding ops.

**Expected effect, as an upper estimate.** The tier removes about 73% of a small method call (556
to 151 ns). If the sub and closure frames of §1.3 shrink by as much and nothing else changes,
Quantile's cycles drop by about 15% and Trie-native's by about 27%. That would bring Quantile from
1.27x to about 1.07x rakupp and Trie-native from 1.50x to about 1.1x. Body ops may gain as well; no
number is claimed for them. Neither row is promised to pass rakupp: Quantile also needs its 10.2%
of sub resolution, and Trie-native its `CArray` stores (#23197).

C0 comes first because it pays without the tier, and because D4 depends on it.

## 4. Consequences

- `vm_spec_body*` and `vm_spec_exec*` lose their direct use of `MethodCallPlan`. That touches most
  of the tier's files once, in C1, and conflicts with parallel work on the tier while it is open.
- Most routines become candidates, so the tier compiles more bodies. The compile count and the
  binary size are reported at each stage (ADR-22730's footprint ratchet).
- `MUTSU_SPEC_STRESS` and ADR-22739 D7's invalidation matrix gain sub, multi and closure rows:
  `wrap`, a later `multi` candidate, `EVAL`, and a closure called from another thread.

## 5. Alternatives considered

- **Only C0 and more light-path admissions, no tier.** Cheaper, and C0 is exactly that. It removes
  frames, but it leaves every body op generic, and each admission rule is written per path.
- **Extend TRIR instead.** TRIR serves what the source types. These bodies take untyped or named
  parameters (`chebyshev-t` is declined for `:$method`), and their kinds come from observation.
- **Compile per closure object, with captured values as constants.** Better code for a long-lived
  closure, but Quantile's basis closures are many objects over a few chunks, so it would compile
  the same body many times.
- **On-stack replacement first.** It would serve Classification, which mutsu already runs well. It
  does not touch the two rows above.

## 6. Risks

- A closure observes more than a method does: the caller's `$_`, `&?BLOCK`, `CALLER::`, and a
  `return` that targets the enclosing routine. The entry reuses the light closure call's refusals,
  and anything not on its list declines.
- An earlier attempt to admit sub bodies with `for` broke two `t/` files (#17497), and the reason
  was not identified. C0 has to identify it before it relaxes the rule.
- Multi winners are chosen on more than kinds (`where`, subsets, literals). The tier is entered
  after that choice and never caches it.

## 7. Open questions

- Whether the sub entry needs a plan object per call site, as methods have, or a cell on the
  `CompiledFunction` is enough. C1 decides from the entry's measured cost.
- Whether `.map` should bind a whole run of elements to one native loop. Decided after C2.
