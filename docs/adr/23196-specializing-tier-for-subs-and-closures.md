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

### 1.1 Who runs in the tier today

Share of cycle samples on Anton's benchmarks (PGO build, frame pointers, i7-1355U). *Direct*: the
innermost body runner on the stack is the tier. *Inclusive*: the tier is anywhere on the stack.

| bench | direct | inclusive | wall vs rakupp |
|---|---:|---:|---|
| Trie-creation | 71% | 80% | faster |
| Grid-graph | 56% | 60% | faster |
| Frequent-sets | 38% | 51% | faster |
| 1D-integrals | 3.5% | 21% | 1.65x |
| File-imports | 1.2% | 2.1% | 1.42x |
| nD-integrals | 0.7% | 1.7% | 1.25x |
| Quantile | 0 | 0 | 1.26x |
| Trie-native | 0 | 0 | 1.73x |

On Quantile and Trie-native `MUTSU_VM_STATS` reports 22 and 2 bodies with settled feedback and no
specialization: the feedback exists, and nothing asks for a compile.

### 1.2 What a call costs by the kind of its callee

One body, `my $c = $a + $b; $c > 10 ?? $c - $b !! $c * 2`, called 1M times from a loop
(same machine and build, medians of 3; rakudo 2026.11, one run, for reference):

| callee | mutsu ns/call | rakudo |
|---|---:|---:|
| `sub`, untyped (a kernel serves it) | 63 | 137 |
| method, tier on / off | 148 / 508 | 140 |
| `sub`, typed parameters and `return` | 310 | |
| `sub`, named parameters | 357 | |
| `.map` block, per element | 328 | 84 |
| `multi sub` | 598 | |
| pointy block with a capture | 1,079 | 143 |

The pointy block's cost is its frame. The same call with the body `$a + $b` takes 206 ns, because
`LightClosureShape::of` admits it; one `my` makes the shape decline, and the call pays the full
closure frame (`call_compiled_closure_in_unit` alone is 36% of the cycles).

### 1.3 Where the target rows spend their time

The innermost of {frame, resolution, body op} on each sample's stack:

| bench | sub frame | closure frame | sub resolution | body ops | rest |
|---|---:|---:|---:|---:|---:|
| Quantile | 8.2% | 13.8% | 11.6% | 56.0% | 10.4% |
| Trie-native | 26.2% | 6.5% | 5.2% | 48.2% | 13.9% |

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
- A write to a captured variable declines in this ADR's stages.
- A routine context other than the caller's (`routine_ctx`, #18135) declines.

### D3. Entry points

- **Sub and multi candidate**: after resolution has chosen the `CompiledFunction`, before a frame
  is built. A `multi` is entered at its winner; the dispatch itself stays as it is. A body a kernel
  or TRIR already serves stays there: both are cheaper than the tier (63 ns against 148 ns).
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
from the argument. An omitted parameter whose default is a constant is that constant.

### D6. Invalidation

Subs add two facts to the spec gate epoch: the function table's version and a routine being
wrapped. Both already move `registry_write_generation()`, which the sub entry checks along with
the epoch.

## 3. Stages

Each stage lands alone and is measured paired on Quantile and Trie-native and on §1.2's table.
A stage that measures near zero is dropped with its numbers recorded, not extended.

| stage | content | exit target |
|---|---|---|
| C0 | Light closure call admits `my` scalars; sub bodies with `for` take the light frame (#17497). No tier change | pointy block of §1.2 ≤ 300 ns (from 1,079) |
| C1 | `SpecTarget` (D1), sub and multi entry (D3), resume on the light frame (D4), `Div`, `IntDiv`, `Pow`, `WhileLoop` | typed `sub` of §1.2 ≤ 150 ns (from 310); method benches unchanged within noise |
| C2 | Closure and `.map` entry, upvalue reads (D2) | pointy block and `.map` block ≤ 150 ns |
| C3 | Named arguments (D5), `CallFuncNamed`, `DoGivenExpr`, `IndexAssignLocal`, `JumpIfNotNil`, `ConsumeReifiedSeq` | seven of §1.4's nine bodies run compiled |

**Expected effect, as an upper estimate.** The tier removes about 70% of a small method call (508
to 148 ns). If the sub and closure frames of §1.3 shrink by as much and nothing else changes,
Quantile's cycles drop by about 15% and Trie-native's by about 23%. That would bring Quantile from
1.26x to about 1.07x rakupp and Trie-native from 1.73x to about 1.33x. Body ops may gain as well;
no number is claimed for them. Neither row is promised to pass rakupp: Quantile also needs its
11.6% of sub resolution, and Trie-native its `CArray` stores (#23197).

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
