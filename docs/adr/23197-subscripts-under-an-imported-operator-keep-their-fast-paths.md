# ADR-23197: Subscripts under an imported `postcircumfix` keep their fast paths, and a `CArray` element gets one

- **Status**: Accepted (maintainer decision 2026-12-23)
- Date: 2026-12-23
- Issue: [#23197](https://github.com/tokuhirom/mutsu/issues/23197), from the bare-metal measurement
  in [#23053](https://github.com/tokuhirom/mutsu/issues/23053)
- Completes: [ADR-22620](22620-lexical-operator-prefix-only-where-a-use-may-bind-it.md), which
  removed the operator prefix wherever no `use` can bind the operator, and left `[ ]` under
  `use NativeCall` as it was.
- Builds on: [ADR-22471](22471-nativecall-call-and-carray-read-run-as-vm-intrinsics.md) D2 and D5
  (the `CArray` element intrinsics and their pins, unchanged),
  [ADR-8751](8751-imports-bind-lexically-in-the-importing-block.md) stage 2 (the prefix).
- Related: [ADR-23196](23196-specializing-tier-for-subs-and-closures.md), whose stage C3 wants
  `word-array`, a body made of `CArray` stores.

## Decision question

NativeCall exports `postcircumfix:<[ ]>`, so every `[ ]` in a unit that uses it carries the
`LexImportBuiltinOp` prefix. How do the kernels, the JIT and the specializing tier run a
subscript in such a unit, for a plain array and for a `CArray`?

## 1. Context

### 1.1 The prefix makes plain arrays slow too

One element operation in a `for ^$n` loop (`main` at `c9facbe3c1`, PGO build, i7-1355U; the slope
between 20k and 220k iterations, warm):

| operation | instructions | cycles | same line without `use NativeCall` |
|---|---:|---:|---:|
| `$v = @a[3]` | 2,312 | 514 | 37 |
| `@a[3] = $v` | 4,171 | 1,054 | 217 |
| `$c[3] = $v`, `CArray[num64]` | 3,016 | 720 | |
| `$c[3] = $v`, `CArray[Str]` | 4,563 | 1,343 | |
| `$v = $c[3]`, `CArray[num64]` | 12,414 | 3,830 | |

A plain array read costs 62 times as much because of a `use` that has nothing to do with it. The
candidates NativeCall exports all take `CArray:D` first, so none can ever accept that array.

Against rakudo 2026.11 (one run each): `CArray[num64]` store 160 ns against 76, read 834 ns against
386, `CArray[Str]` store 286 ns against 308.

### 1.2 Why

- The loop kernels have no rule for the prefix, so the loop runs its iterations op by op.
- The JIT compiles the prefix to a helper call. The helper finds the dispatcher, pushes an operator
  scope, runs the op after it through the interpreter's dispatch, and pops the scope.
- The specializing tier compiles the prefix as `NoOpImport`, which holds only while the chain binds
  nothing to the operator. Under `use NativeCall` it does, so the body stops there.
- #22620 tried a decline at the site itself (no candidate accepts this receiver, so run the op as
  itself) and measured no gain. The cost is in the paths that refuse the body, not in the probe.

### 1.3 What it is worth

Trie-native makes about 1.05M `CArray[Str]` stores. At 1,343 cycles each that is about 12% of its
11.4G cycles. 42% of a `CArray[Str]` store is `carray_ref_bind`, the store itself, which this ADR
does not change, so the gain there is about 7% at most. The other benchmark that uses NativeCall is
Find-clusters; its share was not measured. For any other program that loads NativeCall, §1.1's
first two rows are the case that matters.

## 2. Decision

### D1. An import set says which receivers its subscript candidates can never accept

When a set binds candidates of a `postcircumfix` operator, the dispatcher records whether they are
**disjoint from the core aggregates**: every candidate's first positional parameter has a nominal
constraint that no plain `Array`, `List`, `Hash` or `Map` satisfies. An untyped parameter, a subset, a
`where`, a role a core aggregate does (`Positional`), or an `augment` that could add one makes the
answer "no". For NativeCall's six candidates it is "yes".

The answer is computed once per dispatcher and lives under the lexical-import generation and the
registry write generation.

### D2. Under a disjoint family, a prefixed subscript on a plain aggregate is the subscript

One shared function answers, for the prefix at `ip`, "is the op after it the built-in for a core
aggregate receiver?" from D1. These ask it instead of refusing the prefix:

- the loop kernels, the JIT range compiler and the specializing tier (`NoOpImport`);
- the method kernels and the light closure call, which already know the prefix or refuse it.

The subscript op alone is not equivalent to the prefixed one: on a receiver that is not a plain
aggregate it would skip the imported candidates. So each path keeps the prefix as its fallback:

- A **loop kernel** or **method kernel** is entered only for plain aggregates. It compiles the
  subscript as it does without a prefix, and its bail reruns the bytecode, prefix included.
- The **JIT range compiler** has no such entry check: its `Index` step falls to the generic op when
  the fast path declines. It tries the fast path first, which answers for plain arrays only, and
  calls the prefix helper when that declines.
- The **specializing tier**'s `Index` stops on a receiver it cannot read. Its resume point for a
  prefixed subscript is the prefix, not the op after it.

Each compares the lexical-import generation at entry, with its other process-wide gates. A changed
generation takes the general path.

The general path keeps today's behaviour, prefix included, for every other receiver.

### D3. A `CArray` element operation is an op of its own in compiled code

Where the receiver is not a plain aggregate, and the site has seen one class that ADR-22471's checks
accept, compiled code calls a helper for that element kind directly: `int`, `uint` and `num` load and
store, and the reference store for `CArray[Str]` and `CArray[Pointer]`. The guard is the receiver's
class, the index being a non-negative `Int`, the value's kind, and the two generations of D1. The
helper is the Rust function the intrinsic already calls; there is no second implementation.

A read whose result is only used as a value takes the element's value. It does not build the native
element reference and fetch it again. A read that needs the reference (`is raw`, a store through the
result) keeps D2 of ADR-22471.

`MUTSU_NATIVECALL_INTRINSICS=0` turns this off with the rest.

### D4. Testing

- A counter test, not a timing test: the loops of §1.1 enter a kernel under `use NativeCall`.
- A module that exports a `postcircumfix:<[ ]>` for its own class, one for `Positional`, one untyped
  and one with a `where`: each must be called exactly when rakudo calls it, before and after the loop
  is compiled, and when the `use` is reached after the loop has run.
- A receiver that changes from `Array` to `CArray` in the middle of a loop.
- ADR-22471's `t/nativecall/` comparisons run with the intrinsics on and off.

## 3. Stages

| stage | content | exit target |
|---|---|---|
| S1 | D1, and D2 for the loop kernels and the JIT | `@a[3]` read and store under `use NativeCall` within 1.2x of the same line without it |
| S2 | D2 for the specializing tier and the method kernels | the same, inside a method body |
| S3 | D3 | `CArray[num64]` store ≤ 1,000 instructions (from 3,016), read ≤ 1,500 (from 12,414); Trie-native reported |

S1 comes first: it is the largest ratio, and it helps every program that loads NativeCall.

**#23197's close condition has to change.** It asks for a `CArray[num64]` store within 2x of a store
into a `my num @a`. That store turned out to cost 21.7k instructions itself ([#23230](https://github.com/tokuhirom/mutsu/issues/23230)),
so the condition is met today and says nothing. S1's and S3's targets replace it.

## 4. Consequences

- The prefix stays in the bytecode. Nothing changes for an operator other than a subscript.
- ADR-22620 §4 rejected teaching each scanner about the prefix, because every operator would have
  needed it and removing the prefix served them all. It is accepted here for one operator family
  that cannot lose its prefix, and through one shared question.
- A new op or kernel that handles `Index` has to ask D2's function. A scanner that never accepts the
  prefix is slow, not wrong.

## 5. Alternatives considered

- **Drop the prefix at compile time when the receiver has an `@` sigil.** An `@a` can be bound to a
  `CArray` (`my @a := CArray[int32].new`), and rakudo calls the candidate then.
- **Make NativeCall's candidates not count.** Correct for NativeCall only, and a name test. D1 answers
  the same question from the signatures, for any module.
- **Only D3.** It serves the benchmark, and leaves plain arrays 19 to 62 times slower in the same file.
- **A native `CArray` type.** Banned: ADR-0096 keeps the vendored module as the implementation.

## 6. Risks

- D1 answering "disjoint" for a family that is not would skip a user's candidate silently. The rule
  is a closed list of accepted constraints, anything else is "no", and D4 tests each refused form.
- A fallback that resumes after the prefix instead of at it: a `CArray` would then be indexed by the
  built-in. D4's receiver change in the middle of a loop is the test for it.
- Compiled code that outlives an import. The generation comparison is the only protection, so a loop
  that runs a `use` or an `EVAL` in its body must compare again after that op.

## 7. Open questions

- Why a `CArray[num64]` read costs four times a store. Building and fetching the element reference is
  21% of its cycles and the check of the pinned family 12%; the rest was not split further.
- Whether `{ }` subscripts need the same treatment. No bundled module exports one.
