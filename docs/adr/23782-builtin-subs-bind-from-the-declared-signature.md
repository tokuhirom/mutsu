# ADR-23782: Built-in subs bind their arguments once, from the declared signature

- **Status**: Accepted (2026-12-25, tokuhirom)
- **Issue**: [#23782](https://github.com/tokuhirom/mutsu/issues/23782)
- **Related**: [#23701](https://github.com/tokuhirom/mutsu/issues/23701) (one group of the bugs),
  [ADR-11276](11276-built-in-methods-are-handler-rows.md) and
  [ADR-21132](21132-method-rows-end-state.md) (the same step for built-in methods)

## Context

A Raku programmer sees one rule per parameter: `+values` takes a lone list apart but not one in a
`$` container, `*@a` flattens, `**@a` does not, `@a` sees through the container. In mutsu a
built-in sub is found by a match on its name (`src/runtime/builtins.rs`), and each handler applies
these rules to the raw argument list by itself. There are 350 calls of `value_to_list` and one
shared `one_arg_rule_list` that only some handlers use.

A test program crosses about 65 routines and operators with 19 shapes of the argument (a bare list,
`@a`, `$list`, a range, an array element, a `Set`, a subclass of `List`, a native array, ...).
Against rakudo 2026.11, on `main` @ 462367b9b:

- 1,919 cells, of which **455 print something else**, 359 after ignoring the order of elements;
- most often `cache` (37), `val` (32), `classify` and `categorize` (21 each), `[|]` (15), `reverse`,
  `bag` and `mix` (14 each);
- by shape: a subclass of `List` (57), a hash in `$` (28), a `Set` (27), a native array (24), an
  array element (23).

(Routines from `cache` on are counted without order.) A few cells differ only in how `.raku` prints
a container. The whole run takes 20 seconds.

The right answers are already in the repository. `rakudo_candidates.txt` holds every candidate of
rakudo's core routines with its signature, 2,248 rows for subs. It answers `&max.signature`, but
nothing dispatches from it.

## Decision

**D1. A built-in sub is a row of candidates.** Each candidate has its parameter kinds and a
handler. The kinds are the ones signatures use:

| kind | in a signature | the handler receives |
| --- | --- | --- |
| `Item` | `$x`, with an optional type | one value |
| `Raw` | `\x` | the argument with its container |
| `List` | `@x` | the elements; refuses what is not Positional |
| `OneArg` | `+x` | the elements of a lone argument that has no container, else the arguments |
| `Flat` | `*@x` | the flattened arguments |
| `Whole` | `**@x` | the arguments as they are |
| `Capture`, `Code`, `Named` | `\|c`, `&f`, `:$x` | as named |

"The elements" is a sequence that is pulled, never a list that was read in advance. Binding pulls
nothing: `first` on an infinite list stops where it finds its element, and a `Seq` is consumed by the
handler that iterates it, once. A handler that needs every element (`sort`, `reverse`, `elems`) asks
for them, and that request is where a lazy list is refused with `X::Cannot::Lazy`.

**D2. One binder applies them.** It picks the candidate as rakudo does (arity, then type), binds,
and raises the error rakudo raises when nothing fits. A handler gets bound values. It cannot reach
the raw argument list.

**D3. The binder's two questions have one answer each.** "Is this argument in a container?" is
decided where the argument is pushed: a value read from a `$` variable or from an element of an
array or hash arrives marked as an item. "Can this be taken apart?" is decided by the type
(`Iterable`), not by the representation, so a subclass of `List`, a `Set` and a native array follow
the same path as a list.

**D4. The rows agree with rakudo's signatures.** A unit test compares each row with
`rakudo_candidates.txt`. A row may differ only with a written reason (candidates that exist for
speed on native types are the expected case).

**D5. The matrix is a test.** The generator and rakudo's output are committed, and the suite runs
mutsu against them. Methods with the same names, and the list operators, are in the matrix too. So
is laziness: an infinite source that counts how many elements were pulled, a `Seq` given to two
calls, a `gather` that prints. A first try of twelve such cases found four that differ in v2.0.0:
`head` and `skip` of a mapped infinite range return nothing, `reverse` does not refuse it, and `sum`
reads a consumed `Seq` again.

A cell where mutsu differs is in one of two lists:

- **Accepted**, for good: the entry names its section of `docs/rakudo-divergences.md`. A bug of
  rakudo that mutsu does not copy is recorded there first, by that page's own rules.
- **Open**, for now: the entry names an issue. The test reports an open cell that
  starts to pass and does not fail for it, so that a fix elsewhere need not know the list; the pull
  requests of this ADR take such cells off.

A pull request that adds a routine or a shape may add open cells for the new row or column. No other
pull request may add one, so the list can only shrink for what is already covered.

rakudo's output is written by the generator alone, with the release named in `.rakudo-version`. The
pull request that raises the release runs it again. Cells whose expected output changed show in the
diff and are handled like new ones.

Cost in CI: mutsu runs the 1,919 cells in under two seconds on one core (v2.0.0, 70 short
programs). rakudo does not run in CI.

## Order of work

1. The matrix and its list of failing cells.
2. The binder and the `OneArg` family (about 30 subs: `max`, `min`, `unique`, `classify`, `sort`, ...).
   This closes #23701.
3. `Flat` and `Whole` (about 25 subs), then `List` (about 12).
4. The rest, mostly `Item` and `Raw`; then the name match and the handlers' own unpacking go.

## Consequences

- A class of bugs goes at once instead of one routine at a time, and a new built-in cannot get the
  rules wrong.
- `&max.signature`, dispatch and error messages come from one description.
- Programs that rely on today's wrong answer change. The ecosystem sweep will show them.
- A call of a built-in goes through one more table. The candidate can be chosen when the call is
  compiled if the number of arguments decides it, so hot calls need not pay for it. Calls that have
  an instruction of their own keep it.

## Alternatives considered

- **Fix #23701's routines one by one with `one_arg_rule_list`.** Faster for the first ten routines.
  It leaves the choice of rule in every handler, which is how the 455 cells came about.
- **Write the built-ins in Raku and use the ordinary binder.** Correct by construction, but slower
  at startup and per call, and a rewrite of several hundred routines.
- **Generate the rows from `rakudo_candidates.txt` at build time.** Tempting, but a handler has to
  be named for each candidate anyway, and many rakudo candidates share one in mutsu. D4 gives the
  same guarantee.

## Open questions

- Whether operators (`Z`, `X`, `[op]`, `(|)`) should be rows too, or only share the binder.
- What marking an element read as an item (D3) costs for calls that ignore containers. The compiler
  can leave the mark out when the callee is known and has only `Item` parameters.
