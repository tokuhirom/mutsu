# doc-diff backlog — raku-doc differential findings

Tracked ledger of every `raku-doc` example where **mutsu** diverges from reference
**raku**, produced by the doc-diff harness. This is the "ranked backlog of minimal
repros" that [PLAN.md](../PLAN.md) §6 calls for — the QA-campaign analogue of
the roast table in [roast-compatibility.md](roast-compatibility.md#non-whitelisted-roast-files-and-why).

- Harness + method: [docs/qa-doc-diff-harness.md](qa-doc-diff-harness.md)
- Tools: `scripts/doc-diff-harness.raku` (one run), `scripts/doc-diff-sweep.sh` (whole corpus, parallel)

## How to refresh

```
cargo build --release
scripts/doc-diff-sweep.sh -m target/release/mutsu   # -j8 over Type/ + Language/
```

Outputs (all under `tmp/sweep/`, gitignored): `reports/<file>.txt` (per-file
minimal-repro reports), `progress.txt` (one stats line per file), `summary.txt`
(files ranked by `mismatch + crash`). Regenerate the survey table below from
`summary.txt`, and the counts drop as fixes land — that is the visible progress
signal.

**When a finding is confirmed real (not a harness false positive — see "Known
harness false positive" below), file it as an issue immediately** on
`tokuhirom/mutsu`, labelled `bug` per `docs/issue-workflow.md`, and add a row to
[Ticketed](#ticketed-open) below linking the doc location to that
issue. This is what keeps this backlog and the issue queue in sync — a finding
sitting only in a sweep report, or only in an issue with no cross-link, is easy to
lose track of.

The **raw output of the latest committed sweep** is checked in under
[doc-diff-sweep/](doc-diff-sweep/) — read a per-file report there to get the minimal
repros without re-running the sweep. Re-copy it (see that dir's `README.md`) whenever
you refresh the survey.

**Always re-verify a finding directly before treating it as a real bug.** The
harness oracle-gates on raku, but it can only compare what a doc block actually
prints.

**The `raku-drift` bucket no longer exists** (#7590). It was described here as
"version skew, not mutsu bugs — lowest priority", and that was measured wrong on
2026-09-07b: the bucket was only reachable *after* mutsu had already been found to
differ from raku, so it filed real divergences as non-bugs — 67 of its 114 blocks
were confirmed real mutsu bugs against 5 that the name actually described. Whether
raku still matches the doc's own `# OUTPUT:` is **provenance, not priority**, so it
now rides along as an annotation on an ordinary `output-mismatch` finding
("mutsu matches the doc's own `# OUTPUT:` here; raku does not").

**`nondet` in a summary is the noise floor, not a finding.** The harness runs the
oracle twice and drops any block whose *raku* output is not reproducible — unordered
container iteration (`Set`/`Bag`/`Mix`/`*Hash`/`Map`/`Hash.kv`/enum `.keys`), object
addresses and `WHICH` ids, thread ids. Those blocks used to be compared, diverge on
the unreproducible token alone, and land in the low-priority bucket on every run
forever; nine real mutsu bugs hid there, #7587 among them. A rising `nondet` count
means the corpus has more such examples, not that mutsu got worse.

## Corpus snapshot

- **Latest numbers:** 2026-12-31, debug `mutsu` 2.1.0 (main of 2026-12-30), `raku` v2026.11:
  462 files, match = 2514, mismatch = 54, crash = 3, error parity = 56 (13 of them
  `mutsu-accepts`). Every finding was read: the real bugs are
  [#25707](https://github.com/tokuhirom/mutsu/issues/25707); the rest is hash order, the
  `Perl6::` prefix of metaclasses, version and thread numbers, or a bug or an internal of
  Rakudo. The committed reports and the lists below are still those of 2026-09-27.
- **Date:** 2026-09-27 (full re-sweep) · release `mutsu` at `8458a31f` ·
  `raku` v2026.07
- **443 files scanned · 130 have signal**
- stdout parity: **match = 2430 · mismatch = 120 · crash = 16**
- error parity: **same failure = 120 · different failure = 175 · mutsu-accepts = 46**
- silent parity: **both quiet = 1031 · mutsu fails = 29 · mutsu chatters = 2**
- dropped: oracle-nondet 62 · marker 837 · nondet heuristic 383 · no oracle 2537

### The corpus is half again as large as it looked

The harness only ever compared blocks where **raku exits 0 with output**. On the
2026-09-09 morning sweep that was 2559 of 7768 blocks; the other 3916 were
counted as "no oracle", as if they were unrunnable fragments. Most were not:
they were examples that **deliberately fail**, which is the whole point of the
`Type/X*.rakudoc` corpus, or that succeed silently.

Comparing those too (see [qa-doc-diff-harness.md](qa-doc-diff-harness.md) for the
three oracle modes) took the compared population from **2559 to 3971 blocks** and
produced **294 findings that no previous sweep could see**, 70 of them
`mutsu-accepts` — mutsu running to a clean exit a program raku refuses.

| bucket | compared | findings |
|---|---:|---:|
| stdout parity (pre-existing) | 2570 | 154 |
| **error parity** (new) | 339 | **241** |
| **silent parity** (new) | 1062 | **53** |

`mism` and `crash` keep their old meaning, so they stay comparable with earlier
sweeps: 129 → 132 and 21 → 22, the small rise coming from `# ERROR`-marked blocks
that the nondeterminism heuristic used to drop before the oracle ever ran.

### Reading the two new buckets

- **`mutsu-accepts` (70) is the highest-signal thing in this document.** raku
  refuses the program; mutsu runs it and exits 0. That is a semantic divergence,
  and it is invisible to any stdout comparison.
- **`error-mismatch` (171) is mostly wording**, and largely one root cause:
  [#7750](https://github.com/tokuhirom/mutsu/issues/7750), the compile-time
  "will never work with declared signature" wrapper on runtime binding failures.
  Do not file these one by one — fix the wrapper and re-sweep.
- **`silent-crash` (50) is mixed.** 15 are the type synopsis line at the top of a
  `Type/*.rakudoc` page (`role Baggy does QuantHash { }`), one root cause, now
  [#7780](https://github.com/tokuhirom/mutsu/issues/7780); 5 are mutsu parse
  errors on doc fragments raku happens to accept; the remaining 30 are ordinary
  findings.

### Comparability across sweeps

| sweep | match | mismatch | crash | drift | error-parity | nondet dropped |
|---|---:|---:|---:|---:|---:|---:|
| 2026-09-06 | 2376 | 74 | 34 | 119 | — | — |
| 2026-09-07b | 2402 | 59 | 28 | 114 | — | — |
| 2026-09-09 | 2409 | 129 | 21 | *(retired)* | — | 59 |
| 2026-09-09b | 2416 | 132 | 22 | *(retired)* | 294 | 60 |
| 2026-09-27 | 2430 | 120 | 16 | *(retired)* | 252 | 62 |
| **2026-12-31** | **2514** | **54** | **3** | *(retired)* | **56** | **57** |

Two bucket changes have moved these numbers for reasons that are not mutsu
regressions, and both are one-time: #7590 retired `raku-drift-from-doc` (its
findings moved into `mismatch`, which is why 59 → 129), and error/silent parity
added a population that was never compared at all. Compare `match` and `crash`
across the whole table; compare `mismatch` only from 2026-09-09 on.

**Read a report, not this table, to pick work.** The survey at the bottom ranks
files by `mism + crash + err`; the per-file minimal repros are committed under
[doc-diff-sweep/reports/](doc-diff-sweep/reports/) (only signal files are kept,
captured output capped at 40 lines per section by the harness).

**Always re-verify a finding directly before treating it as a real bug** — and
always re-sweep on current `main`, since a report goes stale as soon as a fix
lands.

## Triaged

### Resolved (will drop from the next sweep)
- `Language/operators.rakudoc:1795` — the baggy operators combined Mix weights as raw
  `f64`, so a `Rat` weight came back as `4.140000000000001`. Weights now combine under
  the numeric tower in one canonical place, which also fixed `(.)`, `Mix.total`, and the
  saturating weight renderer —
  [news](../news/2026-09/mix-weight-arithmetic-under-the-numeric-tower.md).
- `Cool.rakudoc:1416` — `"foo".Rat` returned a silent `Rat` `0` instead of the lazy
  `X::Str::Numeric` `Failure` every sibling coercion already produced; the guard was
  simply missing from the `"Rat"` arm —
  [news](../news/2026-08/str-rat-coercion-should-fail.md).
- `X/Str/Match/x.rakudoc:15` — `.match(…, :x(BAD))` accepted a plain `Str` and then
  silently ignored the adverb; the accept-list is `Numeric`/`Range`/`*` (so `<2>` is
  in and `"2"` is out), `.match` returns the `Failure` while `.subst` throws, and the
  message always names `Str.match` —
  [news](../news/2026-08/str-match-x-adverb-type-not-validated.md).
- `independent-routines.rakudoc:687,692` — `.printf` had no method form, and the
  Junction handling was dispatch-shaped rather than directive-shaped: only `printf`
  has a `Junction:D` argument candidate, while the `Str(Cool) $format` parameter
  autothreads in both `printf` and `sprintf` —
  [news](../news/2026-08/printf-method-form-and-junction-autothread-missing.md).
- `Str.rakudoc:647` — `.comb(:match)` (named-arg-only) already dispatches: closed by
  the implicit-`*%_` retry, with the ticket's expected output corrected (raku returns
  plain `Str`s, not `Match`es, when no matcher is given) —
  [news](../news/2026-08/str-comb-named-arg-only-dispatch-missing.md).
- `objects.rakudoc:1067` — a `class Foo is Str {}` instance lost the parent's string
  payload; `Mu.new`'s `:value` named argument now lands in a reserved
  `__mutsu_str_value` attribute, the string twin of the existing
  `__mutsu_array_storage`/`__mutsu_int_value` payloads —
  [news](../news/2026-08/str-subclass-loses-native-stringify.md).
  **Over-claimed: the 2026-09-09 sweep still reports this line.** The fix landed
  on the `Mu.new` path only, and the doc's example reaches the payload through
  `self.bless(value => $str)` — `~S.new(value => "abc")` is `abc` in mutsu,
  `~S.bless(value => "abc")` is `S()`. Now filed as
  [#7759](https://github.com/tokuhirom/mutsu/issues/7759).
- `nativecall.rakudoc:598` — `Pointer[T].deref` was missing on a `--> Pointer[T]`
  native return (and SEGFAULTed for `Pointer[Str]` even where it existed);
  `.deref` is now `nativecast(.of, self)` as in Rakudo. See
  [news](../news/2026-08/nativecall-pointer-deref-method-missing.md).
- `nativetypes.rakudoc:172` — `Pointer[T].raku` rendered a bare type parameter and
  a named-arg constructor; `.raku`/`.gist`/`.^name` now all derive from one
  fully-qualified, parameterised name. See
  [news](../news/2026-08/nativecall-pointer-raku-format-mismatch.md).
- `$.name()` self-accessor interpolation left `()` literal — **#4979**.
- Harness scratch-file race producing phantom findings — **#4982** (this is why the
  survey below supersedes every earlier scan).
- `regexes.rakudoc` [20] — positional captures (`$0`/`$1`/`$/[0]`) empty in `$/`
  after `s///` — **#4992**.
- `regexes.rakudoc` [13] — `<?@var>` / `<!@var>` array-variable lookahead assertions
  never matched — **#4994**.
- `regexes.rakudoc` [28] — `m:pos(N)` / `m:continue(N)` discarded the `(N)` argument
  and matched from the start — **#4996**.
- `typesystem.rakudoc` [1] — a quoted MOP pseudo-method call (`$obj."WHAT"()`) invoked
  the reflection macro instead of a user-defined `method WHAT`. `dispatch_method_by_name_1`
  intercepted `WHAT`/`HOW`/`WHO`/`WHY` before user-method resolution; now the quoted-call
  flag (`skip_pseudo_method_native`) makes those arms fall through to the user method.
- `typesystem.rakudoc` [10] — an anonymous enum value's `.^name` returned the internal
  marker `__ANON_ENUM__` instead of raku's empty string.
- `Str.rakudoc` [match] — `.match(/../, :1st/:2nd/:Nth)` ignored the ordinal adverb
  shortcuts (they parse as `st => 1`, `nd => 2`, `rd => 3`, `th => N`) and always
  returned the first match — **#5057**.
- `Str.rakudoc` [match] — `.match([1,2,3])` / `.match(123)` returned `Nil`; a defined
  non-Regex/non-Str matcher is now coerced to its string form and matched literally
  (`"1 2 3".match([1,2,3])` → `｢1 2 3｣`) — **#5060**.
- `Str.rakudoc` [parse-base] — `Rat.Str` printed the full exact terminating expansion
  (`'FF.DD'.parse-base(16)` → `255.86328125`); it now rounds to Rakudo's digit budget
  (`255.863281`) — **#5063**. Big Rats/FatRats are left on the old exact-expansion path
  pending a `BigFatRat` variant (see "FatRat-vs-Rat repr tag" under Deferred).
- `hashmap.rakudoc` [2] — the postcircumfix guillemet/double-angle subscript
  (`%h«oranges "$fruit"»`, `%h<<oranges "$fruit">>`) did not interpolate: it kept
  `"$fruit"` (quotes and all) as a literal key. The subscript path used a naive
  whitespace splitter (`angle_words_index_expr`, bare-`$name`-only) instead of the
  qqww word-splitter that a standalone `«...»` term uses; it now shares
  `split_quotish_words` via `angle_words_subscript_index_expr`, so quoted words and
  full sigil interpolation work and the single-word-scalar / multi-word-slice
  distinction is preserved. Pin: `t/angle-subscript-interpolation.t`.
- `perl-var.rakudoc` [2] (partial) — a CATCH that *handled* an exception (matching
  `when`/`default`, or `.resume`) wrongly left the handled exception in `$!` outside
  the `try`. Per Raku, `$!` is only updated when the exception propagates out
  unhandled; a handled `try` keeps `$!`'s pre-`try` value. Fixed in the try/catch VM
  op (restore the prior `$!` on the handled paths). Pin:
  `t/dollar-bang-handled-exception.t`. NB: the doc line still shows a residual
  `$!.^name` mismatch (`Any` vs `Nil`) because the *cleared* `$!` is `Value::NIL`,
  which reports `Any` — that is the deferred Nil-vs-Any identity knot below, not this
  fix.
- `Type/QuantHash.rakudoc` [1]/[2]/[3] — `.Setty`/`.Baggy`/`.Mixy` on a
  `Set`/`Bag`/`Mix` (or `*Hash`) returned the bare mapped type object (`(Set)`,
  `(Bag)`, `(Mix)`) instead of coercing the receiver. `dispatch_setty_baggy_mixy`
  now delegates to the existing `.Set`/`.Bag`/`.Mix` (and `*Hash`) coercion
  helpers, preserving hashiness via the container's mutable flag. Also fixed
  `Mix.Set`/`Mix.Setty` dropping non-positive weights (`to_set` `Mix` arm kept
  every key) — **#5228**. Pin: `t/setty-baggy-mixy-coerce.t`.
- `hashmap.rakudoc` [1] — a Junction used as a hash-initializer key
  (`%( "a"|"b" => 1 )`) was stored under its stringification (`any(a, b)`) as a
  single literal key instead of threading. Per Rakudo a Junction key stores the
  value under each of its members (`%h<a> == %h<b> == 1`). Added `hash_pair_keys`
  (expands a Junction key to its members, else the key itself) and routed every
  hash-initializer `ValuePair` arm through it (`build_hash_from_items`,
  `coerce_to_hash`, `MakeHashFromPairs`), covering `%( )`, plain list assignment,
  and single-pair assignment. Pin: `t/hash-junction-key.t`.
- `SetHash.rakudoc` [1]/[2] — a QuantHash (SetHash/BagHash/MixHash) **slice**
  assignment (`$sh<a b> = False, True`) wrongly replaced the container with a
  fresh plain Hash of the raw rvalues, dropping every untouched member and the
  membership/count/weight semantics (mutsu gave `(apple kiwi)` for
  `<peach apple orange>.SetHash; $_<apple kiwi> = False, True` instead of
  `(kiwi orange peach)`). The named-slice-assign path only handled Array/Hash
  containers; added a mutable-Set/Bag/Mix arm that mirrors the single-key store
  (per-key membership/count/weight, Nil-pads a short rvalue rather than cycling,
  early-returns the per-key result list — Set → Bool, Bag → count, Mix → weight)
  and throws RO for an immutable Set/Bag/Mix. This also fixed the doc's
  `$fruits<apple banana kiwi>»++` hyper-increment over a SetHash slice. Pin:
  `t/quanthash-slice-assign.t`.
- `operators.rakudoc` [25]/[26] — the left-exclusive sequence operators
  (`^...` / `^...^`) failed to parse as an unparenthesized listop argument
  (`say 1 ^... 4`). `build_sequence_from_seeds` recognized `...`/`...^`/`…`/`…^`
  but not the `^`-prefixed forms; added them (strip the `^`, build the plain
  sequence, wrap in `.skip(1)`) — **#5116**. Pin: `t/seq-left-exclusive-listop.t`.
- `operators.rakudoc` [22]/[23] — a `Bool` was ordered by string, not numeric,
  value, so `0 cmp False`/`0 <=> False` were Less/More instead of Same and
  `min False, 0` dropped the first-on-tie rule. Normalize a Bool operand to its
  Int (False→0, True→1) in both `compare_values` and `spaceship_ordering`, fixing
  `cmp`/`<=>`/`before`/`after`/`min`/`max`/`sort` — **#5119**. Pin:
  `t/bool-numeric-compare.t`.
- `operators.rakudoc` [1] — `++$a.=abs` (`++($a.=abs)`) died with "prefix:<++>
  requires mutable arguments"; the prefix `++`/`--` compiler did not recognize an
  `AssignExpr` (the `.=` mutator shape) as an lvalue. Added an `AssignExpr` branch
  — **#5120**. Pin: `t/prefix-incr-dot-assign.t`.
- `operators.rakudoc` [17] — a qualified method call on a *type object*
  (`Foo.Bar::baz`) died X::Method::InvalidQualifier because `value_type_name`
  reports a type object's meta-type ("Package") and the non-instance path
  dispatched unqualified. Added a `Package` branch to
  `dispatch_qualified_non_instance_method` mirroring the instance path
  (`class_mro` + `resolve_method_with_owner`) — **#5124**. Pin:
  `t/qualified-parent-method-on-type-object.t`.
- `operators.rakudoc` [20]/[21] (partial) — `≅`/`=~=` short-circuited to True on
  any `a == b` (so `1 ≅ 1` stayed True at `$*TOLERANCE = 0`) and used `<=`. Now
  the short-circuit is infinities-only, the relative test is strict `<`, and pure
  reals skip the imaginary-part test. Also exempted built-in dynamics from
  X::Dynamic::Postdeclaration (`say $*OUT; { my $*OUT }`) via
  `is_builtin_dynamic_var` — **#5128**. Pin: `t/approx-equal-tolerance.t`.
  **Still open:** a bare `say $*TOLERANCE` reads undefined (not 1e-15); seeding it
  is blocked by the block-scope-dynamic desync below.
- `Mix.rakudoc` [1]/[2], `Baggy.rakudoc` [1] — Mix **construction** folded
  repeated-key weights with lossy f64 addition, so
  `(sugar => 0.1, sugar => 0.02).Mix<sugar>` was `0.12000000000000001` instead of
  `0.12` (and `Mix.new-from-pairs` the same). `MixData.weights` is still a
  `HashMap<String,f64>` store, but the two coercion ctors (`to_mix` in
  `quanthash_coerce.rs`, `dispatch_new_from_pairs`) now accumulate weights as
  exact `Value`s (`arith_add` keeps `Rat + Rat` exact via `mix_pair_weight_value`
  + `mix_accum`) and lower to the stored f64 only at the boundary, so the nearest
  double to `0.12` (which formats as `0.12`) is stored. Pin:
  `t/mix-weight-exact-accumulation.t`. **Still deferred:** Mix *arithmetic*
  operators (`$a (+) $b`) still add the already-f64 stored weights, so
  `(a=>0.1).Mix (+) (a=>0.02).Mix` remains `0.12000000000000001` — that needs the
  full exact-weight storage rework (the "FatRat-vs-Rat repr tag" class below), not
  a construction fix.

### Ticketed (open)

Confirmed-real findings with a filed issue, not yet fixed. When the issue is
resolved, write it up in `news/` (per `docs/issue-workflow.md`) and delete the
row here.

> Every issue filed from the 2026-09-09 and 2026-09-09b sweeps (#7746–#7759,
> #7770–#7780) is **closed** as of 2026-09-27. Where the 2026-09-27 sweep still
> reports one of their doc lines, the remainder was a different or incomplete
> defect and was filed again below, cross-linked to the old issue (e.g. #9767 for
> #7771, #9776 for #7772, #9798 for #7777, #9864 for #7748). The 2026-09-09
> "triaged real, not yet filed" clusters are all filed below too.

#### Filed from the 2026-09-27 sweep

All ~390 findings of the sweep were re-run against `raku` v2026.07 and a
release `mutsu` at `8458a31f`, reduced to minimal repros, and clustered by root
cause: 117 issues, #9766–#9882, plus #9885–#9887 filed afterwards from
the first "not filed" list. Paths are under `raku-doc/doc/`.

| file:line | one-line summary | issue |
|---|---|---|
| Type/independent-routines:263, Language/rb-nutshell:372, Type/Proc:50,193, Language/contexts:45, Language/perl-func:2310 | last mainline statement / sub-call result never sunk | [#9766](https://github.com/tokuhirom/mutsu/issues/9766) |
| Language/control:178, Type/Promise:81 | unhandled exception in `start` does not terminate the process | [#9767](https://github.com/tokuhirom/mutsu/issues/9767) |
| Type/Metamodel/EnumHOW:39 | undeclared bareword term evaluates to a `Str` | [#9768](https://github.com/tokuhirom/mutsu/issues/9768) |
| Type/Iterator:88 | `=:=` ignores Scalar containers | [#9769](https://github.com/tokuhirom/mutsu/issues/9769) |
| Type/independent-routines:238 | variable visible in its own initializer | [#9770](https://github.com/tokuhirom/mutsu/issues/9770) |
| Type/Variable:76 | undeclared dynamic variable reads as `Nil`, not a Failure | [#9771](https://github.com/tokuhirom/mutsu/issues/9771) |
| Language/signatures:299, Language/perl-nutshell:1011,1027 | Cool/Str methods on a type object stringify it as `(Str)` | [#9772](https://github.com/tokuhirom/mutsu/issues/9772) |
| Language/perl-nutshell:137,515, Language/subscripts:194 | positional subscript with a type-object / Callable / Failure index returns Nil | [#9773](https://github.com/tokuhirom/mutsu/issues/9773) |
| Language/perl-func:507 | `my %h = Any` builds `{(Any) => (Any)}` | [#9774](https://github.com/tokuhirom/mutsu/issues/9774) |
| Language/perl-nutshell:86,97,200,816,1260,1268,1771, Language/structures:233, Type/atomicint:158,193 | `no strict` / undeclared package variables are `Nil`, not `Any` | [#9775](https://github.com/tokuhirom/mutsu/issues/9775) |
| Language/perl-nutshell:86 | `.name` / `.package` answer on every object | [#9776](https://github.com/tokuhirom/mutsu/issues/9776) |
| Language/perl-nutshell:1483,1488, Language/quoting:317, Type/Junction:164 | `Exception.die` / handled `Failure.die` missing; `die $failure` prints `Failure()` | [#9777](https://github.com/tokuhirom/mutsu/issues/9777) |
| Language/variables:1938 | `$*RAT-OVERFLOW` not defined | [#9778](https://github.com/tokuhirom/mutsu/issues/9778) |
| Type/Nil:72, Language/variables:1172, Language/faq:492 | `Nil` into `Int:D` throws the wrong exception; `use variables :D` not enforced | [#9779](https://github.com/tokuhirom/mutsu/issues/9779) |
| Language/perl-nutshell:1570, Type/Test:777 | stub listops `...`/`???` parse wrong (`... if $x`, `??? $x or …`) | [#9780](https://github.com/tokuhirom/mutsu/issues/9780) |
| Language/control:48 | `{ … } or die` fails to parse | [#9781](https://github.com/tokuhirom/mutsu/issues/9781) |
| Type/List:43 | anonymous `$` in a list literal is not a container | [#9782](https://github.com/tokuhirom/mutsu/issues/9782) |
| Type/List:417 | `(1..∞).List` returns the Range | [#9783](https://github.com/tokuhirom/mutsu/issues/9783) |
| Type/List:874 | `sort` with no arguments does not die | [#9784](https://github.com/tokuhirom/mutsu/issues/9784) |
| Type/Junction:205 | lazily-read `gather` with `».take` yields only the first value | [#9785](https://github.com/tokuhirom/mutsu/issues/9785) |
| Type/Junction:64 | `%h{junction}:exists` always False | [#9786](https://github.com/tokuhirom/mutsu/issues/9786) |
| Language/objects:1457, Language/perl-func:2281 | `but role` on a List becomes `Array+{R}` and stops flattening | [#9787](https://github.com/tokuhirom/mutsu/issues/9787) |
| Language/quoting:546 | placeholder sub accepts unexpected named args | [#9788](https://github.com/tokuhirom/mutsu/issues/9788) |
| Type/Sequence:69 | `.lazy` Seq can be iterated twice | [#9789](https://github.com/tokuhirom/mutsu/issues/9789) |
| Type/Whatever:90 | `Any ... *` produces values | [#9790](https://github.com/tokuhirom/mutsu/issues/9790) |
| Type/Whatever:78, Language/haskell-to-p6:455,464 | numeric ops on `Whatever`/`Block` throw X::AdHoc or return a number | [#9791](https://github.com/tokuhirom/mutsu/issues/9791) |
| Language/regexes:3212 | regex `a:?` quantifier modifier rejected | [#9792](https://github.com/tokuhirom/mutsu/issues/9792) |
| Language/regexes:2014 | regex parameter type constraints unchecked | [#9793](https://github.com/tokuhirom/mutsu/issues/9793) |
| Type/Method:30 | `my method m(Int:D: $b)` miscounts positionals | [#9794](https://github.com/tokuhirom/mutsu/issues/9794) |
| Type/Grammar:64, Language/grammars:167,323,364, Language/grammar_tutorial:54,181,413, Type/CompUnit/Repository/FileSystem:94, Language/packages:64, Type/Rational:16 | internal "Unknown method value dispatch" message leaks | [#9795](https://github.com/tokuhirom/mutsu/issues/9795) |
| Language/create-cli:122,172,201,273,355,481,611, Language/variables:1832 | generated `USAGE` differs from Rakudo's format | [#9796](https://github.com/tokuhirom/mutsu/issues/9796) |
| Type/Metamodel/Primitives:18,31 | `install_method_cache` / `set_parameterizer` missing | [#9797](https://github.com/tokuhirom/mutsu/issues/9797) |
| Type/Seq:208,217,224,230,235 | `Seq.skip` multi-arg order disagrees with Rakudo | [#9798](https://github.com/tokuhirom/mutsu/issues/9798) |
| Type/Cool:737 | stale `uniprop("Grapheme_Cluster_Break")` | [#9799](https://github.com/tokuhirom/mutsu/issues/9799) |
| Type/Cool:422,433,535 | `log10`/`atanh`/`tanh` last-ulp differences | [#9800](https://github.com/tokuhirom/mutsu/issues/9800) |
| Language/grammars:289 | non-capturing `<.rule>` action runs out of order | [#9801](https://github.com/tokuhirom/mutsu/issues/9801) |
| Language/grammars:289 | a `Match` used as a positional index returns Nil | [#9802](https://github.com/tokuhirom/mutsu/issues/9802) |
| Language/grammars:387 | grammar attributes set during the parse lost on the Match (deep) | [#9803](https://github.com/tokuhirom/mutsu/issues/9803) |
| Language/grammars:387 | interpolation drops `"$m.<x>"` / `"@a.[1]"` postfixes | [#9804](https://github.com/tokuhirom/mutsu/issues/9804) |
| Language/py-nutshell:541 | sigilless `\i` in a `for` sub-signature is the imaginary unit | [#9805](https://github.com/tokuhirom/mutsu/issues/9805) |
| Language/objects:1397 | `::?CLASS:U:` invocant rejects a parameterized role's type object | [#9806](https://github.com/tokuhirom/mutsu/issues/9806) |
| Language/objects:580, Type/Attribute:186 | attribute container itemization (`self.x` vs `$!x`) | [#9807](https://github.com/tokuhirom/mutsu/issues/9807) |
| Type/Iterator:277 | bound user `Iterable` not iterated by list assignment | [#9808](https://github.com/tokuhirom/mutsu/issues/9808) |
| Language/signatures:299 | `min(2, Int)` returns `(Int)` | [#9810](https://github.com/tokuhirom/mutsu/issues/9810) |
| Language/subscripts:697 | `@a[i]:v = x` leaks `__mutsu_subscript_adverb` | [#9811](https://github.com/tokuhirom/mutsu/issues/9811) |
| Type/Any:1307,311 | `.tree(1)` / `».List.flat` add one item level | [#9812](https://github.com/tokuhirom/mutsu/issues/9812) |
| Type/Any:1549 | `.snitch(&dd)` rejects a Callable | [#9813](https://github.com/tokuhirom/mutsu/issues/9813) |
| Type/X/Numeric/Real:15 | `(1+2i).Int` truncates | [#9814](https://github.com/tokuhirom/mutsu/issues/9814) |
| Language/exceptions:464 | `X::AdHoc` subclass loses `payload` | [#9815](https://github.com/tokuhirom/mutsu/issues/9815) |
| Type/Failure:187 | exceptions carry a backtrace before being thrown | [#9816](https://github.com/tokuhirom/mutsu/issues/9816) |
| Type/Backtrace:72,96 | `next-interesting-index(:named)` / `nice(:oneline)` wrong frame | [#9817](https://github.com/tokuhirom/mutsu/issues/9817) |
| Type/Routine:58, Type/Code:195, Language/traits:135 | Routine/Code introspection gaps | [#9818](https://github.com/tokuhirom/mutsu/issues/9818) |
| Type/IntStr:7, Type/RatStr:7, Type/NumStr:7, Type/ComplexStr:7 | `Allomorph` / `IntStr` cannot be subclassed | [#9819](https://github.com/tokuhirom/mutsu/issues/9819) |
| Type/IO/Path/Parts:71 | `IO::Path::Parts` `$p[0]` empty | [#9820](https://github.com/tokuhirom/mutsu/issues/9820) |
| Type/Thread:90 | `Thread.yield` missing | [#9821](https://github.com/tokuhirom/mutsu/issues/9821) |
| Type/IO/Handle:231 | `IO::Handle.new.gist` empty path | [#9822](https://github.com/tokuhirom/mutsu/issues/9822) |
| Language/objects:302 | assigning to a missing method throws X::Multi::NoMatch | [#9823](https://github.com/tokuhirom/mutsu/issues/9823) |
| Type/Telemetry:148 | `use Telemetry` fails (deep) | [#9824](https://github.com/tokuhirom/mutsu/issues/9824) |
| Language/traps:1989 | inner `.map` in a map block is evaluated eagerly | [#9825](https://github.com/tokuhirom/mutsu/issues/9825) |
| Language/traps:1076 | `for` over a Match iterates the wrong things | [#9826](https://github.com/tokuhirom/mutsu/issues/9826) |
| Language/traps:2028,2044 | `grep(True)` throws a bare `X::Match::Bool` | [#9827](https://github.com/tokuhirom/mutsu/issues/9827) |
| Type/Test:725 | `Str.ACCEPTS` ignores a user `.Str` | [#9828](https://github.com/tokuhirom/mutsu/issues/9828) |
| Type/Test:725 | `~$*KERNEL` / `eq` give `Kernel()` | [#9829](https://github.com/tokuhirom/mutsu/issues/9829) |
| Type/Parameter:176 | `f(my $x)` into `\x` is not writable | [#9830](https://github.com/tokuhirom/mutsu/issues/9830) |
| Type/Nil:118 | `Nil` through an rw alias ignores the container default | [#9831](https://github.com/tokuhirom/mutsu/issues/9831) |
| Language/traps:63 | `%h is default(Nil)` stores `(Any)` | [#9832](https://github.com/tokuhirom/mutsu/issues/9832) |
| Language/numerics:609 | native array declared inside an expression loses its type | [#9833](https://github.com/tokuhirom/mutsu/issues/9833) |
| Language/typesystem:657 | role attribute default lost through role inheritance | [#9834](https://github.com/tokuhirom/mutsu/issues/9834) |
| Language/compilation:159 | role method params reject some core type names | [#9835](https://github.com/tokuhirom/mutsu/issues/9835) |
| Language/nativecall:1024,327 | `Pointer[T]` parameter type; `CArray.allocate` missing | [#9836](https://github.com/tokuhirom/mutsu/issues/9836) |
| Type/independent-routines:561,289 | `spurt` without content; `chmod` on a list | [#9837](https://github.com/tokuhirom/mutsu/issues/9837) |
| Type/independent-routines:312 | `».` on a lazy Seq returns `()`; `indir` makes a gather lazy | [#9838](https://github.com/tokuhirom/mutsu/issues/9838) |
| Type/IO/Spec/Unix:201, Type/IO/Spec/Win32:126,162,190,251 | `IO::Spec` `rel2abs` / Win32 split/join edge cases | [#9839](https://github.com/tokuhirom/mutsu/issues/9839) |
| Language/syntax:307 | `infix:<+>` as a term is not a listop call | [#9840](https://github.com/tokuhirom/mutsu/issues/9840) |
| Type/Test:294 | "Cannot resolve caller" message formatting | [#9841](https://github.com/tokuhirom/mutsu/issues/9841) |
| Type/Match:261, Type/Range:110,359, Type/Format:58 | missing `replace-with`, `in-range(v, what)`, lazy `Range.reverse`, `Format.directives` | [#9842](https://github.com/tokuhirom/mutsu/issues/9842) |
| Type/Metamodel/ConcreteRoleHOW:26 | `ConcreteRoleHOW` `.^compose` missing | [#9843](https://github.com/tokuhirom/mutsu/issues/9843) |
| Type/Match:150 | `make` without a Match in `$/` succeeds | [#9844](https://github.com/tokuhirom/mutsu/issues/9844) |
| Language/packages:80, Language/using-modules/code:452 | lookups in a non-existent package succeed | [#9845](https://github.com/tokuhirom/mutsu/issues/9845) |
| Type/CallFrame:76 | `callframe` in a `for` block has undefined `.code` | [#9846](https://github.com/tokuhirom/mutsu/issues/9846) |
| Language/io:217 | `dir` Seq gist not truncated at 100 | [#9847](https://github.com/tokuhirom/mutsu/issues/9847) |
| Type/IO/CatHandle:75,98 | thunked `xx` returns a List | [#9848](https://github.com/tokuhirom/mutsu/issues/9848) |
| Type/independent-routines:598, Language/traps:1543,1646 | `X::Proc::Unsuccessful` names the whole command line | [#9849](https://github.com/tokuhirom/mutsu/issues/9849) |
| Language/control:484 | `when X {…}` treated as a function call | [#9850](https://github.com/tokuhirom/mutsu/issues/9850) |
| Type/Associative:82 | `$obj{33}` with `AT-KEY` dispatched positionally | [#9851](https://github.com/tokuhirom/mutsu/issues/9851) |
| Language/list:604,583 | typed-array rebinding narrows `@a`; `eqv` ignores element type | [#9852](https://github.com/tokuhirom/mutsu/issues/9852) |
| Language/list:250, Type/PositionalBindFailover:15 | Seq bind to `my @s` accepted; infinite Seq to `@` param hangs | [#9853](https://github.com/tokuhirom/mutsu/issues/9853) |
| Language/list:382,496 | `:delete` on a List succeeds; a Pair in a slice index ignored | [#9854](https://github.com/tokuhirom/mutsu/issues/9854) |
| Language/math:185 | lazy-array slice with a nested index list returns Nil | [#9855](https://github.com/tokuhirom/mutsu/issues/9855) |
| Language/list:338 | geometric sequence overflows to Num | [#9856](https://github.com/tokuhirom/mutsu/issues/9856) |
| Language/functions:720 | `infix:<X>(…)` call form flattens itemized args | [#9857](https://github.com/tokuhirom/mutsu/issues/9857) |
| Language/list:707, Type/Positional:25 | enum-valued shape dims; `(my int @).of` | [#9858](https://github.com/tokuhirom/mutsu/issues/9858) |
| Type/Str:647,677 | `Str.comb(Regex)` ignores `<( )>` | [#9859](https://github.com/tokuhirom/mutsu/issues/9859) |
| Language/using-modules/code:408 | `::T` capture not visible in nested sub signatures | [#9860](https://github.com/tokuhirom/mutsu/issues/9860) |
| Language/using-modules/code:175 | false redeclaration for `class M::MyClass` inside `unit module M` | [#9861](https://github.com/tokuhirom/mutsu/issues/9861) |
| Type/Mu:435 | trailing `#=` after a multi-line sub dropped | [#9862](https://github.com/tokuhirom/mutsu/issues/9862) |
| Language/functions:447 | `multi f(LOG;; $x)` fails to parse | [#9863](https://github.com/tokuhirom/mutsu/issues/9863) |
| Language/containers:397 | Proxy bound to a typed scalar checked as `Proxy` | [#9864](https://github.com/tokuhirom/mutsu/issues/9864) |
| Language/containers:373 (+ Type/Associative:98, Type/Positional:59, …) | assignment type-check reports the previous line | [#9865](https://github.com/tokuhirom/mutsu/issues/9865) |
| Type/Metamodel/EnumHOW:39 | `Metamodel::EnumHOW` MOP API missing (deep) | [#9866](https://github.com/tokuhirom/mutsu/issues/9866) |
| Type/SetHash:129 | `SetHash[Pair].new(pairs)` treats Pairs as weights | [#9867](https://github.com/tokuhirom/mutsu/issues/9867) |
| Type/X/NYI:32 | `X::NYI.message` omits did-you-mean / workaround | [#9868](https://github.com/tokuhirom/mutsu/issues/9868) |
| Language/structures:458 | `.^can` returns one method, not one per MRO class | [#9869](https://github.com/tokuhirom/mutsu/issues/9869) |
| Type/IO/Path:970,1090,1101,1112,1051,113 | `IO::Path` `inode`/`dev`/`devtype`/`chown` missing | [#9870](https://github.com/tokuhirom/mutsu/issues/9870) |
| Language/rb-nutshell:1046 | `[+].^name` is "Two terms in a row" | [#9871](https://github.com/tokuhirom/mutsu/issues/9871) |
| Language/terms:343 | anonymous `constant = …` rejected | [#9872](https://github.com/tokuhirom/mutsu/issues/9872) |
| Language/using-modules/code:123 | `try require Foo` installs no stub package | [#9873](https://github.com/tokuhirom/mutsu/issues/9873) |
| Type/Attribute:418 | attribute `is DEPRECATED` not exposed | [#9874](https://github.com/tokuhirom/mutsu/issues/9874) |
| Language/rb-nutshell:324 | `&g:($)` rejects a pointy block | [#9875](https://github.com/tokuhirom/mutsu/issues/9875) |
| Type/List:29 | binding to a List element rejected at compile time | [#9876](https://github.com/tokuhirom/mutsu/issues/9876) |
| Language/signatures:362, Language/functions:1316 | binding messages leak `$__ANON_STATE__` / "got Package" | [#9877](https://github.com/tokuhirom/mutsu/issues/9877) |
| Language/io-guide ×6, Language/io, Type/IO/Handle, Type/IO/Path, … (~30 blocks) | file-open error wording | [#9878](https://github.com/tokuhirom/mutsu/issues/9878) |
| Type/Distribution/Resource:127, Language/variables:1440 | `%?RESOURCES` outside a distribution is `{}` | [#9879](https://github.com/tokuhirom/mutsu/issues/9879) |
| Type/Baggy:355 | `Baggy.hash` is a plain `Hash` | [#9880](https://github.com/tokuhirom/mutsu/issues/9880) |
| Type/independent-routines:246 | `PROCESS::<&chdir> = …` accepted | [#9881](https://github.com/tokuhirom/mutsu/issues/9881) |
| Type/Capture:70, Language/control:647,1368, … | arity message count / missing candidate list | [#9882](https://github.com/tokuhirom/mutsu/issues/9882) |
| Language/signatures:445 | `use v6.c; my Int:D $x .= new: 42` succeeds | [#9886](https://github.com/tokuhirom/mutsu/issues/9886) |
| Type/CompUnit/Repository/Installation:46 | `.uninstall(Any)` succeeds silently | [#9887](https://github.com/tokuhirom/mutsu/issues/9887) |

**Triaged, deliberately not filed (2026-09-27).**
- Rakudo 2026.07 disagrees with its own doc and mutsu follows the doc:
  `Type/Int:134,150` (`polymod`), `Type/Any:817` (argument-less `.first`),
  `Type/Any:617,628` (`minpairs`/`maxpairs` return type),
  `Type/independent-routines:473` and `Type/IO/CatHandle:162` (`readchars`
  read-ahead). Revisit only if roast pins Rakudo's behaviour.
- Upstream doc still shows a removed feature: `Language/experimental:66,78,93,104`
  and `Type/X/TypeCheck/Splice:30` (experimental `macro` / `quasi`). Rakudo 2026.09
  rejects `use experimental :macros`; not planned per
  [ADR-9885](adr/9885-experimental-macros-not-planned.md) (#9885 closed).
- Rakudo internals leaking into docs: `Type/Code:166,175,211`,
  `Type/Iterable:52`, `Type/Match:7`, `Type/Metamodel/MethodContainer:15,40`,
  `Language/classtut:805`, `Type/CallFrame:122`, `Type/ForeignCode:18`,
  `Language/perl-var:110`, `Language/traps:1260` (MoarVM's 65535-argument limit).
- `Language/perl-func:778`: mutsu implements `goto`, so `FOO: goto FOO` really
  loops; Rakudo has no `goto`.
- The remaining `error-mismatch` rows are message wording with the same failure
  kind; the systematic ones are filed (#9877, #9878, #9882), the rest are
  one-offs (`⏏` vs `<HERE>` in X::Str::Numeric, "Did you mean" lists, NativeCall
  `dlopen` text).

**Environment noise, not findings.** `Language/variables:1719,1725,1737,1745,1756`
compare `$*DISTRO` / `$*VM` / `$*RAKU.compiler.version` against the reference
build, and `Type/independent-routines:148` needs an interactive REPL. They will
diverge on every run by construction. `Language/variables:868` is a
concurrency-interleaving example whose oracle happened to reproduce twice.

**Known harness false positive (not ticketed):** any block whose expected output
embeds an unordered-container iteration order, an object address, a `WHICH` id,
or a thread id. The twice-run oracle gate drops most of these (62 on 2026-09-27);
the survivors are ones raku happened to reproduce, e.g.
`Language/structures:108` (`<a b c d>.Hash.kv`) and `Type/List:695`
(`.Capture.keys`).

### Deferred / deep (tracked elsewhere — do not re-open as a shallow slice)
These root causes account for a large share of the survey's `mism`/`crash` and are
intentionally deferred; see PLAN.md §6 and the ADRs (the old §8.5 pointer was stale):
- **Nil-vs-Any identity knot** — `Nil.rakudoc`, `Mu.rakudoc`, uninit-scalar `.raku`/gist. No clean safe subset (closed #4822 twice).
- **Lazy-list cluster — MOSTLY RESOLVED 2026-07-23** (4 PRs; memory
  `lazy-list-cluster-progress`). What landed: Iterator `push-*`/`sink-all` on
  temporary receivers + count return values (#5292, shared
  `runtime/iterator_protocol.rs`); infinite `...` sequences survive `@`-array
  assignment as reify-on-demand lazy arrays = L2b step 6, plus the `lazy`-prefix
  sequence operand and the `gather do {…}; say` terminator misparse (#5294);
  `.flat` itemization depth — Array elements stay single/itemized (#5295);
  `loop`/`while`/`until` expressions are lazy Seqs pulled on demand (#5296,
  gather-lowered like `lazy for`). **Still deferred (the real container-repr
  core, fused with GC per ADR-0001):** closure_seq (`1, {rand} ... *`) /
  scan_spec arrays stay force-capped on `@`-assign because
  `S32-array/create.t` requires `.clone` to *share* the reifier — needs the
  element-cell store (TODO in `value_lazy.rs`); `=:= IterationEnd` container
  identity; the custom `does Iterator` residue where an `is Array` subclass skips
  its user iterator (`__mutsu_array_storage` guard in
  `vm_for_loop_dispatch.rs`); big-Int→Float degradation in geometric
  sequence generation past i64 (`list.rakudoc` [1] tail).
- **`and`/`or`/`not` word-logical precedence** — `operators.rakudoc`, `control.rakudoc`, `traps.rakudoc` (looser than list-prefix; needs statement-level re-association).
- **FatRat-vs-Rat repr tag** — `Rat`/`FatRat`/`numerics` (`.^name` of a big FatRat is `Rat`).
- **`$/<key>` postcircumfix vs. lexical-name collision inside a block** — `regexes.rakudoc` [23]
  (`my regex line {...}; if "..." ~~ /<line> def/ { say $<line> }` → *No such method 'line' for Match*).
  When the hash-key of a `$/<key>` / `$<key>` access **names a lexical `my regex`/`token`/sub** and the
  access is **inside a block**, it mis-dispatches as a method call `$/.key`. Evidence it is a
  compile-context / runtime-scope bug, not a parse bug: `--dump-ast` is identical to the working
  top-level form (both `Index { index: Literal("key") }`); the same access works at top level, works for
  a builtin subrule key (`<alpha>`), and works for a `$<k>=(…)` named-capture key — only a
  block + lexical-regex-name-collision fails. Needs a focused look at how `Expr::Index` with a
  string-literal key resolves on `$/` when the key is also a lexical slot in a nested frame.
  (NB: `regexes.rakudoc` [3] `<same>` is a *separate* missing builtin subrule, not this root.)
- **WHICH-keyed QuantHash storage** — `QuantHash.rakudoc`, `Baggy`, `setbagmix` (Set/Bag key by stringification).
- **Custom `does Iterable`/`does Iterator` protocol** — `iterating.rakudoc`, `Iterator.rakudoc`.
- **CallFrame frame modeling** — `CallFrame.rakudoc`. Mostly landed: G4
  `.annotations→Map` (#5095), G2 the synthetic "setting" frame (`callframe(1)` at
  top level is now line 1 / code `Mu`), and G1/G3 the `for`-block frame (a `for`
  body is a distinct call frame, so the documented `calling-frame` walk reaches
  `(GLOBAL)`). The `for`-block level is a compile-time count (`callframe_block_depth`)
  passed as the hidden `__callframe_blocks` arg — zero runtime cost. **Remaining (1
  finding, deferred):** the statement-form `FIRST` phaser example (`$frame.code()`
  → `Code.new`) — Rakudo models a statement-form phaser as a `Code` frame and a
  block-form phaser as a `Block` frame, a distinction mutsu's AST does not preserve
  (both desugar to `Phaser { body }`), and there is no roast coverage. The
  remaining `.my<$the-answer>` example is raku-drift (`LoweredAwayLexical`). See
  [docs/callframe-introspection-plan.md](callframe-introspection-plan.md).

- **Sigilless-parameter scoping (`py-nutshell.rakudoc`)** — a sigilless binding
  shadowing the `i` term constant is fixed for `my \i` reads and single
  `-> \i { }` pointy params (#5113). **Mostly resolved** as of 2026-07-23; pin
  `t/sigilless-param-scoping.t`:
  - **Fixed** — `-> (\i, \j) { i + j }` (destructuring): `compile_closure_body`
    now allocates the `sub_signature` sigilless sub-params as sigilless locals
    and prepends a `MarkSigillessReadonly` prologue per sigilless sub-param, so a
    bare-word read resolves the binding, not the imaginary unit. Routine
    destructure (`sub f((\i,\j))`) is covered by the same
    `alloc_sub_signature_locals` sigilless registration.
  - **Fixed** — `for 1,2,3 -> \x { }; say x` (single for-param leak): this was
    NOT sigilless-specific — a sigiled `for ... -> $x` reusing an outer `my $x`
    leaked too. The single-param restore only touched env, not the compile-time
    local *slot* that the loop overwrote each iteration. The
    `for_param_restore_stack` entry now carries the colliding local slot
    (`spec.param_local`), and `RestoreForParam` writes the saved value back
    through it (both the array-source and int-range loop paths). LAST/post
    phasers still see the final value (restore stays deferred).
  - **Already worked** — `for ^5 -> \x { block-capturing x }` (nested-closure
    capture) and `py-nutshell` [5] `{ $_[0] + $_[1] }` over an `X`-crossed list
    topic both pass on current `main`; no change needed.
  - **Still deferred (1 niche case, compiler local-scope leak)** —
    `{ my \i = 5 }; say i` should revert `i` to the imaginary unit after the
    block, but a bare-block `my \i` leaks its `local_map`/`sigilless_locals`
    registration past the block, so the outer `say i` compiles to `GetLocal`
    (the now-Nil block slot) instead of `GetBareWord` (which would reach the
    imaginary-unit fallback). This is the general compiler bare-block
    local-scope leak — for a *sigiled* `{ my $x }; say $x` it surfaces only as a
    runtime "not declared" (vs raku's compile-time), and `i` is the sole name
    whose term fallback the leak observably suppresses. Fixing it means scoping
    the compiler's `local_map`/`sigilless_locals` per bare block (broad blast
    radius), so it is left for a dedicated pass.
- **List-infix (`Z`/`X`/meta/infix-func) comma precedence** — `operators.rakudoc`
  [24] (`say 100, 200 Z+ 42, 23` → raku `(142 223)`; `1, 2 Z 3, 4` → `((1 3) (2 4))`).
  `Z`/`X` are **looser than comma** in Raku, so the comma list on each side is the
  operand (`(100,200) Z+ (42,23)`). **Fixed for the statement/argument listop paths:**
  `say`/`print`/`put`/`note` and `is`/`ok`/`is-deeply` (#5268), and the no-paren
  **user-sub / imported-sub / hyphen-forward** call path (#5271) — each applies a
  per-argument `extend_listop_arg_list_infix` + whole-level
  `lift_list_infix_in_arg_list` (the paren form already lifted post-parse). **Still
  deferred (two sub-cases):**
  - **Builtin listop path** (`join`/`grep`/`map` in `identifier_call.rs` ~1490-1529):
    subtler raku semantics — `join "-", 1, 2 Z 3, 4` returns `""` in raku, not a
    clean `(1,2) Z (3,4)` cross — and a distinct code path, so it is NOT the same
    shallow lift.
  - **Comparison-operand precedence** (`1 == 1 Z 2 == 2` → raku `(True True)`, mutsu
    `False`): mutsu's list-infix operand is `range_expr`, tighter than comparison,
    inverting raku where the `Z` operand is the comparison level. A core
    precedence-layer redesign (do NOT bolt on) — see the pin memo.
- **Forward-declaration stub upgrade** — `operators.rakudoc` [6]
  (`sub a() { ... }; say a; sub a() { 42 }` → raku 42, mutsu X::Redeclaration). A
  `{ ... }` yada stub is a forward declaration a later real definition upgrades.
  Top-level is fixable (thread `existing_single_is_stub` through the
  `registration_sub.rs` guards + gate an inline stub-over-real no-op on
  `!__hoisted`), but it **regresses `stub-and-supersede.t`**: a *block-scoped*
  stub redefinition (`{ sub l {...}; throws-like 'l()', X::StubCode; sub l {42} }`)
  passes on `main` only because of `throws-like`'s EVAL context — the plain block
  form already errors on `main`. The real fix must design the hoist-pass +
  inline-pass double-registration together with block-shadow + EVAL; deferred.
- **Block-scope restore of a dynamic var with a pre-existing outer value** — a
  `{ my $*X = v; ... }` block does not fully restore `$*X` for `get_dynamic_var`
  when `$*X` had an outer (e.g. seeded) value: after the block, the plain read is
  restored but `get_dynamic_var("$*X")` still resolves the stale inner `v`. Surfaced
  by an attempt to seed `$*TOLERANCE` (reverted in #5128); it broke
  `S32-num/complex.t`'s `<=>`-with-negligible-imaginary subtest. This gap blocks a
  clean `$*TOLERANCE` default (operators.rakudoc [20] bare read). Needs the
  block-scope snapshot to cover the seeded/outer dynamic key.

### Untriaged
Everything in the survey below not listed above. The per-file minimal repros for the
2026-09-27 sweep are committed under [doc-diff-sweep/reports/](doc-diff-sweep/reports/)
(captured output truncated to 40 lines per section) — read those first; re-run
`scripts/doc-diff-sweep.sh` into `tmp/sweep/` only when you need a truncated block in
full or the tree has moved. Re-verify each block against `raku` before writing a fix.

## Survey — files with divergences (high-signal first)

`mism` = output-mismatch · `crash` = mutsu exited non-zero where raku succeeded ·
`err` = the error/silent-parity findings added on 2026-09-09b (`mutsu-accepts`,
`error-mismatch`, `mutsu-hangs`, `mutsu-error-on-silent-success`,
`mutsu-extra-output`) · `nondet` = blocks dropped because the **oracle** disagreed
with itself across two runs (the noise floor, not findings).

Ranked by `mism + crash + err`. `mism` and `crash` keep their pre-2026-09-09b
meaning so their counts stay comparable with earlier sweeps. Regenerated from
[doc-diff-sweep/summary.txt](doc-diff-sweep/summary.txt) on every sweep.

| file (under raku-doc/doc/) | mism | crash | err | nondet |
|---|---:|---:|---:|---:|
| Type/independent-routines.rakudoc | 4 | 0 | 15 | 1 |
| Language/perl-nutshell.rakudoc | 1 | 0 | 18 | 0 |
| Type/IO/Handle.rakudoc | 0 | 0 | 13 | 1 |
| Language/traps.rakudoc | 2 | 0 | 10 | 0 |
| Type/IO/Path.rakudoc | 1 | 0 | 11 | 0 |
| Language/variables.rakudoc | 4 | 0 | 5 | 0 |
| Language/list.rakudoc | 3 | 0 | 6 | 0 |
| Language/signatures.rakudoc | 2 | 0 | 7 | 1 |
| Language/nativecall.rakudoc | 0 | 0 | 8 | 1 |
| Language/subscripts.rakudoc | 2 | 0 | 5 | 0 |
| Type/Seq.rakudoc | 1 | 0 | 6 | 0 |
| Language/io.rakudoc | 1 | 0 | 6 | 0 |
| Language/rb-nutshell.rakudoc | 0 | 0 | 7 | 1 |
| Language/create-cli.rakudoc | 0 | 0 | 7 | 0 |
| Type/Any.rakudoc | 4 | 1 | 1 | 4 |
| Language/numerics.rakudoc | 3 | 0 | 3 | 0 |
| Language/control.rakudoc | 2 | 1 | 3 | 0 |
| Language/structures.rakudoc | 1 | 1 | 4 | 3 |
| Language/io-guide.rakudoc | 0 | 0 | 6 | 0 |
| Language/haskell-to-p6.rakudoc | 0 | 0 | 6 | 0 |
| Type/Cool.rakudoc | 4 | 0 | 1 | 0 |
| Language/grammars.rakudoc | 1 | 1 | 3 | 0 |
| Type/Test.rakudoc | 0 | 0 | 5 | 2 |
| Type/Map.rakudoc | 4 | 0 | 0 | 3 |
| Type/Iterator.rakudoc | 4 | 0 | 0 | 0 |
| Type/IO/Spec/Win32.rakudoc | 4 | 0 | 0 | 0 |
| Type/IO/CatHandle.rakudoc | 4 | 0 | 0 | 0 |
| Type/Enumeration.rakudoc | 3 | 0 | 1 | 0 |
| Type/Code.rakudoc | 2 | 1 | 1 | 2 |
| Language/objects.rakudoc | 2 | 1 | 1 | 0 |
| Language/perl-var.rakudoc | 2 | 0 | 2 | 0 |
| Language/perl-func.rakudoc | 2 | 0 | 2 | 0 |
| Type/List.rakudoc | 1 | 0 | 3 | 1 |
| Language/experimental.rakudoc | 0 | 3 | 1 | 0 |
| Language/using-modules/code.rakudoc | 0 | 0 | 4 | 2 |
| Type/atomicint.rakudoc | 0 | 0 | 4 | 0 |
| Type/Junction.rakudoc | 3 | 0 | 0 | 0 |
| Language/typesystem.rakudoc | 2 | 0 | 1 | 3 |
| Language/concurrency.rakudoc | 2 | 0 | 1 | 1 |
| Type/CompUnit/Repository/Installation.rakudoc | 1 | 0 | 2 | 0 |
| Language/regexes.rakudoc | 1 | 0 | 2 | 0 |
| Language/functions.rakudoc | 1 | 0 | 2 | 0 |
| Type/Associative.rakudoc | 0 | 1 | 2 | 0 |
| Type/Match.rakudoc | 0 | 0 | 3 | 0 |
| Language/grammar_tutorial.rakudoc | 0 | 0 | 3 | 0 |
| Type/Baggy.rakudoc | 2 | 0 | 0 | 2 |
| Type/Metamodel/MethodContainer.rakudoc | 2 | 0 | 0 | 1 |
| Type/Hash.rakudoc | 2 | 0 | 0 | 1 |
| Type/Backtrace.rakudoc | 2 | 0 | 0 | 1 |
| Type/Nil.rakudoc | 2 | 0 | 0 | 0 |
| Type/Int.rakudoc | 2 | 0 | 0 | 0 |
| Type/Compiler.rakudoc | 2 | 0 | 0 | 0 |
| Type/CallFrame.rakudoc | 2 | 0 | 0 | 0 |
| Type/Attribute.rakudoc | 2 | 0 | 0 | 0 |
| Language/py-nutshell.rakudoc | 1 | 0 | 1 | 1 |
| Language/contexts.rakudoc | 1 | 0 | 1 | 1 |
| Language/containers.rakudoc | 1 | 0 | 1 | 1 |
| Type/Whatever.rakudoc | 1 | 0 | 1 | 0 |
| Type/Thread.rakudoc | 1 | 0 | 1 | 0 |
| Type/Str.rakudoc | 1 | 0 | 1 | 0 |
| Type/Promise.rakudoc | 1 | 0 | 1 | 0 |
| Type/Positional.rakudoc | 1 | 0 | 1 | 0 |
| Type/Metamodel/Primitives.rakudoc | 1 | 0 | 1 | 0 |
| Language/classtut.rakudoc | 1 | 0 | 1 | 0 |
| Language/syntax.rakudoc | 0 | 0 | 2 | 1 |
| Type/Range.rakudoc | 0 | 0 | 2 | 0 |
| Type/Proc.rakudoc | 0 | 0 | 2 | 0 |
| Type/Grammar.rakudoc | 0 | 0 | 2 | 0 |
| Type/ComplexStr.rakudoc | 0 | 0 | 2 | 0 |
| Language/quoting.rakudoc | 0 | 0 | 2 | 0 |
| Language/perl-op.rakudoc | 0 | 0 | 2 | 0 |
| Language/packages.rakudoc | 0 | 0 | 2 | 0 |
| Language/faq.rakudoc | 0 | 0 | 2 | 0 |
| Type/Mu.rakudoc | 1 | 0 | 0 | 2 |
| Type/Mix.rakudoc | 1 | 0 | 0 | 1 |
| Type/IO/Spec/Unix.rakudoc | 1 | 0 | 0 | 1 |
| Type/X/Str/Numeric.rakudoc | 1 | 0 | 0 | 0 |
| Type/X/Proc/Async/OpenForWriting.rakudoc | 1 | 0 | 0 | 0 |
| Type/X/Proc/Async/AlreadyStarted.rakudoc | 1 | 0 | 0 | 0 |
| Type/X/Numeric/Real.rakudoc | 1 | 0 | 0 | 0 |
| Type/X/Assignment/RO.rakudoc | 1 | 0 | 0 | 0 |
| Type/Sequence.rakudoc | 1 | 0 | 0 | 0 |
| Type/Routine.rakudoc | 1 | 0 | 0 | 0 |
| Type/Parameter.rakudoc | 1 | 0 | 0 | 0 |
| Type/Pair.rakudoc | 1 | 0 | 0 | 0 |
| Type/Iterable.rakudoc | 1 | 0 | 0 | 0 |
| Type/IO/Path/Parts.rakudoc | 1 | 0 | 0 | 0 |
| Type/ForeignCode.rakudoc | 1 | 0 | 0 | 0 |
| Type/Failure.rakudoc | 1 | 0 | 0 | 0 |
| Type/Exception.rakudoc | 1 | 0 | 0 | 0 |
| Language/math.rakudoc | 1 | 0 | 0 | 0 |
| Type/X/TypeCheck/Splice.rakudoc | 0 | 1 | 0 | 0 |
| Type/PositionalBindFailover.rakudoc | 0 | 1 | 0 | 0 |
| Type/Method.rakudoc | 0 | 1 | 0 | 0 |
| Type/Metamodel/ConcreteRoleHOW.rakudoc | 0 | 1 | 0 | 0 |
| Type/Format.rakudoc | 0 | 1 | 0 | 0 |
| Language/traits.rakudoc | 0 | 1 | 0 | 0 |
| Type/SetHash.rakudoc | 0 | 0 | 1 | 2 |
| Type/Set.rakudoc | 0 | 0 | 1 | 2 |
| Type/Bag.rakudoc | 0 | 0 | 1 | 1 |
| Language/nativetypes.rakudoc | 0 | 0 | 1 | 1 |
| Language/hashmap.rakudoc | 0 | 0 | 1 | 1 |
| Type/X/Scheduler/CueInNaNSeconds.rakudoc | 0 | 0 | 1 | 0 |
| Type/X/NYI.rakudoc | 0 | 0 | 1 | 0 |
| Type/Variable.rakudoc | 0 | 0 | 1 | 0 |
| Type/Telemetry.rakudoc | 0 | 0 | 1 | 0 |
| Type/Rational.rakudoc | 0 | 0 | 1 | 0 |
| Type/RatStr.rakudoc | 0 | 0 | 1 | 0 |
| Type/RakuAST/Doc/Markup.rakudoc | 0 | 0 | 1 | 0 |
| Type/Proc/Async.rakudoc | 0 | 0 | 1 | 0 |
| Type/NumStr.rakudoc | 0 | 0 | 1 | 0 |
| Type/Metamodel/PackageHOW.rakudoc | 0 | 0 | 1 | 0 |
| Type/Metamodel/EnumHOW.rakudoc | 0 | 0 | 1 | 0 |
| Type/Metamodel/AttributeContainer.rakudoc | 0 | 0 | 1 | 0 |
| Type/IntStr.rakudoc | 0 | 0 | 1 | 0 |
| Type/IO/Socket/INET.rakudoc | 0 | 0 | 1 | 0 |
| Type/IO/Notification.rakudoc | 0 | 0 | 1 | 0 |
| Type/Distribution/Resource.rakudoc | 0 | 0 | 1 | 0 |
| Type/CompUnit/Repository/FileSystem.rakudoc | 0 | 0 | 1 | 0 |
| Type/Capture.rakudoc | 0 | 0 | 1 | 0 |
| Type/Cancellation.rakudoc | 0 | 0 | 1 | 0 |
| Type/Bool.rakudoc | 0 | 0 | 1 | 0 |
| Language/terms.rakudoc | 0 | 0 | 1 | 0 |
| Language/phasers.rakudoc | 0 | 0 | 1 | 0 |
| Language/operators.rakudoc | 0 | 0 | 1 | 0 |
| Language/glossary.rakudoc | 0 | 0 | 1 | 0 |
| Language/exceptions.rakudoc | 0 | 0 | 1 | 0 |
| Language/distributions/configuration-structure.rakudoc | 0 | 0 | 1 | 0 |
| Language/compilation.rakudoc | 0 | 0 | 1 | 0 |
| Language/101-basics.rakudoc | 0 | 0 | 1 | 0 |
