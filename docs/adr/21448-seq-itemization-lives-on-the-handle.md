# ADR-21448: A `Seq`'s itemization lives on the handle, not on the shared body

- **Status**: Accepted (2026-12-13)
- **Relates to**: ADR-0034 (a `Seq` has a real, shared body), ADR-0038 (the `SeqView` tag is a
  property of the value; its 2026-08-30 amendment added `ItemList`), ADR-11276 §2.4 (the
  receiver step every dispatch entry runs), ADR-21132 D3 (`CONSUMES` / `LAZY_OK` rows)
- **Issues**: #21448 (a sunk `Seq` handed back decontainerized is not sunk), #21556 (`.item`
  pulls the `Seq`)

## 1. Context

A `Seq` value is a handle, `Arc<SeqBody>`, over a reification core that every handle of the same
sequence shares. The handle carries a `SeqView` tag (ADR-0038): `Seq`, `List`, and their
`$`-container forms `ItemSeq` and `ItemList`. `my $s = SEQ` retags the handle it stores to
`ItemSeq` (`itemize_scalar_store_value`), and so does an element store.

The same stores *also* set a flag on the shared core, `itemized` (`SeqBody::mark_itemized`), and
the statement sink reads only that flag: `SeqBody::sink` does nothing for a core marked
itemized. That is how `$s;` after `my $s = (gather die)[]` stays unpulled, as rakudo has it.

The flag says "some handle of this sequence was once put in a container". Rakudo's rule is about
the value being sunk: a `Scalar` is not sunk, a bare `Seq` is. Every handle of the sequence
answers the flag the same way, so a bare handle of an itemized sequence is wrongly exempt:

| statement (after `my $s = Seq.new($iterator)`) | raku 2026.11 | mutsu |
| --- | --- | --- |
| `$s.Seq;` (`Seq.Seq` answers `self`) | pulled | not pulled until #21567's peephole |
| `$s<>;` | pulled | not pulled until #21567's peephole |
| `$k.s;` (generated accessor, decontainerizes) | pulled | not pulled |
| `$k.dself;` with `method dself { $!s.Seq }` | pulled | not pulled |
| `$s.item;` | not pulled | pulled (the row reifies first, #21556) |
| `for $s.item { }` | one iteration, the `Seq` | (after a fix to `.item`) iterates the elements |

#21567 patched the first two at the call site: when the next opcode is the statement's sink and the
answer is the very handle the receiver was, the call pulls it. It cannot reach the accessor or the
user-method rows, because by the time the value is sunk nothing distinguishes it from the
attribute's own itemized handle -- except the handle tag, which the sink does not read.

`.item` has the converse problem. It wraps the `Seq` in a `Scalar` (`Value::item`'s fallback
arm), which hides the `Seq` from every reify-before-read guard (they probe `is_seq_value()`), so
its row has to reify the receiver first, and the pull is visible.

## 2. Decision

**D1. A `Seq` is itemized exactly when its handle's view is `ItemSeq` or `ItemList`.** The
`itemized` flag on the shared core and `SeqBody::mark_itemized` are removed. The statement sink
(`SeqBody::sink`, reached from `SinkPop`) skips a handle whose view is an item view and sinks
every other handle; the `.sink` method (`sink_explicit`) sinks either. A store that itemizes
retags the handle it stores and touches nothing shared.

**D2. A method's invocant is decontainerized.** The receiver step (ADR-11276 §2.4) redirects an
`ItemSeq`/`ItemList` receiver to the same core's `Seq`/`List` handle, as it already does for an
itemized `Array` or `Hash`, except for the methods that observe the container (`raku`, `perl`, `VAR`).
So `$s.Seq` answers a bare `Seq` (rakudo's `self` is decontainerized) and its statement sink pulls
it, with no call-site special case.

**D3. `.item` of a `Seq` retags, it never wraps or pulls.** `Value::item` gives a `Seq` handle its
item view (as a scalar store does), and the `Seq` `item` row is `LAZY_OK`. The answer stays a
`Seq` to every reader, so reading it later still reifies it. Every single-argument-rule site
that keeps an itemized `Array` whole keeps an item-view `Seq` whole too: the `[...]` constructor
(`[$s.item]`), `Array.new($s.item)` and a `*@` slurpy are one element, as in rakudo, while a `+@`
slurpy still flattens it (three elements), also as in rakudo.

**D4. `for` iterates an item-view `Seq` handle as one item**, as it does an itemized `Array`
(`for $(1, 2)`): `for $s.item { }` runs once with the `Seq`. A variable read (`for $s`) already
behaves this way through the variable's container.

**D5. #21567's call-site peephole is removed** (`src/vm/vm_sink_decont_seq.rs`); D1 and D2 cover
what it did. Its test stays.

**D6. A block that ends in `$x = ...` yields what `$x` holds, read back** (see §3.1 for what
this changes beyond `Seq`), as a routine's tail
assignment already does (`emit_tail_var_stmt_value`), instead of a copy of the right-hand side taken
before the store. Rakudo yields the container. Without this a `do { $s = SEQ }` (or a nested
parse-time `BEGIN $s = SEQ`, whose value the unit replays and sinks) handed a bare handle to the
sink, which the core flag used to hide. It also makes `my @x = do { $a = [1, 2] }` one element,
as in rakudo.

## 3. Consequences

- A sink decision reads the value in hand, so a returned, passed or copied handle keeps exactly the
  container status it has, and different handles of one sequence can differ, as rakudo's
  `Scalar`s do.
- Every `mark_itemized` call site must already retag the handle it stores; the ones that only
  marked the core (the `$`-local arm of `SetLocal`, the `.=` element store) are audited and either
  retag or are dropped as redundant.
- A routine that hands an itemized `Seq` back to a caller who sinks it (`sub f(&c) { c() }` with
  `c` returning a `$`-held `Seq`) stays unpulled through the handle tag, as it was through the
  flag. A routine whose return path strips the tag would change behaviour; finding one is a bug
  in that path, not a reason to keep the flag.
- `Value::item` of a `Seq` is no longer a `Scalar`: code that matched `ValueView::Scalar` to find
  an item gets an item-view `Seq` instead. The renderer (`$(...)`) and `flat.rs` (an item-view
  `Seq` element stays one element; a top-level `flat` operand is de-itemized) already treated it
  as an item. The single-argument-rule sites that matched only `Scalar` or an itemized `Array` --
  `MakeRealArray` (`[...]`), `Array.new` and both `*@` flatteners (`flatten_into_slurpy`,
  `flatten_value_for_slurpy`) -- now also keep an item-view `Seq` whole (D3).

### 3.1 What D6 changes about a block's value

D6 is a change to the value of any block whose last statement is `$x = ...`, `@a = ...` or
`%h = ...`, not only to `Seq`s: the value is now the variable after the store, as rakudo has it.
Before, the value was a copy of the right-hand side taken before the store, so the store's
container, coercion, default and `FETCH` never reached it. Each row below is the value now, and
matches raku 2026.11:

| block | value now |
| --- | --- |
| `my @x = do { $a = [1, 2] }` | one element (the `$`-held Array), was two |
| `do { @a = 1, 2 }` | the `Array` `@a` |
| `do { %h = a => 1 }` | the `Hash` `%h` |
| `do { $x = Nil }` with `$x is default(7)` | `7` |
| `do { $x = "42" }` with `my Int() $x` | `42`, the coerced `Int` |
| `do { $p = 5 }` with `$p` a `Proxy` | what the `Proxy`'s `FETCH` answers |
| `sub f($x) { if 1 { $x = 5 } }` | dies `Cannot assign to a readonly variable or a value` |

The last row is a correctness fix that can surface in existing code: the tail fast path skipped
the readonly check a non-tail assignment enforces; the full statement compile now runs it.

## 4. Alternatives considered

- **Keep the core flag and patch each place a bare handle leaves** (#21567's approach, extended to
  accessors and user methods). Rejected: the accessor and a user method's last statement are not
  call-site shapes, so each new route needs a new patch, and the flag stays wrong for any handle
  nobody patched.
- **A `Scalar` wrapper for every `$`-held `Seq`.** Rejected for the reasons ADR-0038's amendment
  and `itemize_scalar_store_value` record: the wrapper hides `Kind::Seq` from tag probes, so
  readers stop reifying, and a `$`-held `Seq` must still flatten into a `+@` slurpy.

## 5. Open questions

- Whether `LazyList`'s own `itemized` flag (the `gather` representation that ADR-11678 is
  retiring) needs the same treatment; it is a value-level flag already, so it does not share the
  core-flag problem.
