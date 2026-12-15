# ADR-21132: The end state of ADR-11276 — frame-bound built-ins, dispatch protocol and the `Seq` shape

- **Status**: Accepted (2026-12-12, G1 option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21133#issuecomment-7644522858)
- **Relates to**: ADR-11276 (built-in methods are handler rows; this ADR decides what its slice 5
  deletes and what stays), ADR-12529 (frames and the static link), ADR-14032 (the oracle snapshot)

## 1. Context

ADR-11276 moves every built-in method into a row `(owner, name, shape, flags, handler)` of the
one method table, and its slice 5 deletes the name-matching cascades. On `main` @ `2238f90e`,
`scripts/method-rows-report.py --arms` shows 7 arms left in the pure arity cascades and 205 in the
runtime slow path. Of these, 98 name a built-in method; the rest are argument keys, type names and
encoding names. The campaign's 2026-12-09 status notes on #11276 list what is left in front of the
table: the by-name gates in the VM's call-method ops (`vm_call_method_ops.rs`,
`vm_call_method_mut_ops.rs`), each judged to need "its own design step". They fall into five
groups.

| group | members | why it is not a row today |
| --- | --- | --- |
| **G1 frame-bound** | `Lock.protect` (block run inline in the calling frame, `exec_protect_block_inline`); pseudo-package `.WHO` (`build_pseudo_stash(code, …)`); `Stash.BIND-KEY`/`ASSIGN-KEY`/`package_at_key` (`bind_stash_key(code, …, bind_source)`); the QuantHash weight-pair `.value` (reads its source variable by name) | the handler needs the calling frame's `CompiledCode` or the call's bind source, which no `Handler` kind receives |
| **G2 dispatch protocol** | junction autothreading of invocant and arguments; `Failure`'s own methods and the print-family `X::Multi::NoMatch`; Nil absorption; the `__mutsu_thrown_message` cache (4 copies) | not a method of any owner: a step every dispatch takes before the method is chosen |
| **G3 `Seq` shape** | the lazy receiver lane, `vm_helpers_lazy.rs` (about 33 names: `elems`, `head`, `map`, `grep`, `Bool`, `iterator`, `pull-one`, …), `try_gather_seq_bool_method`, `lazy_pipe_truth_answer` | no `Seq` shape exists: a row cannot say whether it consumes its receiver, or whether it may see an unreified one |
| **G4 snapshot gaps** | `Regex.Bool`/`.so` (`vm_regex_bool.rs`) | the oracle snapshot has no `Regex` owner, so a row fails `rows_are_declared_by_rakudo` |
| **G5 container machinery** | decontainerising a `ContainerView`/`Scalar` receiver; `ContainerView.of`/`.name`; the Hash/Baggy subclass delegates | not a method lookup: it decides *which value* is the receiver |

Slice 5 cannot be scheduled while it is unclear which of these it must delete.

## 2. Decision (proposed)

### D1. G1 gets one handler kind, `Handler::Frame`, reached only from the VM's call-method ops

A `Frame` row's handler receives `&mut Interpreter`, the receiver, the arguments and a
`CallFrameCtx { code: &CompiledCode, bind_source: Option<&str> }`. Only the VM's
`CallMethod`/`CallMethodMut` ops have a frame, so only they can invoke one. Every other entry
(`call_method_with_values`, `.^find_method(...)(…)`, a method object called directly) gets the
row's **fallback**: a second, frame-free function every `Frame` row must also supply, with the
same semantics minus the frame-dependent shortcut.

- `Lock.protect`: the frame-free fallback calls the block as the closure it is; that is what
  `exec_protect_block_inline` already does for any block not literal to the calling frame. The
  frame path keeps the inline run of a block literal. The inline run is an optimisation, so the
  two must agree, and a parity test pins it.
- `.WHO` on `MY`/`OUTER`/`CALLER`-style pseudo-packages: the frame path builds the stash from the
  frame's locals, the fallback from the materialised env (as `EVAL` does).
- `Stash.BIND-KEY`/`ASSIGN-KEY`/`package_at_key`: the frame path passes the bind source; the
  fallback binds the value.
- The QuantHash weight-pair `.value` stops reading its source by name. The pair carries the
  weight cell it came from (ADR-0097's descriptor model), which makes it a plain `Mut` row and
  removes it from G1.

`Handler::Frame` is not a new slow path. The row is found through the same table and the same
call-site inline cache, and the frame is data the op already holds.

### D2. G2 stays in the dispatcher as named protocol steps, outside the method table

Autothreading, `Failure` handling and Nil absorption run before the method is chosen, as they
do in Rakudo's dispatcher (`raku-meth-call`'s junction and Failure handling). They are not
cascade arms. Slice 5 does not delete them. They become one ordered function,
`dispatch_protocol_steps`, called from every method entry, instead of copies in each op. The
thrown-message cache becomes a private detail of the code that renders an *uncaught*
exception. It must never answer a Raku-level `.message` call that a user `message` method
should answer. The four copies collapse into `exception_message.rs`.

### D3. G3: the `Seq` shape, with a consumption flag

A `Seq` receiver gets a shape like any other. Rows on it declare:

- `RowFlags::CONSUMES`: the handler takes the receiver's iterator (`elems`, `map`, `head`, `Bool`
  on a non-cached `Seq`, …). The guard marks the `Seq` consumed (or caches it, per the `Seq`'s
  `.cache` state) exactly once, before the handler runs, so a second consuming call raises
  `X::Seq::Consumed` from one place.
- `RowFlags::LAZY_OK`: the handler accepts an unreified, possibly infinite receiver and pulls only
  what it needs (`head`, `iterator`, `is-lazy`, `Bool`). A row without it receives the receiver
  reified by the guard. The guard refuses a known-infinite one with Rakudo's `X::Cannot::Lazy`.

A non-consuming row (`WHAT`, `is-lazy`, `iterator` on an already-cached `Seq`) declares neither.
The lazy lane's names become rows with these flags, and `vm_helpers_lazy.rs`'s name matching
goes. This is the shape ADR-11276's *Plan from here* item 2.2 deferred.

### D4. G4 extends the snapshot, then becomes rows

Add `Regex` (and every other owner a remaining arm needs) to the oracle snapshot from a rakudo
run, as ADR-14032 already does for every owner. `Regex.Bool`/`.so` then become `Interp` rows,
since they read `$_`. This needs no new mechanism.

### D5. G5 is out of the method table's scope

Choosing the receiver (decontainerising, delegating from a `Hash`/`Baggy` subclass instance to
its storage) is receiver classification. It happens before the table lookup and is not a cascade
arm. Slice 5 does not delete it. It lives in the receiver classifier, next to ADR-20967's view of
a composed aggregate.

### D6. The close condition of #11276

Slice 5 is done when:

1. `method-rows-report.py --arms --list` shows no arm naming a built-in method in any cascade;
2. the VM's call-method ops contain no `method == "…"` test except the G2 protocol steps, which
   are listed by name in `dispatch_protocol_steps` and nowhere else;
3. `.^can` and `.^methods` read rows only (ADR-11276 slice 5's own list);
4. slice 4's resolver cutover is complete (#12387 and the storage bridges, ADR-11276 §9.29).

## 3. Options considered for G1

- **A. `Handler::Frame` with a mandatory frame-free fallback (D1, recommended).**
  - Pro: every built-in is a row, so `.^can`, `.^find_method`, `wrap` and `nextsame` see them.
    The frame-dependent shortcut is explicit and confined to one entry.
  - Con: two implementations per frame row. A parity test per row keeps them in step, and there
    are only four such rows.
- **B. Compile-time lowering.** Emit dedicated opcodes for `MY::`/`OUTER::` literals and for
  `.protect` calls with a block literal.
  - Pro: no new handler kind.
  - Con: `.protect` cannot be lowered without knowing the receiver is a `Lock`, so it needs a
    guarded opcode with a by-name fallback, which is the intercept again. The stash methods'
    receivers are dynamic. Rejected as the general answer. It is still a fine optimisation on
    top of A for the `MY::` literal case.
- **C. Leave G1 as a permanent VM allowlist.** Name the four intercepts in a fixed list and
  exclude them from slice 5.
  - Pro: no work.
  - Con: these four stay invisible to `.^can` and to deferral, and the list becomes the place the
    next intercept is added. Rejected.

For G3, the alternative was to keep the lazy lane as a pre-table step like G2. It was rejected
because lazy-lane methods *are* methods of `Seq`/`Iterable` in Rakudo: they are overridable,
wrappable and introspectable. The consumption flag puts the one real difference, reification,
in the guard where it belongs.

## 4. Implementation plan

Each slice is one PR under the campaign's rules (ADR-11276 §10.3; "part of #11276", never a
closing keyword next to it).

1. **G4 snapshot** (small): regenerate the oracle snapshot with `Regex` (and any other owner
   the remaining arms name); `Regex.Bool`/`.so` rows; delete `vm_regex_bool.rs`'s name test.
   Test: `Regex.Bool` against `$_`, inside and outside a `given`.
2. **G2 protocol function**: one `dispatch_protocol_steps`, called by every method entry, and the
   copies deleted. The thrown-message cache is moved behind the uncaught-exception renderer.
   Test: a user `message` depending on a dynamic variable, read inside `CATCH`, after `try`, and
   in an uncaught report, each matching raku.
3. **G3 `Seq` shape**: the shape, `CONSUMES`/`LAZY_OK` in the guard, and the lazy lane's names as
   rows; `vm_helpers_lazy.rs`'s name matching deleted. Tests: `X::Seq::Consumed` on a second
   consuming call through every row; `head`/`Bool`/`iterator` on `1..Inf` and `gather` without
   reifying; `.cache` making rows non-consuming.
4. **G1 `Handler::Frame`**: the kind, the VM entry, the four rows with fallbacks, and the
   QuantHash weight pair moved to a descriptor-carrying `Mut` row. Test: each row reached through
   a direct call, `.^find_method(…)`, `."$name"()` and a `callsame` from a subclass, giving the
   same answer.
5. Then ADR-11276's slice 4 remainder and slice 5 under D6.

## 5. Consequences

- `#11276` gets a checkable end: D6's four conditions.
- `Handler` gains one kind, and the guard gains two flags. No new slow path: every new row is
  reached through the table and the inline cache.
- The protocol steps (G2) and receiver classification (G5) are named as permanent parts of
  dispatch, so a reviewer can tell a protocol step from a regressed cascade arm.

## 6. Named callbacks in compiled dispatch

The compiled mutable resolver can build the deferred writeback map for a named
plain Array after user-method resolution. It uses the same builder as the
literal call-site lane, retaining the source Array until consumption. Named
Hash callbacks continue to use Pairs backed by the original element containers.
The receiver classification declines proxies, wrapped calls and user
overrides so ordinary resolution retains their dispatch semantics.

## 7. Environment policy for whole lazy reification

The whole-receiver reification table now carries the existing environment
policy. Both VM method opcodes and the runtime lazy receiver step read that
policy from the same table. Lazy VM pipelines continue to retain their
callback writes regardless of the force policy.

## 8. Configuration belongs to the hyper and race rows

`List`, `Map`, `Range`, and `Seq` bind `:batch` and `:degree` in their
method rows. The composed `Iterable` rows use the source's iterator and
forward those arguments to the same List handlers. Lazy sources keep
their existing lazy-pull handlers. The VM opcodes no longer select a
configured call by name before checking that the receiver has the method.

Direct `.AT-KEY` calls on deferred hash entries extend the pending path in
receiver classification (D5). Its call site still runs after key coercion
and still declines modified calls.
