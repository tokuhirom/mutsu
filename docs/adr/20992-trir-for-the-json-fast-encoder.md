# ADR-20992: TRIR for the JSON::Fast encoder: typed `nqp::` ops first, then the topic, `for` and captured lexicals

- **Status**: Accepted (2026-12-11, by tokuhirom: option A first, then option B; option C is not the main route. [Decision](https://github.com/tokuhirom/mutsu/pull/20993#issuecomment-7617561645))
- **Issue**: [#20992](https://github.com/tokuhirom/mutsu/issues/20992). It is a sub-issue of
  [#20411](https://github.com/tokuhirom/mutsu/issues/20411), whose goal is
  `bench-json-fast-encode@section+jit` below 1.0x rakudo. The last row was 1.71.
- **Builds on**: [ADR-0110](0110-typed-resolved-ir-for-statically-typed-routines.md) (TRIR),
  [ADR-0112](0112-trir-completion-plan-for-beating-rakudo.md) (Step 1 linkage, Step 3 typed
  container ops), [ADR-8673](8673-trir-calls-without-an-eager-routine-frame.md) (frameless calls,
  inlining).

## 1. Context

### 1.1 The encoder does not reach TRIR

`to-json` declares its helpers as inner subs that close over its lexicals:

```raku
my str @out;                       # captured by every helper
my str $comma = ...;               # assigned by pretty-positional / pretty-associative
sub pretty-positional(\positional --> Nil) {
    $comma = nqp::concat($comma, $spaces);
    for positional.list { jsonify($_); nqp::push_s(@out, $comma) }
    ...
}
sub jsonify(\obj --> Nil) {
    with obj {
        if nqp::istype($_, Bool) { nqp::push_s(@out, obj ?? "true" !! "false") }
        elsif nqp::istype($_, Str) { nqp::push_s(@out, '"'); nqp::push_s(@out, str-escape($_)); ... }
        elsif nqp::istype($_, Int) { nqp::push_s(@out, .Str) }
        ...
    }
    else { nqp::push_s(@out, 'null') }
}
```

`MUTSU_TRIR_WHY=1` on `main` @ `f98f623b`:

```
trir: jsonify declined on method .defined                       # `with` desugars to `.defined` + `given`
trir: pretty-positional declined on assignment to non-local comma
trir: unpretty-positional declined on container @out is not this frame's
```

Only `str-escape` is TRIR. The rest runs on the bytecode path. P33's status note on #20411
(issuecomment-7609697583) took the bytecode path apart. The largest self cost per element is
≤ 2.8k Ir. The two shaving options it measured are worth ~2% and ~1%, and the goal needs 1.71x
(-42% of mutsu's section time at the same rakudo time). By perf-tuning §5a, no shaving slice gets
there.

### 1.2 What TRIR would buy, measured

To measure the gain before building anything, `jsonify` / `pretty-positional` /
`pretty-associative` were rewritten into a form today's TRIR accepts. The rewrite has no `with`
(it uses `nqp::isconcrete`) and no `for` (it uses `nqp::while` over the list's `$!reified`). It
captures no lexicals: the output array and the comma are passed as arguments. Every routine is
`accepted` under `MUTSU_TRIR_DUMP`, and its output equals `to-json`'s on the benchmark document.
A second variant goes further: the whole per-element path is in one TRIR routine with no call
at all, which is a lower bound for "TRIR-resident jsonify".

Profiling build, callgrind, warm module cache. Each figure is the per-element slope between
n=500 and n=1500 elements, 3 encodes per run, so startup, module load and the document build
cancel out:

| per element | today (`to-json`) | TRIR rewrite, same call structure | the same loop, untyped (bind declined) | TRIR, one routine, no calls |
|---|---:|---:|---:|---:|
| `Int` | 27.2k Ir | 24.9k (-8%) | 22.2k (-18%) | 17.9k (-34%) |
| `Str` | 35.0k Ir | 28.8k (-18%) | 32.1k (-8%) | 23.7k (-32%) |

The middle column is weaker than the work it stands for. With the calls kept, the per-element
loop still ran untyped: `jsonify-b → pretty-pos-b` is a forward `CallGen`, and its link
(`run_trir_gen_linked`) declines every `Array`/`Hash` argument. So `MUTSU_VM_STATS` counts one
TRIR entry per element from outside. The last column is what full residency is worth on today's
TRIR execution: **about a third.**

Inside that call-free TRIR loop the routine costs 10.1k Ir per `Int` element. **6.3k of it is
`NqpOpGen`**: the by-id generic dispatch (`dispatch_nqp_op_by_id` → `call_nqp_op`, with an
`nqp_op_name` string match on the way) of `istype`, `isconcrete`, `atpos`, `decont` and
`push_s`. Every `nqp::` op without a typed form goes there: `compile_nqp_value_op` has typed
forms for the string and `_i` list ops the decoder needed, and none for the ops a type-dispatching
encoder uses.

### 1.3 The arithmetic

The goal needs -42%. Full residency alone gives at most -32% to -34% per element (the last
column), and less once calls come back. That alone reaches ~1.15x. Removing most of the
`NqpOpGen` share (up to 6.3k of the 17.9k) takes the `Int` element to ~12-13k (-52% to -56%),
which reaches ~0.8-0.9x if the per-element work scales to the whole encode. That is the only
combination measured here whose estimate crosses 1.0. It is still an estimate: the call cost that
returns when the helpers stay separate routines is not in it. Each step re-measures (§4).

## 2. Decision (proposed)

Two parts, in this order. Each one is useful without the other.

### Part A: typed TRIR forms for the encoder's `nqp::` ops

These ops get typed forms in `compile_nqp_value_op`, executed directly on the operand with no
by-id dispatch:

- `nqp::istype(x, T)` with `T` a compile-time type constant: the type test the bytecode VM's
  `NqpIsTypeC` already does, with its memo, emitted as one TRIR op that yields an `Int`;
- `nqp::isconcrete(x)`;
- `nqp::push_s(a, s)`, when `a` is a `str` array (or `list_s`): a direct push of the native
  string onto its storage, the shape `try_push_s_lexfree` already has on the bytecode side;
- `nqp::atpos(a, i)` on an `IterationBuffer` / `List`'s `$!reified`, and `nqp::decont(x)`.

Each one shares its implementation with the bytecode op (AGENTS.md "one primitive, one
implementation"). The TRIR op is a new caller of the same routine, not a copy. This is ADR-0112
Step 3 ("typed container ops inside TRIR") extended to the ops an encoder emits. The decoder's
TRIR routines use `NqpOpGen` too, so #8673 gains as well.

Gate: the call-free TRIR loop in §1.2 at or below 13k Ir per `Int` element, with an unchanged
result. The differential gate (`t/vm/codegen/adr0110-trir-differential.t`) pins every new form,
called twice.

### Part B: admit the encoder's constructs

1. **The topic.** `with EXPR { ... } else { ... }`, which the parser desugars to
   `if (my $tmp = EXPR).defined { given $tmp { ... } }`, and statement-form `given`, lower to a
   topic slot. Inside the block, `$_` is a readonly binding of that value, and `.method` and
   `nqp::op($_, ...)` read it. The routine-owned `$_` outside such a block stays declined, as it
   is today (ADR-12529 phase 3).
2. **`for EXPR.list { ... }` with `$_`.** The loop iterates the reified elements of a `List` /
   `Array` / `Seq` that is already fully reified, binding each to the topic slot. A list that is
   lazy or not reified makes TRIR take the generic iteration path before the loop's first
   effect. That is a run-time decision, not a bail of the whole routine.
3. **Captured lexicals.** A free `@`/`%` variable is read as a free variable (`LoadOuter`). A write
   to a free scalar (`$comma = ...`) becomes a `StoreOuter` through the shared cell that
   `outers.rs` already resolves. Only a free variable that resolves to a shared cell is
   admitted, so a write through it is the same write the untyped path makes.
4. **The value-only methods the encoder calls** (`.key`, `.value`, `.list`, `.cache`, `.contains`)
   join `VALUE_METHODS`. None of them rebinds its receiver.
5. **Linking an aggregate into a sigilless parameter.** `run_trir_gen_linked` declines an
   `Array`/`Hash` argument because a `$` parameter would share its container. A sigilless
   parameter binds the argument as it is, so for a sigilless parameter that refusal is too
   broad. `pretty-positional(\positional)` gets linked.

Gate: `jsonify`, `pretty-*` and `unpretty-*` reported `accepted`; `trir: entries` from outside at
~1 per `to-json`; the per-element `Int` cost at or below §1.2's call-free column. After Part A,
that becomes Part A's gate figure.

## 3. Options considered

| option | expected gain (measured basis) | verdict |
|---|---|---|
| **A then B** (this ADR) | A: up to -6.3k of the 10.1k TRIR body per `Int` element, also for the decoder; B: -8% (calls, partial) to -34% (call-free) per element; together ~-52% per element | proposed |
| B only | -8% to -34% per element: ~1.15-1.55x | does not reach 1.0 by §1.3 |
| A only | helps the TRIR routines that exist today (decode; `str-escape` in encode). The encoder's `jsonify` stays untyped, so its effect on the encode row is ~0 | useful but does not move #20411 |
| Keep shaving the bytecode path (P33's (a) `Arc` activation cells ~2%, (b) gated alias-unshadow probe ~1%) | ≤ 3% | cannot reach 1.71x; still fine as independent slices |
| Native lowering of TRIR (ADR-0116 / ADR-0004 backend) | removes the interpretive factor | needs B first: there is nothing to lower until the encoder is TRIR |
| A native `to-json`, or editing the vendored encoder | n/a | banned (ADR-0096; vendored trees are not modified) |

## 4. Consequences

- TRIR's admitted surface grows by the topic, a `for` loop, outer writes and five methods. Each
  of them is a new differential-gate case. A TRIR bug gives a right first answer and a wrong later
  one (ADR-0110 Stage 2), so every pin calls twice.
- Building the rewrite exposed an order-dependent TRIR bug: a `Scalar`-contained `Str` reaching a
  `MethodGen` receiver fails with "No such method 'NFD'"
  ([#20991](https://github.com/tokuhirom/mutsu/issues/20991)). Part B passes containers (hash
  values, array elements) into exactly such routines, so #20991 is a prerequisite of Part B.
- Part B's `for` lowering and outer writes are general. Any module whose helpers close over an
  accumulator gets them, not only JSON::Fast: the YAML and CBOR batteries' emitters have the same
  shape.

## 5. Open questions

- Is the topic slot (B.1) one mechanism for `with`, `given` and `for`? Proposed: yes, one slot per
  topicalizing block.
- If B.5 (aggregate into a sigilless parameter) proves insufficient for the call-carrying column,
  should B add ADR-8673-style inlining of `pretty-*` into `jsonify`? It is recursive, so only a
  bounded one-level inline would apply. To be decided on Part B's measurement, not now.

## Amendment B.6 (Accepted, 2026-12-12): capture-free closures in a TRIR body

- **Status**: Accepted (2026-12-12, by tokuhirom, as proposed. [Decision](https://github.com/tokuhirom/mutsu/pull/21078#issuecomment-7639766723))

### Context

After B.1 (`with` / `given`, PR #21077) `jsonify` and both `*-positional`
helpers run in TRIR, and the encode bench went from 3.97M to 3.00M Ir per
encode. `pretty-associative` and `unpretty-associative` still do not. They
are never offered to the TRIR compiler, because their pair source

```raku
my \pairs := $sorted-keys
  ?? associative.sort($sorted-keys<> =:= True ?? *.key !! $sorted-keys)
  !! associative.list;
```

contains a closure (`*.key`, a `WhateverCurry` that compiles to
`MakeLambda`). Any closure sets `CompiledFunction::has_inner_subs`, and the
TRIR gate in `compiler/helpers_sub_body.rs` skips such a routine
outright. B.1 to B.5 do not cover a closure. The branch is cold on the bench
(`:sorted-keys` is off), but the gate is per routine. So every hash value's
`jsonify(.value)` still enters TRIR from the bytecode loop through the
frame-lexical door (`trir_seed_frame_lexical_outers` plus
`lexsub_alias_binding_for`, ~8% of the encode in callgrind), and the loop
body itself runs on the bytecode path.

### Proposal

Admit a closure literal into a TRIR body when its body names **no free
lexical at all**: no variable, no `&sub` or bare routine name, and no
implicit (`$_`, `$/`, `$!`, `self`) other than its own parameters and the
whatever-arguments. `*.key`, `*.Str` and `{ .key }` qualify.

- The gate admits a routine whose only inner subs are such closures. An
  `ast_visit::Visit` analysis over each closure body decides it (AGENTS.md:
  no private walker).
- A new `TrOp::MakeClosure` builds the closure through the same routine as
  the VM's `MakeLambda` / `MakeBlockClosure` (`build_closure`), from the
  template the routine's bytecode compile already produced. The TRIR chunk
  holds that `CompiledCode` and the statement index.
- The captured environment is the TRIR frame's declaring scope. A closure
  with no free lexical resolves nothing through it, so which activation it
  names is unobservable. That is why the free-lexical condition is the whole
  safety argument. A closure that names anything stays declined, because
  TRIR slots are not published to an env a closure could capture.

The rest of the two helpers is ordinary B work: a sigilless `my \x := EXPR`
local, `.sort` in `VALUE_METHODS`, `$x<>` (a decont) and `=:=`.

### Gain (estimate, to be measured)

This removes ~50 bytecode-to-TRIR entries per encode, along with the
bytecode `for` loop around them. From the profile: ~8% for the entries
alone. The loop share is not yet measured.

### Alternatives

- Shave the frame-lexical door instead: give a TRIR entry from bytecode the
  bytecode path's static link (`lexsub_static_link_cells`) rather than the
  by-name alias walk. This keeps the loop on bytecode. It helps every
  frame-lexical TRIR callee, so it is worth doing either way.
- General closures in TRIR (captured slots published as cells): a much
  larger change, and not needed here.
