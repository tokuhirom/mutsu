# ADR-0050: A Block's routine-ness is a definition-site lexical property, not a re-derived dynamic one

- Status: Accepted — Slices 1 and 2 implemented ([#9892](https://github.com/tokuhirom/mutsu/issues/9892), see §7); Slice 3 completed under [#11675](https://github.com/tokuhirom/mutsu/issues/11675), see §§8–11
- Date: 2026-08-20
- Origin: `todo/deep/nextsame-in-wrap-closure-lexical-return-target.md` (the
  architectural half; the small half became
  `todo/tickets/nextsame-tail-call-is-not-a-real-return-signal.md`)
- Related: [ADR-0037](0037-eval-context-frame-owns-the-return-target.md) — the
  *other branch of the same `if`*. ADR-0037 fixes the `is_eval_unit == true`
  branch of `compile_block_value_opts`'s `in_routine` derivation. This ADR
  originally covered the `else` branch for recompiled closure bodies; those
  bodies now run their definition-site bytecode directly (§11).

## 1. Context

Raku decides where a `return` goes **lexically**: a bare `Block` (`{ ... }`,
`-> |c { ... }`) is not a `Routine` and therefore not a return boundary, so a
`return` written inside one keeps searching lexically outward for an enclosing
`sub`/`method`. With no enclosing Routine at all, it is an error at the
`return` site — `X::ControlFlow::Return`, "Attempt to return outside of any
Routine".

mutsu already implements exactly this, and implements it in the right place —
the **compiler**:

```rust
// src/compiler/stmt.rs:2866-2875
Stmt::Return(expr) => {
    self.with_escape(true, |c| c.compile_expr(expr));
    if self.is_routine {
        self.code.emit(OpCode::Return);
    } else {
        self.code.emit(OpCode::ReturnFromNonRoutine(self.lexically_in_routine));
    }
}
```

`OpCode::ReturnFromNonRoutine(false)` throws `X::ControlFlow::Return` right at
the `return` (`src/vm/vm_exec_dispatch.rs:4100-4114`);
`ReturnFromNonRoutine(true)` raises a `CX::Return` signal that the closure
boundary re-targets at the closure's captured `__mutsu_callable_id`
(`src/runtime/resolution_call_sub.rs:1060-1081`, twin at
`src/vm/vm_closure_dispatch.rs:862-895`), so it unwinds *past* any intervening
routine to the lexically enclosing one. Both flags are computed at the block's
**definition site** by `compile_closure_body_with_routine_flag`
(`src/compiler/helpers_sub_body.rs:1312`), which is handed `is_routine: false`
for a pointy/bare block. That is the correct, lexical answer.

### 1.1 The defect — the definition-site answer is thrown away on re-compile

A closure body is compiled twice. The definition-site compile above produces
the correct classification. But when the body is later re-compiled by the
block-value carrier — `call_sub_value` → `eval_block_value_inner` →
`compile_block_value_cached` → `compile_block_value_opts`
(`src/runtime/resolution_eval.rs:128-134`) — the classification is
**re-derived from the dynamic call stack**:

```rust
let in_routine = if is_eval_unit {
    self.enclosing_routine_exists()
} else {
    !self.routine_stack.is_empty()
};
compiler.is_routine        = in_routine;
compiler.lexically_in_routine = in_routine;
```

For any re-compiled closure body the `else` branch runs, and
`!self.routine_stack.is_empty()` is a question about *who is on the stack right
now*, not about what encloses the block in the source. A bare block invoked
from inside any routine therefore compiles as `is_routine = true` — i.e. as its
own return boundary — and `OpCode::Return` is emitted unconditionally,
erasing both halves of the lexical answer.

The comment at that site already records the bind:

> Only for an EVAL unit. The other callers hand this an ordinary closure/sub
> BODY to (re-)compile, and there the live frame is the routine being run —
> including an anonymous `sub`, which pushes a block frame — so narrowing it
> would turn their `return` into a throw.

That is true of the *predicate*, and it is why this cannot be fixed by
narrowing the predicate: the predicate is answering the wrong question
entirely. The block already knows its own answer; the carrier just fails to
carry it.

### 1.2 Measured, against `raku` v2026.06 (mutsu @ `227e38e4f`)

The visible symptom is a `.wrap()` wrapper block, because `.wrap()` routes the
wrapper through `call_sub_value` (`src/vm/vm_call_method_compiled.rs:333` →
`check_method_wrap_chain` → `vm_call_sub_value`), which is precisely the
re-compiling carrier.

**(a) Wrapper block with no lexically enclosing Routine — raku dies, mutsu
returns.** (`tmp/v13`)

```raku
class C { method m() { say "orig"; "o" } }
my &w = -> |c { say "wrap"; return "R" };
C.^lookup('m').wrap(&w);
say C.new.m;
say "after";
```

```
raku                                        mutsu
wrap                                        wrap
Attempt to return outside of any Routine    R
  in block <unit> at ... line 2             after
```

Confirmed under `rust-gdb -batch`: the **definition-site** compile of that
block reaches `compiler/stmt.rs:2869` with `self.is_routine == false` and
`self.lexically_in_routine == false` (frame `compile_closure_body_with_routine_flag
(..., is_routine=false)`) — the correct answer. A **second** compile of the same
body then reaches the same line via `compile_block_value_opts` →
`Compiler::compile` → `compile_unit` with `self.is_routine == true`, and it is
that chunk that runs: the breakpoint on the `ReturnFromNonRoutine` arm
(`vm_exec_dispatch.rs:4101`) never fires, while `RuntimeError::return_signal`
is reached from `vm_exec_dispatch.rs:4098` — the `OpCode::Return` arm.

The same shape with the block called *directly* (not through `.wrap()`) dies
correctly in mutsu, matching raku — the pointy block invoked from a sub
(`tmp/v12`), from a method (`tmp/v15`), and via an intermediate `my &w`
(`tmp/v16`) all agree. Only the re-compiling carrier diverges.

**(b) The lexical-target half is masked, not fixed.** When a Routine *does*
enclose the block, the wrong `is_routine = true` classification is papered over
downstream: the untargeted `CX::Return` reaches
`resolution_call_sub.rs:1060`'s non-routine arm — which keys off `data`'s
own block-ness (`data.is_bare_block || !cc.is_routine`), not the re-compiled
chunk's flag — and is stamped with the captured `__mutsu_callable_id`. So

```raku
sub run5() {
    class C5 { method m() { say "orig"; "o" } }
    C5.^lookup('m').wrap(-> |c { say "wrap"; return "R" });
    say C5.new.m; say "run5-end"; return "run5-normal";
}
say run5();
```

answers `wrap / R` in both — correct, by a different route. The masking is
what makes (a) look like an isolated `.wrap()` quirk instead of a general
classification loss.

## 2. Decision

**A Block's `is_routine` / `lexically_in_routine` classification is fixed at its
definition-site compile and travels with the callable. The block-value carrier
must read it, never re-derive it.**

Concretely:

1. `SubData` / `CompiledCode` records the definition-site pair
   (`is_routine`, `lexically_in_routine`) as computed by
   `compile_closure_body_with_routine_flag`. `CompiledCode::is_routine` already
   exists and is already read at two closure boundaries
   (`vm_closure_dispatch.rs:866`, `resolution_call_sub.rs:1061`) — this
   extends the same recorded fact with its `lexically_in_routine` companion and
   makes it the *only* source for the re-compile.
2. `compile_block_value_opts` takes the classification as an argument rather
   than sampling `self.routine_stack`. Its callers supply it:
   - the closure-body carrier (`eval_block_value_inner` /
     `compile_block_value_cached`) passes the `SubData`'s recorded pair;
   - the EVAL-unit caller keeps its own derivation, which is ADR-0037's
     subject and is unaffected by this ADR;
   - a caller with no owning callable (a genuinely ad-hoc body) keeps today's
     dynamic answer as an explicit, named fallback rather than an implicit one.
3. The classification joins `carrier_compile_ctx_key`
   (`resolution_eval.rs:216`) so the compile cache cannot serve a chunk
   compiled under the other classification. This is the same cache-key
   discipline ADR-0037 §2.3 imposes on its own context field, and for the same
   reason: today the key is derived from ambient state that the classification
   is also derived from, so the two happen to agree; once the classification
   stops being ambient, the key must name it.

The downstream mechanisms need no change. `ReturnFromNonRoutine(true)` already
re-targets correctly, `ReturnFromNonRoutine(false)` already throws with the
right class, and the decline-if-not-my-target logic at every routine boundary
(`vm_call_named_inner.rs:326-343`, `vm_method_dispatch.rs:743-751` / `:1726-1735`,
`resolution_call_sub.rs:1060-1081`) already honours a stamped target. This ADR
only stops the classification being lost on the way to them.

## 3. Alternatives considered and rejected

**(a) Narrow the predicate — replace `!self.routine_stack.is_empty()` with
`enclosing_routine_exists()` for the non-EVAL branch too.** This is what the
existing comment explicitly warns against, and the warning is right: an
anonymous `sub` pushes a *block* frame, so `enclosing_routine_exists()` would
answer `false` for it and turn its perfectly legal `return` into a throw. More
fundamentally it keeps answering a dynamic question in place of a lexical one,
so it would still get (a) wrong whenever some routine happens to be on the
stack. Rejected as the "correct only under an incomplete analysis" shape
CLAUDE.md's gain/risk doctrine names as the *risky* route.

**(b) Do not re-compile closure bodies at all — always run the definition-site
chunk.** Architecturally the cleanest statement, and it would dissolve this ADR
along with several siblings. Rejected as far larger than this decision: the
carrier exists because a closure body's compile depends on ambient context the
definition site does not always have (package scope, `$?DISTRIBUTION`, seeded
sigilless params, prebound placeholders — `resolution_eval.rs:138-155`), and
retiring it is a campaign in its own right. Recording the classification is the
slice that makes *this* fact carrier-independent without taking that on.

**(c) Fix it downstream — teach the `.wrap()` invocation path to throw when the
wrapper block has no captured `__mutsu_callable_id`.** Rejected: it treats the
one visible symptom, leaves every other carrier-invoked block misclassified,
and re-encodes a lexical property as a runtime absence check at a single call
site. It is also demonstrably not where the information is: the compiler had
the right answer and discarded it two frames earlier.

**(d) Do nothing — the enclosing-Routine case already behaves correctly.** It
behaves correctly *by masking* (§1.2(b)): the classification is wrong and a
downstream stamp happens to repair it. That is exactly the band-aid-over-a-
wrong-mechanism shape this repo's doctrine counts as risk, and it leaves the
no-enclosing-Routine case silently wrong.

## 4. Performance

None of this is on a hot path. The classification is two `bool`s recorded on a
structure that already exists, read once per carrier compile — and a carrier
compile is already the expensive path (it compiles an AST). The
`carrier_compile_ctx_key` gains two bits; no additional cache misses are
expected, since the classification is stable per callable and therefore
constant across that callable's cache entries.

## 5. Implementation plan

### Slice 1 — record the definition-site classification

- `compile_closure_body_with_routine_flag`
  (`src/compiler/helpers_sub_body.rs:1312`) already receives the pair; store it
  on the produced `CompiledCode` beside the existing `is_routine`.
- No behaviour change yet. Pin: a Rust unit test asserting the recorded pair
  for a pointy block, a bare block, an anonymous `sub`, and a named `sub`.

### Slice 2 — the carrier reads it instead of sampling the stack

- `compile_block_value_opts` (`src/runtime/resolution_eval.rs:128-134`) takes
  the classification; `eval_block_value_inner` /
  `compile_block_value_cached` thread the owning `SubData`'s recorded pair
  through; the ad-hoc-body fallback is named explicitly.
- Add the classification to `carrier_compile_ctx_key`
  (`resolution_eval.rs:216`).
- Pin: `t/` regression for §1.2(a) (a `.wrap()` wrapper block with no enclosing
  Routine dies with `X::ControlFlow::Return`) plus the four already-correct
  shapes of §1.2 (`tmp/v12`, `tmp/v15`, `tmp/v16`, and the enclosing-Routine
  `run5` case) so the fix cannot regress them.
- Must stay green — this slice changes the answer to a predicate that gates
  `return`'s compilation in every carrier-invoked body, so it is the
  high-blast-radius one: `roast/S04-statements/return.t` (**test 15 is the
  recorded reason `enclosing_routine_exists()` exists at all**,
  `src/runtime/accessors_stack.rs:19-25`), `roast/S06-advanced/return.t`,
  `roast/S06-advanced/wrap.t`, `t/wrap.t` and the wrap/`callsame` corner
  (14 files), plus full CI.

### Slice 3 — residue

- Audit the remaining `compile_block_value_opts` callers for other ambient
  facts re-derived per compile (the `scope` / `enclosing_package` derivation at
  `resolution_eval.rs:140-149` is the obvious neighbour) and record whichever
  of them are lexical properties in the same way, or note explicitly that they
  are genuinely dynamic.
- Retire the origin ticket per the `todo/` lifecycle.

## 6. Out of scope

- `nextsame`/`nextwith`'s tail-call signal not being a real `CX::Return`. That
  is an independent, verified, one-line-per-site defect with its own ticket
  (`todo/tickets/nextsame-tail-call-is-not-a-real-return-signal.md`); it is
  *not* blocked by this ADR and this ADR is not blocked by it. The two were
  filed together only because the same repro exposes both.
- `EVAL ..., context => $frame` and the light-dispatch-path routine frames —
  ADR-0037.
- Deep `CALLER::CALLER::` / `callframes()` chains — ADR-0035.

## 7. Implementation status

**Slices 1 and 2 shipped together** ([#9892](https://github.com/tokuhirom/mutsu/issues/9892),
`news/2026-10/block-routineness-is-a-definition-site-property.md`):

- `CompiledCode::lexically_in_routine` records the definition-site half beside the existing
  `is_routine` (`compile_closure_body_with_routine_flag`). The pair travels as
  `resolution_eval::BlockRoutineness`.
- `compile_block_value_opts` takes an `Option<BlockRoutineness>` parameter (a parameter, not a
  `pending_*` field). `call_sub_value`'s closure-body carrier passes the `SubData`'s recorded pair;
  an EVAL unit keeps ADR-0037's derivation; a body with no owning callable (regex code blocks and
  closure interpolation, `where` clauses run by name, grammar actions) keeps the dynamic answer.
- **Deviation from §2: only the `return` half moves.** `Compiler::is_routine` turned out to carry a
  second meaning on a recompiled body — "this body runs as a scope activation" — which
  `binds_lexsub_free_vars` (a lexical `sub` binding its free variables per activation, #11238),
  scoped `my TYPE $x` constraints and the ENTER/LEAVE phaser scope all read. Replacing it with the
  definition-site answer broke those (a lexical sub inside a `supply` block stopped seeing its
  block's `@order` from a worker thread). So the carrier keeps setting `is_routine` /
  `lexically_in_routine` to the ambient answer and hands the definition-site pair to the new
  `Compiler::return_routineness`, which only `Stmt::Return`'s emission
  (`Compiler::return_is_routine` / `return_lexically_in_routine`) and the closures nested in that
  body read. Untangling the activation meaning from `is_routine` is part of the Slice 3 audit.
- `CarrierCompileCtxKey` keys on both: the ambient `in_routine` and the owned body's
  `return_routineness` (§2.3).
- Every site that turns an escaped `return` signal into `X::ControlFlow::Return` (out of dynamic
  scope) now attaches a backtrace (`Interpreter::dead_return_error`): a lazily-forced `.map`
  block's `return` reaches that path now that its classification is correct, and rakudo reports a
  backtrace there too.
- The inline map/grep compile (`compile_loop_block_cached`) reads the origin chunk's
  `lexically_in_routine` the same way, keeping its stack sample only for a block with no
  `CompiledCode`.

Pinned by `t/routines/closure/wrap-block-return-definition-site.t` (§1.2(a) dies, §1.2(b)'s
enclosing-sub case, the already-correct direct-call shapes, a wrapper `sub`, an anonymous `sub`,
and a `return` from a map block). The roast files §5 names (`S04-statements/return.t`,
`S06-advanced/return.t`, `S06-advanced/wrap.t`) stay green.

Slice 3 (auditing the other ambient facts the carrier re-derives — `scope`/`enclosing_package`
foremost) is [#11675](https://github.com/tokuhirom/mutsu/issues/11675).

## 8. Stored regex return targets

[#20395](https://github.com/tokuhirom/mutsu/issues/20395) extends Slice 3's
definition-site routine-context stamp with the identity of the routine
invocation that owns a regex literal's embedded `return`. The literal captures
that id when evaluated, and the match-time code forwards it on an otherwise
untargeted `CX::Return`. Routine boundaries can then decline a signal belonging
to an outer invocation. If the defining invocation has already exited, the
signal becomes a catchable `X::ControlFlow::Return` before it leaves the regex
engine. A nested block uses its recorded lexical return target rather than the
routine that happened to call the block.

## 8. Slice 3a: fallback routine compile seeds

The original `call_sub_value` route through `eval_block_value_inner` no longer
exists: code values now run their compiled bytecode. In particular, a `.wrap`
block defined in another package keeps its definition-site `$?PACKAGE` on both
rakudo and mutsu. `eval_block_value_cached_for_site` currently has one call
site, regex code evaluation, which has no owning code object. Thus a wrapper's
package no longer needs a carrier recompilation fix.

The fallback route for a user routine still compiles its body afresh. It used
two `Interpreter` fields, `pending_eval_sigilless` and
`pending_eval_placeholder_params`, to hand parameter names to that compiler.
They are definition-site facts of the routine, not ambient facts of the
interpreter. The fallback now builds `CarrierCompileSeeds` from its own
`FunctionDef` and passes it through the body compiler and cache-key construction
as an argument. PRE/POST phaser bodies receive the same seeds. A nested
fallback invocation therefore cannot replace the outer invocation's names.

The remaining Slice 3 audit concerns the scope and distribution chosen for
unowned ad-hoc bodies (regex code, `where` and other interpreter fallback
sites), and the activation meaning of `Compiler::is_routine` described in §7.

## 9. Slice 3b: package of a stored regex's embedded code

An `rx/ <{ $?PACKAGE.^name }> /` literal created in package A and matched
from package B used B while compiling its code body. Rakudo uses A. The body
is an unowned carrier input at match time, but its regex value owns a captured
definition-site scope. The literal's compiled chunk now stamps its package in
that scope beside the already captured defining unit. It also captures the
distribution visible when the literal is created, including an explicit Nil
when there is none. The regex evaluator switches to the captured package while
running embedded code; the carrier compiler and its cache key use the package
and distribution stamps rather than the match site's ambient values.
Adverb-bearing and ordinary regex values take the same
route; the one-op smartmatch optimization constructs the regex closure when
the pattern carries code, so it cannot skip the stamp. A named subrule called
inside that regex still needs its own match-time package scope: matching
`rx/<G::named>/` from another package leaves `$?PACKAGE` in `G::named` at
the match site's package even though the rule resolves under `G`. That is a
separate remaining part of the Slice 3 package audit.

The scope of other unowned bodies remains dynamic: a `where` expression,
signature default or registration-time expression does not carry a regex
literal's definition-site package. The remaining named Slice 3 audit is the
activation meaning of `Compiler::is_routine` (§7).

## 10. Slice 3c: package of code in a named subrule

A stored regex literal in package H can call a rule in grammar G from package
I. The rule's embedded code must compile under G: `$?PACKAGE.^name` inside
`G::named` is `G`, on Rakudo, independently of the literal and caller packages.
The anchored single-subrule matcher already switched the current package to G
while measuring and matching each candidate, but the carrier compiler read
the outer regex's `regex-package` env stamp first and used H. Switching the
current package alone therefore could not fix the body.

The candidate scope now sets the carrier's package and distribution stamps to
the named rule's defining package for the duration of its match, then restores
the outer literal's stamps. A candidate carries its declaration package
separately from its dispatch package: an inherited `Base::named` reached through
`Child` dispatches nested calls through `Child` but compiles its own code under
`Base`. An eager named call starts a fresh inner regex VM, so that boundary is
`subrule_candidate_ends`; a compiled subrule frame instead carries the
declaration package to its code and interpolation ops. This preserves the outer
regex's definition-site context after the call.
`t/regex/regex-named-subrule-lexical-package.t` pins direct, nested and
inherited calls, interpolation and assertion code, and the restoration case
against Rakudo.
The remaining named Slice 3 audit is the activation meaning of
`Compiler::is_routine` (§7).

## 11. Slice 3d: activation audit

The owned-body carrier described in §7 is no longer called. An owned closure
now runs its definition-site bytecode directly; `eval_block_value_cached_for_site`
has only the regex interpolation caller, which has no owning `CompiledCode`.
The remaining carrier compiles EVAL units and bodies without owning compiled
code (including fallback routines). An ad-hoc body uses the live frame for both
`return` and activation; EVAL uses its separate context rule from ADR-0037.
There is no compiled-closure body in which the two answers can disagree.

The compiler's activation consumers were audited: per-activation lexical-sub
aliases, scoped type constraints, ENTER/LEAVE scope, routine-scoped free names,
lexical stash specials, tail decontainerization and `OUTERS`/`CALLERS` routing.
They still read `is_routine` or `lexically_in_routine` in their respective
compiled bodies. Since an owned closure is no longer recompiled under an
ambient frame, the carrier-specific `return_routineness` override and its
cache-key component are dead state and have been removed. The map/grep inline
compiler still takes the callback's definition-site
`CompiledCode::lexically_in_routine`, and its cache key retains that input.

The live regex path exposed two gaps. First, a regex literal owns a captured
definition-site scope even without a `CompiledCode` for each embedded code
block. Sampling the match-time routine stack made a literal defined in
mainline acquire its caller's return target. The literal now stamps its
definition-site routine context beside the package and distribution stamps;
the carrier reads it when compiling the embedded code. A named subrule's code
uses that rule's own non-Routine context, restoring the caller literal's stamp
afterward. Second, regex evaluators treated a returned `RuntimeError` as the
block's value or silently discarded it. They now park that control signal
just as they park a `die`;
the match entry point re-raises it after unwinding the regex engine.
`t/routines/carrier-routine-scope.t` checks the live fallback, action,
assertion, interpolation and quantifier code, and an owned closure's lexical
answer against Rakudo.
The §7 exception has thus been retired, completing #11675's activation audit.
A stored regex still needs its defining routine's callable identity: its
`return` must bypass an intervening routine while the target is live, and
become a catchable dead-routine error after the target exits. That distinct
target-identity gap is tracked in [#20395](https://github.com/tokuhirom/mutsu/issues/20395).
