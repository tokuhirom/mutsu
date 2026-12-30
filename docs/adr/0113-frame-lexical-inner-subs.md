# ADR-0113: A call-only `my sub` in a routine body is a frame lexical, not a registry entry

- **Status**: Accepted (2026-09-23); first slice implemented in the same PR as the decision
  (see "Implementation status").
- **Context**: [#9103](https://github.com/tokuhirom/mutsu/issues/9103) (follow-up to #9081,
  #9073, parent #8673).

## 1. Problem

A `my sub` declared in a routine body is lexical to that body. mutsu implemented the
lexical scope on top of the one program-global routine registry:

1. every call of the enclosing routine executed the declaration's `RegisterDecl` twice
   (the hoisted registration and the in-sequence one), each installing the inner sub into
   the registry and invalidating the name-keyed resolution caches (`fn_resolve_gen`);
2. the call snapshotted the whole routine registry on entry and restored it on return, so
   the next call started over;
3. the declaration set `CompiledFunction::has_inner_subs`, which bars the enclosing routine
   from the positional-light, light, OTF-cache and TRIR call paths;
4. each call to the inner sub resolved its name through the registry, whose generation had
   just moved, so none of the generation-tagged memos helped.

On a microbenchmark (a two-line routine declaring a one-line inner sub that it calls twice)
the enclosing routine cost 71.4K instructions per call against 12.7K for the same code with
the inner sub hoisted to file scope. `RegisterDecl` alone was 40% of the program. The same
shape is JSON::Fast's `unjsonify-string` / `fetch-codepoint`.

## 2. Decision

When the enclosing routine body provably does **nothing with the inner sub except call it
by its bare name**, the inner sub is bound as a *frame lexical*:

- **It never enters the registry.** Its `RegisterDecl` still runs, but it only derives the
  routine's definition — once per interpreter, through the ordinary registration inside a
  registry snapshot/restore, so every check and signature normalization a declaration
  owes is still performed — and memoizes it in
  `Interpreter::frame_lexical_routines`. Every later execution is one table probe.
- **Its call sites are resolved at compile time.** Each chunk that calls it lists it in
  `CompiledCode::lexical_routines`. The `CallFunc`, `CallFuncNamed`, `ExecCall` and
  `ExecCallPairs` handlers consult that table before any name-keyed resolution or cache,
  and dispatch straight to the routine's compiled body through the fast, positional-light,
  light or named call path, whichever the callee is eligible for. The opcodes themselves
  are unchanged, so the JIT needs no change either.
- **The enclosing routine keeps its light call paths.** A frame-lexical declaration no
  longer counts toward `has_inner_subs` or `declares_inner_routines`, so the body takes the
  positional-light path and no registry snapshot is taken. The `RegisterDecl` op stays in
  the body, which keeps every local of the enclosing frame env-synced
  (`compute_needs_env_sync`'s "defines a lazy body" rule) — the inner sub still reads the
  enclosing routine's lexicals by name, exactly as before.
- **The memo key is compile-time data**: the routine's name, the package its compiled
  body was keyed under, and that body's fingerprint (`FrameLexicalRef`). The declaration and
  every call site carry the same triple, so they agree without consulting any registry, and
  compiled-function key renames during import cannot desynchronize them.

### What "provably only called" means

Decided by `compiler/frame_lexical_routines.rs` after the routine body is compiled:

- The declaration itself is plain: not `multi`, no computed name, no traits, not
  exported, no `is rw`/`is raw`, no alternate signatures, not the body's final statement
  (whose value is the `&name` code object), a plain identifier that no builtin answers to,
  declared once in the body, parameters carrying only `copy`/`rw`/`raw`/`readonly`.
- The body's AST, serialized, mentions the name only as the callee of a `Call` node, as
  the declaration, as a bare `&name` read (`CodeVar`, slice 3), or as the name of a
  scalar variable or parameter (`$name` is `name` in the AST, a different symbol than
  `&name`; slice 3). Any other mention — `&name` bound or declared as a variable,
  `&name(...)`, a qualified `Pkg::name`, a string literal, a bare word — disqualifies
  that name. Any `EVAL`, symbolic or indirect lookup, pseudo-package
  (`MY::`, `OUTER::`, `CALLER::`, ...), `callframe`, `&?ROUTINE`, dispatcher redispatch
  (`samewith`, `callsame`, ...) or lexical type declaration disqualifies every name in the
  body.
- The compiled bytecode agrees: every op that names the routine is a bare call in the
  body, one of its closures, or a routine declared in it, and no body stashed in a
  `stmt_pool` for run-time compilation mentions it. A closure literal's pool slot is
  exempt when every op creating it carries its compiled chunk (slice 2): several
  runtime paths compile such a closure's AST again instead of running that chunk, and
  those fresh chunks inherit the call table (see "Implementation status").
- The routine has no `state`/`once` storage and is not `is cached`: that storage is keyed by
  the registration clone the routine no longer gets.

Anything outside the proof keeps the registry-based behaviour unchanged.

## 3. Rejected alternatives

- **Keep registering, make the churn cheaper.** Every layer of the per-call install is
  already memoized (`prepared_fn_defs`, the idempotent re-registration path, the per-key
  invalidation of #8314). What remained was structural: a lexical scope implemented as a
  global table that is written and rolled back on every call.
- **Bind `&name` in the frame's env and resolve bare calls through it.** A `&name` value
  created at the hoisted declaration captures the env of the body's entry, before the body's
  own `my` declarations run, so a first-class `&name` that escapes would read stale
  captures. The call-only restriction removes the need for a code object at all; a
  first-class `&name` keeps the registry path until a later slice gives it one.
- **A new opcode for lexical calls.** It would have to be taught to the JIT and duplicate
  the argument marshalling of four call opcodes; a per-chunk table consulted by the
  existing handlers needs neither.

## 4. Consequences

- The name-keyed dispatch caches can no longer be poisoned by an inner sub: a frame-lexical
  call never reads or fills them, so a same-named package routine on either side of the
  call is unaffected.
- An inner sub that is used as a value (`&name`, returned, passed to `.map`) took the
  registry path until slice 3 gave it a code object whose captured env is taken at the
  point of use (see "Implementation status").
- Known and unchanged: a closure that escapes its routine and then calls an inner sub reads
  the inner sub's free variables from the caller's env, not from the routine's frame. That
  is a pre-existing gap of the dynamic free-variable resolution of named inner subs; it is
  neither introduced nor fixed here. (Fixed since by
  [ADR-0114](0114-routine-nested-sub-free-var-aliases.md), mutsu#9111.)

## Implementation status

- Slice 1 (this ADR's PR): call-only inner subs of `sub`/`method` bodies compiled through
  `Compiler::compile_sub_body`. Callgrind, per unit of input: the microbenchmark of §1
  went from 71.4K to 19.8K instructions per call of the enclosing routine (hoisted: 12.7K);
  the #9103 `from-json` repro from 541K to 444K per string (-18%).
- Slice 2: calls from inside the routine's closures. Slice 1 disqualified a name that any
  closure literal's stashed AST mentioned, because the inline `map`/`grep` path, sequence
  generators and the carrier `eval_block_value`/`compile_block_raw` family compile a
  closure's body again from its AST and would have compiled the call without the table.
  Those recompiles now inherit it: `compile_loop_block_cached` and the sequence
  generator from the closure's own chunk, the carrier compiles through
  `Interpreter::frame_lexical_closure_bodies`, which every closure-creating op fills
  (keyed by the shared body `Arc`'s address, the `Arc` kept alive by the entry) when its
  chunk's `CompiledCode::lexical_subtree` is set. Over the vendored modules and zef this
  took every "called only from a closure" rejection to zero (18 -> 26 distinct
  frame-lexical inner subs), among them the SHA-1/SHA-2/RIPEMD round helpers of `Digest`, whose
  `sha1`+`sha256` of a 9 KB string went from 4.2 s to 3.7 s (-12%, release, wall clock).
- Slice 3: a frame-lexical code object for an inner sub used as a value (`&name`). The
  AST scan accepts a `CodeVar` node naming the routine, and the bytecode scan counts a
  `GetCodeVar` of its bare name as a use the lexical table serves, so such a chunk lists
  the routine in `lexical_routines` like a call site does. `FrameLexicalTarget` keeps the
  definition registration derived, and `GetCodeVar` builds the code object from it
  (`sub_value_from_function_def`, the same builder a registered routine's `&name` goes
  through), capturing the env at the point of use — which is where §3's objection to an
  env-bound `&name` does not apply: the value is built when it is read, not at the
  hoisted declaration. The declaration plan carries `frame_lexical_value`, and each
  execution of such a declaration mints the routine's callable identity in the frame's
  env, as registration did, so every `&name` read in one activation is the same object
  and each activation a new one. Two guards keep the observable behaviour: a bare call
  steps aside to the ordinary dispatch while a wrapper installed through `&name.wrap`
  is active (wrappers intercept by name), and everything the proof of §2 rejects
  (`&name` bound as a variable or parameter name, `&name(...)`, a qualified name,
  dispatcher redispatch) still keeps the registry path.
  The same slice stops a scalar variable or parameter of the routine's name from
  disqualifying it: the AST scan accepts it in `Var`, `VarDecl`, `Assign`, `AssignExpr`,
  `MarkReadonly`, `MarkBoundContainer` and parameter-name position, and the bytecode scan
  skips a by-name variable op (`CompiledCode::op_name_const_idx`) whose constant is the
  bare name. That was what kept JSON::Fast's `from-json-changed`/`to-json-changed`
  (`sub EXPORT` holds `$from-json-changed` beside `&from-json-changed`) out, and both are
  frame lexicals now. Of the five value-used inner subs the vendored corpus had,
  zef's `dir-delete` (`*.&dir-delete`), Slangify's inner `EXPORT` and Template::Mustache's
  `pragma` are still rejected by other clauses of §2. None of the five is on a hot path:
  the gain is that a lexical routine keeps one mechanism whether or not it is used as a
  value.
- Slice 4 (2026-12-30, #25495): `my multi` families. A family whose every candidate
  passes the proof of §2, and which is only called by its bare name from the routine's own
  body, carries one `FrameLexicalRef` for all its declarations (its fingerprint folds the
  candidates'). A family in an EVAL, or with a parameter typed by a type capture or a role
  parameter, keeps the registry path: its ranking differs between runs of one text. The first entry of the process registers the candidates once, reads the
  ranked candidate list back and rolls the registry back; that `LexicalFamily`
  (`vm/vm_lexical_multi.rs`) is kept for the process and later entries only bind the scope (a family that extends one another running routine may
  have declared is derived again by each entry).
  A call picks its winner from the kept list, remembered per argument types unless a
  candidate looks at the value. Junction and `Proxy` arguments, and families that extend an
  outer one in a way the list cannot answer, still go by name with the family registered for
  the duration of the call. Memory: one entry per declaring routine, bounded by the program
  text, in place of registry entries rebuilt on every activation.
