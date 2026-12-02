# ADR-19873: A routine-nested sub reaches its free variables through a static link

- **Status**: Proposed
- Date: 2026-12-02
- Issue: [#19873](https://github.com/tokuhirom/mutsu/issues/19873); found on
  [#8673](https://github.com/tokuhirom/mutsu/issues/8673) (JSON::Fast encode)
- Relates to: mutsu#9111 and mutsu#10114 (`compiler/lexsub_aliases.rs`,
  `vm/vm_lexsub_aliases.rs`), mutsu#17971 (`vm/vm_lexsub_free_cache.rs`),
  [ADR-0024](0024-mainline-lexicals-for-named-subs.md) (mainline / bare-block subs' capture buckets)

## Decision question

Should a call of a sub declared inside a routine find its free variables through a **static
link**, a reference to the declaring activation's alias cells handed to the call, instead of
by name through the **dynamic** env chain of its callers?

| | Static link (proposed) | Dynamic walk (today) |
| --- | --- | --- |
| Semantics | Lexical, as rakudo: the sub sees the activation that declared it | Whichever frame of the caller chain bound the alias first |
| Cost per first read of a name in a call | O(1) | O(d), d = env frames between the callee and the declaring frame; grows with recursion depth |
| Special cases needed | Fewer: the walk's guards (`frame_capture_holds_name`, same-name shadowing) become link rules | `frame_capture_holds_name`, the "several declarations share a name, the bound one answers" rule, `lexsub_latest_cells` for escaped subs |
| Risk | A new piece of frame state, and every call path that reaches a routine-nested sub must pass the link | None new |
| Work | A staged migration (section 5) | — |

## 1. Context

A sub declared inside a routine reads its free variables through a hidden alias local,
`__mutsu_lexsub_<sub>_<var>`:

```raku
sub to-json(\obj) {
    my str @out;
    sub jsonify(\o) { … nqp::push_s(@out, …) … }
    jsonify(obj)
}
```

- **Binding the alias.** Each execution of the declaration (hoisted and in-sequence) binds the
  alias to the variable's cell in the declaring frame (`bind_lexsub_free_aliases`).
- **Reading through it.** A call finds the alias **by name**: the first `GetLexFree` of each name
  in a call runs `lexsub_alias_binding`, which runs `env.get_sym(alias)`. That walk starts at the
  callee's env overlay and goes through every caller env until it reaches a frame that bound the
  alias.

The walk is correct, but it is dynamic resolution standing in for lexical resolution.

- **Cost.** It scales with the call depth. JSON::Fast's encode recurses
  `jsonify` → `unpretty-associative` → `jsonify`. `lexsub_alias_binding` costs 2.9M Ir per
  workload (10,080 lookups, ~290 Ir each). Env walks cost 4.4M in total, about 2% of the
  workload, which is still 1.09x slower than rakudo.
- **Rules.** Because the answer depends on who called, the mechanism carries rules that only
  exist to make a dynamic walk give the lexical answer:
  - a call through a code object that captured the name declines the alias
    (`frame_capture_holds_name`);
  - several same-named declarations each bind an alias, and "the one bound in the live env
    chain answers";
  - an escaped sub (`is export`, an `our` alias) falls back to `lexsub_latest_cells` when no
    alias is in the chain (mutsu#10114).
- **No cheaper fix.** A per-frame memo inherited from the caller (the first design on #8673)
  does not help the common sibling-recursion shape. Sharing a cell between siblings by variable
  name is unsound under the walk, because an intermediate frame that declares another sub of
  the same name changes the walk's answer.

### How rakudo resolves it

In rakudo each code object has a **static outer**. MoarVM resolves an outer lexical by
following the frame's `outer` chain, fixed when the closure was captured, never the caller
chain. A named sub declared in a routine is `capturelex`ed when the declaration runs: its outer
becomes the running activation of the declaring routine. Every later call of the sub, from
anywhere, resolves free variables in that activation. A call of a sibling sub from inside the
first one uses the sibling's own outer, which is the same activation because both were
captured by it. A closure (`-> { … }`, `{ … }`) is cloned per evaluation (`p6capturelex` /
`takeclosure`) and carries its own outer.

## 2. Decision (proposed)

### D1. A call of a routine-nested sub carries a static link

A **static link** is a reference to the alias cells of one activation of the declaring routine:
the values of that frame's alias slots for the subs it declares. A frame running a
routine-nested sub holds the link it was called with. The first `GetLexFree`/`GetGlobal` of a
free variable reads the cell from the link, an indexed load, and no longer walks the env.

The call that enters the sub decides the link:

1. **From the declaring routine's own code** (`to-json` calling `jsonify`): the running
   frame's alias slots.
2. **From a sibling sub declared in the same routine** (`unpretty-associative` calling
   `jsonify`): the caller frame's own link. Both subs are lexically inside the same routine, so
   their static outer is the same activation. This is known at compile time from the subs'
   declaring scope.
3. **From the sub itself, recursively:** as 2.
4. **From anywhere else**, which means an escaped sub: an `is export` import, an `our` alias, a
   code object stored and called later. The link is the one the latest execution of the
   declaration recorded. That is rakudo's `capturelex` and today's `lexsub_latest_cells`
   (mutsu#10114).

### D2. The link is lexical, so the walk's rules retire

A call through a code object that holds its own captures uses the link captured with the code
object, so `frame_capture_holds_name` needs no special case for aliases.

Same-name shadowing (`my sub f` declared again in a nested scope) is decided at compile time.
The call site names the declaration it resolves to, and the link comes from that declaration's
declaring scope.

## 3. Interactions

- **Closure cloning.** A closure that calls a routine-nested sub captures the link at clone
  time, as it captures today's alias local (ADR-0024 folds the alias into its capture set). The
  closure keeps the activation it was cloned in, which is rakudo's behaviour and mutsu's today.
- **Re-bound lexsubs.** `&jsonify := …` or a second `my sub jsonify` in an inner scope is a
  different declaration, with its own declaring scope and its own link source. A `:=` rebind of
  a free *variable* seats the new binding inside the shared cell (unchanged), so a link sees it.
  `free_var_rebinds` keeps rebinding bodies on the cell path, as today.
- **`EVAL`.** Code compiled by `EVAL` inside the sub resolves names through the runtime env, by
  name, so it still sees the sub's free variables. The link is an additional fast path for code
  the compiler compiled, not a replacement for the env. The env keeps the alias locals for
  `EVAL`, `OUTER::`, `CALLER::` and `::('$x')`. D1 changes only where the compiled reads look
  first.
- **`OUTER::` / `CALLER::`.** `OUTER::<$x>` from the sub means the declaring activation, which
  is exactly the link. `CALLER::<$x>` means the dynamic caller, which stays the env walk and is
  unaffected. The `reflective_name_access_possible` / `caller_frame_read_possible` latches
  already make such programs keep the by-name mirrors.
- **Threads.** A link is per call and read-only after the call starts. The cells it names are
  the shared `ContainerCell`s the aliases hold today, under ADR-12814's rules.

## 4. Consequences

- The first read of each free variable in a call is O(1). `lexsub_alias_binding`'s walk and its
  O(d) cost leave the common path, and encode loses about 2.9M Ir per workload, ~1.3%.
- `RoutineFrame` gains a link field. Per [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) it belongs to the routine-stack subsystem,
  not `Interpreter`. Every call path that can enter a routine-nested sub fills it, and a missing
  link falls back to today's walk. A missed path is therefore slower, never wrong.
- The walk remains the fallback, so the migration can land path by path.

## 5. Migration plan

1. Add the link to the frame record. The light and frame-lexical call paths (`exec_frame_lexical_call`,
   `call_compiled_function_positional_light`) fill it for cases D1.1–3, and
   `lexsub_alias_binding` reads it before walking. Debug builds assert that link and walk
   agree.
2. Fill it for escaped subs (D1.4) from the latest-activation record. `lexsub_latest_cells`
   becomes the link's source instead of a fallback table.
3. Once every path fills the link and the debug assertion has run over the suite and roast,
   retire the alias walk for compiled reads. Keep the alias locals in the env for `EVAL` and the
   pseudo-packages.

## 6. Alternatives considered

- **Per-frame memo inherited from the caller** (#8673 design note): sound only for a direct
  self-recursion, and misses the sibling-recursion shape.
- **A cheaper walk** (a cached chain position): the walk's answer depends on frames that come and
  go, so any cache has to re-validate them, which costs about what it saves.
- **Leaving it:** keeps a cost that scales with recursion depth, and the dynamic-scoping rules.

## 7. Open questions

- Whether the link should be the whole alias-slot vector of the declaring frame (one pointer),
  or a per-sub slice (smaller, but built per call).
- Whether D1.4's latest-activation link should follow rakudo for an escaped sub called after its
  declaring routine has returned: the outer is the last activation, still alive through the
  link. Today's `lexsub_latest_cells` already behaves this way.
