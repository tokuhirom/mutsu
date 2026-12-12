# ADR-21159: `p6staticouter` through a static-code descriptor chain

- **Status**: Accepted (2026-12-12; maintainer decision:
  https://github.com/tokuhirom/mutsu/pull/21161#issuecomment-7644813931). Supersedes
  ADR-11504 §2.3 (option B, the weak child→parent chunk link).
- **Issue**: [#21159](https://github.com/tokuhirom/mutsu/issues/21159) (op issue
  [#11505](https://github.com/tokuhirom/mutsu/issues/11505), campaign
  [#11488](https://github.com/tokuhirom/mutsu/issues/11488))
- **Related**: ADR-11505 §2.6 (the observable behaviour), ADR-11504 §2.1 (`forceouterctx`'s
  static-outer check uses the same link)

## 1. Context

ADR-11505 §2.6 fixed what `nqp::p6staticouter($do)` answers: a code object for the code the
given code was declared in (its static outer), whose `nqp::getcodename` is the enclosing
routine's name, or `<unit>` at the top, chained through the outer units. Two calls do not answer
the same object. ADR-11504 §2.3 chose how a chunk reaches its enclosing chunk: option B, a
`Weak<CompiledCode>` from each child chunk to its parent, set when the parent is wrapped in an
`Arc`, answering `nqp::null` once the parent is dropped.

Mapping the compiler and VM for the implementation (2026-12-12) found three facts that B
depends on and that do not hold:

1. **The mainline chunk has no `Arc`.** The program's unit is compiled to an owned
   `CompiledCode` and run by reference (`src/runtime/run.rs`: `compiler.compile(&body_main)`,
   then `run_top(&code, …)`); so are a module's mainline (`compile_module_mainline`,
   `src/runtime/module_bytecode.rs`) and `run_block_raw`'s units. A top-level routine's parent
   is exactly the chunk with no `Arc` to point a `Weak` at, so the most common answer,
   `<unit>`, has nothing behind it. Wrapping every unit in an `Arc` changes how the VM holds its
   running code everywhere a unit is run.
2. **Parents are deep-cloned after their children exist.** Compiler post-passes clone a routine
   and then `Arc::make_mut` its still-shared code (`unit_hidden_lexicals` in
   `src/compiler/mod.rs`, `lexsub_aliases.rs`, `frame_lexical_routines.rs`,
   `frame_lexical_inherit.rs`, which runs after compilation), and source-file stamping
   (`CompiledCode::stamp_source_file`, `CompiledFns::stamp_code_source_file`) does the same. A
   clone keeps the children's `Arc`s, so each child's `Weak` still names the *old* parent, which
   is then dropped or stale. B would have to re-point every child after every such clone.
3. **A named routine has no structural parent.** Named subs and methods live in a flat
   `CompiledFns` table that `import_compiled_functions` copies to every enclosing level; the
   parent chunk only holds the routine's key in a `CompiledSubDeclPlan` /
   `CompiledMethodDecl`. Precompilation encodes each table separately and decodes each routine
   lazily (`LazyFn`) as an independent copy, so a parent back-reference cannot be re-linked
   in-stream.

What the op needs from the parent is small: its name, its own outer, and an identity that
ADR-11504 §2.1's `forceouterctx` check can compare. None of that needs the parent's bytecode.

## 2. Decision

**Option D: a compile-time descriptor chain.** Each `CompiledCode` carries

```rust
pub(crate) struct StaticCodeInfo {
    /// Minted at compile time; kept by the precomp codec, so identity survives
    /// clones, `make_mut` and a decode.
    pub(crate) id: u64,
    /// `nqp::getcodename` of this code: the routine's name, `""` for a block,
    /// `<unit>` for a unit's mainline.
    pub(crate) name: Symbol,
    /// The descriptor of the code this one was declared in; `None` above a unit.
    pub(crate) outer: Option<Arc<StaticCodeInfo>>,
}
```

as `static_info: Arc<StaticCodeInfo>`.

- **Who sets it.** `Compiler::new()` starts a unit with `<unit>`, no outer. Every sub-compiler a
  compiler spins up for a nested body (closure, block, pointy block, named sub, method, the
  declaration-expression and parameter chunks of `decl_plan.rs` / `param_chunks.rs`) gets a
  fresh descriptor whose `outer` is the creating compiler's own descriptor. The descriptor exists
  from the moment the compiler does, so it does not wait for any chunk to become an `Arc`.
- **Ownership.** The links point only from child to parent. A parent never refers to a child's
  descriptor, so there is no cycle; a descriptor lives while any chunk or answer that names it
  does, and costs a few words per chunk.
- **Clones and precomp.** A cloned chunk shares its descriptor `Arc`, so `make_mut` and the
  post-passes need no fix-up. The codec writes each chunk's chain (ids and names, outermost
  last) and re-shares equal ids within one decode; the routine copies a lazy decode produces
  get equal descriptors with equal ids.
- **The op.** `p6staticouter($do)` reads the operand's chunk (`SubData.compiled_code`, or the
  routine's `compiled_routine.code`) and answers a fresh direct code object named
  `outer.name` over an empty chunk whose descriptor is `outer`, so the answer chains. Past the
  outermost unit it answers `nqp::null`. An operand that is not a code object keeps
  `p6staticouter requires a CodeRef`.
- **`forceouterctx` (ADR-11504 §2.1).** "The context belongs to the code's static outer" is
  `ctx_code.static_info.id == code.static_info.outer.id`.

### 2.1 What the answer is not

The answer is not the parent's code: invoking it runs an empty body. Rakudo's answer is a
static code ref that no Raku program calls either (it would run the routine without its
frame's setup); the observable contract in ADR-11505 §2.6 is the name, the chain and
`iscoderef`, which D provides. A later need to run or introspect the parent's body (its
signature, its lexpad) would extend the descriptor with what that need reads, or revisit B.

## 3. Consequences

- `p6staticouter` never ends the chain early: an escaped closure from a dropped `EVAL` still
  answers its `EVAL`'s `<unit>`. ADR-11504 §2.3 B's divergence entry is not needed.
- One `Arc` clone per nested chunk at compile time, and one `Arc` drop when a chunk is dropped.
  No run-time cost for code that does not call the op; the closure-creation path (ADR-18393) is
  untouched, since the descriptor rides on the chunk, not on the closure value.
- The chain's length differs from rakudo's above the program: rakudo continues from the program
  unit into the setting's units (`f`, `<unit>`, `<unit>`, `<unit>`, then null on 2026.11);
  mutsu has no setting units, so it ends after the program's `<unit>`. Recorded in
  `docs/rakudo-divergences.md` by the implementing PR.
- A precompiled module's chunks answer the same chain as a freshly compiled one.

## 4. Alternatives considered

- **ADR-11504 §2.3 B, weak link.** Blocked by §1's three facts: it needs every unit wrapped in an
  `Arc`, a re-link after every parent clone, and a link scheme for lazily decoded routines.
- **ADR-11504 §2.3 A / C, strong links to the parent chunk or unit.** A is an `Arc` cycle
  (rejected there); C pins whole units and pays an `Arc` pair per closure value. Neither
  addresses the missing mainline `Arc`.
- **Capture the creating chunk when a closure is built** (`build_closure` has the creator as
  `&CompiledCode`). It only covers anonymous closures, not named routines registered from a
  plan, and still needs an owned handle to the creator.
