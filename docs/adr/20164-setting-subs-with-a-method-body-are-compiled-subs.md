# ADR-20164: A setting sub whose body is a method call is a compiled Sub

- **Status**: Accepted (maintainer decision, 2026-12-04, on #20209)

## Context

Rakudo's setting declares several routines as one-line subs over a method:

```raku
sub WHAT(Mu \x)     { x.WHAT }      # also HOW, WHO, WHICH, WHERE, DEFINITE, REPR
sub EVAL(...)       { ... }
sub atomic-fetch($x is rw) { ... }  # and the other atomic-* routines, cas
```

A program can call each one, and it can also take each one as a value. `&WHAT`
is a `Sub` with a signature (`(Mu \x)`). It can be passed to `map`
(`.map(&DEFINITE)`), and `CORE::` lists it (#20164).

mutsu now compiles the *call* form of the seven MOP macros, a one-argument
`NAME(x)`, as the method call `x.NAME` (#20164, slice 2). The *value* form has
no body to run:

- `&WHAT` and `&HOW` resolve to a by-name routine handle. Calling the handle
  reaches the builtin function match (`runtime/builtins.rs`), which calls the
  method through `call_method_with_values`. That is the run-time slow path
  AGENTS.md forbids for new features.
- `&DEFINITE`, `&WHICH`, `&WHERE`, `&WHO` and `&REPR` do not resolve at all.
  Giving them the same by-name handle would add five more slow paths.
- The same gap blocks the other #20164 groups. `&EVAL` is callable but has no
  code reference. `&atomic-fetch` and the other atomics need a code reference
  that keeps the caller's container (`is rw`).

What these routines lack is a compiled body. Their meaning is exactly a small
piece of Raku: a signature and a method call.

## Decision

A setting routine whose rakudo body is a single method call, or a short
expression over its parameters, gets a real `Sub`. That `Sub` is compiled once
from that Raku text, per interpreter, the first time its `&NAME` is needed.

1. **Source.** A table of `(name, Raku source)` rows, for example
   `("DEFINITE", "sub DEFINITE(Mu \\x) { x.DEFINITE }")`. Each source is the
   rakudo setting's declaration, copied with its signature.
   - It lives in `src/runtime/` as Rust string constants. It is not a vendored
     file, because these are mutsu's own sources of the setting's declarations.
2. **Compilation.** The first resolution of `&NAME` (`resolve_code_var`'s
   core-routine arm) parses and compiles the row through the ordinary compiler
   into a `CompiledFunction`. It is cached for the interpreter's life. The
   resulting `Sub` has the declared signature, so it binds and refutes as
   rakudo's does, and its body is bytecode.
   - Its name is `NAME`, in the `CORE`/`SETTING` package.
   - It is pure setting code, so it runs no `BEGIN` and loads no module. It
     needs no new trust boundary (docs/security.md).
3. **Calls.** The direct call form keeps its compiled lowering: `NAME(x)` is
   `x.NAME`, with no `Sub` and no frame. Only the value form uses the compiled
   `Sub`.
4. **Scope.** First the seven MOP macros, retiring the `&WHAT` / `&HOW`
   by-name fallback in `runtime/builtins.rs`. Then the atomics and `cas`,
   whose `is rw` parameter the compiled signature binds to the caller's
   container. `EVAL` / `EVALFILE` keep their dedicated implementation; their
   `&NAME` may wrap it. The control-flow routines (`callsame`, `nextwith`,
   `take-rw`, `emit`, ...) are not covered: their meaning depends on the
   caller's dispatcher, gather or frame, which a separately compiled body
   cannot reach.

## Consequences

- `&DEFINITE`, `.map(&WHICH)` and `CORE::<&REPR>` work. Each is a `Sub` with
  rakudo's signature and a compiled body.
- The `WHAT` / `HOW` arm that calls `call_method_with_values` is removed.
- A first `&NAME` costs one parse and compile of a one-line sub, once per
  interpreter. A program that never takes the value pays nothing.
- The rows are a second spelling of rakudo's declarations. A row that drifts
  from rakudo's signature is a bug, so a test compares each row's `.signature`
  with rakudo's output.

## Alternatives considered

- **A by-name handle that calls the method at run time** (today's `&WHAT`).
  Rejected: it is the slow path AGENTS.md bans, and it binds no signature.
  `&DEFINITE()` would not refute like rakudo.
- **A Rust-native handler per name**, calling each method row's handler
  directly. Rejected: `WHICH` must reach a user class's own `WHICH`, so a
  table handler is wrong for user types. Each new name would also need its own
  handler.
- **A synthesized AST in the compiler**, building the sub's AST in Rust instead
  of parsing source. Viable, but the Raku text is shorter, reviewable against
  rakudo's setting, and goes through the same parser and compiler as user code.
- **A whole Raku-source setting prelude compiled at startup.** Rejected for
  now: it puts every program's startup on the critical path, against the
  fixed-cost work in #19807. Lazy per-name compilation pays only for what a
  program uses.

## Open questions

- Whether the compiled `Sub`s should be shared across threads
  (`clone_for_thread`) or recompiled per interpreter. The default is per
  interpreter, like other caches keyed by the interpreter.
