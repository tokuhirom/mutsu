# ADR-23781: The compiler resolves a name once, to a place, and no later layer looks the name up again

- **Status**: Proposed (2026-12-25)
- **Issue**: [#23781](https://github.com/tokuhirom/mutsu/issues/23781)
- **Related**: [ADR-0097](0097-a-binding-descriptor-addressed-by-slot.md),
  [ADR-12529](12529-frames-resolve-names-through-the-static-link.md),
  [ADR-0047](0047-type-identity-is-a-declaration-site-not-a-registry-name.md),
  [ADR-0084](0084-the-frame-env-is-not-the-programs-symbol-table.md),
  [ADR-15760](15760-namescope-and-build-time-lowering.md). They decided the principles. This ADR
  decides the single place that carries them out and the check that keeps it so.

## Context

mutsu has already decided that a lexical is a slot or an upvalue (ADR-12529 §2.1), that no store or
read may be keyed by a variable's name (ADR-0097), and that a type is its declaration site
(ADR-0047). The code does not follow yet, and each gap is a place where a scoping rule has to be
written again.

**One read has three routes.** For a variable that is not local, the compiler emits
`GetGlobal(name)` (`compile_expr_var`, `emit_get_named_var`). Later passes over the finished
bytecode turn some of these into `GetUpvalue` (`compute_free_vars`) or `GetLexFree`
(`lexsub_free_slots`). What stays `GetGlobal` is looked up in the run-time `Env`. A rule about
shadowing, block exit or closures that is added to one route is missing from the other two.

Counts on `main` @ 462367b9b:

| what | count |
| --- | ---: |
| lookups in the compiler's `local_map` | 236 |
| by-name instructions emitted by the compiler (`GetGlobal`, `SetGlobal`, `GetBareWord`, ...) | 101 sites |
| by-name `env` reads, inserts and removes in `runtime` and `vm` | about 2,300 |
| `MetaNs` namespaces (a variable's property stored under a derived name) | 45 |
| functions with `readonly` in their name | 160 |
| share of variable reads that go by name in zef's 31 modules (v2.0.0) | 19% |

**The cost shows up as bugs.** Of the 192 bug issues numbered from #23158 on, 39 are about which
declaration a name means and 7 about type identity (classified by title). Recent fixes repair
one route or one table at a time: #23441 (the typed tier kept a branch's variable), #23452, #23475, #23579, #23650,
#23688.

## Decision

**D1. One resolver.** `mutsu-compiler` gets one function, `resolve(name, namespace) -> Place`,
over the existing scope chain (`ScopeFrame`). It is the only reader of that chain.

| `Place` | names |
| --- | --- |
| `Local(slot)` | a lexical of the running frame |
| `Upvalue(index)` | a lexical of an enclosing frame |
| `UnitCell(id)` | a lexical of the unit's mainline or of a package body |
| `Package(symbol)` | `our` names, constants, routines of a package |
| `Type(declaration)` | a class, role, enum or subset, `my` ones included |
| `Dynamic(symbol)` | `$*x` |
| `ByName(reason)` | everything the compiler cannot settle |

An enclosing lexical is entered in the capture list when it is resolved, while the scope that
declares it is still open. The passes that rewrite finished bytecode go away.

**D2. A by-name instruction carries its reason.** `ByNameReason` is an enum. Some reasons are
permanent: `EVAL` and interpolated lookups, symbolic references, pseudo-packages, names a module
exports only at run time. The others name a gap in the compiler, one variant for each. Only the
resolver's module can build a by-name instruction, and `make checks` refuses any other site from
the first slice on. A gap is closed by deleting its variant, so the compiler itself shows that no
use is left. There is no count to keep.

**D3. A binding's properties belong to the place.** The declared type, the read-only state and the
container kind are fields of the binding descriptor of ADR-0097. The compiler refuses a write it
knows to be wrong. What only the run time knows (a `:=` to a value, a parameter bound to a
literal) is a mark on the slot or the cell. The set of read-only *names* (`ReadonlySet`) and its
undo log are removed, so a block exit has nothing to restore.

**D4. A type in a declaration is a reference, not a string.** `type_constraint: Option<String>`
becomes a resolved `TypeRef` in `ParamDef`, attributes and variables. Two classes of one name in
two scopes are then two references, and a check compares identities. The spelling is kept for
messages.

**D5. Every later tier reads places.** TRIR, the JIT and the specializing tier take the place from
the instruction. None of them scans for a name.

**D6. A table of scope shapes is tested against rakudo.** A generated test crosses the kind of
declaration (`my`, `our`, `state`, parameter, loop variable, `constant`, sigilless, `&`, class),
the scope (block, branch, loop, routine, class body with and without a role in the unit, module
mainline, `EVAL`) and the use (direct, closure, named sub, string interpolation, regex, after the
scope has ended). The expected output is committed from rakudo.

## Order of work

1. D6's table with today's failures listed, and D2 as a mechanical move of the 101 sites.
2. Reads and writes of plain lexicals through `resolve`; remove the bytecode rewriting passes.
3. Bodies compiled again at run time (`map`, `grep`, `gather`) reuse the compiled chunk instead.
4. Read-only marks (D3), then the remaining `MetaNs` namespaces, one variant or namespace per PR.
5. Type references (D4).

Each step is useful alone and leaves `main` working.

## Consequences

- A scoping rule is written once. The three-route repairs above become one change.
- Compile time takes over work the run time does per access. The 19% of reads that go by name in
  zef get cheaper, but speed is not the reason for this ADR.
- The change touches the compiler's most used functions, so it conflicts with bug fixes under way.
  Slices stay small, and step 1 should land in a quiet hour.
- A name that today is found by luck at run time (declared later, or in a caller) becomes a
  compile-time error or a listed reason. D6 and the ecosystem sweep decide which.

## Alternatives considered

- **Keep repairing routes.** This is today's way; the bug count above is its price.
- **Finish ADR-12529 phase 4 (#22982) first.** It removes the capture fallback, but the three
  routes would stay. After D1 it becomes small.
- **A resolver pass over RakuAST before the compiler.** Cleaner, and closer to rakudo, but it needs
  the whole declaration logic moved first. `resolve` can move there later without changing its
  callers.

## Open questions

- Whether `UnitCell` and `Upvalue` can be one place once package bodies are ordinary frames.
- How `ByName` should treat a routine imported from a module whose `EXPORT` sub runs user code:
  known at `use` time, but not from the source alone.
