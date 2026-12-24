# ADR-23781: The compiler resolves a name once, to a place, and no later layer looks the name up again

- **Status**: Accepted (2026-12-25, tokuhirom)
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

A name that the compiler finds nowhere is also a reason, `Undeclared`, not a new compile error. The
look-up at run time goes on as today, and `MUTSU_VM_STATS` counts the names it still finds. One full
ecosystem sweep then shows which modules live on such luck. Only after that does each kind (a
variable declared later, a name of the caller, a routine of another module) become the error rakudo
gives, one kind per pull request.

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

**D6. Reflection reads a cold table of names.** `EVAL`, `MY::`, `OUTER::`, `::($name)` and
`CALLER::` need to go from a name to a place while the program runs. Every chunk keeps a *scope
table* beside its code: for each scope, the range of instructions it covers and its names with their
places. It is written once by the resolver, is saved with a precompiled module, costs memory only,
and no ordinary read touches it.

| form | looks in |
| --- | --- |
| `MY::`, `::($name)`, `EVAL` | the table of the running chunk at the current instruction, then the enclosing chunks |
| `OUTER::`, `OUTERS::` | the same, starting one or more scopes out |
| `CALLER::`, `CALLERS::`, `DYNAMIC::` | the calling frame's chunk at the instruction of the call |

The table is kept for every chunk, because any routine may be the caller of one that says `CALLER::`.
The *values* are a different matter. A closure holds only the outer variables it names, so a body
that contains `EVAL`, a symbolic look-up or a pseudo-package captures every lexical visible to it, as
`needs_reflective_capture` does today. `CALLER::` reads a frame that is still on the stack, whose
slots are there. A tier that keeps slots in registers writes them back before a call when
`caller_frame_read_possible` says that some code may look. A routine reached through
`CALLER::OUTER::` keeps the capture that ADR-12529's Amendment A1 decided.

**D7. `resolve` answers from what has been declared so far.** `BEGIN`, `use` and `constant` run
while the enclosing scopes are still open.

- A **variable** or a **type** must be declared before it is named. A `BEGIN` body is resolved when
  its closing brace is reached, against the chain as it stands. A variable found there is the static
  one, whose value the frame's slot starts from (ADR-0134).
- A **routine** may be called before its declaration. `resolve` then answers `Later`, and the site is
  settled when the scope that declares the name closes, or becomes `Undeclared` when the unit ends.
  A `BEGIN` cannot wait: for it a routine declared later is undeclared, as in rakudo.
- A `my $x` after a use of an outer `$x` in the same scope is refused, as in rakudo and in mutsu
  today ("already bound to an outer symbol"). An `EVAL` that ran in between is not a use: it sees the
  new `$x`, undefined, because the scope table lists a name for the whole scope.
- `use` adds its imports to the open scope at that point. A module's `EXPORT` sub has run by then
  (ADR-17558), so its names are ordinary entries. The analysis surfaces do not load modules; there an
  unknown name has the reason `NotLoaded`.

Later declarations never change an answer already given, so code compiled for a `BEGIN` is not
compiled again.

**D8. A table of scope shapes is tested against rakudo.** A generated test crosses the kind of
declaration (`my`, `our`, `state`, parameter, loop variable, `constant`, sigilless, `&`, class),
the scope (block, branch, loop, routine, class body with and without a role in the unit, module
mainline, `EVAL`) and the use (direct, closure, named sub, string interpolation, regex, after the
scope has ended). The expected output is committed from rakudo.

## Order of work

1. D8's table with today's failures listed, and D2 as a mechanical move of the 101 sites.
2. Reads and writes of plain lexicals through `resolve`, and the scope table (D6); remove the
   bytecode rewriting passes.
3. Bodies compiled again at run time (`map`, `grep`, `gather`) reuse the compiled chunk instead.
4. Read-only marks (D3), then the remaining `MetaNs` namespaces, one variant or namespace per PR.
5. Type references (D4).

Each step is useful alone and leaves `main` working.

One thread owns steps 1 and 2, and until they are merged it also takes every bug about which
declaration a name means, so that no other branch edits the same functions. The other bug-fix threads
are told before each pull request of these steps.

## Consequences

- A scoping rule is written once. The three-route repairs above become one change.
- Compile time takes over work the run time does per access. The 19% of reads that go by name in
  zef get cheaper, but speed is not the reason for this ADR.
- The change touches the compiler's most used functions, so it conflicts with bug fixes under way.
  Slices stay small, and steps 1 and 2 have one owner.
- Every chunk carries a scope table. Its size is measured in step 2 on zef and on the program with
  the most modules in the sweep.
- A name that today is found by luck at run time keeps working until a sweep has shown who needs it.

## Alternatives considered

- **Keep repairing routes.** This is today's way; the bug count above is its price.
- **Finish ADR-12529 phase 4 (#22982) first.** It removes the capture fallback, but the three
  routes would stay. After D1 it becomes small.
- **A resolver pass over RakuAST before the compiler.** Cleaner, and closer to rakudo, but it needs
  the whole declaration logic moved first. `resolve` can move there later without changing its
  callers.

## Open questions

- Whether `UnitCell` and `Upvalue` can be one place once package bodies are ordinary frames.
