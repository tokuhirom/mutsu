# ADR-21148: A typed scalar's constraint lives on its slot and on the cell it escapes in, not under its name

- **Status**: Accepted (2026-12-13, by tokuhirom)
- Related: ADR-0042 (a type constraint belongs to the container), ADR-0097
  (a binding descriptor addressed by slot; §10 and §20), ADR-13757 (declared
  slot constraints), ADR-15309 (native-typed cells), #14702 (the baked slot
  constraint), #21148 (the carrier).

## 1. Context

A typed scalar declaration (`my Int $x`, `my str $s`, `my Point $p`) writes
its resolved constraint into the running frame under the name-keyed record
`__mutsu_type::$x` (`MetaNs::Type`). ADR-0097 §10 left this namespace alone
because ~150 readers ask for it, and several of them hold only a name.
§20 then retired its sibling `hash_key_type` by noticing that the hash
itself already carries the key type, so the record only repeated a fact of
the value.

For a scalar the same move is half done. ADR-0042 slice 2 gave
`ContainerCell` an `of` (`CellConstraint`), and a typed declaration that
shares its slot with a same-named shadow is boxed into such a cell
(`vm_var_assign_set_local.rs`, "A typed scalar declaration owns a scalar
container..."). Every other typed local stays a bare word in its slot, for
the native and CAS fast paths, and its constraint lives only in the record.

#14702 (PR #21632) adds a compile-time copy for the common case: a slot
declared once with a plain builtin type keeps the constraint text on its
binding descriptor (`BindingDesc::local_constraint`), and the slot's own
readers answer from it.

### 1.1 What an experiment showed (2026-12-13)

On top of #21632, a typed declaration of a baked slot that no closure,
by-name op or reflective lookup reaches (the `lean_readonly_term_slot` test:
`needs_env_sync` false, no stashed body, no duplicate name) was made to
write no record. Three readers outside the slot's own store path then lost
the constraint:

| Shape | rakudo | without the record |
| --- | --- | --- |
| `sub w($p is rw) { $p = "s" }; my Int $x = 1; w($x)` | `X::TypeCheck::Assignment` | stores `"s"` |
| `my Int $x = 1; my $y := $x; $y = "s"` | `X::TypeCheck::Assignment` | stores `"s"` |
| `my Int $x; $x.VAR.of` | `(Int)` | `(Mu)` |

All three are the slot's container *escaping* the slot: as an rw argument
(`WrapVarRef`), as a `:=` source, and as `.VAR`. Each one later asks for the
constraint by the variable's name, from another frame or another binding.
Adding each as a poison of the bake would be an incomplete static analysis
of who can reach the slot, which AGENTS.md's design judgment rejects.

## 2. Decision

A typed scalar's constraint has exactly two homes, and neither is a name:

1. **The slot, for the code that declares it.** The slot's own readers ask
   the binding descriptor (#14702's `local_constraint`) when the declaration
   is a plain builtin, and otherwise a per-activation slot fact (§2.2).
2. **The cell, once the container escapes.** Every point that hands the
   slot's container to anything other than this code's own slot ops
   materializes a `ContainerCell` that carries the constraint (ADR-0042's
   `CellConstraint`; `NATIVE_TYPED` for a native, ADR-15309), and seats it in
   the slot. Every later reader, in any frame, asks that cell.

The escape points are the ones that already box a slot: the rw/raw argument
wrap (`WrapVarRef` and the call-site arg sources), a `:=` whose source is the
slot, `.VAR` on the slot (`CallMethodMut` with `target_slot`), a closure
capture (`box_captured_lexicals`), and a by-name or reflective read that
flushes the slot to the env. This ADR adds no new escape point; it makes each
one copy the constraint from the slot into the cell it makes, instead of
leaving the cell to find it by name later.

### 2.0 Making the list of escape points checkable

The list above is what the code is known to do today; it is not assumed to
be complete. Stage 1 (§4) keeps writing the record and adds an assertion on
the *reading* side, in debug builds: every reader that answers a scalar's
constraint by name (`var_type_constraint*`, `own_var_type_constraint_value_sym`,
the frame-scope record walk) checks, when it finds a record for a name that
has a declared slot in a live frame, that the slot holds a constrained cell
or a baked bare word. A record found where the slot holds neither is an
escape point this list missed: the assertion names the reader and the
variable, and that path is made to seed a cell before stage 2 removes the
record. Stage 2 starts only when the full `t/`, the roast whitelist and the
batteries run clean under that assertion.

### 2.1 What retires

Once every escape point seeds its cell from the slot, the record
`__mutsu_type::<name>` has no reader for a slot the code declares, and the
typed declaration stops writing it (`SetVarTypeScoped` / `SetVarType` for a
`$` slot). With it go `save_type_meta_for_scope_exit` for scalars and the
`loop_local_saved_env` restore of the type key, the `MetaNs::Type` key on a
scalar's call-local set (`value/mod.rs`), and the frame-scope record walk
(`env/frame_scope.rs`) for scalars.

The record stays for what is not a declared slot: a by-name `$x` with no
slot (a mainline variable read from an `EVAL` unit compiled later, a
`SetGlobal` store), `our` variables (package storage, not a slot), and `@`/`%`
declarations, whose value type already lives on `ArrayData`/`HashData` and
whose retirement is a separate step of the same shape. A parameter's
constraint is the signature's and is read from it already
(`bind_param_type_constraint`).

### 2.2 The non-plain constraint

A constraint resolved at run time (a `::T` capture, a package-qualified user
type, a subset) differs per activation, so it cannot live on the
compile-time descriptor (ADR-0097 §10's `shaped_array_dims` argument). Such a
declaration boxes its slot into a constrained cell **at the declaration**,
which is what the shadowed-slot case already does today. The cost is one
cell per execution of a non-builtin typed declaration; a builtin-typed one
(every `my int`/`my Str` in JSON::Fast and the benchmarks) stays a bare word
with its constraint in the code.

## 3. Consequences

- A store into a typed local reads no env at all: the descriptor, or the
  slot's cell.
- `my Int $x; my $y := $x; $y = "s"` and the rw writeback are checked by the
  cell they share, the same mechanism that already makes an alias of a
  boxed typed variable check (ADR-0042 §3).
- `$x.VAR.of` answers from the cell `.VAR` makes.
- The native fast paths keep their bare slot word: the bake answers
  `DeclaredConstraint::Native*` as today, and a native cell is made only at
  an escape.
- A slot declared twice (sibling blocks, #21632's poison) has two
  declaration sites. Each declaration writes its own fact into the slot (a
  bare word with the text in the code for a builtin, a cell otherwise), so
  the readers stop depending on a record that the second scope's frame lookup
  may not see.

## 4. Verification

- The three rows of §1.1, plus the same shapes with a non-builtin type, a
  `::T` capture and a native, as a `t/` file checked against rakudo.
- Stores that reach the variable by name after it was flushed to the env are
  checked through the cell, in the same file: `EVAL q[$x = "s"]`,
  `MY::<$x> = "s"`, `OUTER::<$x> = "s"` from a nested block, `CALLER::<$x>`
  from a routine reading a `is dynamic` typed variable, and `::('$x') = "s"`,
  each against a `my Int $x` (builtin, baked) and a `my Point $x` (cell at the
  declaration).
- The reading-side assertion of §2.0 runs clean (stage 1's exit condition).
- A debug-build assertion at each escape point that the cell's constraint
  equals what the record held, kept for one release cycle while the record
  is still written (stage 1), before the record writes are removed (stage 2).
- The full `t/` and the roast whitelist, plus the Text::CSV, JSON::Fast and
  Red batteries, whose typed locals shaped ADR-0042's history.
- A callgrind A/B (`perf-tuning`) of `bench-json-fast`, a builtin-typed local
  in a hot loop (`my Int $i` per iteration), and a **non-builtin-typed local
  declared in a hot loop** (`for ^N { my Point $p = $q; ... }`), the case §2.2
  makes allocate one cell per iteration. Removing the record writes must not
  cost more than the cells added; if the `my Point $p` loop regresses past
  the 2% landing bar, §2.2 is revisited (for example a per-activation reuse of
  the slot's cell) before stage 2 lands.

## 5. Alternatives rejected

- **Poison the bake for each escaping use.** The experiment's three readers
  are the ones the tests found, not all there are; a missed one silently
  drops a type check. A cell travels with the container whoever reads it.
- **Box every typed scalar into a cell at its declaration.** Correct, and
  the simplest, but it takes the bare-word native and CAS paths away from
  every `my int`, which ADR-15309 and the JSON::Fast measurements rely on.
- **A per-frame side array parallel to `locals` (ADR-0097 §10's runtime
  half).** It would hold the resolved constraint per activation without a
  cell, but a reader in another frame (the rw writeback) still could not
  reach it without the slot's frame, which is the problem being solved.
- **Keep the record and only add the bake (#21632 as the end state).** The
  record is the name-keyed lane ADR-0042 and ADR-0097 exist to retire, and it
  is what makes sibling-block declarations disagree with their readers.

## 6. Open questions

- Whether the rw argument wrap can always seed its cell from the slot: a
  forwarded rw parameter (`sub o($p is rw) { w($p) }`) passes the caller's
  cell, which already carries the constraint, so it should need nothing new;
  stage 1's assertion will show any other shape.
- Whether `@`/`%` declarations take the same path in this ADR's
  implementation or in a follow-up (their value type is already on the
  container; only the record write and its readers would move).
