# ADR-21128: A desugaring's identity is typed, not recovered from a `SyntheticBlock`'s shape

- **Status**: Accepted (2026-12-12, option C; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21129#issuecomment-7644524682)
- **Issue**: [#21128](https://github.com/tokuhirom/mutsu/issues/21128) (reading (A) family 3 of
  [#15761](https://github.com/tokuhirom/mutsu/issues/15761))
- **Related**: [ADR-15761](15761-param-placeholders-are-typed.md) (family 1),
  [ADR-17198](17198-write-through-call-spellings-have-one-definition.md) (family 2, implemented as
  `Expr::LvalueCall`), [ADR-15334](15334-stage-2-parser-builds-typed-rakuast-nodes.md) Amendments
  4-5 (`SyntheticBlock` stays as lowering output), [ADR-0137](0137-typed-ast-visitor-for-analyses.md)

## 1. Context

`Stmt::SyntheticBlock(Vec<Stmt>)` is the lowering output for one source construct that becomes
several statements without a scope of its own: `my $x will begin {...}`, `my ($a, $b) = ...`,
`my $x := ...` (`[bound VarDecl]`), `my $x is readonly` (`[MarkReadonly, VarDecl]`), a declaration
with a re-reading tail (`decl_tail`), a loop whose condition declares (`loop_cond_decl`), an
immediately called sub (`immediate_call`), `my $x += ...` (`decl_compound_assign`), `has $.x
if ...` (`attribute_modifier`), `temp`/`let` (`temporize`), and others. ADR-15334 keeps the variant
as lowering output, and that part is not in question.

The debt is on the consumer side. A consumer that needs to know *which* desugaring a block came from
works it out from the block's shape. Measured on `main` (8af26215c), there are 266 references:
79 in `src/compiler`, 59 in `src/runtime`, 56 in `src/rakuast`, 60 in `src/ast` (mostly the
producers, already gathered into one module per desugaring), and 10 in `src/parser`. Examples of
shape sniffing:

- `[MarkReadonly, VarDecl]` and `inner.last()` checks in `compiler/expr_block.rs` and
  `compiler/mod.rs`;
- `[bound VarDecl]` in `compiler/stmt.rs`;
- `is_will_begin_group` in `runtime/begin_prologue/mod.rs`;
- `[Stmt::VarDecl { .. } | Stmt::SyntheticBlock(_)]` in `runtime/begin_prologue/nested.rs`;
- `inner.len() == 1` unwraps in `compiler/helpers_ast_utils.rs`;
- `SyntheticBlock([head, tail])` in `parser/sink_warn.rs`.

The trouble is the same as with family 2's `__mutsu_assign_*` spellings. The layout of a
desugaring is known separately by its producer and by each consumer. A producer that changes order
or adds a statement silently breaks a consumer it cannot find. Two desugarings that happen to share
a shape are also told apart by luck. Any desugaring that ends `[.., VarDecl]` looks like a
declaration to a consumer that checks `last()`.

## 2. Options

### Option A: a kind tag on the one variant

`Stmt::SyntheticBlock { kind: SyntheticKind, body: Vec<Stmt> }`, where `SyntheticKind` has one
value per desugaring plus `Plain`. Consumers match on `kind`, and each producer sets its own kind.

- **Pro**: a mechanical change. Generic code that only flattens a sequence (most compiler arms)
  keeps a single arm. `Stmt` gets no bigger, apart from one byte.
- **Con**: the body is still a bare `Vec`. That a `ReadonlyDecl` holds `[MarkReadonly, VarDecl]` is
  still a convention each reader indexes into (`body[1]`). The kind stops the misidentification,
  but nothing enforces the layout.

### Option B: a typed variant per desugaring

Each desugaring becomes its own `Stmt` variant with named fields, for example
`Stmt::DeclTail { head, tail }` and `Stmt::LoopCondDecl { decl, loop_stmt }`, the way family 2
became `Expr::LvalueCall`.

- **Pro**: the layout is enforced by construction. The `ast_visit::Visit` walker visits the fields
  by name, so a new field cannot be skipped.
- **Con**: about a dozen new variants, each needing a compiler arm, a `Visit` arm, a `stable_hash`
  arm and a RakuAST-view arm. The many sites that only flatten now need one arm per variant, or a
  shared `as_sequence()` helper. This is the most churn.

### Option C: hybrid (recommended)

Give a typed variant (option B) only to the desugarings whose identity a consumer outside
`src/ast` needs. Every other expansion stays an untagged `SyntheticBlock`: one construct, several
statements, which no consumer looks inside except to run it in order. A shared
`Stmt::as_sequence(&self) -> Option<&[Stmt]>` lets flattening code treat a typed desugaring and a
plain sequence alike.

- **Pro**: types exactly what is read, and leaves alone what is only executed. Matches ADR-17198's
  outcome. The plain variant keeps the name ADR-15334 uses.
- **Con**: the census of which desugarings are "read" must be done first, and it must be kept up:
  a consumer that starts sniffing a plain sequence reintroduces the debt. A ratchet holds that
  (below).

### Option D: shared readers only

Keep the variant untyped, but move every shape test into a reader function in the producer's
`src/ast/<desugaring>.rs` module (`decl_tail::split(&Stmt) -> Option<(&Stmt, &Expr)>`). Consumers
call the reader. This is ADR-17198's step 2 without its step 3.

- **Pro**: the smallest change. The layout lives in one module.
- **Con**: identity is still inferred from the shape, so two desugarings with the same shape stay
  confused. Family 2 found step 2 was not enough and went on to the typed node.

## 3. Recommendation

**Option C**, implemented along ADR-17198's proven route. Option D is its first step, not the end
state.

## 4. Implementation plan

1. **Census and readers** (option D as a step). For each `SyntheticBlock` match outside `src/ast`,
   decide which desugaring it recognizes. Replace the inline pattern with a reader in that
   desugaring's `src/ast` module. The census table (desugaring → consumers) goes in the PR body.
   Add a ratchet in the `scripts/frontend-debt.d/` pattern: a count of `SyntheticBlock(` *pattern*
   sites outside `src/ast`, with a lowering-only ceiling.
2. **Typed variants for the read desugarings.** One PR per desugaring, most-read first. The census
   should rank them; the expected first ones are the readonly declaration, the bound declaration and
   the `will`-phaser group. Each PR: the variant with named fields, its producer, `Visit`, the
   compiler arm (through `as_sequence()` where it only runs the statements in order), the RakuAST
   view, `stable_hash`, and a precompilation cache-format bump.
3. **Plain sequences stay `SyntheticBlock`.** Once every reader is gone, the ratchet from slice 1 is
   at zero. Lower its ceiling to 0, so a new shape test outside `src/ast` fails `make checks`.

Tests: no behaviour changes. Every slice is a refactor gated by the gate's focused suites over what
it touches (`t/phasers/`, `t/lang/` declaration files, `t/rakuast/`) and by the full roast in CI.
Each typed variant gets a `#[test]` that its producer builds it and its `.AST` view is unchanged.

Risks:

- A missed consumer keeps matching the old `SyntheticBlock` shape and silently stops firing,
  because the desugaring is now a different variant. Slice 1's census and ratchet are there to
  catch that. Grep for the old reader name after each slice.
- Precompilation caches: each slice bumps the format.

## 5. Open questions

- Should `temporize` (`temp`/`let`), whose expansion has run-time semantics (restore on scope exit),
  be a typed statement even if no consumer reads it today? The census decides.

## 6. Progress

### 6.1 Slice 1: census and readers (#21232)

The shape tests outside `src/ast` moved into readers in each desugaring's module, and
`check-frontend-debt` gained the `synthetic-block-consumers` metric (ceiling 122).

### 6.2 Slice 2: the `will` group is `Stmt::WillGroup`

`my $x will PHASE { ... }` now lowers to `Stmt::WillGroup(Vec<Stmt>)`, built only by
`ast::var_will::group(decl, phasers)`. Its readers stay in `ast::var_will`: `has_begin` (the
BEGIN-time prologue, four sites in `runtime/begin_prologue`) and `has_exit` / `partition_exits`
(the exit-phaser lift in `runtime/phasers.rs` and `runtime/resolution_call_sub.rs`, two sites the
slice 1 census had not named; both recognized the group as "a `VarDecl` plus an exit phaser").

Implementation notes, within option C as written:

- The variant keeps its statements in one `Vec` in the producer's layout (the declaration, then
  one phaser per trait), not in named fields, so that `Stmt::scopeless_body()` (the plan's
  `as_sequence()`) can hand flattening code a slice. The layout is fixed by `var_will::group`, the
  one producer, and read only by the readers next to it.
- The pattern form of `as_sequence()` is the `ast::sequence!(stmts)` macro, which expands to
  `Stmt::SyntheticBlock(stmts) | Stmt::WillGroup(stmts)`. Every site that only flattens or walks a
  sequence (the `Visit` walkers, the compiler's statement arm, the declaration scans) now matches
  with it, so the next typed desugaring adds one alternative to the macro instead of an arm at each
  of those sites. A site that tests a sequence's shape with a guard keeps naming
  `SyntheticBlock`, with an explicit `| Stmt::WillGroup(..)` where a `will` group can pass the
  guard, so the ratchet still counts it. `Stmt::sequence_mut()` rewrites a sequence in place
  without changing its variant.

### 6.3 Slice 3: the bound and readonly declaration groups

A declaration that binds now lowers to one of two typed variants, both stored like `WillGroup`
and both alternatives of `ast::sequence!`:

- `Stmt::BindGroup(Vec<Stmt>)`: a `VarDecl` marked `VarMarks::bound`, with the statements that go
  with it (a trailing re-read of `my @a := ...`, the alias mark of a pointy parameter). Built only
  by `ast::var_marks::bind_group` (and `bound_decl_group` for the one-declaration form). Every
  producer that wrapped a bound declaration in a `SyntheticBlock` calls it: `bind_decl::expand`,
  the pointy, `with` and destructuring binds in `src/rakuast`, `param_destructure`, and the
  compiler's own expansions (imported terms, type captures, the loop index, `block_imported_vars`).
- `Stmt::ReadonlyBindGroup(Vec<Stmt>)`: `my $x := LITERAL`, `[MarkReadonly, VarDecl { bind:
  Scalar }]`. Built only by `bind_decl::expand`.

The reader `var_marks::is_bind_group` (any bound `VarDecl` in a sequence) and
`bind_decl::is_readonly_scalar_bind_group` are gone. Their consumers match the variant instead:
the class/role body plans (`ScopeMembers::keep_bind_groups`, replacing `keep_whole` and its
predicate), `body_bind_source_slots`, the given/with pointy-parameter lookup, the expression
arms of `compile_block_stmt_value`, the phaser flattening in `runtime/phasers.rs`,
`bind_decl::declared`, and the statement-modifier rebind in `decl_modifier_split` (its
`[bound VarDecl]` arm). Sites that read a sequence's contents for another reason, and that a bind
group used to reach as a `SyntheticBlock`, name `Stmt::BindGroup` beside it, so nothing they
saw changed: the destructure-temp test, the restored pointy topic, the sigilless-wrapper scan,
`pointy_topic_bind`'s in-place mark, and `split_compound_decl` (`my @a := @b for ...`).

Before the readers were removed, a temporary check in the compiler's sequence arm panicked on any
`SyntheticBlock` that still held a bound declaration or the readonly-literal layout. Every `t/`
file and every whitelisted roast file ran with it. This found the producers the first pass had
missed (the pointy `given` parameter, imported terms, type captures), and they now build the
variants too. `synthetic-block-consumers` is 53.

### 6.4 Slice 4: the destructuring declaration is `Stmt::DestructureGroup`

`my ($a, $b) = RHS` and `my ($a, $b) := RHS` lower to `Stmt::DestructureGroup(Vec<Stmt>)`, built
only by `ast::signature_decl::destructure_group`. Its callers are `signature_expand::signature_decl`
for an initialized declarator list, and the BEGIN-prologue split for the run-time half it leaves.
The bare `my ($a, $b);` stays a plain sequence. Its reader `signature_decl::is_destructure_block`
(the staging temporary found after the predeclared targets) is gone, and its consumers match the
variant:

- the expression arm of `compile_block_stmt_value`;
- the result-list elision in `compile_synthetic_stmt`, which the statement arm now tells whether it
  compiles a destructuring group;
- the BEGIN-prologue split (`runtime/begin_prologue/destructure.rs`);
- the statement-modifier rebind in `decl_modifier_split`.

`split_compound_decl` rebuilds the variant it split. The same temporary tripwire as slice 3, over
every `t/` file and the whitelisted roast, checked that no `SyntheticBlock` still held the
destructuring layout. `synthetic-block-consumers` is 50.

### 6.5 Slice 5: the list of plain declarations is `Stmt::GroupDecl`

A list of plain declarations lowers to `Stmt::GroupDecl(Vec<Stmt>)`, one `VarDecl` per element,
built only by `ast::signature_decl::group_declaration`. It is an alternative of `ast::sequence!`.
It declares each element in the enclosing scope. As an expression it is the list of the declared
variables. Three producers call it:

- `signature_expand::signature_decl` for the bare `my ($a, @b);`;
- the lowering of `ParsedStmt::CommaDecls` (`my $a = 1, my $b = 2`), when every item expanded to one
  plain declaration;
- the subscript store through inline declarations, `(my $y = 2, my $z = 3)[1] = 99`.

`group_declaration` leaves an empty list, or one with any other statement, a plain sequence. The
old reader `is_group_declaration` matched any sequence made only of `VarDecl`s. So it matched all
three forms, and also the one-declaration wrappers that have no typed variant yet: a sigilless
declaration, and a typed `.=` declaration. Its five consumers now go through
`signature_decl::declared_one_by_one` / `take_declared_one_by_one`, which return the group's
members, or the declaration such a wrapper holds:

- the BEGIN-prologue partition;
- the package-body split (`split_body_stmt`, `has_runtime_part`);
- the expression arm of `compile_block_stmt_value`;
- the `X`/`Z` operand in `compile_expr_meta_op`.

Without the wrapper case, the partition would no longer split a typed `.=` declaration's static
half into the prologue, where a routine compiled there captures it (#11263). The phaser flattening in
`runtime/phasers.rs` opens a group as it opened the sequence. `split_compound_decl` hoists a whole
group out of a statement-modifier `for` loop.

A temporary check panicked on a `SyntheticBlock` that the old reader matched and that held more
than one statement. It ran over every `t/` file and the whitelisted roast. It found the comma-list
and subscript-store producers, which now build the variant. `synthetic-block-consumers` is 40, and
`synthetic-block-sites` is 7.

### 6.6 Slice 6: the sigilless term declaration is `Stmt::TermDeclGroup`

A sigilless declaration that binds no container, `my \x = 5` or `my \x .= new`, lowers to
`Stmt::TermDeclGroup(Vec<Stmt>)`. It holds the term's `VarDecl`, marked `TermMark::Readonly`, alone.
It is built only by `ast::sigilless_decl::term_decl_group`, and is an alternative of
`ast::sequence!`. One that binds a container stays the one-declaration `Stmt::BindGroup` of
slice 3. The two producers are `sigilless_lower::build_sigilless_bind_stmt` and
`sigilless_decl::call_assign_expansion`. The consumers match the variant:

- the expression arm of `compile_block_stmt_value`. It used to find the wrapper with
  `var_marks::is_term_decl_group`, a sequence ending in a term declaration;
- the sigilless predeclaration scan (`SigillessPredecls`);
- `declared_one_by_one`;
- the phaser flattening;
- the pointy topic mark (`pointy_bind`);
- the statement-modifier split's `.=` reader, `lowered_method_assign_declaration`.

The TRIR sigilless-local arm matched `SyntheticBlock` beside `BindGroup`. It accepts only a
declaration marked `bound`, and that lowers to a `BindGroup` since slice 3, so the `SyntheticBlock`
alternative is gone.

A temporary check panicked on a `SyntheticBlock` ending in a term declaration that reached the
expression arm or the predeclaration scan. It ran over every `t/` file and the whitelisted roast,
and found nothing. `synthetic-block-consumers` is 36.

### 6.7 Slice 7: the `.=` declaration is `Stmt::MethodAssignGroup`

A written `.=` declaration lowers to `Stmt::MethodAssignGroup(Vec<Stmt>)`. The group holds either
the one declaration `my T $x = T.m(...)`, or the untyped `my $x; $x = $x.m(...)`, followed by the
postfix chain if there is one. It is built only by `ast::method_assign_decl::expand`, and is an
alternative of `ast::sequence!`. Two readers used to recognize the plain sequence by its shape:

- `declared_one_by_one` / `take_declared_one_by_one` matched any one-`VarDecl` `SyntheticBlock`.
  They now match a one-declaration `MethodAssignGroup` instead. A plain sequence is no longer
  read by contents anywhere in `src/ast`.
- the statement-modifier split's `lowered_method_assign_declaration` matches the variant beside
  `TermDeclGroup` (`my \x .= m`).

Some sites reached the plain sequence as a `SyntheticBlock` and read it for another reason. They
name the variant beside it, so they see the same statements as before: the phaser flattening,
`split_compound_decl` (`my $x .= m for ...`), the generic expression arm of
`compile_block_stmt_value`, and the package-body `has_runtime_part`.

A temporary check panicked when either reader met a `SyntheticBlock` that it would have read
before. It ran over every `t/` file and the whitelisted roast, and found nothing.
`synthetic-block-consumers` is 35.

### 6.8 Slice 8: the hoisted loop-condition declaration is `Stmt::LoopCondDeclGroup`

`while my $x { }` / `until my $done { }` (a condition that is a bare declaration with no
initializer) lowers to `Stmt::LoopCondDeclGroup(Vec<Stmt>)`: the hoisted `VarDecl`, then the
`While` that re-reads the variable. It is built only by `ast::loop_cond_decl::expand`, and is an
alternative of `ast::sequence!`.

The one reader that recognized the plain sequence by its shape was the supply lowering's
`split_loop_decl` (`[VarDecl, While]`), which splits the pair so a hoisted `CLOSE` registration can
land between the declaration and the loop. It now matches the variant.

Three sites reached the plain sequence as a `SyntheticBlock` for another reason. They name the
variant beside it, so they see the same statements as before: the phaser flattening,
`split_compound_decl`, and the generic expression arm of `compile_block_stmt_value`.

A temporary check panicked when the statement compiler or `split_loop_decl` met a plain
`[VarDecl, While]` sequence. It ran over every `t/` file and the whitelisted roast, and found
nothing. `synthetic-block-consumers` is 34.

### 6.9 Slice 9: attribute declaration groups are `Stmt::AttributeDeclGroup`; the `for`-modifier hoist moves to `src/ast`

Two readers in `rakuast/modifier_lower.rs` read a plain sequence by its contents.

- `is_attribute_declaration` matched a `SyntheticBlock` whose first statement is a `HasDecl`. Two
  lowerings produce one: the attribute lists `has ($.a, $.b)` / `has Int $.a: has Str $.b`
  (`ParsedStmt::AttributeGroup` / `AttributeColonArglist`), and the attribute compound initializer
  `has $!g //= 5`. Both now lower to `Stmt::AttributeDeclGroup(Vec<Stmt>)`, built only by
  `ast::attribute_list::{expand, compound}`, and the reader matches the variant. The phaser
  flattening, `attribute_modifier::expand` and the generic expression arm of
  `compile_block_stmt_value` name it beside the plain sequence.
- `split_compound_decl` hoisted the first statement of any declaration-led sequence out of a `for`
  modifier's loop. It does not ask which desugaring a block is: the rule is structural, and it
  covers about a dozen producers (`decl_compound_assign`, `decl_tail`, `var_does`, the
  statement-modifier split `my $x = 5 if C for L`, `temp my`, the bind and destructuring groups,
  the comma-declaration fallback, ...). Typing each of them would add variants that no other
  consumer reads, which option C rules out. The split moves as is to
  `ast::modifier_decl_hoist::split`, the one reader of that layout. Its dead arm for a hoisted
  `SyntheticBlock` is gone: the hoisted statement is always a `VarDecl` or a `GroupDecl`.

`synthetic-block-consumers` is 27.

### 6.10 The compound declaration is `Stmt::DeclCompoundGroup`

`my $x OP= EXPR` lowers to `Stmt::DeclCompoundGroup(Vec<Stmt>)`: the declaration, then the
assignment of the compound value. It is built only by `ast::decl_compound_assign::expand`. A
consumer needs to know which desugaring it is: the statement-modifier split
(`rakuast::decl_modifier_split`) declares the variable whatever an `if`/`unless`/`with`/`without`
says, and gates only the assignment, as it already did for `my $x = 1 if C` and the `.=`
declaration. Before this, `my $y += 1 if 0` left `$y` declared only inside the `if`, so it read as
`Nil` instead of `(Any)`. Under `for`, `my $y += $_ if $_ > 1 for 1..4` re-declared `$y` on every
iteration, giving 4 instead of 9. The phaser flattening, the `for`-modifier hoist and the generic
expression arm of `compile_block_stmt_value` name the variant beside the plain sequence.

### 6.11 Slice 10: the package header is `Stmt::PackageHeaderGroup`

A package-like declaration with a header (`class C:ver<1.0> is export { }`) lowers to
`Stmt::PackageHeaderGroup(Vec<Stmt>)`: the `__MUTSU_SET_META__` setters, the declaration, then
the `__MUTSU_EXPORT_TYPE__` registration. It is built only by `ast::package_header::wrap`. The
module's own readers (`declaration`, `declaration_mut`, `unwrap`) match the variant. They matched
any `SyntheticBlock` holding a type declaration before. The readers outside `src/ast` that
recognized the pair by its contents now ask the module:

- `begin_prologue::is_begin_time_stmt`: a header group is begin-time when its declaration is.
- the stub reorder in `helpers_ast_utils`: an intervening type declaration is
  `package_header::declaration(s)`.
- `package_body::has_runtime_part` mirrors `split_package_decl`, which splits any
  `ast::sequence!` member by member. It now matches `sequence!` too, so it no longer names
  `SyntheticBlock` or one typed group.

The phaser flattening and the generic expression arm of `compile_block_stmt_value` name the
variant beside the plain sequence.

Temporary checks panicked when any of these readers met a plain `SyntheticBlock` that it would
have read before. They ran over every `t/` file and the whitelisted roast, and found nothing.
`synthetic-block-consumers` is 24.

### 6.12 Slice 11: the pointy-topic restore mark has a producer and a reader in `src/ast`

A pointy `given`/`with` parameter's binding marks its declaration
`restore_pointy_given_topic`, so that the compiler restores the enclosing `$_` right after it. The
producer (`rakuast::pointy_bind`) wrapped a binding that is not a sequence, then matched
`SyntheticBlock | BindGroup | TermDeclGroup` to find the declaration. The two compiler readers
(the statement and the expression `given` arms) matched `SyntheticBlock | BindGroup` to look
inside. This is a different list, so a marked `TermDeclGroup` went unread. Both halves now live in
`ast::var_marks`, over `ast::sequence!`:

- `with_restore_pointy_given_topic(binding)` wraps a non-sequence binding and marks its last
  declaration;
- `restores_pointy_given_topic(stmt)` reads the mark.

The readers learn nothing from the sequence's shape; the mark carries the meaning.

Not changed, and still reading a plain sequence's contents:

- the phaser flattening's `MarkReadonly` guard. `pointy_bind` still builds
  `SyntheticBlock([VarDecl, MarkReadonly(Alias)])` for a native-typed pointy parameter.
- `decl_modifier_split::split_decl_for_topic_modifier`, which reads its own module's split output.

`synthetic-block-consumers` is 20.
