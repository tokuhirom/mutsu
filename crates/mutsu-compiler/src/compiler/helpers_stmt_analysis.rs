use super::*;

use crate::lexical_import_marks::EVAL_UNIT_MARK;

/// An import region that is being compiled (`open_import_scope_region`).
pub(super) struct ImportScopeRegion {
    /// The `OpCode::ImportScope`, when the block needs one.
    op: Option<usize>,
    region_mark: usize,
    chain_mark: usize,
    /// What was noted of the import sets open around the block.
    around: Vec<(Symbol, Option<usize>, Option<usize>)>,
}

impl Compiler {
    /// Whether `stmts` declares a `state` variable at its OWN statement level.
    ///
    /// Deliberately shallow: a `state` inside a nested loop, `if` branch or bare
    /// block belongs to that construct's clone and is reset at ITS entry (see
    /// `OpCode::ResetStateLocals` / `reset_state_locals_in_range`), so descending
    /// would only make this block emit a redundant reset. Drives whether an
    /// inline nested block needs a `ResetStateLocals` at all, so the common
    /// state-free `if` keeps its current bytecode. A statement modifier opens no
    /// block, so `state $n = 0 if 1` declares at this level.
    // Cost: O(n), n = size of the part of `stmts` in the block's own scope.
    pub(super) fn stmts_declare_state(stmts: &[Stmt]) -> bool {
        super::body_scans::stmts_declare_state(stmts)
    }

    /// Emit a [`OpCode::ResetStateLocals`] for an inline nested block body that
    /// declares `state` at its own level, returning the index to patch once the
    /// body is compiled. `None` (nothing emitted) otherwise.
    pub(super) fn emit_nested_block_state_reset(&mut self, stmts: &[Stmt]) -> Option<usize> {
        Self::stmts_declare_state(stmts)
            .then(|| self.code.emit(OpCode::ResetStateLocals { body_end: 0 }))
    }

    /// Whether a loop body consists of exactly one source `{ ... }` block
    /// (the statement-modifier form `{ ... } for @xs` parses that way, with
    /// only `SetLine` markers beside it). That block IS the loop's body — the
    /// loop statement clones it once and its iterations share the clone, so
    /// its `state` must persist across iterations (raku: `{ state $n = 0;
    /// $n = $n + 1; say $n } for 1..3` prints 1 2 3). The compile sites set
    /// [`Compiler::suppress_loop_block_state_reset`] from this so the block's
    /// per-execution `ResetStateLocals` is skipped; the loop-entry reset
    /// already restarts the state when the loop STATEMENT re-executes.
    pub(super) fn loop_body_is_sole_block(body: &[Stmt]) -> bool {
        let mut semantic = body.iter().filter(|s| !s.is_marker());
        matches!(
            (semantic.next(), semantic.next()),
            (Some(Stmt::Block(_)), None)
        )
    }

    /// [`Self::emit_nested_block_state_reset`] for an `if`/`unless` branch: a
    /// postfix statement MODIFIER introduces no block, so the statement it gates
    /// belongs to the enclosing block and its `state` must not restart
    /// (`sub f { state $n = 0 if 1; ++$n }` counts across calls).
    pub(super) fn emit_branch_state_reset(
        &mut self,
        stmts: &[Stmt],
        is_statement_modifier: bool,
    ) -> Option<usize> {
        // An `elsif` / `orwith` clause is no block: its condition belongs to the
        // block the conditional is in, and its own branches reset themselves.
        (!is_statement_modifier && !crate::ast::is_chain_clause(stmts))
            .then(|| self.emit_nested_block_state_reset(stmts))
            .flatten()
    }

    /// Patch the [`OpCode::ResetStateLocals`] emitted by
    /// [`Self::emit_nested_block_state_reset`] to end at the current position.
    pub(super) fn patch_nested_block_state_reset(&mut self, idx: Option<usize>) {
        if let Some(idx) = idx {
            self.code.patch_reset_state_locals_end(idx);
            self.scope_once_sites(idx);
        }
    }

    /// Check if a statement list contains `let` or `temp` saves this block's
    /// save frame must resolve (not inside closures, routines or loop bodies,
    /// which own a frame of their own).
    ///
    /// This is what decides whether a block gets an `OpCode::LetBlock` save
    /// frame, so every position a `let` can hide in has to be seen — a
    /// declaration's or an assignment's initializer (`my $seen = $( let $a =
    /// 23; $a )`, GH-7645), a ternary arm, an operand, a `given`/`when` body.
    /// Missing one does not merely defer the resolution to the enclosing
    /// block: nothing resolves the save at all and the speculative value
    /// becomes permanent. The walk is `body_scans::has_let` (ADR-0137).
    // Cost: O(n), n = size of `stmts` outside nested code objects.
    pub(super) fn has_let_deep(stmts: &[Stmt]) -> bool {
        super::body_scans::has_let(stmts, false)
    }

    /// Whether a block of `stmts` has a `temp` or `let` of its own to take back.
    // Cost: O(n), n = size of `stmts` outside nested code objects.
    pub fn saves_variables(stmts: &[Stmt]) -> bool {
        Self::has_let_deep(stmts)
    }

    /// Check if a statement list contains actual `let` (not `temp`) statements.
    /// Used to decide whether the block's return value matters for save/restore.
    // Cost: O(n), n = size of `stmts` outside nested code objects.
    pub(super) fn has_real_let_deep(stmts: &[Stmt]) -> bool {
        super::body_scans::has_let(stmts, true)
    }

    /// Compile `body` inside an `OpCode::ImportScope` region when `stmts` (the
    /// block it compiles) directly contains a `use`/`no`/`import`. An import
    /// is lexical to its block, and a module's EXPORT may attach a LEAVE
    /// phaser to that block (`runtime::attach_target`); the region is what
    /// closes both on every exit. Blocks that the compiler inlines (a tail
    /// block, a loop body) have no other scope opcode to hang this on.
    // Cost: O(s) plus `body`, s = statements of the block.
    pub(super) fn with_import_scope_region(
        &mut self,
        stmts: &[Stmt],
        body: impl FnOnce(&mut Self),
    ) {
        let region = self.open_import_scope_region(stmts);
        body(self);
        self.close_import_scope_region(region);
    }

    /// Open the region of [`Self::with_import_scope_region`] for a block whose
    /// compiler is no closure; [`Self::close_import_scope_region`] ends it.
    // Cost: O(s), s = statements of the block.
    pub(super) fn open_import_scope_region(&mut self, stmts: &[Stmt]) -> ImportScopeRegion {
        let region_mark = self.import_region_chain.len();
        let op = self.emit_import_scope_region(stmts);
        // The block may open a set that is open around it already, the unit's
        // `use` of the same import list: what was noted of that one holds
        // again behind the block.
        let around: Vec<_> = match op {
            Some(_) => (self.lexical_import_chain.iter())
                .map(|&id| {
                    let mark = self.lexical_set_decl_mark.get(&id).copied();
                    (id, mark, self.lexical_set_scope.get(&id).copied())
                })
                .collect(),
            None => Vec::new(),
        };
        let chain_mark = self.enter_lexical_use_block(stmts);
        ImportScopeRegion {
            op,
            region_mark,
            chain_mark,
            around,
        }
    }

    // Cost: O(i), i = the import sets open around the block.
    pub(super) fn close_import_scope_region(&mut self, region: ImportScopeRegion) {
        self.lexical_import_chain.truncate(region.chain_mark);
        for (id, mark, scope) in region.around {
            match mark {
                Some(mark) => self.lexical_set_decl_mark.insert(id, mark),
                None => self.lexical_set_decl_mark.remove(&id),
            };
            match scope {
                Some(scope) => self.lexical_set_scope.insert(id, scope),
                None => self.lexical_set_scope.remove(&id),
            };
        }
        self.import_region_chain.truncate(region.region_mark);
        if let Some(op) = region.op {
            self.code.patch_import_scope_end(op);
        }
    }

    /// Whether a block with the statements `stmts` is an import region: it has
    /// a `use` or an operator routine of its own.
    // Cost: O(s), s = statements of the block.
    pub fn opens_import_region(stmts: &[Stmt]) -> bool {
        Self::import_region_start(stmts).is_some()
    }

    /// Emit the `OpCode::ImportScope` that opens the import region of `stmts`
    /// (a block body) when it holds an import statement or declares a plain
    /// built-in operator routine of its own (#17771), and open the region
    /// for the code compiled next: its key joins `import_region_chain`, which
    /// the caller truncates when the block ends. The key is the unit's file
    /// plus the line of the block's first import statement, so a recompile of
    /// the same AST (a `.map` callback) names the same region.
    // Cost: O(s), s = statements of the block.
    pub(super) fn emit_import_scope_region(&mut self, stmts: &[Stmt]) -> Option<usize> {
        let first = Self::import_region_start(stmts)?;
        let region = self.import_region_key(stmts, first);
        self.import_region_chain.push(region);
        Some(self.code.emit(OpCode::ImportScope {
            body_end: 0,
            region,
        }))
    }

    /// Open the lexical import sets of the `use`s `stmts` (a block body)
    /// holds: every call site the block encloses sees them, one before the
    /// `use` included (ADR-8751). Only a block below the unit's top level
    /// comes here -- the unit's own statements are not a block region -- so a
    /// top-level import stays the whole unit's, on the registry. Returns the
    /// mark to truncate `lexical_import_chain` back to on exit.
    // Cost: O(s), s = statements of the block.
    pub(super) fn enter_lexical_use_block(&mut self, stmts: &[Stmt]) -> usize {
        let mark = self.lexical_import_chain.len();
        let mut local_multis: Option<Vec<String>> = None;
        let mut earlier: Vec<Symbol> = Vec::new();
        for stmt in stmts {
            if let Some(id) = Self::block_lexical_use_set_id(stmt) {
                let local = local_multis.get_or_insert_with(|| Self::block_multi_names(stmts));
                let own = Self::with_block_multis(id, local);
                self.note_use_set_exports(own, stmt);
                let id = Self::with_earlier_uses(own, &earlier);
                self.note_use_set_exports(id, stmt);
                if !earlier.contains(&own) {
                    earlier.push(own);
                }
                // A block's `use` of the import list the unit's own `use`
                // opened is the block's own set: it takes a second entry.
                if !self.lexical_import_chain.contains(&id) || self.unit_active_sets.contains(&id) {
                    self.lexical_import_chain.push(id);
                    let mark =
                        self.inherited_scope_routine_decls.len() + self.scope_routine_decls.len();
                    self.lexical_set_decl_mark.insert(id, mark);
                    let scope = self.enclosing_scopes.len() + self.local_scopes.len();
                    self.lexical_set_scope.insert(id, scope);
                }
            }
        }
        // The block's own plain operator routines bind in a set of their own
        // (#17771).
        self.enter_block_operator_set(stmts);
        mark
    }

    /// Note what the `use` statement `stmt`, which fills the set `id`, may
    /// bind (ADR-22620 D1): the routines its module exports to it when the
    /// parse loaded the module for this very statement, so its export list
    /// is complete; otherwise nothing is known and the set may bind any name.
    /// Two `use`s that fill the same set keep the list only when both know
    /// it and agree. The table is process-wide: a routine body compiled
    /// later, by a compiler seeded with the chain alone
    /// (`seed_lexical_import_chain_from`), asks it too.
    // Cost: O(r), r = routines the `use` imports.
    pub(super) fn note_use_set_exports(&mut self, id: Symbol, stmt: &Stmt) {
        let known = match stmt {
            // `Test`'s list is fixed, so it is known without a parse that
            // loaded the module: a RakuAST tree has no use site, and an
            // unknown set puts a prefix on every operator of the unit.
            Stmt::Use {
                module,
                arg: None,
                tags,
                condition: None,
                ..
            } if module == "Test" && tags.is_empty() => Some(std::sync::Arc::new(
                crate::parser::TEST_EXPORTS
                    .iter()
                    .map(|n| Symbol::intern(n))
                    .collect(),
            )),
            Stmt::Use {
                site,
                condition: None,
                imports,
                ..
            } if *site != 0 => Some(std::sync::Arc::new(
                imports
                    .iter()
                    .map(|n| Symbol::intern(n))
                    .collect::<std::collections::HashSet<Symbol>>(),
            )),
            _ => None,
        };
        let mut table = use_set_exports().write().unwrap_or_else(|e| e.into_inner());
        match table.get(&id) {
            Some(prev) if *prev != known => {
                table.insert(id, None);
            }
            Some(_) => {}
            None => {
                table.insert(id, known);
            }
        }
    }

    /// Whether the set `id` may bind the routine `name`: its `use`'s export
    /// list is unknown, or names it (ADR-22620 D1). A set no `use` statement
    /// noted (a block's own operator set) may bind anything.
    // Cost: O(1).
    pub(super) fn use_set_may_bind(&self, id: Symbol, name: Symbol) -> bool {
        let table = use_set_exports().read().unwrap_or_else(|e| e.into_inner());
        match table.get(&id) {
            Some(Some(names)) => names.contains(&name) || Self::set_extends_family(id, name),
            _ => true,
        }
    }

    /// Whether a `use` in a block around the code compiled here binds the
    /// routine `name` nearer than the innermost `my &name`
    /// (`my &f; { use M; f() }` calls M's `f`).
    // Cost: O(c), c = open import sets; else also O(s), s = scope frames.
    pub(super) fn import_hides_amp(&self, name: &str) -> bool {
        if self.lexical_set_scope.is_empty() {
            return false;
        }
        let sym = Symbol::intern(name);
        let table = use_set_exports().read().unwrap_or_else(|e| e.into_inner());
        let import = self
            .lexical_import_chain
            .iter()
            .filter(|id| matches!(table.get(id), Some(Some(names)) if names.contains(&sym)))
            .filter_map(|id| self.lexical_set_scope.get(id))
            .max();
        let Some(&import) = import else {
            return false;
        };
        let key = crate::symbol::amp_sym(sym).as_str();
        let outer = self.enclosing_scopes.len();
        let binding = self
            .local_scopes
            .iter()
            .rposition(|frame| frame.contains_key(key))
            .map(|i| outer + i)
            .or_else(|| {
                self.enclosing_scopes
                    .iter()
                    .rposition(|frame| frame.contains_key(key))
            });
        binding.is_some_and(|binding| binding < import)
    }

    /// Whether a `use` in a block around the code compiled here is known to
    /// export the operator `name`, and no nearer scope declares one. Another
    /// routine is asked for in the import sets before its binding.
    // Cost: O(1) outside every `use`-block and for a plain name; else O(c * d),
    // c = open import sets, d = the routines of the scopes around the code.
    pub(super) fn import_hides_operator(&self, name: Symbol) -> bool {
        if self.lexical_import_chain.is_empty() || !name.with_str(|n| n.contains(":<")) {
            return false;
        }
        let table = use_set_exports().read().unwrap_or_else(|e| e.into_inner());
        self.lexical_import_chain.iter().any(|id| {
            matches!(table.get(id), Some(Some(names)) if names.contains(&name))
                && self.lexical_set_decl_mark.get(id).is_some_and(|mark| {
                    let outer = self.inherited_scope_routine_decls.iter();
                    let mut nearer = outer.chain(&self.scope_routine_decls).skip(*mark);
                    !nearer.any(|&(_, decl)| decl == name)
                })
        })
    }

    /// The `multi`/`proto` routine names `stmts` (a block body) declares
    /// directly, sorted. A built-in operator is left out: its family keeps
    /// its registry alias or binds through `crate::lexical_builtin_op`. A
    /// user operator that is no built-in one is kept (#8751): its imported
    /// family would bind in the block's set, so [`Self::with_block_multis`]
    /// names it apart and the import keeps the registry path for it.
    // Cost: O(s log s), s = statements of the block.
    pub fn block_multi_names(stmts: &[Stmt]) -> Vec<String> {
        let mut names: Vec<String> = Vec::new();
        Self::collect_block_multi_names(stmts, &mut names);
        names.sort();
        names.dedup();
        names
    }

    /// The lexical import set id of a `use` in a block that declares the
    /// multi families `local` of its own: the base id plus those names, which
    /// the import must merge with rather than hide (`{ use M; multi f($x)
    /// {...} }` dispatches over M's and the block's candidates of `f`), so
    /// such a family keeps the registry path (ADR-8751 stage 2).
    // Cost: O(n), n = length of the names.
    ///
    /// A user operator the block extends goes in a section of its own
    /// (`BLOCK_OPS_MARK`): the family binding asks for it, and the import
    /// leaves the operator to the registry, where the block's candidates are.
    pub fn with_block_multis(id: Symbol, local: &[String]) -> Symbol {
        if local.is_empty() {
            return id;
        }
        let (ops, multis): (Vec<&str>, Vec<&str>) = local
            .iter()
            .map(String::as_str)
            .partition(|name| name.contains(":<"));
        let mut text = id.resolve().to_string();
        if !multis.is_empty() {
            text.push_str(crate::lexical_import_marks::BLOCK_MULTIS_MARK);
            text.push_str(&multis.join(","));
        }
        if !ops.is_empty() {
            text.push_str(crate::lexical_import_marks::BLOCK_OPS_MARK);
            text.push_str(&ops.join(","));
        }
        Symbol::intern(&text)
    }

    /// The id of the set `id` for a `use` that stands after the `use`s
    /// filling `earlier` in the same block. A multi family two of them import
    /// is one family there (#23099), so the set then differs from the one the
    /// same `use` fills in another block; `id` itself when no earlier `use`
    /// exports a routine of the same name.
    // Cost: O(e * r + n), e = `earlier`, r = routines `id` imports, n = the
    // length of the ids.
    fn with_earlier_uses(id: Symbol, earlier: &[Symbol]) -> Symbol {
        if earlier.is_empty() || earlier.contains(&id) {
            return id;
        }
        let shared: Vec<String> = {
            let table = use_set_exports().read().unwrap_or_else(|e| e.into_inner());
            let Some(Some(names)) = table.get(&id) else {
                return id;
            };
            earlier
                .iter()
                .filter(|set| match table.get(*set) {
                    Some(Some(other)) => names.iter().any(|name| other.contains(name)),
                    _ => false,
                })
                // The marks inside an earlier id are not this id's sections.
                .map(|set| set.resolve().replace('\u{1}', "\u{2}"))
                .collect()
        };
        if shared.is_empty() {
            return id;
        }
        Symbol::intern(&format!(
            "{}{}{}",
            id.resolve(),
            crate::lexical_import_marks::AFTER_USES_MARK,
            shared.join("\u{3}")
        ))
    }

    /// Whether the set `id` names `name` as a family its block extends with a
    /// `multi` of its own (`BLOCK_MULTIS_MARK` / `BLOCK_OPS_MARK`).
    // Cost: O(n), n = length of the id.
    pub(super) fn set_extends_family(id: Symbol, name: Symbol) -> bool {
        use crate::lexical_import_marks::{BLOCK_MULTIS_MARK, BLOCK_OPS_MARK, id_section};
        let text = id.resolve();
        (text.contains(BLOCK_MULTIS_MARK) || text.contains(BLOCK_OPS_MARK))
            && (id_section(&text, BLOCK_MULTIS_MARK).contains(&name)
                || id_section(&text, BLOCK_OPS_MARK).contains(&name))
    }

    /// Whether the operator routine `name` is a user operator that is no
    /// built-in one, whose imported multi family binds in a block's set.
    // Cost: O(m), m = bytes of `name`.
    pub(super) fn is_user_only_operator(name: &str) -> bool {
        !crate::lexical_builtin_op::binds_lexically(name)
            && crate::lexical_builtin_op::lexically_bindable_operator(name)
    }

    /// The lexical import set the `use` statement `stmt` fills: its id as
    /// [`Self::enter_lexical_use_block`] opened it for the innermost block.
    // Cost: O(c + n), c = open import sets, n = length of an id.
    pub(super) fn open_lexical_use_set(&mut self, stmt: &Stmt) -> Option<Symbol> {
        let full = Self::block_lexical_use_set_id(stmt)?;
        // The unit's own top-level `use` opens its set where it stands
        // (`defer_unit_lexical_use_sets`).
        let base_text = full.resolve();
        // A module unit's sets are marked as the module's own.
        let module_text = self.module_unit_set_id(full).resolve();
        // A block's `use` of the same import list (already in the chain) is
        // that block's own, not the unit's.
        if let Some(i) = self.deferred_unit_sets.iter().position(|id| {
            (Self::set_id_matches(*id, base_text.as_str())
                || Self::set_id_matches(*id, module_text.as_str()))
                && !self.lexical_import_chain.contains(id)
        }) {
            let id = self.deferred_unit_sets.remove(i);
            self.lexical_import_chain.push(id);
            // Only the unit's set is subject to `unit_set_line`.
            self.unit_active_sets.insert(id);
        }
        // An `EVAL` unit's sets leave the variables out
        // (`enter_eval_unit_lexical_uses`).
        [
            full,
            self.module_unit_set_id(full),
            Self::eval_unit_set_id(full),
        ]
        .into_iter()
        .find_map(|base| {
            let base_text = base.resolve();
            self.lexical_import_chain
                .iter()
                .rev()
                .copied()
                .find(|id| Self::set_id_matches(*id, base_text.as_str()))
        })
    }

    /// Whether the set `id` is the one for the import list `base_text`: the
    /// list itself or the list plus the multi families (or user operator
    /// families) its block declares and the earlier `use`s of the block.
    // Cost: O(n), n = length of an id.
    fn set_id_matches(id: Symbol, base_text: &str) -> bool {
        let text = id.resolve();
        text.as_str() == base_text
            || text.strip_prefix(base_text).is_some_and(|rest| {
                rest.starts_with(crate::lexical_import_marks::BLOCK_MULTIS_MARK)
                    || rest.starts_with(crate::lexical_import_marks::BLOCK_OPS_MARK)
                    || rest.starts_with(crate::lexical_import_marks::AFTER_USES_MARK)
            })
    }

    /// Declare the import sets of the main unit's top-level `use`s (ADR-8751).
    /// A set becomes part of the unit's own chain where its `use` stands
    /// ([`Self::open_lexical_use_set`]): a statement before it, such as
    /// `&ok` in a block that `use`s Test, still means the name it meant.
    /// Routines and closures compiled meanwhile (the hoisted `sub`s) see
    /// every set, since a routine body is late-bound.
    // Cost: O(s), s = statements of the unit.
    ///
    /// A module unit's sets (`module_unit`) carry `MODULE_UNIT_MARK`: the
    /// variables, constants and types such a `use` imports are pad bindings
    /// of the module's mainline, which the load moves into the module's
    /// compunit lexicals once the mainline has run, so the module's routines
    /// keep them (`ModuleState::module_unit_bound_imports`).
    pub fn defer_unit_lexical_use_sets(&mut self, stmts: &[Stmt], module_unit: bool) {
        let mut local_multis: Option<Vec<String>> = None;
        let mut line = None;
        if module_unit {
            self.module_unit_own_names = Some(Self::unit_declared_names(stmts));
        }
        for stmt in stmts {
            if let Stmt::SetLine(n, _) = stmt {
                line = Some(*n);
            }
            if let Some(id) = Self::lexical_use_set_id(stmt) {
                let id = if module_unit {
                    self.module_unit_set_id(id)
                } else {
                    id
                };
                let local = local_multis.get_or_insert_with(|| Self::block_multi_names(stmts));
                let id = Self::with_block_multis(id, local);
                self.note_use_set_exports(id, stmt);
                if !self.deferred_unit_sets.contains(&id) {
                    self.deferred_unit_sets.push(id);
                    self.lexical_set_decl_mark.insert(id, 0);
                    if let Some(line) = line {
                        self.unit_set_line.insert(id, line);
                    }
                }
            }
        }
    }

    /// The lexical import set id of `stmt` when it is a `use` that binds
    /// routines lexically in its block (ADR-8751 stage 1): a module `use`
    /// (an `:if` condition does not matter). The id names the import list, not the
    /// statement, so a recompile of the block finds the same set and every
    /// `use` importing the same list shares it.
    // Cost: O(n), n = size of the `use`'s argument expression.
    pub fn lexical_use_set_id(stmt: &Stmt) -> Option<Symbol> {
        Self::use_set_id(stmt, false)
    }

    /// [`Self::lexical_use_set_id`] for a `use` below the unit's top level:
    /// `Test` and `Test::*` bind in the block too, while the unit's own
    /// top-level `use Test` stays the whole unit's, on the registry.
    // Cost: O(n), n = size of the `use`'s argument expression.
    pub fn block_lexical_use_set_id(stmt: &Stmt) -> Option<Symbol> {
        Self::use_set_id(stmt, true)
    }

    // Cost: O(n), n = size of the `use`'s argument expression.
    fn use_set_id(stmt: &Stmt, in_block: bool) -> Option<Symbol> {
        let Stmt::Use {
            module, tags, arg, ..
        } = stmt
        else {
            return None;
        };
        // A `use X:if(COND)` opens its set like an unconditional one: the
        // routines it imports are lexical to the scope either way, and a set
        // the false branch never fills is simply empty (#16583).
        if in_block {
            super::begin_use::lexically_importable_module_name(module, tags)?;
        } else {
            super::begin_use::preloadable_module_name(module, tags, None, None)?;
        }
        if tags.iter().any(|t| t == "from") {
            return None;
        }
        let vars = if arg.is_none() {
            Self::block_imported_vars_id_suffix(module, tags)
        } else {
            String::new()
        };
        let arg = arg.as_ref().map(|a| format!("{a:?}")).unwrap_or_default();
        Some(Symbol::intern(&format!(
            "{module}\u{1}{}\u{1}{arg}{vars}",
            tags.join(",")
        )))
    }

    /// Start this recompile of a block's body (a `.map`/`gather` callback
    /// compiled again from its AST) inside the import sets its original
    /// compile `origin` was under (ADR-8751): the chain every call site of
    /// `origin` shares, its outermost sets. A `use` inside the body opens
    /// its own again as the body compiles.
    // Cost: O(s * c), s = call-site chains of `origin`, c = sets per chain.
    pub fn seed_lexical_import_chain_from(&mut self, origin: &crate::opcode::CompiledCode) {
        // The routines declared around the body still shadow the imports of
        // the sets opened before them (`lexical_import_chain_idx`).
        self.inherited_scope_routine_decls = origin
            .enclosing_routine_decls
            .iter()
            .map(|&decl| (0, decl))
            .collect();
        self.outer_routine_names
            .extend(origin.own_rewritten_routines.iter().copied());
        for &(id, mark) in &origin.enclosing_set_decl_marks {
            self.lexical_set_decl_mark.insert(id, mark as usize);
        }
        self.import_region_chain = origin
            .enclosing_import_regions
            .iter()
            .rev()
            .copied()
            .collect();
        let mut chains = origin.lexical_import_chains.iter();
        let Some(first) = chains.next() else {
            // No call site recorded a chain: the body still starts inside the
            // sets around the closure (a nested closure may call an import).
            if !origin.enclosing_import_chain.is_empty() {
                self.seed_lexical_import_chain(origin.enclosing_import_chain.clone());
            }
            return;
        };
        // The sets around the closure that one of its call sites reads. A
        // site's chain leaves out the sets that do not bind its name (a set
        // opened before the block's own routine of the name), so the sites
        // need not share a suffix: `Thing + 1` under a block's `multi
        // infix:<+>` reads [block, unit-use] for `Thing` and [block] for `+`
        // (#18617). Each name is filtered again as the body recompiles.
        if !origin.enclosing_import_chain.is_empty() {
            let used: Vec<Symbol> = origin
                .enclosing_import_chain
                .iter()
                .copied()
                .filter(|id| {
                    origin
                        .lexical_import_chains
                        .iter()
                        .any(|chain| chain.contains(id))
                })
                .collect();
            self.seed_lexical_import_chain(used);
            return;
        }
        // A closure records the sets around it, so there are none: those of its
        // call sites belong to blocks inside it.
        if !origin.is_routine {
            return;
        }
        // Innermost first, so the shared outer sets are a common suffix.
        let mut common: &[Symbol] = first;
        for chain in chains {
            let shared = common
                .iter()
                .rev()
                .zip(chain.iter().rev())
                .take_while(|(a, b)| a == b)
                .count();
            common = &common[common.len() - shared..];
        }
        self.seed_lexical_import_chain(common.to_vec());
    }

    /// Open the import sets of the top-level `use`s of an `EVAL`'d unit
    /// `stmts` for the whole unit (ADR-8751): what such a `use` imports is
    /// lexical to the EVAL, so it binds as a block's `use` does.
    // Cost: O(s), s = top-level statements.
    ///
    /// The variables, constants and types such a `use` imports are declared
    /// as the EVAL's own top-level lexicals, like a `my` there: the EVAL's
    /// lexical cleanup (`run_eval_unit_stmts`, `eval_declared_lexical_keys`)
    /// takes them out of the caller's env once the EVAL returns. The set ids
    /// carry `EVAL_UNIT_MARK`: a block's `use` of the same import list fills
    /// a set of its own, which an `EVAL`'s import must not stand in for
    /// (`lexical_import_replay`).
    pub fn enter_eval_unit_lexical_uses(&mut self, stmts: &[Stmt]) {
        for (stmt, id) in stmts.iter().zip(Self::eval_unit_use_set_ids(stmts)) {
            let Some(id) = id else { continue };
            self.note_use_set_exports(id, stmt);
            if !self.lexical_import_chain.contains(&id) {
                self.lexical_import_chain.push(id);
            }
        }
    }

    /// The lexical import set id of each top-level statement of an `EVAL`'d
    /// unit `stmts` that is a `use` filling one
    /// ([`Self::enter_eval_unit_lexical_uses`]), `None` for every other.
    // Cost: O(s), s = top-level statements.
    pub fn eval_unit_use_set_ids(stmts: &[Stmt]) -> Vec<Option<Symbol>> {
        let mut local_multis: Option<Vec<String>> = None;
        stmts
            .iter()
            .map(|stmt| {
                let id = Self::eval_unit_set_id(
                    // `Test` too: the closures that outlive the `EVAL` call it.
                    Self::lexical_use_set_id(stmt)
                        .or_else(|| Self::block_lexical_use_set_id(stmt))?,
                );
                let local = local_multis.get_or_insert_with(|| Self::block_multi_names(stmts));
                Some(Self::with_block_multis(id, local))
            })
            .collect()
    }

    /// The import sets of the main unit's top-level `use`s, innermost first:
    /// the chain a routine of the unit is compiled under
    /// ([`Self::defer_unit_lexical_use_sets`], which this mirrors). For a
    /// compile of a routine body made outside the unit's own compile, such as
    /// the CHECK-time pre-registration of an inline package's subs.
    // Cost: O(s), s = statements of the unit.
    pub fn unit_use_set_ids(stmts: &[Stmt]) -> Vec<Symbol> {
        let mut probe = Compiler::new();
        probe.defer_unit_lexical_use_sets(stmts, false);
        probe.deferred_unit_sets.into_iter().rev().collect()
    }

    /// The id of the `EVAL`-unit set for the block set id `id`: the same
    /// import list, marked `EVAL_UNIT_MARK`.
    // Cost: O(n), n = length of `id`.
    fn eval_unit_set_id(id: Symbol) -> Symbol {
        Symbol::intern(&format!("{}{EVAL_UNIT_MARK}", id.resolve()))
    }

    /// Open the import region of an `EVAL` unit's own scope for the code
    /// compiled next (the routines it declares list it among their
    /// `enclosing_import_regions`).
    // Cost: O(1).
    pub fn seed_import_region(&mut self, region: Symbol) {
        self.import_region_chain.push(region);
    }

    /// Start this (EVAL) unit inside the import sets `innermost_first` of the
    /// blocks running around its `EVAL` call (ADR-8751).
    pub fn seed_lexical_import_chain(&mut self, innermost_first: Vec<Symbol>) {
        self.lexical_import_chain = innermost_first.into_iter().rev().collect();
    }

    /// The `LexImportCall` chain index for a bareword call of `name` compiled
    /// here, or `None` when no enclosing block `use`s a module or the name
    /// cannot be an imported routine's.
    // Cost: O(c), c = enclosing `use`-blocks.
    /// Mark this code as naming lexicals by string when a routine it declares
    /// does (`sub inner { ::('$x') }` in a closure body): the routine is not
    /// linked to the code it is declared in, so it resolves such a name
    /// through this code's frame, and that frame's capture must hold every
    /// lexical its creation site sees, as cells (#13595). Run before
    /// `compute_needs_env_sync`, which reads the flag.
    // Cost: O(r), r = routines compiled in this body (its own compiler's
    // `compiled_functions` or its code's `compiled_fns`, which hold nothing
    // from outside it).
    pub(super) fn note_routines_naming_lexicals(&mut self) {
        // A closure body hands its routines to its code (`compiled_fns`)
        // before this runs; a sub body still holds them.
        let names_lexicals = self
            .compiled_functions
            .values()
            .chain(self.code.compiled_fns.iter().flat_map(|fns| fns.values()))
            .any(|cf| cf.code.static_name_lookup);
        if names_lexicals {
            self.code.static_name_lookup = true;
        }
    }

    /// Emit an `OpCode::LexImportInfix` prefix for the binary `InfixFunc` over
    /// operator `op` the caller emits next, when an enclosing block's `use`
    /// may have imported `infix:<op>` (ADR-8751 stage 2). Every path that
    /// emits a binary `InfixFunc` calls this -- the RakuAST frontend lowers a
    /// user operator to an `Expr::Binary`, not an `Expr::InfixFunc`.
    // Cost: O(c + m), c = enclosing `use`-blocks, m = bytes of `op`.
    pub(super) fn emit_lex_import_infix(&mut self, op: &str) {
        let name = Symbol::intern(&format!("infix:<{op}>"));
        // The `InfixFunc` op finds the binding of an operator that a block or
        // an `EVAL` unit around this closure declares (`block_lexsubs.rs`). A
        // block that extends an imported family binds both in the import set.
        if self.reads_enclosing_lexsub(name)
            && !self
                .lexical_import_chain
                .iter()
                .any(|id| Self::set_extends_family(*id, name))
        {
            self.note_lexsub_ref(name);
            // Unless a `use` nearer than that declaration binds the operator:
            // its set is asked first, and answers only what it imported. Of a
            // set that an `EVAL` was seeded with the place is not known.
            let placed = |id: &Symbol| self.lexical_set_decl_mark.contains_key(id);
            if !self.lexical_import_chain.iter().any(placed) {
                return;
            }
        }
        if let Some(chain_idx) = self.lexical_import_chain_idx(name) {
            let name_idx = self.code.add_constant(Value::str(name.resolve()));
            self.code.emit(OpCode::LexImportInfix {
                chain_idx,
                name_idx,
            });
        }
    }

    /// Emit an `OpCode::LexImportBuiltinOp` prefix for the binary `opcode`
    /// the caller emits next, when an enclosing block's `use` may have
    /// imported user candidates of the built-in operator it applies
    /// (ADR-8751 stage 2, `crate::lexical_builtin_op`).
    // Cost: O(c), c = enclosing `use`-blocks; O(1) outside every `use`-block.
    pub(super) fn emit_lex_import_builtin_op(&mut self, opcode: &OpCode) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        if let Some(name) = crate::lexical_builtin_op::infix_of_opcode(opcode) {
            self.emit_lex_import_builtin_named(name);
        } else if let Some(name) = crate::lexical_builtin_op::relation_of_opcode(opcode)
            .or_else(|| crate::lexical_builtin_op::replaced_infix_of_opcode(opcode))
        {
            // A set relation's opcode, and every other op of
            // `crate::lexical_builtin_op::is_replaced_infix`, asks no user
            // candidate: an imported one replaces the op through the call
            // prefix, which skips it on a hit.
            let sym = Symbol::intern(name);
            if let Some(chain_idx) = self.lexical_import_chain_idx(sym) {
                let name_idx = self.code.add_constant(Value::str(name.to_string()));
                self.code.emit(OpCode::LexImportInfix {
                    chain_idx,
                    name_idx,
                });
            }
        }
    }

    /// [`Self::emit_lex_import_builtin_op`] for the compound assignment over
    /// `op` the caller emits next.
    // Cost: as `emit_lex_import_builtin_op`.
    pub(super) fn emit_lex_import_builtin_compound(&mut self, op: crate::opcode::CompoundBaseOp) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        if let Some(name) = crate::lexical_builtin_op::infix_of_compound(op) {
            self.emit_lex_import_builtin_named(name);
        }
    }

    /// [`Self::emit_lex_import_builtin_op`] for the subscript op
    /// (`OpCode::Index`) the caller emits next: its user candidates are
    /// `postcircumfix:<[ ]>`'s or `postcircumfix:<{ }>`'s.
    // Cost: as `emit_lex_import_builtin_op`.
    pub(super) fn emit_lex_import_subscript(&mut self, is_positional: bool) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        self.emit_lex_import_builtin_named(crate::lexical_builtin_op::postcircumfix_of_subscript(
            is_positional,
        ));
    }

    // Cost: O(c + m), c = enclosing `use`-blocks, m = bytes of `name`.
    fn emit_lex_import_builtin_named(&mut self, name: &str) {
        if let Some(prefix) = self.lex_import_builtin_named_prefix(name) {
            self.code.emit(prefix);
        }
    }

    /// The `OpCode::LexImportBuiltinOp` prefix [`Self::emit_lex_import_builtin_named`]
    /// would emit for `name`, without emitting it.
    // Cost: as `emit_lex_import_builtin_named`.
    fn lex_import_builtin_named_prefix(&mut self, name: &str) -> Option<OpCode> {
        let chain_idx = self.lexical_import_chain_idx_where(Symbol::intern(name), true)?;
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        Some(OpCode::LexImportBuiltinOp {
            chain_idx,
            name_idx,
        })
    }

    /// The prefix [`Self::emit_lex_import_builtin_op`] emits for an operator
    /// that `crate::lexical_builtin_op::infix_of_opcode` names, as an op the
    /// caller places itself (a fused op that replaces already-emitted
    /// operand reads, #18211); `None` when no prefix is due.
    // Cost: as `emit_lex_import_builtin_op`.
    pub(super) fn lex_import_builtin_infix_prefix(&mut self, opcode: &OpCode) -> Option<OpCode> {
        if self.lexical_import_chain.is_empty() {
            return None;
        }
        let name = crate::lexical_builtin_op::infix_of_opcode(opcode)?;
        self.lex_import_builtin_named_prefix(name)
    }

    /// Emit an `OpCode::LexImportMeta` prefix for the reduction or hyper over
    /// user operator `op` the caller emits next, when an enclosing block's
    /// `use` may have imported it (ADR-8751 stage 2). A built-in operator
    /// whose user candidates bind lexically gets `LexImportBuiltinOp`
    /// instead; any other built-in operator gets none: its opcode finds user
    /// candidates in the registry.
    // Cost: O(c + m), c = enclosing `use`-blocks, m = bytes of `op`.
    pub(super) fn emit_lex_import_meta(&mut self, op: Symbol) {
        let op = op.as_str();
        if op.is_empty() || self.lexical_import_chain.is_empty() {
            return;
        }
        // A set operator runs the bound dispatcher, which falls back to the
        // built-in (`crate::lexical_builtin_op::meta_runs_bound_dispatcher`).
        if crate::compiled_operator::is_builtin_infix(op)
            && !crate::lexical_builtin_op::meta_runs_bound_dispatcher(op)
        {
            if let Some(name) = crate::lexical_builtin_op::infix_of_meta(op)
                .or_else(|| crate::lexical_builtin_op::infix_under_metas(op))
            {
                self.emit_lex_import_builtin_named(&name);
            }
            return;
        }
        let name = Symbol::intern(&format!("infix:<{op}>"));
        if let Some(chain_idx) = self.lexical_import_chain_idx(name) {
            let name_idx = self.code.add_constant(Value::str(name.resolve()));
            self.code.emit(OpCode::LexImportMeta {
                chain_idx,
                name_idx,
            });
        } else if let Some(name) = crate::lexical_builtin_op::infix_under_metas(op) {
            // `[Z+]` applies the `+` in scope.
            self.emit_lex_import_builtin_named(&name);
        }
    }

    /// Emit an `OpCode::LexImportBuiltinOp` prefix for the bare `X` / `Z` the
    /// caller emits next (`meta` is `"X"` or `"Z"`): it is the routine
    /// `infix:<X>` / `infix:<Z>`, whose user candidates a block-scoped `use`
    /// may have imported.
    // Cost: O(c), c = enclosing `use`-blocks; O(1) outside every `use`-block.
    pub(super) fn emit_lex_import_list_infix(&mut self, meta: &str) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        self.emit_lex_import_builtin_named(&format!("infix:<{meta}>"));
    }

    /// Emit an `OpCode::LexImportBuiltinOp` prefix for the `X`/`Z`/`R`
    /// meta-op over the built-in `op` the caller emits next, when its user
    /// candidates bind lexically (ADR-8751 stage 2). A meta-op over a user
    /// operator does not parse yet (#13591).
    // Cost: O(c + m), c = enclosing `use`-blocks, m = bytes of `op`; O(1)
    // outside every `use`-block.
    pub(super) fn emit_lex_import_builtin_meta(&mut self, op: &str) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        if let Some(name) = crate::lexical_builtin_op::infix_of_meta(op) {
            self.emit_lex_import_builtin_named(&name);
        }
    }

    /// Record, for a bareword call or `&name` written above the unit's
    /// top-level `use`, the sets [`Self::lexical_import_chain_idx`] drops for
    /// their line. Raku binds the `use` at compile time, so a name that meant
    /// nothing before it still reaches the imported routine. The sets are kept
    /// in a chain led by [`crate::lexical_import_marks::LATE_IMPORT_MARK`]
    /// that no op names: the run-time lookup that is about to report the name
    /// as unknown consults it last (`Interpreter::unit_late_import`), so a
    /// name that means anything else keeps that meaning.
    // Cost: O(c), c = enclosing `use`-blocks (usually 1).
    pub(super) fn register_late_import_fallback(&mut self, name: Symbol) {
        if self.lexical_import_chain.is_empty()
            || self.lexically_in_routine
            || crate::qualified::is_qualified(name)
            || name.resolve().starts_with("__mutsu")
            || crate::builtin_functions::is_builtin_function(name.as_str())
            || self.amp_binding_in_active_scope(name.as_str())
            || self
                .inherited_scope_routine_decls
                .iter()
                .chain(self.scope_routine_decls.iter())
                .any(|&(_, decl)| decl == name)
        {
            return;
        }
        let Some(line) = self.last_source_line else {
            return;
        };
        let mut chain = vec![Symbol::intern(
            crate::lexical_import_marks::LATE_IMPORT_MARK,
        )];
        for id in self.lexical_import_chain.iter().rev() {
            if self
                .unit_set_line
                .get(id)
                .is_some_and(|&use_line| line < use_line)
                && self.unit_active_sets.contains(id)
                && self
                    .lexical_import_chain
                    .iter()
                    .filter(|c| *c == id)
                    .count()
                    == 1
                && !chain.contains(id)
            {
                chain.push(*id);
            }
        }
        if chain.len() > 1 && !self.code.lexical_import_chains.contains(&chain) {
            self.code.lexical_import_chains.push(chain);
        }
    }

    pub(super) fn lexical_import_chain_idx(&mut self, name: Symbol) -> Option<u32> {
        self.lexical_import_chain_idx_where(name, false)
    }

    /// [`Self::lexical_import_chain_idx`], keeping only the sets that may
    /// bind `name` when `only_binding` (ADR-22620 D1: a built-in operator's
    /// prefix): a set whose `use` is known not to export `name` cannot
    /// change what the operator dispatches to.
    // Cost: as `lexical_import_chain_idx`, plus O(c log r).
    pub(super) fn lexical_import_chain_idx_where(
        &mut self,
        name: Symbol,
        only_binding: bool,
    ) -> Option<u32> {
        if self.lexical_import_chain.is_empty()
            || crate::qualified::is_qualified(name)
            || name.resolve().starts_with("__mutsu")
        {
            return None;
        }
        // A `my &name` / `state &name` binding visible here is what the name
        // means: it shadows an imported routine or code variable of the name.
        let amp = format!("&{}", name.as_str());
        if self.amp_binding_in_active_scope(name.as_str())
            || self.prebound_amp_params.contains(&amp)
        {
            return None;
        }
        let chain: Vec<Symbol> = self
            .lexical_import_chain
            .iter()
            .rev()
            .copied()
            .filter(|id| !only_binding || self.use_set_may_bind(*id, name))
            .filter(|id| {
                // The unit's top-level `use` binds from its line on: mainline
                // code above it (outside any routine, whose body is
                // late-bound) means what the name meant before.
                if let Some(&use_line) = self.unit_set_line.get(id)
                    && self.unit_active_sets.contains(id)
                    && self
                        .lexical_import_chain
                        .iter()
                        .filter(|c| *c == id)
                        .count()
                        == 1
                    && !self.lexically_in_routine
                    && self.last_source_line.is_some_and(|line| line < use_line)
                {
                    return false;
                }
                // A family the block extends with a `multi` of its own is the
                // set's (the import binds the block's candidates with it,
                // #19934): the block's declaration does not hide the set.
                if Self::set_extends_family(*id, name) {
                    return true;
                }
                if self.hidden_imports.contains(&(*id, name)) {
                    return false;
                }
                let mark = self.lexical_set_decl_mark.get(id).copied().unwrap_or(0);
                !self
                    .inherited_scope_routine_decls
                    .iter()
                    .chain(self.scope_routine_decls.iter())
                    .skip(mark)
                    .any(|&(_, decl)| decl == name)
            })
            .fold(Vec::new(), |mut acc: Vec<Symbol>, id| {
                if !acc.contains(&id) {
                    acc.push(id);
                }
                acc
            });
        if chain.is_empty() {
            return None;
        }
        let chains = &mut self.code.lexical_import_chains;
        if let Some(i) = chains.iter().position(|c| *c == chain) {
            return Some(i as u32);
        }
        chains.push(chain);
        Some((chains.len() - 1) as u32)
    }

    /// Check if a block directly contains a `use`/`need`/`require`/`import`/`no`
    /// statement (non-recursive). A `need` or `require` merges a module into the
    /// block too (ADR-11136).
    pub fn has_use_stmt(stmts: &[Stmt]) -> bool {
        stmts.iter().any(Self::opens_import_scope)
    }

    /// Whether `stmt` makes the block holding it open a run-time import scope
    /// (`OpCode::ImportScope`): a `use`, `need`, `import`, `no` or `require`.
    pub(super) fn opens_import_scope(stmt: &Stmt) -> bool {
        match stmt {
            Stmt::Use { .. } | Stmt::Need { .. } | Stmt::Import { .. } | Stmt::No { .. } => true,
            Stmt::Expr(crate::ast::Expr::Call { name, .. }) => *name == crate::sym!("require"),
            _ => false,
        }
    }

    /// The declaration inside the bind source of `$target := my $z = ...`,
    /// with the variable it declares, when the declared name is a plain scalar
    /// lexical and the target one or a `$` attribute. Such a bind aliases `$target` to `$z`'s container, so the
    /// caller compiles the declaration and then binds `$z` as a variable
    /// (#9308).
    pub(super) fn scalar_decl_bind_source<'a>(
        target: &str,
        expr: &'a Expr,
    ) -> Option<(&'a Stmt, &'a str)> {
        let Expr::DoStmt(stmt) = expr else {
            return None;
        };
        let Stmt::VarDecl { name, .. } = stmt.as_ref() else {
            return None;
        };
        ((Self::is_plain_lexical_name(target) || crate::value::attr_twigil_base(target).is_some())
            && !target.starts_with(['@', '%', '&'])
            && Self::is_plain_lexical_name(name))
        .then_some((stmt.as_ref(), name.as_str()))
    }

    pub(super) fn next_tmp_name(&mut self, prefix: &str) -> String {
        let name = format!("${}{}", prefix, self.tmp_counter);
        self.tmp_counter += 1;
        name
    }
}

/// What each lexical import set's `use` exports, when known
/// ([`Compiler::note_use_set_exports`], ADR-22620 D1).
type UseSetExports = HashMap<Symbol, Option<std::sync::Arc<std::collections::HashSet<Symbol>>>>;

// Cost: O(1).
fn use_set_exports() -> &'static std::sync::RwLock<UseSetExports> {
    static TABLE: std::sync::OnceLock<std::sync::RwLock<UseSetExports>> =
        std::sync::OnceLock::new();
    TABLE.get_or_init(Default::default)
}
