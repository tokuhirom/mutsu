//! Per-activation free-variable aliases for a sub declared inside a routine
//! (mutsu#9111).
//!
//! A named sub reads its free variables by name, in whatever env is live when
//! it is called. ADR-0024 gives a mainline or bare-block sub lexical
//! resolution through the `unit_lexicals` buckets, but those are keyed by the
//! sub's name, so they cannot hold one `$p` per call of the routine that
//! declares a `my sub t() { $p }`. Such a sub read its caller's `$p` instead —
//! the local of a closure or a nested block that happened to shadow it.
//!
//! The declaring frame therefore gets one hidden local per free variable. Each
//! execution of the declaration binds it to that variable's cell (see
//! `vm/vm_lexsub_aliases.rs`), and the callee's by-name resolution consults it
//! before the ambient env. Being an ordinary local of the declaring frame, the
//! alias is per activation by construction, survives the call-return merge,
//! and is captured by every closure that calls the sub (it is folded into the
//! sub's entry of [`Compiler::lexical_sub_free_vars`]).

use super::Compiler;
use crate::opcode::LexSubFreeAlias;
use crate::symbol::Symbol;

/// Prefix of every alias local. A `__mutsu_` name is a system name: never a
/// plain user lexical, so no user code can spell it and the capture machinery
/// keeps it as is.
const LEXSUB_ALIAS_PREFIX: &str = "__mutsu_lexsub_";

impl Compiler {
    /// Whether a sub declared here binds its free variables per activation of
    /// the declaring scope: inside a routine body (mutsu#9111), or inside a
    /// block of a package body (mutsu#10559).
    ///
    /// The package-block case is the shape whose sub escapes the block through
    /// the package's interface — `is export`, imported by an inline module's
    /// importer at BEGIN time, before the block ran. The importer's alias and
    /// the in-sequence registration are the same routine identity (name,
    /// package, file), so the latest activation's cells answer the import
    /// alias's call as they answer every other one. A mainline block of
    /// `GLOBAL` keeps ADR-0024's per-block bucket.
    ///
    /// A compilation unit's mainline is no routine body even when it is
    /// compiled under a routine's frame: a module `require`d inside a routine
    /// runs its body there, in that routine's env, but its top-level subs
    /// read the module's file-scope lexicals, not an alias of a routine
    /// activation that never declared them (#18017).
    // Cost: O(1) outside a statement of a class or role body; else O(s), s =
    // the scopes open around the site.
    pub(super) fn binds_lexsub_free_vars(&self) -> bool {
        ((self.is_routine || self.lexically_in_routine) && !self.is_mainline)
            || self.in_block_of_package()
    }

    /// Whether an `our sub` declared here outlives the block around it and so
    /// holds the routines beside it. In a block of the mainline it holds
    /// those only: the variables are in the block's bucket (ADR-0024).
    // Cost: as `binds_lexsub_free_vars`.
    pub(super) fn our_sub_outlives_block(&self) -> bool {
        !self.is_routine
            && !self.lexically_in_routine
            && (self.binds_lexsub_free_vars() || self.in_block_of_global() || self.is_closure_block)
    }

    /// Whether the site is in a block of the mainline, in no package body.
    // Cost: O(1).
    fn in_block_of_global(&self) -> bool {
        (self.decl_scope_depth > 0 || self.is_closure_block)
            && crate::qualified::is_global_package(Symbol::intern(&self.current_package))
    }

    /// Whether the site is in a block of a class, role or package body.
    // Cost: as `binds_lexsub_free_vars`.
    pub(super) fn in_block_of_package(&self) -> bool {
        (self.lexically_in_block || self.in_block_of_type_body() || self.in_block_of_package_body())
            && !crate::qualified::is_global_package(Symbol::intern(&self.current_package))
    }

    /// Whether the site is in a block of a class or role body, also in one that
    /// `lexically_in_block` does not stand for (`given`).
    // Cost: as `binds_lexsub_free_vars`.
    fn in_block_of_type_body(&self) -> bool {
        match self.split_body_scopes {
            Some(open) => self.local_scopes.len() > open,
            None => {
                self.body_statement_unit
                    && self
                        .local_scopes
                        .iter()
                        .skip(self.own_body_scopes())
                        .any(|frame| !frame.no_block)
            }
        }
    }

    /// How many of the open scopes are around the blocks of the package body
    /// being compiled: in a statement of a class body none, but a `module` in
    /// that statement is no block of the class.
    // Cost: O(1).
    pub(super) fn own_body_scopes(&self) -> usize {
        self.package_body_level
            .as_ref()
            .map_or(0, |level| level.scopes)
    }

    /// Whether `name`, read in a block of a split package body, is the body's
    /// own variable, which the package holds: `local_map` can still have the
    /// slot of a block that ended (`{ my $z }; our sub f { $z }`).
    // Cost: O(s + p), s = the scopes open around the site, p = the parameters
    // of the open `for` loops; O(1) elsewhere.
    fn means_split_body_variable(&self, name: &str) -> bool {
        self.split_body_scopes.is_some_and(|open| {
            (self.package_body_lexicals.contains(name)
                || self.enclosing_package_ours.contains(name))
                && !self
                    .local_scopes
                    .iter()
                    .skip(open)
                    .any(|frame| frame.declares(name))
                // The parameter of a `for`, which can be in no frame.
                && !self.loop_params_from(open).any(|param| param == name)
        })
    }

    /// Allocate the hidden alias locals for the sub `name` whose bodies were
    /// compiled under `keys`, and add them to the sub's
    /// [`Compiler::lexical_sub_free_vars`] entry. Empty unless this scope is a
    /// routine body (or lexically inside one), or a closure's block that the
    /// sub outlives (`escapes_block`, [`Self::our_sub_outlives_block`]).
    /// With `holds_routines` the sub's body reads the routines around it as
    /// bindings (`next_body_escapes_block`).
    pub(super) fn alloc_lexsub_free_aliases(
        &mut self,
        name: &str,
        fingerprint: Option<u64>,
        keys: &[Symbol],
        escapes_block: bool,
        holds_routines: bool,
    ) -> Vec<LexSubFreeAlias> {
        if name.contains("::") {
            return Vec::new();
        }
        let routines_only =
            !self.binds_lexsub_free_vars() && !(escapes_block && self.is_closure_block);
        if routines_only && !self.in_block_of_global() && !holds_routines {
            return Vec::new();
        }
        let mut vars: Vec<Symbol> = Vec::new();
        for key in keys {
            let Some(cf) = self.compiled_functions.get(key) else {
                continue;
            };
            // The default of a parameter reads the block's variables too.
            let mut in_signature: Vec<Symbol> = Vec::new();
            Self::visit_param_chunks(&cf.param_defs, &mut |chunk| {
                in_signature.extend_from_slice(&chunk.code.free_var_syms);
            });
            // So can the string of an `EVAL` in a sub that outlives the block,
            // or in a closure of such a sub.
            if !self.is_routine && !self.lexically_in_routine && cf.code.static_name_lookup {
                in_signature.extend(self.evalled_around(&cf.code));
            } else if cf.code.static_name_lookup {
                // In a routine the string finds the variable by name, but for
                // one that the package's body declares too. A method does not
                // know those.
                let names = self.evalled_around(&cf.code).into_iter();
                in_signature.extend(names.filter(|sym| {
                    self.lexically_in_method || self.around_body_declares(sym.as_str())
                }));
            }
            let free = cf.code.free_var_syms.iter();
            let called = cf.code.lexsub_refs.iter();
            for sym in free
                .chain(cf.code.free_var_writes.iter())
                .chain(&in_signature)
                .copied()
                .chain(called.map(|name| crate::symbol::amp_sym(*name)))
            {
                if !vars.contains(&sym) {
                    vars.push(sym);
                }
            }
        }
        // Two declarations with identical text share a fingerprint; the
        // serial keeps their aliases apart when one's frame calls the other's.
        let serial = super::compile_session::mint();
        let tag = fingerprint.unwrap_or(0);
        let mut out = Vec::new();
        for var in vars {
            let var_name = var.resolve();
            // Plain `my` lexicals only: dynamic, attribute, special and
            // `__mutsu_*` names resolve through their own stores. A `&` code
            // variable is aliased like any other lexical (mutsu#10483).
            if !crate::env::is_plain_user_lexical(&var_name)
                || self.sigilless_locals.contains(&var_name)
                || self.enclosing_sigilless.contains(&var_name)
            {
                continue;
            }
            if self.means_split_body_variable(&var_name) {
                continue;
            }
            let var_slot = self.local_map.get(&var_name).copied();
            // A single `for ... -> $i` parameter has no slot: the `ForLoop`
            // opcode binds it by name in this frame's env (mutsu#10512).
            let env_param = var_slot.is_none() && self.for_param_names.contains(&var_name);
            // The binding of a routine of the block (`next_body_escapes_block`).
            let routine = keys.iter().any(|key| {
                self.compiled_functions.get(key).is_some_and(|cf| {
                    let named = |r: &Symbol| crate::symbol::amp_sym(*r) == var;
                    cf.code.lexsub_refs.iter().any(named)
                })
            });
            // A bucket holds no `my &h` either.
            let code_var = escapes_block && var_slot.is_some() && var_name.starts_with('&');
            if routines_only && !routine && !code_var {
                continue;
            }
            if var_slot.is_none()
                && !env_param
                && !routine
                && !self.enclosing_local_names.contains(&var_name)
            {
                continue;
            }
            // The body of an `our sub` around this one holds it then.
            if routine && self.holds_block_routines {
                let name = var_name.trim_start_matches('&');
                self.note_lexsub_code_var(name);
            }
            let alias_name = format!("{LEXSUB_ALIAS_PREFIX}{tag:x}_{serial}_{name}_{var_name}");
            let alias_slot = self.alloc_local(&alias_name);
            let origin = match routine {
                true => self.lexsub_origin_here(Symbol::intern(var_name.trim_start_matches('&'))),
                false => crate::opcode::LexsubOrigin::Own,
            };
            let hidden_inside = keys.iter().any(|key| {
                let body = self.compiled_functions.get(key);
                body.is_some_and(|cf| cf.code.locals.contains(&var_name))
            });
            out.push(LexSubFreeAlias {
                origin,
                var,
                var_slot,
                env_param,
                hidden_inside,
                alias: Symbol::intern(&alias_name),
                alias_slot,
            });
        }
        if !out.is_empty() {
            let sub = Symbol::intern(name);
            let table = std::rc::Rc::make_mut(&mut self.lexical_sub_free_vars);
            let free = table.entry(sub).or_default();
            for a in &out {
                if !free.contains(&a.alias) {
                    free.push(a.alias);
                }
            }
        }
        out
    }

    /// Rewrite the bodies compiled under `keys` to read the free variables
    /// `aliases` covers through slots of their own frames
    /// ([`CompiledCode::lexsub_free_slot_plan`](crate::opcode::CompiledCode::lexsub_free_slot_plan)).
    // Cost: O(k * (o + v * c)), k = `keys`, o = a body's ops, v = aliased
    // variables, c = its constants.
    pub(super) fn assign_lexsub_free_slots(
        &mut self,
        keys: &[Symbol],
        aliases: &[LexSubFreeAlias],
    ) {
        if aliases.is_empty() {
            return;
        }
        let vars: Vec<Symbol> = aliases.iter().map(|a| a.var).collect();
        self.rewrite_free_slot_reads(keys, &vars);
    }

    /// [`Self::assign_lexsub_free_slots`] for a sub declared at the unit's
    /// mainline or in a bare block of `GLOBAL`, which reads its free variables
    /// through ADR-0024's captured cells: each plain lexical this scope
    /// declares (`decl_slots`, baked from `local_map`) that the bodies read.
    /// The VM takes the cell from the running sub's capture bucket.
    // Cost: as `assign_lexsub_free_slots`.
    pub(super) fn assign_mainline_free_slots(
        &mut self,
        keys: &[Symbol],
        decl_slots: &[(Symbol, u32)],
    ) {
        if self.binds_lexsub_free_vars()
            || !crate::qualified::is_global_package(Symbol::intern(&self.current_package))
        {
            return;
        }
        let vars: Vec<Symbol> = decl_slots
            .iter()
            .map(|(sym, _)| *sym)
            .filter(|sym| {
                sym.with_str(|name| {
                    crate::env::is_plain_user_lexical(name)
                        && !self.sigilless_locals.contains(name)
                        && !self.enclosing_sigilless.contains(name)
                })
            })
            .collect();
        self.rewrite_free_slot_reads(keys, &vars);
    }

    /// Apply [`CompiledCode::lexsub_free_slot_plan`](crate::opcode::CompiledCode::lexsub_free_slot_plan)
    /// for `vars` to each body compiled under `keys`.
    // Cost: O(k * (o + v * c)).
    fn rewrite_free_slot_reads(&mut self, keys: &[Symbol], vars: &[Symbol]) {
        if vars.is_empty() {
            return;
        }
        for key in keys {
            let Some(cf) = self.compiled_functions.get(key) else {
                continue;
            };
            let Some(plan) = cf.code.lexsub_free_slot_plan(vars) else {
                continue;
            };
            let mut cf = (**cf).clone();
            std::sync::Arc::make_mut(&mut cf.code).apply_lexsub_free_slot_plan(plan);
            // The appended locals grow the frame: whether the parameters alone
            // fill it (`params_fill_frame`, which sizes the light paths' frame)
            // was decided for the body before them.
            cf.precompute_param_local_slots();
            self.compiled_functions.insert(*key, cf);
        }
    }

    /// A `&name` code-variable read (`&t`, `&t(...)`) of a lexically visible
    /// routine-nested sub: the fetched Sub may be called after the declaring
    /// routine returned, so fold its free variables exactly as a call site
    /// does (mutsu#9110). A `&name` local of this very code (a `&t` parameter
    /// or `my &t`) shadows the sub, so it folds nothing.
    pub fn fold_lexical_sub_free_vars_for_code_var(&mut self, name: &str) {
        if self.lexical_sub_free_vars.is_empty() || name.contains("::") {
            return;
        }
        if self.local_map.contains_key(&format!("&{name}")) {
            return;
        }
        self.fold_lexical_sub_free_vars(&Symbol::intern(name));
    }
}
