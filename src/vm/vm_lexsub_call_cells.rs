//! Bind a compiled nested sub's free variables to its declaring activation.
//! The declaration installs cells once; call entry selects them by compiled
//! body and activation identity, so `GetLexFree` never searches the caller env.

use super::vm_lexsub_aliases::LexSubOwner;
use super::*;

/// The compiled body identifies a declaration, even when another sub has the
/// same name. Keep the body alive so its address cannot be reused.
#[derive(Clone)]
pub(crate) struct LexSubCodeCapture {
    pub(crate) _code: Arc<CompiledCode>,
    pub(crate) owner: LexSubOwner,
    pub(crate) declaration: Symbol,
    pub(crate) aliases: Vec<(Symbol, Symbol)>,
}

/// Cells bound by one execution of a declaration in a routine activation.
#[derive(Clone)]
pub(crate) struct LexSubActivation {
    pub(crate) code: usize,
    pub(crate) declaration: Symbol,
    pub(crate) declaring_id: u64,
    pub(crate) declaring_depth: usize,
    pub(crate) cells: Vec<(Symbol, Value)>,
}

/// The cells one running call of a routine-nested sub selected at entry.
pub(crate) struct LexSubCallCells {
    pub(crate) cells: Vec<(Symbol, Value)>,
    /// The `invocation_id` of the declaring activation these cells are
    /// exactly the recorded cells of: the call's static link. `None` when the
    /// selection came from anywhere else (a code value's captured env, the
    /// latest-activation table, a by-name alias of another activation).
    pub(crate) outer: Option<u64>,
    /// The hidden aliases of the running body's own declaration, as (free
    /// variable, alias), when another live same-named sub has an alias for
    /// one of the variables too: a by-name access must take these. Empty
    /// otherwise.
    pub(crate) own: Vec<(Symbol, Symbol)>,
}

impl Interpreter {
    /// Retain the declaration's identity and the cells this activation bound.
    /// A subsequent registration in the same activation replaces the hoisted
    /// pass's cells after the lexical declarations have run.
    // Cost: O(a + v + d), a = activation records, v = free variables,
    // d = routine depth.
    pub(super) fn record_lexsub_activation(
        &mut self,
        plan: &crate::opcode::CompiledSubDeclPlan,
        compiled_fns: &CompiledFns,
    ) {
        let Some(frame) = self.routine_stack().last() else {
            return;
        };
        let declaring_id = frame.invocation_id;
        let declaring_depth = self.routine_stack_len() - 1;
        let Some(first) = plan
            .compiled_routine_keys
            .first()
            .and_then(|key| compiled_fns.get(key))
        else {
            return;
        };
        let owner = (first.package_sym(), first.source_file_sym());
        let Some(declaration) = plan.lexsub_free_aliases.first().map(|a| a.alias) else {
            return;
        };
        let cells: Vec<_> = plan
            .lexsub_free_aliases
            .iter()
            .filter_map(|a| {
                self.locals
                    .get(a.alias_slot as usize)
                    .filter(|cell| !cell.is_nil())
                    .map(|cell| (a.var, cell.clone()))
            })
            .collect();
        let live_ids: Vec<_> = self
            .routine_stack()
            .iter()
            .map(|frame| frame.invocation_id)
            .collect();
        for key in &plan.compiled_routine_keys {
            let Some(cf) = compiled_fns.get(key) else {
                continue;
            };
            let ptr = Arc::as_ptr(&cf.code) as usize;
            let declarations = self.lexicals.lexsub_code_captures.entry(ptr).or_default();
            if !declarations
                .iter()
                .any(|entry| entry.declaration == declaration)
            {
                declarations.push(LexSubCodeCapture {
                    _code: cf.code.clone(),
                    owner,
                    declaration,
                    aliases: plan
                        .lexsub_free_aliases
                        .iter()
                        .map(|a| (a.var, a.alias))
                        .collect(),
                });
            }
            self.lexicals.lexsub_activations.retain(|entry| {
                (entry.declaring_id != declaring_id
                    || entry.code != ptr
                    || entry.declaration != declaration)
                    && live_ids.get(entry.declaring_depth) == Some(&entry.declaring_id)
            });
            self.lexicals.lexsub_activations.push(LexSubActivation {
                code: ptr,
                declaration,
                declaring_id,
                declaring_depth,
                cells: cells.clone(),
            });
        }
    }

    /// Bind the running compiled call directly to its declaring activation.
    /// A sibling or recursive call inherits the live activation; an escaped
    /// routine uses the declaration's latest cells, as `capturelex` does.
    // Cost: O(a + v^2) through the static link (a = activation records,
    // v = the sub's free variables); otherwise O(a + d * v * c), d =
    // declarations sharing the compiled body, c = the env chain's depth.
    pub(super) fn bind_lexsub_call_cells(
        &mut self,
        code: usize,
        name: Symbol,
        capture: Option<&crate::env::Env>,
    ) {
        let selected = if capture.is_none()
            && let Some(linked) = self.lexsub_static_link_cells(code, name)
        {
            #[cfg(debug_assertions)]
            self.debug_assert_static_link_agrees(code, name, &linked);
            Some(linked)
        } else {
            self.select_lexsub_call_cells(code, name, capture)
        };
        if let Some(selected) = selected
            && let Some(frame) = self.routine_stack().last()
        {
            let call_id = frame.invocation_id;
            self.lexicals.lexsub_call_cells.insert(call_id, selected);
        }
    }

    /// The call's cells through its static link, without a by-name walk:
    /// the latest live activation of this body is the one the calling frame
    /// is (the declaring routine calls its nested sub) or the one the calling
    /// frame is itself linked to (a nested sub calls itself or a sibling).
    ///
    /// The by-name selection ([`Self::select_lexsub_call_cells`]) answers the
    /// same then. A declaration's hidden aliases are written to the env and
    /// to that activation's record together (`bind_lexsub_free_aliases`), so
    /// the record is what the declaring tier holds. The calling frame is a
    /// routine (not a block that may run on another activation's captured
    /// env), its own tiers hold no alias of a sub it did not declare, and the
    /// tiers below it are the ones its own selection walked to reach that
    /// same activation. Anything that could make the walk answer otherwise
    /// declines: several declarations sharing the body, another declaration
    /// of the same name whose aliases the walk would also try, a variable the
    /// record has no cell for (the walk would continue below the activation),
    /// or a unit-lexical bucket. A debug build checks every answer against the
    /// by-name selection.
    // Cost: O(a + v^2), a = activation records, v = the sub's free variables.
    fn lexsub_static_link_cells(&self, code: usize, name: Symbol) -> Option<LexSubCallCells> {
        if self.lexicals.lexsub_activations.is_empty() {
            return None;
        }
        let stack = self.routine_stack();
        let [.., caller, frame] = stack else {
            return None;
        };
        if caller.is_block {
            return None;
        }
        let entry = self
            .lexicals
            .lexsub_activations
            .iter()
            .rev()
            .find(|entry| {
                entry.code == code
                    && stack
                        .get(entry.declaring_depth)
                        .is_some_and(|f| f.invocation_id == entry.declaring_id)
            })?;
        if entry.declaring_id != caller.invocation_id
            && self
                .lexicals
                .lexsub_call_cells
                .get(&caller.invocation_id)
                .and_then(|linked| linked.outer)
                != Some(entry.declaring_id)
        {
            return None;
        }
        let owner = (frame.package, frame.def_file);
        let mut owned = self
            .lexicals
            .lexsub_code_captures
            .get(&code)?
            .iter()
            .filter(|decl| decl.owner == owner);
        let decl = owned.next()?;
        if owned.next().is_some()
            || decl.declaration != entry.declaration
            || entry.cells.len() != decl.aliases.len()
        {
            return None;
        }
        let searched = self.lexicals.lexsub_free_aliases.get(&name)?;
        if searched.len() != decl.aliases.len()
            || !searched.iter().all(|pair| decl.aliases.contains(pair))
            || self.active_unit_lexical_bucket().is_some()
        {
            return None;
        }
        Some(LexSubCallCells {
            cells: entry.cells.clone(),
            outer: Some(entry.declaring_id),
            own: Vec::new(),
        })
    }

    /// The static link answered `linked`: the by-name selection must agree.
    #[cfg(debug_assertions)]
    fn debug_assert_static_link_agrees(&self, code: usize, name: Symbol, linked: &LexSubCallCells) {
        let by_name = self.select_lexsub_call_cells(code, name, None);
        let agrees = by_name.as_ref().is_some_and(|by_name| {
            by_name.cells.len() == linked.cells.len()
                && by_name.cells.iter().all(|(var, cell)| {
                    linked
                        .cells
                        .iter()
                        .any(|(v, c)| v == var && c.same_binding(cell))
                })
        });
        debug_assert!(
            agrees,
            "lexsub static link: `{}`'s cells are not what the by-name selection answers",
            name.as_str()
        );
    }

    /// The call's cells, selected by the declaration's hidden aliases as the
    /// env chain answers them by name.
    // Cost: O(a + d * v * c), a = activation records, d = declarations
    // sharing the compiled body, v = their free variables, c = the env
    // chain's depth.
    fn select_lexsub_call_cells(
        &self,
        code: usize,
        name: Symbol,
        capture: Option<&crate::env::Env>,
    ) -> Option<LexSubCallCells> {
        let frame = self.routine_stack().last()?;
        let owner = (frame.package, frame.def_file);
        // A declaration's hidden alias is the lexical link even when its
        // body is deduplicated with a program-scope routine's compiled code.
        // Match the existing by-name alias order once at call entry.
        // The declaration probe below often asks for these same aliases.
        // Keep the alias identity with each resolved cell so one call entry
        // never walks the same lexical chain twice for the same binding.
        let mut alias_cells: Vec<(Symbol, Symbol, Value)> = Vec::new();
        if let Some(aliases) = self.lexicals.lexsub_free_aliases.get(&name) {
            for &(var, _) in aliases {
                if alias_cells.iter().any(|(seen, _, _)| *seen == var) {
                    continue;
                }
                let of_var = || {
                    aliases
                        .iter()
                        .filter(|(v, alias)| *v == var && self.lexsub_alias_is_of(*alias, owner))
                        .map(|(_, alias)| *alias)
                };
                if let Some((alias, cell)) = capture
                    .and_then(|env| Self::innermost_lexsub_alias(env, of_var()))
                    .or_else(|| Self::innermost_lexsub_alias(self.env(), of_var()))
                {
                    alias_cells.push((var, alias, cell.clone()));
                }
            }
        }
        let Some(declarations) = self.lexicals.lexsub_code_captures.get(&code) else {
            return unlinked_alias_cells(alias_cells);
        };
        // Identical bodies may share a `CompiledCode` even when they were
        // declared in different scopes (#13890). The hidden alias, minted at
        // each declaration, identifies the one this lexical caller captured.
        let bound = declarations
            .iter()
            .filter(|decl| decl.owner == owner)
            .find_map(|decl| {
                let found: Vec<_> = decl
                    .aliases
                    .iter()
                    .filter_map(|&(var, alias)| {
                        alias_cells
                            .iter()
                            .find(|(_, seen_alias, _)| *seen_alias == alias)
                            .map(|(_, _, cell)| cell.clone())
                            .or_else(|| {
                                capture
                                    .and_then(|env| env.get_sym(alias))
                                    .or_else(|| self.env().get_sym(alias))
                                    .cloned()
                            })
                            .map(|cell| (var, cell))
                    })
                    .collect();
                (!found.is_empty()).then_some((decl, found))
            });
        let (decl, captured) = if let Some(bound) = bound {
            bound
        } else {
            // A program-scope sub can share this body's address. With no
            // declaration alias in scope, its unit bucket is authoritative.
            if self.active_unit_lexical_bucket().is_some() && alias_cells.is_empty() {
                return None;
            }
            let Some(decl) = declarations.iter().rev().find(|decl| decl.owner == owner) else {
                return unlinked_alias_cells(alias_cells);
            };
            (decl, Vec::new())
        };
        let active = self.lexicals.lexsub_activations.iter().rev().find(|entry| {
            entry.code == code
                && entry.declaration == decl.declaration
                && self
                    .routine_stack()
                    .get(entry.declaring_depth)
                    .is_some_and(|frame| frame.invocation_id == entry.declaring_id)
        });
        let mut cells = if self.active_unit_lexical_bucket().is_some() {
            Vec::new()
        } else if let Some(entry) = active {
            entry.cells.clone()
        } else {
            decl.aliases
                .iter()
                .filter_map(|(var, _)| {
                    self.lexicals
                        .lexsub_latest_cells
                        .get(&(name, *var))
                        .filter(|entry| entry.owner == owner)
                        .map(|entry| (*var, entry.cell.clone()))
                })
                .collect()
        };
        let covered: Vec<Symbol> = captured.iter().map(|(var, _)| *var).collect();
        let mut own = Vec::new();
        for (var, cell) in captured {
            if let Some((_, bound)) = cells.iter_mut().find(|(name, _)| *name == var) {
                *bound = cell;
            } else {
                cells.push((var, cell));
            }
        }
        for (var, alias, cell) in alias_cells {
            // The body's own declaration is live: an alias of another
            // same-named sub (each branch of an `if` in a loop declares its
            // own `k`, and an earlier pass left the other branch's alias
            // bound) does not answer for a variable it covers.
            if covered.contains(&var) && !decl.aliases.contains(&(var, alias)) {
                own.extend(decl.aliases.iter().filter(|(v, _)| *v == var));
                continue;
            }
            if let Some((_, bound)) = cells.iter_mut().find(|(name, _)| *name == var) {
                *bound = cell;
            } else {
                cells.push((var, cell));
            }
        }
        // The static link a nested call can follow: these are exactly the
        // live activation's recorded cells.
        let outer = active
            .filter(|entry| {
                capture.is_none()
                    && entry.cells.len() == cells.len()
                    && entry.cells.iter().all(|(var, cell)| {
                        cells.iter().any(|(v, c)| v == var && c.same_binding(cell))
                    })
            })
            .map(|entry| entry.declaring_id);
        Some(LexSubCallCells { cells, outer, own })
    }

    /// The alias of the running sub's own declaration for its free variable
    /// `name`, when a same-named sub's alias competes with it.
    // Cost: O(1) expected, plus O(v) for such a sub (v = its variables).
    pub(super) fn lexsub_own_alias(&self, name: &str) -> Option<Symbol> {
        if self.lexicals.lexsub_call_cells.is_empty() {
            return None;
        }
        let id = self.routine_stack().last()?.invocation_id;
        self.lexicals
            .lexsub_call_cells
            .get(&id)?
            .own
            .iter()
            .find(|(var, _)| var.as_str() == name)
            .map(|(_, alias)| *alias)
    }

    /// The binding selected at call entry for a compiled free-variable read.
    // Cost: O(v), v = free variables of the running sub.
    pub(super) fn lexsub_call_cell(&self, var: Symbol) -> Option<&Value> {
        let id = self.routine_stack().last()?.invocation_id;
        self.lexicals
            .lexsub_call_cells
            .get(&id)?
            .cells
            .iter()
            .find(|(name, _)| *name == var)
            .map(|(_, cell)| cell)
    }
}

/// The by-name alias cells alone, when no declaration of the body is
/// known: no static link.
// Cost: O(v), v = the cells.
fn unlinked_alias_cells(alias_cells: Vec<(Symbol, Symbol, Value)>) -> Option<LexSubCallCells> {
    (!alias_cells.is_empty()).then(|| LexSubCallCells {
        cells: alias_cells
            .into_iter()
            .map(|(var, _, cell)| (var, cell))
            .collect(),
        outer: None,
        own: Vec::new(),
    })
}
