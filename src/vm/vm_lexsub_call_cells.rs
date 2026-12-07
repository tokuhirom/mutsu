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
    // Cost: O(a + d * v), a = active declarations, d = declarations sharing
    // the compiled body, v = their free variables.
    pub(super) fn bind_lexsub_call_cells(
        &mut self,
        code: usize,
        name: Symbol,
        capture: Option<&crate::env::Env>,
    ) {
        let Some(frame) = self.routine_stack().last() else {
            return;
        };
        let call_id = frame.invocation_id;
        let owner = (frame.package, frame.def_file);
        // A declaration's hidden alias is the lexical link even when its
        // body is deduplicated with a program-scope routine's compiled code.
        // Match the existing by-name alias order once at call entry.
        // The declaration probe below often asks for these same aliases.
        // Keep the alias identity with each resolved cell so one call entry
        // never walks the same lexical chain twice for the same binding.
        let mut alias_cells: Vec<(Symbol, Symbol, Value)> = Vec::new();
        if let Some(aliases) = self.lexicals.lexsub_free_aliases.get(&name) {
            for &(var, alias) in aliases {
                if alias_cells.iter().any(|(seen, _, _)| *seen == var) {
                    continue;
                }
                if let Some(cell) = capture
                    .and_then(|env| env.get_sym(alias))
                    .or_else(|| self.env().get_sym(alias))
                {
                    alias_cells.push((var, alias, cell.clone()));
                }
            }
        }
        let Some(declarations) = self.lexicals.lexsub_code_captures.get(&code) else {
            if !alias_cells.is_empty() {
                self.lexicals.lexsub_call_cells.insert(
                    call_id,
                    alias_cells
                        .into_iter()
                        .map(|(var, _, cell)| (var, cell))
                        .collect(),
                );
            }
            return;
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
                return;
            }
            let Some(decl) = declarations.iter().rev().find(|decl| decl.owner == owner) else {
                if !alias_cells.is_empty() {
                    self.lexicals.lexsub_call_cells.insert(
                        call_id,
                        alias_cells
                            .into_iter()
                            .map(|(var, _, cell)| (var, cell))
                            .collect(),
                    );
                }
                return;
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
        for (var, cell) in captured {
            if let Some((_, bound)) = cells.iter_mut().find(|(name, _)| *name == var) {
                *bound = cell;
            } else {
                cells.push((var, cell));
            }
        }
        for (var, _, cell) in alias_cells {
            if let Some((_, bound)) = cells.iter_mut().find(|(name, _)| *name == var) {
                *bound = cell;
            } else {
                cells.push((var, cell));
            }
        }
        self.lexicals.lexsub_call_cells.insert(call_id, cells);
    }

    /// The binding selected at call entry for a compiled free-variable read.
    // Cost: O(v), v = free variables of the running sub.
    pub(super) fn lexsub_call_cell(&self, var: Symbol) -> Option<&Value> {
        let id = self.routine_stack().last()?.invocation_id;
        self.lexicals
            .lexsub_call_cells
            .get(&id)?
            .iter()
            .find(|(name, _)| *name == var)
            .map(|(_, cell)| cell)
    }
}
