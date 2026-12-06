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
    pub(crate) aliases: Vec<(Symbol, Symbol)>,
}

/// Cells bound by one execution of a declaration in a routine activation.
#[derive(Clone)]
pub(crate) struct LexSubActivation {
    pub(crate) code: usize,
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
            self.lexicals
                .lexsub_code_captures
                .entry(ptr)
                .or_insert_with(|| LexSubCodeCapture {
                    _code: cf.code.clone(),
                    owner,
                    aliases: plan
                        .lexsub_free_aliases
                        .iter()
                        .map(|a| (a.var, a.alias))
                        .collect(),
                });
            self.lexicals.lexsub_activations.retain(|entry| {
                (entry.declaring_id != declaring_id || entry.code != ptr)
                    && live_ids.get(entry.declaring_depth) == Some(&entry.declaring_id)
            });
            self.lexicals.lexsub_activations.push(LexSubActivation {
                code: ptr,
                declaring_id,
                declaring_depth,
                cells: cells.clone(),
            });
        }
    }

    /// Bind the running compiled call directly to its declaring activation.
    /// A sibling or recursive call inherits the live activation; an escaped
    /// routine uses the declaration's latest cells, as `capturelex` does.
    // Cost: O(a + v), a = active declarations, v = free variables.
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
        let Some(decl) = self.lexicals.lexsub_code_captures.get(&code) else {
            return;
        };
        if decl.owner != owner {
            return;
        }
        let active = self.lexicals.lexsub_activations.iter().rev().find(|entry| {
            entry.code == code
                && self
                    .routine_stack()
                    .get(entry.declaring_depth)
                    .is_some_and(|frame| frame.invocation_id == entry.declaring_id)
        });
        let mut cells = if let Some(entry) = active {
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
        // A routine-nested sub taken as `&name` captures the declaration's
        // uniquely named alias in its code object's env. That can be an older
        // activation than either a live recursive call or `capturelex`'s
        // latest registration. Read the capture once here, never at each
        // compiled free-variable read.
        if let Some(capture) = capture {
            for &(var, alias) in &decl.aliases {
                if let Some(cell) = capture.get_sym(alias) {
                    if let Some((_, bound)) = cells.iter_mut().find(|(name, _)| *name == var) {
                        *bound = cell.clone();
                    } else {
                        cells.push((var, cell.clone()));
                    }
                }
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
