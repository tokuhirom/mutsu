//! The variables a multi candidate's `where` clauses read.
//!
//! A clause runs while the dispatcher is still choosing, before the candidate
//! has a frame. What the candidate captured where it was declared is found
//! through that frame, so without it the clause would read the variable of the
//! same name in the block that makes the call (#24697).
use super::*;
use crate::value::FunctionDefHostExt;

impl Interpreter {
    /// The bindings `def` captured of the variables that its `where` clauses
    /// read.
    // Cost: O(n) for clauses that read no variable, n = the names they read;
    // else O(o + n) table probes, o = the routines of `def`'s name that
    // captured something.
    pub(crate) fn candidate_where_captures(&self, def: &FunctionDef) -> Vec<(Symbol, Value)> {
        let mut captures = Vec::new();
        let mut reads: Vec<Symbol> = Vec::new();
        for pd in def.param_defs.iter() {
            let chunk = pd.where_constraint.as_ref().and_then(|_| {
                self.param_chunks(pd)
                    .and_then(|chunks| chunks.where_chunk.as_ref())
            });
            if let Some(chunk) = chunk {
                let outer = |sym: &&Symbol| **sym != crate::symbol::wk::topic();
                reads.extend(chunk.code.free_var_syms.iter().filter(outer));
            }
        }
        if reads.is_empty() {
            return captures;
        }
        let bucket = def
            .compiled
            .get::<crate::compiled_lazy::RoutineBody>()
            .and_then(|body| {
                let code = std::sync::Arc::as_ptr(&body.get().code) as usize;
                let owners = self.lexicals.mainline_lexical_subs.get(def.name.as_str())?;
                owners.iter().find(|owner| owner.runs_code(code))
            })
            .map(|owner| &owner.bucket);
        let table = self.lexicals.unit_lexicals.read();
        let cells = bucket.and_then(|bucket| table.get(bucket));
        for sym in reads {
            let cell = cells
                .and_then(|cells| cells.get(sym.as_str()).cloned())
                // A candidate of a dispatcher that left its scope brings the
                // code object it was captured as.
                .or_else(|| match def.dispatchee()?.view() {
                    ValueView::Sub(data) => data.env.get_sym(sym).cloned(),
                    _ => None,
                });
            captures.extend(cell.map(|cell| (sym, cell)));
        }
        captures
    }

    /// Run `f`, which matches a candidate, with `captures` of
    /// [`Self::candidate_where_captures`] in place of the caller's variables.
    // Cost: O(c) beyond `f`, c = `captures`; O(1) without any.
    pub(crate) fn with_candidate_captures<T>(
        &mut self,
        captures: Vec<(Symbol, Value)>,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if captures.is_empty() {
            return f(self);
        }
        let saved = self.env.clone();
        for (name, value) in captures {
            self.env.insert_sym(name, value);
        }
        let result = f(self);
        self.restore_env_preserving_dynamics(saved);
        result
    }
}
