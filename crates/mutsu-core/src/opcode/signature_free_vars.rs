//! The variables around a routine that its signature names.
use super::*;
use crate::param_code::ParamCode;

impl CompiledFunction {
    /// The free variables of the defaults, `where` clauses and shapes of the
    /// parameters, sub-signatures included, but not the parameters: the body's
    /// own list does not hold them.
    // Cost: O(p * f), p = the parameters, f = the names their code reads.
    pub fn signature_free_vars(&self) -> Vec<Symbol> {
        let mut found: Vec<Symbol> = Vec::new();
        let mut pending: Vec<&ParamDef> = self.param_defs.iter().collect();
        while let Some(pd) = pending.pop() {
            pending.extend(pd.sub_signature.iter().flatten());
            pending.extend(pd.outer_sub_signature.iter().flatten());
            let Some(chunks) = pd.code.chunks() else {
                continue;
            };
            let codes = chunks
                .where_chunk
                .iter()
                .chain(&chunks.default_chunk)
                .chain(chunks.shape_chunks.iter().flatten());
            for chunk in codes {
                let names = chunk
                    .code
                    .free_var_syms
                    .iter()
                    .chain(&chunk.code.free_var_writes);
                for sym in names {
                    if !found.contains(sym) && !self.code.locals_sym.contains(sym) {
                        found.push(*sym);
                    }
                }
            }
        }
        found
    }
}
