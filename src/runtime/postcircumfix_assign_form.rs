//! Whether a subscript assignment (`$obj[$i] = $v`, `%h{$k} = $v`) has a
//! user-declared operator candidate to try before `ASSIGN-POS`/`ASSIGN-KEY`.

use super::*;

impl Interpreter {
    /// Whether any registered candidate of `op_name` (`postcircumfix:<[ ]>`
    /// or `postcircumfix:<{ }>`), in any package, takes the assigned value
    /// (`is_assign_form_candidate`). Only such a candidate intercepts an
    /// assignment, so without one the per-store resolution of the
    /// three-argument call can be skipped. Upstream NativeCall's
    /// `postcircumfix:<[ ]>` candidates all take two arguments or a slurpy,
    /// and a `CArray[Str]` store paid the whole resolution, arity fallback
    /// included, on every element.
    // Cost: O(1) expected while the functions map keeps its version; O(k * p)
    // on a change, k = registered keys of `op_name`, p = their parameters.
    pub(crate) fn has_assign_form_postcircumfix(&mut self, op_name: &str) -> bool {
        let op_sym = Symbol::intern(op_name);
        let version = self.routines().functions_version();
        if let Some(&(built, answer)) = self.caches.assign_form_postcircumfix.get(&op_sym)
            && built == version
        {
            return answer;
        }
        let keys = self.fn_keys_for_base(op_name);
        let answer = {
            let routines = self.routines();
            keys.iter().any(|key| {
                routines
                    .function_def(*key)
                    .is_some_and(|def| Self::is_assign_form_candidate(&def))
            })
        };
        self.caches
            .assign_form_postcircumfix
            .insert(op_sym, (version, answer));
        answer
    }

    /// Whether `def` takes the assigned value of a subscript assignment
    /// positionally (see [`Self::has_assign_form_postcircumfix`]): a third
    /// positional parameter, or a `|c` capture after the invocant and the
    /// index, which forwards the assigned value on (`old SELF, idx, |c`, the
    /// Array::Rounded idiom, #20310). A slurpy array (`*@pos`) is a slice
    /// reader, not an assignment form.
    // Cost: O(p), p = parameters of `def`.
    pub(crate) fn is_assign_form_candidate(def: &FunctionDef) -> bool {
        let positional = def
            .param_defs
            .iter()
            .filter(|p| !p.named && !p.is_variadic())
            .count();
        positional >= 3
            || (positional == 2
                && def
                    .param_defs
                    .iter()
                    .any(|p| p.name == "_capture" || (p.slurpy && p.sigilless)))
    }
}
