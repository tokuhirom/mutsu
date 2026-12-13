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

    /// Whether CORE's own subscript candidates take part in a dispatch of
    /// `op_name`: a user `multi` without a user `proto` joins CORE's family,
    /// and a user `proto` (`proto sub postcircumfix:<[ ]>($, |) {*}`, the
    /// Array::Rounded idiom) starts a family of its own (#21815).
    // Cost: one proto lookup over the bare-name packages, plus the imported
    // family probes.
    pub(crate) fn core_subscript_candidates_compete(&self, op_name: &str) -> bool {
        !self.has_proto(op_name) && !self.imported_operator_family_shadows_core(op_name)
    }

    /// Whether `def` takes the assigned value in a positional parameter of its
    /// own and has no capture or slurpy: the only kind of assignment form
    /// that outranks CORE's assignment candidates (see
    /// [`Self::core_subscript_candidates_compete`]).
    // Cost: O(p), p = parameters of `def`.
    pub(crate) fn is_plain_assign_form_candidate(def: &FunctionDef) -> bool {
        let mut positional = 0;
        for p in def.param_defs.iter().filter(|p| !p.named) {
            if p.is_variadic() || p.slurpy || p.name == "_capture" {
                return false;
            }
            positional += 1;
        }
        positional >= 3
    }

    /// Call the user `postcircumfix:<[ ]>` / `postcircumfix:<{ }>`
    /// assignment form (`multi sub postcircumfix:<[ ]>(A:D \a, $pos, $v)`)
    /// that `target[idx] = value` dispatches to, if one matches. Shared by the
    /// named-variable store and the expression-target store (`A.new[4] = 1`,
    /// #21814), which must reach the same candidate before `ASSIGN-POS` /
    /// `ASSIGN-KEY`. `None` when no assignment-form candidate takes these
    /// arguments.
    // Cost: O(1) when no assignment form is registered; otherwise one
    // candidate resolution plus the call.
    pub(crate) fn try_user_assign_form_postcircumfix(
        &mut self,
        target: &Value,
        idx: &Value,
        value: &Value,
        is_positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let op_name = if is_positional {
            "postcircumfix:<[ ]>"
        } else {
            "postcircumfix:<{ }>"
        };
        if !self.has_assign_form_postcircumfix(op_name) {
            return None;
        }
        let idx_arg = match idx.view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
            _ => idx.clone(),
        };
        let args = vec![target.clone(), idx_arg, value.clone()];
        // Only a candidate that takes the assigned value in a positional
        // parameter of its own is an assignment form: a slurpy one
        // (`postcircumfix:<[ ]>(CArray:D \array, *@pos)`, upstream
        // NativeCall's slice reader) is outranked in rakudo by CORE's
        // `(\SELF, Any:D \pos, Mu \assignee)`, which assigns through
        // `ASSIGN-POS`.
        //
        // Without a user `proto`, CORE's `(\SELF, Int:D \pos, Mu \assignee)`
        // and `(\SELF, Any:D \pos, Mu \assignee)` are candidates of the same
        // dispatch, and they outrank any candidate with a capture or a slurpy
        // (`(B:D \c, $pos, |cap)` assigns through `ASSIGN-POS` in rakudo,
        // #21815): only a candidate of plain positionals beats them.
        let core_competes = Self::core_subscript_candidates_compete(self, op_name);
        let def = self
            .resolve_function_with_types(op_name, &args)
            .ok()
            .flatten()
            .filter(|def| {
                if core_competes {
                    Self::is_plain_assign_form_candidate(def)
                } else {
                    Self::is_assign_form_candidate(def)
                }
            })?;
        let empty_fns = crate::opcode::CompiledFns::default();
        Some(self.compile_and_call_function_def(&def, args, &empty_fns))
    }
}
