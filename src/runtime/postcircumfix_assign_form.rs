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
        // The two subscript operators every store names are constant
        // symbols; only another name pays the intern.
        let op_sym = match op_name {
            "postcircumfix:<[ ]>" => crate::sym!("postcircumfix:<[ ]>"),
            "postcircumfix:<{ }>" => crate::sym!("postcircumfix:<{ }>"),
            _ => Symbol::intern(op_name),
        };
        let version = self.types.routines().functions_version();
        if let Some(&(built, answer)) = self.caches.assign_form_postcircumfix.get(&op_sym)
            && built == version
        {
            return answer;
        }
        let keys = self.fn_keys_for_base(op_name);
        let answer = {
            let routines = self.types.routines();
            keys.iter().any(|key| {
                routines
                    .function_def(*key)
                    .is_some_and(|def| is_assign_form_candidate(&def))
            })
        };
        self.caches
            .assign_form_postcircumfix
            .insert(op_sym, (version, answer));
        answer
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

    /// Whether CORE's own element-read candidate for `index` outranks the
    /// user subscript candidate `def` in a read `target[index]` that CORE
    /// takes part in (see [`Self::core_subscript_candidates_compete`]).
    ///
    /// CORE reads one element through `(\SELF, Int:D \pos)` for an `Int`
    /// and through `(\SELF, Any:D \pos)` (or the `Range:D`, `Iterable:D`,
    /// `Callable:D`, `Whatever:D` forms) for other subscripts. A user
    /// candidate with no capture or slurpy positional keeps the read. A user
    /// candidate WITH one (`(B:D \c, $pos, |cap)`) is the less specific of a
    /// tied pair in rakudo, so it keeps the read only when it is narrower on
    /// the invocant than CORE's `\SELF` (an `Any`) and at least as narrow on
    /// the subscript as CORE's parameter for it: `(B:D \c, $pos, |cap)`
    /// gives `B.new[1]` to CORE and `B.new['a']` to the user, and
    /// `(B:D \c, |cap)` gives both to CORE (an arity mismatch) (#21928).
    ///
    /// An optional positional before the slurpy (`(B:D \c, $pos, $y?, *@r)`)
    /// also takes part in a comparison with CORE's assignment candidate
    /// `(\SELF, Int:D \pos, Mu \assignee)`, which rakudo resolves in the
    /// user's favour; such a candidate keeps the read here too.
    // Cost: O(p) plus two nominal conformance checks, p = parameters of `def`.
    pub(crate) fn core_read_candidate_outranks(&self, def: &FunctionDef, index: &Value) -> bool {
        let is_variadic = |p: &&crate::ast::ParamDef| p.is_variadic() || p.name == "_capture";
        // A slurpy hash (`*%h`) takes named arguments only.
        let positionals: Vec<&crate::ast::ParamDef> = def
            .param_defs
            .iter()
            .filter(|p| !p.named && !p.is_invocant && !p.name.starts_with('%'))
            .collect();
        if !positionals.iter().any(is_variadic) {
            return false;
        }
        let fixed: Vec<&crate::ast::ParamDef> = positionals
            .into_iter()
            .filter(|p| !is_variadic(p))
            .collect();
        if fixed
            .iter()
            .any(|p| p.optional_marker || p.default.is_some())
        {
            return false;
        }
        let [invocant, subscript] = fixed.as_slice() else {
            return true;
        };
        let nominal = |p: &crate::ast::ParamDef| -> Symbol {
            let ty = p.type_constraint.as_deref().unwrap_or("Any");
            Symbol::intern(ty.split_once(':').map_or(ty, |(base, _)| base))
        };
        let core_subscript = match index.view() {
            ValueView::Int(_) | ValueView::BigInt(_) => "Int",
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..) => "Range",
            ValueView::Array(..) | ValueView::Seq(_) | ValueView::LazyList(_) => "Iterable",
            ValueView::Sub(_) => "Callable",
            ValueView::Whatever => "Whatever",
            _ => "Any",
        };
        let invocant_ty = nominal(invocant);
        let invocant_narrower =
            invocant_ty != crate::symbol::wk::any() && invocant_ty != crate::symbol::wk::mu();
        let subscript_as_narrow =
            self.nominal_type_conforms(nominal(subscript), Symbol::intern(core_subscript));
        !(invocant_narrower && subscript_as_narrow)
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
                    is_plain_assign_form_candidate(def)
                } else {
                    is_assign_form_candidate(def)
                }
            })?;
        let empty_fns = crate::opcode::CompiledFns::default();
        Some(self.compile_and_call_function_def(&def, args, &empty_fns))
    }
}

/// Whether `def` takes the assigned value of a subscript assignment
/// positionally (see [`crate::runtime::Interpreter::has_assign_form_postcircumfix`]): a third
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

/// Whether `def` takes the assigned value in a positional parameter of its
/// own and has no capture or slurpy: the only kind of assignment form
/// that outranks CORE's assignment candidates (see
/// [`crate::runtime::Interpreter::core_subscript_candidates_compete`]).
// Cost: O(p), p = parameters of `def`.
pub(crate) fn is_plain_assign_form_candidate(def: &FunctionDef) -> bool {
    let mut positional = 0;
    for p in def.param_defs.iter().filter(|p| !p.named) {
        // A slurpy hash takes named arguments only.
        if p.name.starts_with('%') && p.is_variadic() {
            continue;
        }
        if p.is_variadic() || p.slurpy || p.name == "_capture" {
            return false;
        }
        positional += 1;
    }
    positional >= 3
}
