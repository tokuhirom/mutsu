//! Which of the unit's block-only lexicals a top-level routine can look up by
//! name (ADR-12529 phase 3, #17630).
//!
//! A routine declared at a compunit's top level has the unit's top level as
//! its lexical outer. While a mainline block calls it, the program scope its
//! frame links to also holds that block's own lexicals, which the frame hides
//! (`Env::set_unit_hidden`). A reflective routine hides every one of them; any
//! other routine only those its code can name, so a routine that names none
//! carries no set and its call pays nothing.

use crate::opcode::{CompiledCode, CompiledFunction};
use crate::param_code::ParamCode;
use crate::symbol::Symbol;
use crate::value::ValueView;

/// Whether `cf`'s body, a parameter's `where`, default or shape chunk, or a
/// parameter's or the return's type constraint can look `sym` up by name.
// Cost: O(f + c) per chunk, f = free variables, c = constants, plus O(p) for
// the p parameter type constraints.
pub(super) fn routine_may_name(cf: &CompiledFunction, sym: Symbol) -> bool {
    code_may_name(&cf.code, sym)
        // A type constraint is resolved by name when the call binds or
        // returns: `sub g(Neg $x)` must not see a calling block's `my subset
        // Neg` (ADR-20766, #21848).
        || sym.with_str(|name| {
            let names_type = |constraint: &str| {
                crate::type_smiley::strip_type_smiley(constraint) == name
            };
            cf.param_defs
                .iter()
                .any(|pd| pd.type_constraint.as_deref().is_some_and(names_type))
                || cf.return_type.as_deref().is_some_and(names_type)
        })
        || cf.param_defs.iter().any(|pd| {
            pd.code.chunks().is_some_and(|chunks| {
                chunks
                    .where_chunk
                    .iter()
                    .chain(chunks.default_chunk.iter())
                    .chain(chunks.shape_chunks.iter().flatten())
                    .any(|chunk| code_may_name(&chunk.code, sym))
            })
        })
}

/// Whether `code` can look `sym` up by name past its own frame: a free
/// variable, an `OUTER::` name, or -- for a code variable, a sigilless term
/// or a type-shaped name -- a string constant an op carries. Its own parameters and locals are not
/// counted: the frame answers them before any link, so hiding them would only
/// cost the routine its light call (`vm_call_light`, which gives a frame with
/// a hidden set a root of its own). Code that names lexicals by string, or
/// creates closures (whose own constants it does not carry), can name
/// anything. `CompiledCode::mentions_name_memo` without the locals and the
/// memo: the chunk is still being finished here.
// Cost: O(f + c), f = free variables, c = constants.
fn code_may_name(code: &CompiledCode, sym: Symbol) -> bool {
    if code.needs_reflective_capture
        || code.static_name_lookup
        || !code.closure_compiled_codes.is_empty()
    {
        return true;
    }
    if code.free_var_syms.contains(&sym) {
        return true;
    }
    sym.with_str(|name| {
        // Its own declaration names it too (`SetVarDynamic` carries the name).
        if code.locals.iter().any(|local| local == name) {
            return false;
        }
        if code.outer_ref_names.iter().any(|outer| outer == name) {
            return true;
        }
        // A string constant names a code variable (`GetCodeVar`, a call by
        // name: `&helper`, `&infix:<cmp>`), a sigilless term, an enum key or a
        // type-shaped bareword, and so does the code in a regex. A
        // `$`/`@`/`%` variable is read by name only as a free variable, so a
        // method name (`.key`) is not a read of a block's `$key`.
        let spelled = match name
            .strip_prefix(['&', crate::term_names::TERM_PREFIX])
            .or_else(|| name.strip_prefix(crate::meta_ns::ENUM_BARE_PREFIX))
        {
            Some(bare) => bare,
            None if name.starts_with(|c: char| c.is_ascii_uppercase()) => name,
            None => return false,
        };
        let names_in_code = |pattern: &str| pattern.contains('{') && pattern.contains(spelled);
        code.constants.iter().any(|v| match v.view() {
            ValueView::Str(s) => s.as_str() == spelled,
            ValueView::Regex(pattern) => names_in_code(&pattern),
            ValueView::RegexWithAdverbs(regex) => names_in_code(&regex.pattern),
            _ => false,
        })
    })
}
