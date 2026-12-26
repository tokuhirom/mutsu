//! An omitted named parameter whose default is a bare type name
//! (`:$axis = Whatever`), bound without running the default.
//!
//! The name is not a constant: a class of the program may take it over. The
//! default's own chunk (`ParamChunks::default_chunk`) is one `GetBareWord`
//! (behind the import probe of a scope with a `use`), whose site memo
//! (ADR-0121 D3) knows what the name last resolved to and when that stopped
//! holding. The first call that omits the parameter runs
//! the chunk (the default prologue) and fills the memo; later ones read it.

use super::*;
use crate::param_code::ParamCode as _;
use crate::runtime::MethodDef;

/// The bare word a type default is: its chunk, name constant and import chain.
pub(super) struct TypeDefault<'a> {
    code: &'a CompiledCode,
    name_idx: u32,
    chain: Option<u32>,
}

/// The type name `def`'s parameter `idx` defaults to, with the chunk that
/// resolves it: an untyped, trait-free named scalar (`:$x`, `:$!x`) whose
/// default is one unqualified capitalized bare word that names no parameter.
// Cost: O(p), p = parameters.
pub(super) fn type_default_site(def: &MethodDef, idx: usize) -> Option<TypeDefault<'_>> {
    let pd = def.param_defs.get(idx)?;
    if !pd.named
        || pd.default.is_none()
        || pd.type_constraint.is_some()
        || !pd.traits.is_empty()
        || pd.sub_signature.is_some()
    {
        return None;
    }
    // The prologue never runs an attributive parameter's default, so its scan
    // answers no for one. A bare type name reads no variable, so nothing else
    // the scan looks for applies.
    let scalar_attributive = crate::value::attr_twigil_base(&pd.name).is_some()
        && crate::value::attr_twigil_sigil(&pd.name).is_none_or(|sigil| sigil == '$');
    if !scalar_attributive && !def.default_prologue(idx) {
        return None;
    }
    let chunk = pd.code.chunks()?.default_chunk.as_ref()?;
    // (`SetTopic` leaves the chunk's value to the binder.)
    let word = match chunk.code.ops.as_slice() {
        [word @ .., OpCode::SetTopic] => word,
        word => word,
    };
    let (name_idx, chain) = match *word {
        [OpCode::GetBareWord(i, _)] => (i, None),
        [
            OpCode::LexImportCall { chain_idx },
            OpCode::GetBareWord(i, _),
        ] => (i, Some(chain_idx)),
        _ => return None,
    };
    let name = chunk.code.const_sym(name_idx).as_str();
    (name.starts_with(|c: char| c.is_ascii_uppercase())
        && !crate::qualified::is_qualified_str(name)
        && !def.param_defs.iter().any(|p| p.name == name))
    .then_some(TypeDefault {
        code: &chunk.code,
        name_idx,
        chain,
    })
}

/// The type object parameter `idx` binds when omitted, once
/// [`Interpreter::omitted_type_default`] has answered for the call. The run
/// of a body a frame continues may have declared a type since, which must not
/// change what the call bound.
// Cost: O(p), p = parameters.
pub(super) fn admitted_type_default(def: &MethodDef, idx: usize) -> Option<Value> {
    let site = type_default_site(def, idx)?;
    Some(Value::package(site.code.const_sym(site.name_idx)))
}

impl Interpreter {
    /// The type object an omitted parameter `idx` binds, when the default's
    /// memo still answers here with the type of that very name.
    // Cost: O(p), p = parameters.
    pub(super) fn omitted_type_default(&self, def: &MethodDef, idx: usize) -> Option<Value> {
        let TypeDefault {
            code,
            name_idx,
            chain,
        } = type_default_site(def, idx)?;
        let v = self.smartmatch_rhs_word_type(code, name_idx, chain)?;
        matches!(v.view(), ValueView::Package(sym) if sym == code.const_sym(name_idx)).then_some(v)
    }
}
