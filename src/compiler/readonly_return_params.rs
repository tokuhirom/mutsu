//! The parameters whose bare read as a routine's or block's return value is
//! the parameter's own read-only `Scalar` (#17094, #17134).
//!
//! rakudo binds a plain `$k` parameter into a read-only `Scalar` when the
//! value could be an `Iterable`, so that a list argument stays one item; the
//! body's tail (or `return $k`) then hands out that Scalar:
//! `sub s($k) { $k }; s(1).VAR.^name` is `Scalar`, and two calls return
//! distinct containers. A parameter whose nominal type cannot hold an
//! `Iterable` (`Int $k`, `Str:D $k`, `Positional $k`) is bound to the value
//! itself, so `sub t(Int $k) { $k }; t(1).VAR.^name` is `Int`.

use std::collections::HashSet;

use crate::ast::{ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit};

/// Whether a parameter of nominal type `type_name` is bound inside a
/// read-only `Scalar` (rakudo itemizes it). `None` (no type) does.
///
/// The types that itemize are the classes `List` inherits from (`Mu`, `Any`,
/// `Cool`) and the `Iterable` types themselves; every other nominal type
/// binds the bare value. A name this table does not know (a user class, a
/// subset) is treated as non-itemizing.
// TODO: resolve a user type through the type registry at run time (a subset
// of `Any`, or a class doing `Iterable`, itemizes in rakudo); the compiler
// only sees the type's name here.
// Cost: O(1).
pub(crate) fn param_type_itemizes(type_name: Option<&str>) -> bool {
    let Some(raw) = type_name else {
        return true;
    };
    // `Int(Str)` coerces to `Int`; `Any:D` keeps the base type.
    let base = raw.split('(').next().unwrap_or(raw);
    let base = base.split(':').next().unwrap_or(base);
    matches!(
        base,
        "Mu" | "Any"
            | "Cool"
            | "Iterable"
            | "List"
            | "Array"
            | "Seq"
            | "Range"
            | "Map"
            | "Hash"
            | "Slip"
            | "Set"
            | "Bag"
            | "Mix"
            | "SetHash"
            | "BagHash"
            | "MixHash"
            | "QuantHash"
            | "HyperSeq"
            | "RaceSeq"
    )
}

/// The plain (non-`rw`/`raw`/`copy`) scalar parameters of a routine or block
/// whose bare read as the return value is a fresh read-only `Scalar`: those
/// [`param_type_itemizes`] accepts, minus any name the body declares again
/// (a `my $k` in a nested scope shadows the parameter there).
// Cost: O(p + n), p = the parameters, n = the size of `body`.
pub(crate) fn readonly_return_param_names(
    params: &[String],
    param_defs: &[ParamDef],
    body: &[Stmt],
) -> HashSet<String> {
    let mut names: HashSet<String> = param_defs
        .iter()
        .filter(|pd| {
            !pd.name.is_empty()
                && !pd.sigilless
                && !pd.slurpy
                && !pd.double_slurpy
                && !pd.named
                && !pd.is_invocant
                && pd.sub_signature.is_none()
                && !pd.name.starts_with(['@', '%', '&', '?', '!', '.'])
                && param_type_itemizes(pd.type_constraint.as_deref())
                && !pd
                    .traits
                    .iter()
                    .any(|t| matches!(t.as_str(), "rw" | "raw" | "copy"))
        })
        .map(|pd| pd.name.clone())
        .collect();
    // A parameter with no `ParamDef` (a placeholder / simple pointy
    // parameter) is untyped and has no traits.
    for p in params {
        // A method's synthetic `self` / `__ANON_STATE#` entries are not
        // parameters a body reads as `$name`.
        if !param_defs.iter().any(|pd| &pd.name == p)
            && !p.starts_with(['@', '%', '&', '?', '_'])
            && p != "self"
        {
            names.insert(p.trim_start_matches('$').to_string());
        }
    }
    if !names.is_empty() {
        let mut scan = DeclaredScalars {
            names: &names,
            redeclared: HashSet::new(),
        };
        scan.visit_stmts(body);
        for name in scan.redeclared {
            names.remove(&name);
        }
    }
    names
}

/// The walk of [`readonly_return_param_names`] (ADR-0137): which of `names`
/// a `my`/`our`/`state` declaration in the body declares again.
struct DeclaredScalars<'a> {
    names: &'a HashSet<String>,
    redeclared: HashSet<String>,
}

impl<'ast> Visit<'ast> for DeclaredScalars<'_> {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::VarDecl)
            && let Some(bare) = name.strip_prefix('$')
            && self.names.contains(bare)
        {
            self.redeclared.insert(bare.to_string());
        }
    }
}

impl super::Compiler {
    /// Emit [`crate::opcode::OpCode::ReadonlyParamCell`] after the parameter read just
    /// compiled, fusing a plain `GetLocal(slot)` into
    /// [`crate::opcode::OpCode::ReadonlyParamLocal`].
    // Cost: O(1).
    pub(super) fn emit_readonly_param_cell(&mut self) {
        use crate::opcode::OpCode;
        if let Some(OpCode::GetLocal(slot)) = self.code.ops.last() {
            let slot = *slot;
            let ip = self.code.ops.len() - 1;
            self.code.ops[ip] = OpCode::ReadonlyParamLocal(slot);
        } else {
            self.code.emit(OpCode::ReadonlyParamCell);
        }
    }
}
