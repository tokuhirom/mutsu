//! Stores through a pseudo-package that starts at a caller frame and that no
//! literal variable name covers: `CALLER::OUTER::<$x> = v`,
//! `CALLERS::{$k} = v` (#23434). The frame is known to the run time only, so
//! they compile to a call of `__mutsu_caller_stash_store`.

use super::Compiler;
use super::pseudo_stash_store::literal_variable_key;
use crate::ast::{Expr, IndexSpelling, Literal};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::value::Value;

/// `stash` without its leading `CALLER::`/`CALLERS::` parts, and their count,
/// when what follows names a scope of that frame (or nothing does).
// Cost: O(l), l = the length of the name.
fn split_caller_stash(stash: &str) -> Option<(usize, &str)> {
    let mut rest = stash;
    let mut callers = 0;
    while let Some(inner) = rest
        .strip_prefix("CALLER::")
        .or_else(|| rest.strip_prefix("CALLERS::"))
    {
        rest = inner;
        callers += 1;
    }
    let known = matches!(rest, "" | "MY::" | "LEXICAL::" | "OUTERS::" | "UNIT::")
        || Compiler::parse_outer_prefix(rest).is_some_and(|(after, _)| after.is_empty());
    (callers > 0 && known).then_some((callers, rest))
}

/// `@CALLER::OUTER::x` as its stash (`CALLER::OUTER::`) and key (`@x`), when a
/// scope follows the caller parts.
// Cost: O(l), l = the length of the name.
pub(super) fn split_scope_variable(name: &str) -> Option<(String, String)> {
    let (sigil, rest) = match name.as_bytes().first() {
        Some(b'@' | b'%') => name.split_at(1),
        Some(b'&') => return None,
        _ => ("$", name),
    };
    let (stash, bare) = rest.split_at(rest.rfind("::")? + 2);
    let (_, scope) = split_caller_stash(stash)?;
    (!scope.is_empty() && !bare.is_empty()).then(|| (stash.to_string(), format!("{sigil}{bare}")))
}

/// The variable `CALLER::OUTER::<$x>` names, as a scope records it.
// Cost: O(l), l = the length of the names.
pub(super) fn written_name(stash: &str, index: &Expr) -> Option<String> {
    let (_, scope) = split_caller_stash(stash)?;
    let (sigil, bare) = literal_variable_key(index)?;
    (!scope.is_empty()).then(|| format!("{sigil}{bare}"))
}

/// What `GetCallerVar` reads for `CALLER::OUTER::<$x>`: the frame and the name
/// from there (`OUTER::x`).
// Cost: O(l), l = the length of the names.
fn caller_scope_read(stash: &str, index: &Expr) -> Option<(usize, String)> {
    let (callers, scope) = split_caller_stash(stash)?;
    if matches!(scope, "" | "MY::" | "LEXICAL::") || stash == "CALLERS::OUTERS::" {
        return None;
    }
    let (sigil, bare) = literal_variable_key(index)?;
    Some((callers, format!("{sigil}{scope}{bare}")))
}

impl Compiler {
    /// `$CALLER::x := value` as `CALLER::<$x> := value`, and `&CORE::f := value`
    /// as `CORE::<&f> := value`; `true` when `name` is a variable of a caller
    /// frame or a routine of the setting and the bind was compiled.
    // Cost: O(n), n = size of `value` (it is copied), plus compiling it.
    pub(super) fn compile_stash_var_bind(&mut self, name: &str, value: &Expr) -> bool {
        let (sigil, rest) = match name.as_bytes().first() {
            Some(b'@' | b'%' | b'&') => name.split_at(1),
            _ => ("$", name),
        };
        let setting_routine = sigil == "&" && rest.starts_with("CORE::");
        if !setting_routine && !super::runtime_key_store::is_caller_stash(rest) {
            return false;
        }
        let Some((stash, bare)) = rest.rfind("::").map(|at| rest.split_at(at + 2)) else {
            return false;
        };
        self.compile_expr(&Expr::IndexAssign {
            target: Box::new(Expr::PseudoStash(stash.to_string())),
            index: Box::new(Expr::Literal(Literal::str(format!("{sigil}{bare}")))),
            value: Box::new(Expr::IndexBindValue(Box::new(value.clone()))),
            is_positional: false,
            spelling: IndexSpelling::Angle,
        });
        true
    }

    /// The stash that names, from an immediate block, what `stash` does: the
    /// block's caller is the scope around it. `None` when that is no change.
    // Cost: O(l), l = the length of the name.
    fn block_caller_stash(&self, stash: &str) -> Option<String> {
        if !self.in_immediate_block() {
            return None;
        }
        let (callers, scope) = split_caller_stash(stash)?;
        match scope {
            _ if callers != 1 => None,
            "MY::" => Some("OUTER::".to_string()),
            "LEXICAL::" => Some("OUTERS::".to_string()),
            "UNIT::" => Some(scope.to_string()),
            _ if scope.starts_with("OUTER::") => Some(format!("OUTER::{scope}")),
            _ => None,
        }
    }

    /// Compile the read `CALLER::OUTER::<$x>`. `true` when it was compiled.
    // Cost: O(l), l = the length of the names.
    pub(super) fn compile_caller_scope_read(&mut self, stash: &str, index: &Expr) -> bool {
        let Some((callers, name)) = caller_scope_read(stash, index) else {
            return false;
        };
        if let Some(lexical) = self.block_caller_stash(stash) {
            self.compile_expr(&Expr::Index {
                target: Box::new(Expr::PseudoStash(lexical)),
                index: Box::new(index.clone()),
                is_positional: false,
                spelling: IndexSpelling::Angle,
            });
            return true;
        }
        // The caller's unit scope is read from the frame's own stash.
        if stash.ends_with("UNIT::") {
            return false;
        }
        let name_idx = self.code.add_constant(Value::str(name));
        self.code.emit(OpCode::GetCallerVar {
            name_idx,
            depth: callers as u32,
        });
        true
    }

    /// Compile the store `STASH::{index} = value` through a caller frame's
    /// scopes. `true` when it was compiled; a literal name in the frame itself
    /// (`CALLER::<$x>`, `CALLER::LEXICAL::<$x>`) has its own path.
    // Cost: O(1), plus compiling `index` and `value`.
    pub(super) fn compile_caller_stash_store(
        &mut self,
        stash: &str,
        index: &Expr,
        value: &Expr,
    ) -> bool {
        let Some((callers, scope)) = split_caller_stash(stash) else {
            return false;
        };
        let binds = matches!(value, Expr::IndexBindValue(_));
        let in_block = callers == 1 && self.in_immediate_block();
        let lexical = match scope {
            // A block's caller is the scope around it, and a bind names that
            // scope's variable: `{ $CALLER::x := 5 }`.
            "" if binds && in_block && literal_variable_key(index).is_some() => {
                Some("OUTER::".to_string())
            }
            // The frame's own pad is the frame.
            "MY::" if binds && !in_block => Some("CALLER::".repeat(callers)),
            _ => self.block_caller_stash(stash),
        };
        if let Some(lexical) = lexical {
            self.compile_expr(&Expr::IndexAssign {
                target: Box::new(Expr::PseudoStash(lexical)),
                index: Box::new(index.clone()),
                value: Box::new(value.clone()),
                is_positional: false,
                spelling: IndexSpelling::Angle,
            });
            return true;
        }
        let refused_bind = binds && stash.starts_with("CALLERS::") && !in_block;
        if !refused_bind {
            let literal = matches!(index, Expr::Literal(_));
            if binds || in_block || (literal && matches!(scope, "" | "LEXICAL::")) {
                return false;
            }
        }
        // The read marks this code as one that reaches its callers' frames.
        let topic = self.code.add_constant(Value::str_from("_"));
        self.code.emit(OpCode::GetCallersVar {
            name_idx: topic,
            depth: callers as u32,
            cascade: false,
        });
        self.code.emit(OpCode::Pop);
        let value = match value {
            Expr::IndexBindValue(bound) => bound.as_ref(),
            _ => value,
        };
        self.compile_expr(&Expr::Call {
            name: Symbol::intern("__mutsu_caller_stash_store"),
            listop: false,
            args: vec![
                Expr::Literal(Literal::str(stash.to_string())),
                index.clone(),
                value.clone(),
                Expr::Literal(Literal::truth(binds)),
            ],
        });
        true
    }
}
