//! Stores through a scope pseudo-package: `CALLERS::<$x> = v`,
//! `@CALLER::x = ...`, `OUTER::<$x>++`, `UNIT::<@x> = ...` (#23397).
//!
//! A pseudo-package names a scope, and `X::<$n>` / `$X::n` are two spellings
//! of the variable `$n` in it. Each store is therefore one of two things: a
//! store to a caller frame's variable, which only the run time can reach
//! (`OpCode::SetCallerVar`), or a store to a lexical this compilation can
//! name, which compiles as the plain `$OUTER::n` / `$n` store does.

use super::Compiler;
use super::own_pad_write::OwnPadWrite;
use crate::ast::{Expr, IndexSpelling};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::value::Value;

/// Split the sigil a name is compiled with off it: `@`, `%`, `&`, or nothing
/// for a scalar.
// Cost: O(1).
fn split_sigil(name: &str) -> (&str, &str) {
    match name.as_bytes().first() {
        Some(b'@' | b'%' | b'&') => name.split_at(1),
        _ => ("", name),
    }
}

/// The key of `STASH::<key>` when it is a literal that spells a sigiled
/// variable, split into the sigil a compiled name keeps and the bare name.
// Cost: O(1).
pub(super) fn literal_variable_key(index: &Expr) -> Option<(&str, &str)> {
    let Expr::Literal(lit) = index else {
        return None;
    };
    let key = lit.as_str()?;
    let (sigil, bare) = match key.as_bytes().first()? {
        b'$' => ("", &key[1..]),
        b'@' | b'%' => key.split_at(1),
        _ => return None,
    };
    (!bare.is_empty() && !bare.contains("::")).then_some((sigil, bare))
}

/// The qualified name (`OUTER::x`, `@CALLERS::x`) that `STASH::<$x>` spells,
/// for a stash that names one scope or one kind of scope.
// Cost: O(l), l = the length of the names.
pub(super) fn qualified_name(stash: &str, index: &Expr) -> Option<String> {
    let (sigil, bare) = literal_variable_key(index)?;
    let scope = match stash {
        // The root stash finds a lexical where the plain name does.
        "LEXICAL::" | "::" | "MY::" => return Some(format!("{sigil}{bare}")),
        // Only a `*` name is looked up in the dynamic scope, which is what
        // the plain name does.
        "DYNAMIC::" if bare.starts_with('*') => return Some(format!("{sigil}{bare}")),
        "UNIT::" | "OUTERS::" => stash,
        _ if Compiler::parse_outer_prefix(stash).is_some_and(|(rest, _)| rest.is_empty())
            || Compiler::parse_caller_prefix(stash).is_some_and(|(rest, _)| rest.is_empty())
            || Compiler::parse_callers_prefix(stash).is_some_and(|(rest, _)| rest.is_empty()) =>
        {
            stash
        }
        _ => return None,
    };
    Some(format!("{sigil}{scope}{bare}"))
}

/// `@CALLER::x` as the `CALLER::<@x>` it stands for (`$DYNAMIC::x` alike). The subscript form reads
/// the frame's own container wherever it is written, so a method call, an
/// element store or a loop over it reaches the caller's array.
// Cost: O(l), l = the length of the name.
pub(super) fn caller_variable_as_subscript(expr: &Expr) -> Option<Expr> {
    let (sigil, name) = match expr {
        Expr::Var(name) => ('$', name),
        Expr::ArrayVar(name) => ('@', name),
        Expr::HashVar(name) => ('%', name),
        _ => return None,
    };
    let (bare, stash) = if name.starts_with("DYNAMIC::") {
        // A chain (`$DYNAMIC::DYNAMIC::x`) still names the dynamic `x`.
        (
            name.trim_start_matches("DYNAMIC::").to_string(),
            "DYNAMIC::",
        )
    } else {
        let (bare, _) =
            Compiler::parse_caller_prefix(name).or_else(|| Compiler::parse_callers_prefix(name))?;
        let stash = &name[..name.len() - bare.len()];
        (bare, stash)
    };
    if bare.is_empty() || bare.contains("::") {
        return None;
    }
    Some(Expr::Index {
        target: Box::new(Expr::PseudoStash(stash.to_string())),
        index: Box::new(Expr::Literal(crate::ast::Literal::str(format!(
            "{sigil}{bare}"
        )))),
        is_positional: false,
        spelling: IndexSpelling::Angle,
    })
}

/// The variable (`x`, `@a`) that `name`, spelled `LEXICAL::x` or `@LEXICAL::a`,
/// names in the nearest scope that declares it. `None` for a dynamic one and
/// for a package's (`LEXICAL::P::x`).
// Cost: O(l), l = the length of the name.
pub(super) fn plain_lexical_name(name: &str) -> Option<String> {
    let (sigil, rest) = split_sigil(name);
    let bare = rest.strip_prefix("LEXICAL::")?;
    (sigil != "&" && !bare.is_empty() && !bare.starts_with('*') && !bare.contains("::"))
        .then(|| format!("{sigil}{bare}"))
}

/// The variable expression for `name` (`x`, `@a`, `%h`).
// Cost: O(l), l = the length of the name.
pub(super) fn variable_named(name: &str) -> Expr {
    match name.split_at_checked(1) {
        Some(("@", name)) => Expr::ArrayVar(name.to_string()),
        Some(("%", name)) => Expr::HashVar(name.to_string()),
        _ => Expr::Var(name.to_string()),
    }
}

/// `$LEXICAL::x` as the `LEXICAL::<$x>` it stands for, which finds a variable
/// declared further down and, in an `EVAL`, one of the scopes around it.
// Cost: O(l), l = the length of the name.
pub(super) fn lexical_variable_as_subscript(name: &str) -> Option<Expr> {
    let plain = plain_lexical_name(name)?;
    let key = if plain.starts_with(['@', '%']) {
        plain
    } else {
        format!("${plain}")
    };
    Some(Expr::Index {
        target: Box::new(Expr::PseudoStash("LEXICAL::".to_string())),
        index: Box::new(Expr::Literal(crate::ast::Literal::str(key))),
        is_positional: false,
        spelling: IndexSpelling::Angle,
    })
}

/// `$DYNAMIC::x = value` (`:=` when `binds`) as the `DYNAMIC::<$x> = value` it
/// stands for, `$LEXICAL::x = value` alike. `None` for a name that is in
/// neither, or spells a `$*x`.
// Cost: O(n), n = size of `value` (it is copied), O(1) for any other name.
pub(super) fn dynamic_name_store(name: &str, value: &Expr, binds: bool) -> Option<Expr> {
    let (stash, bare) = ["DYNAMIC::", "LEXICAL::"]
        .iter()
        .find_map(|stash| Some((*stash, name.strip_prefix(stash)?)))?;
    if binds || bare.starts_with('*') || bare.contains("::") {
        return None;
    }
    Some(Expr::IndexAssign {
        target: Box::new(Expr::PseudoStash(stash.to_string())),
        index: Box::new(Expr::Literal(crate::ast::Literal::str(format!("${bare}")))),
        value: Box::new(value.clone()),
        is_positional: false,
        spelling: IndexSpelling::Angle,
    })
}

/// The variable a store expression's target subscript spells
/// (`OUTER::<$x>++`), as the variable expression.
// Cost: O(l), l = the length of the names.
fn scalar_subscript_as_variable(expr: &Expr) -> Option<Expr> {
    let Expr::Index { target, index, .. } = expr else {
        return None;
    };
    let Expr::PseudoStash(stash) = target.as_ref() else {
        return None;
    };
    // `MY::<$x>++` keeps its own path, which looks in this scope alone.
    if stash == "MY::" {
        return None;
    }
    let name = qualified_name(stash, index)?;
    (!name.starts_with(['@', '%'])).then_some(Expr::Var(name))
}

/// `$x` of a caller frame: where the frame is counted from and how.
struct CallerTarget {
    sigil: &'static str,
    bare: String,
    depth: usize,
    /// `CALLERS::`: any lexical of the frame, a `*` name of any caller.
    callers: bool,
}

impl CallerTarget {
    // Cost: O(l), l = the length of the name.
    fn parse(name: &str) -> Option<Self> {
        let (sigil, rest) = split_sigil(name);
        let sigil = match sigil {
            "" => "",
            "@" => "@",
            "%" => "%",
            _ => return None,
        };
        let (bare, depth, callers) = match Compiler::parse_caller_prefix(rest) {
            Some((bare, depth)) => (bare, depth, false),
            None => {
                let (bare, depth) = Compiler::parse_callers_prefix(rest)?;
                (bare, depth, true)
            }
        };
        (!bare.is_empty() && !bare.contains("::")).then_some(Self {
            sigil,
            bare,
            depth,
            callers,
        })
    }
}

impl Compiler {
    /// `STASH::<$x> = value` as an expression, when the stash and the key name
    /// a variable (see [`qualified_name`]). `true` when it was compiled.
    // Cost: O(s), s = scopes in the chain, plus compiling `value`.
    pub(super) fn compile_pseudo_stash_store(
        &mut self,
        stash: &str,
        index: &Expr,
        value: &Expr,
    ) -> bool {
        let Some(name) = qualified_name(stash, index) else {
            return false;
        };
        if let Expr::IndexBindValue(bound) = value {
            // `OUTER::<$nope> := v` is refused as `$OUTER::nope := v` is; a
            // bind to a variable that exists goes through the pad.
            let refused = self.outer_write_undeclared(&name);
            if refused {
                self.compile_expr(&Expr::AssignExpr {
                    name,
                    expr: bound.clone(),
                    is_bind: true,
                });
            }
            return refused;
        }
        if stash == "MY::" {
            return self.compile_own_pad_store(&name, value);
        }
        self.code.names_enclosing_scope = true;
        let name = match self.lexical_name_to_store(name) {
            Some(name) => name,
            // `LEXICAL::<$nope>` is the `Nil` no scope has a variable for.
            None if stash == "LEXICAL::" => "Nil".to_string(),
            None => return false,
        };
        self.compile_expr(&Expr::AssignExpr {
            name,
            expr: Box::new(value.clone()),
            is_bind: false,
        });
        true
    }

    /// `MY::<$x> = value` as an expression; `true` when it was compiled.
    // Cost: as `compile_own_pad_store`.
    pub(super) fn compile_own_pad_index_store(
        &mut self,
        stash: &str,
        index: &Expr,
        value: &Expr,
    ) -> bool {
        if stash != "MY::" {
            return false;
        }
        let Expr::IndexBindValue(bound) = value else {
            return self.compile_pseudo_stash_store(stash, index, value);
        };
        let Some(name) = qualified_name(stash, index) else {
            return false;
        };
        let declared = self
            .type_body_right_here()
            .or_else(|| self.local_scopes.last().map(std::rc::Rc::as_ref))
            .is_some_and(|scope| scope.contains_key(&name));
        let (sigil, bare) = split_sigil(&name);
        let missing = matches!(
            self.own_pad_write(&format!("{sigil}MY::{bare}")),
            Some(OwnPadWrite::Missing(_))
        );
        if missing {
            self.compile_expr(&Expr::AssignExpr {
                name: format!("{sigil}MY::{bare}"),
                expr: bound.clone(),
                is_bind: true,
            });
            return true;
        }
        if declared {
            self.compile_expr(&Expr::AssignExpr {
                name,
                expr: bound.clone(),
                is_bind: true,
            });
        }
        declared
    }

    /// `MY::<$x> = value`: a store to the innermost scope's own `$x`, or to
    /// the `Nil` its pad answers when only a scope around it has one. `false`
    /// for a variable that scope declares further down.
    // Cost: O(n), n = names the innermost scope declares, plus compiling `value`.
    fn compile_own_pad_store(&mut self, name: &str, value: &Expr) -> bool {
        if matches!(name, "_" | "/" | "!") {
            return false;
        }
        let declared = self
            .type_body_right_here()
            .or_else(|| self.local_scopes.last().map(std::rc::Rc::as_ref))
            .is_some_and(|scope| scope.contains_key(name));
        let ahead = self.key_shared_ahead(name, 0);
        if !declared && ahead.is_none() && self.innermost_pad_declares(name) {
            return false;
        }
        let name = match &ahead {
            Some(key) => key,
            None if declared => name,
            None => "Nil",
        };
        self.compile_expr(&Expr::AssignExpr {
            name: name.to_string(),
            expr: Box::new(value.clone()),
            is_bind: false,
        });
        true
    }

    /// `name` as [`qualified_name`] spells it, as a store can reach it: an
    /// enclosing scope's `$x` declared further down is `$OUTERS::x`. `None` for
    /// a lexical no scope known here declares, which keeps the run-time stash
    /// store.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn lexical_name_to_store(&self, name: String) -> Option<String> {
        let (sigil, bare) = split_sigil(&name);
        if name.contains("::") || bare.starts_with('*') {
            return Some(name);
        }
        if self
            .full_scope_chain()
            .iter()
            .any(|scope| scope.contains_key(&name))
        {
            return Some(name);
        }
        let declared_later = !self.local_scopes.iter().any(|scope| scope.declares(&name))
            && self
                .enclosing_scopes
                .iter()
                .any(|scope| scope.declares(&name));
        declared_later.then(|| format!("{sigil}OUTERS::{bare}"))
    }

    /// The variable that `operand` (`$LEXICAL::x`, `LEXICAL::<$x>`, `::<$x>`,
    /// `$MY::x`) names, when a scope known here declares it.
    // Cost: O(s * n), s = scopes in the chain, n = names each declares.
    pub(super) fn declared_lexical_variable(&mut self, operand: &Expr) -> Option<Expr> {
        let (own_pad, name) = match operand.peel_parens() {
            Expr::Index { target, index, .. } => {
                let Expr::PseudoStash(stash) = target.as_ref() else {
                    return None;
                };
                if !matches!(stash.as_str(), "LEXICAL::" | "::" | "MY::") {
                    return None;
                }
                (stash == "MY::", qualified_name(stash, index)?)
            }
            Expr::Var(name) => match name.strip_prefix("MY::") {
                Some(bare) if !bare.contains("::") => (true, bare.to_string()),
                _ => (false, plain_lexical_name(name)?),
            },
            Expr::ArrayVar(name) => (false, plain_lexical_name(&format!("@{name}"))?),
            Expr::HashVar(name) => (false, plain_lexical_name(&format!("%{name}"))?),
            _ => return None,
        };
        let (_, bare) = split_sigil(&name);
        if !bare.starts_with(|c: char| c.is_alphabetic()) {
            return None;
        }
        if own_pad {
            return self
                .type_body_right_here()
                .or_else(|| self.local_scopes.last().map(std::rc::Rc::as_ref))
                .is_some_and(|scope| scope.contains_key(&name))
                .then(|| variable_named(&name));
        }
        let name = self.lexical_name_to_store(name)?;
        self.code.names_enclosing_scope = true;
        Some(variable_named(&name))
    }

    /// `X::<$x> .= meth`: the store of `meth`'s result to the variable. `true`
    /// when it was compiled.
    // Cost: as `compile_pseudo_stash_store`.
    pub(super) fn compile_pseudo_stash_method_assign(&mut self, target: &Expr, rhs: &Expr) -> bool {
        if matches!(target, Expr::SymbolicDeref { .. }) {
            self.compile_expr(&super::symbolic_name_store::assign_to(target.clone(), rhs));
            return true;
        }
        let Expr::Index { target, index, .. } = target else {
            return false;
        };
        let Expr::PseudoStash(stash) = target.as_ref() else {
            return false;
        };
        self.compile_pseudo_stash_store(stash, index, rhs)
            || self.compile_caller_stash_store(stash, index, rhs)
            || self.compile_runtime_key_store(stash, index, rhs)
    }

    /// `$UNIT::x`'s name as the `OUTER::` chain (or the plain name) that
    /// reaches the unit's outermost scope from here.
    // Cost: O(d), d = scopes between here and the unit's.
    fn unit_name_as_outer(&self, name: &str) -> Option<String> {
        let (sigil, rest) = split_sigil(name);
        let bare = rest.strip_prefix("UNIT::")?;
        let depth = self.unit_scope_depth()?;
        Some(format!("{sigil}{}{bare}", "OUTER::".repeat(depth)))
    }

    /// How many scopes out the unit's outermost scope sits, when this
    /// compilation knows it.
    // Cost: O(1).
    pub(super) fn unit_scope_depth(&self) -> Option<usize> {
        let chain_len = self.enclosing_scopes.len() + self.local_scopes.len();
        chain_len.checked_sub(self.unit_root_index() + 1)
    }

    /// Store `value` to a pseudo-package name, leaving the stored variable's
    /// value on the stack. `true` when `name` was such a name and the store was
    /// compiled; an `OUTER::` name keeps its own path (`outer_ref`).
    // Cost: O(s), s = scopes in the chain, plus compiling `value`.
    pub(super) fn compile_scope_name_store(&mut self, name: &str, value: &Expr) -> bool {
        if let Some(outer) = self.unit_name_as_outer(name) {
            self.compile_expr(&Expr::AssignExpr {
                name: outer,
                expr: Box::new(value.clone()),
                is_bind: false,
            });
            return true;
        }
        // `$CALLER::OUTER::x = v` is `CALLER::OUTER::<$x> = v`.
        if let Some((stash, key)) = super::caller_stash_store::split_scope_variable(name) {
            let key = Expr::Literal(crate::ast::Literal::str(key));
            return self.compile_caller_stash_store(&stash, &key, value);
        }
        let Some(target) = CallerTarget::parse(name) else {
            return false;
        };
        if let Some(lexical) = self.block_caller_name(&target) {
            self.compile_expr(&Expr::AssignExpr {
                name: lexical,
                expr: Box::new(value.clone()),
                is_bind: false,
            });
            return true;
        }
        let CallerTarget {
            sigil,
            bare,
            depth,
            callers,
        } = target;
        if sigil.is_empty() {
            self.compile_expr(value);
            self.code.emit(OpCode::Dup);
            let name_idx = self.code.add_constant(Value::str(bare));
            self.code.emit(OpCode::SetCallerVar {
                name_idx,
                depth: depth as u32,
                callers,
            });
            return true;
        }
        // An Array or Hash is assigned by storing into it: the frame keeps its
        // container, whose element type checks the values.
        let container = match sigil {
            "@" => Expr::ArrayVar(name[1..].to_string()),
            _ => Expr::HashVar(name[1..].to_string()),
        };
        self.compile_expr(&container);
        self.compile_expr(value);
        let name_idx = self.code.add_constant(Value::str_from("STORE"));
        self.code.emit(OpCode::CallMethod {
            name_idx,
            arity: 1,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        });
        true
    }

    /// The lexical name a `CALLER::`/`CALLERS::` target has in an immediate
    /// block, whose caller is the scope around it. For `CALLER::` the read that
    /// refuses a variable that is not dynamic is emitted first.
    // Cost: O(s), s = scopes in the chain.
    fn block_caller_name(&mut self, target: &CallerTarget) -> Option<String> {
        if target.depth != 1 || !self.in_immediate_block() {
            return None;
        }
        let CallerTarget { sigil, bare, .. } = target;
        let key = format!("{sigil}{bare}");
        if !target.callers {
            self.emit_caller_outer_var_access(key, 1);
            self.code.emit(OpCode::Pop);
            return Some(format!("{sigil}OUTER::{bare}"));
        }
        if self.outers_declaring_depth(&key).is_none() {
            // Past the lexical scopes the block's callers are the routine's.
            return bare.starts_with('*').then_some(key);
        }
        Some(format!("{sigil}OUTERS::{bare}"))
    }

    /// The variable a `++`/`--` of `expr` steps, when `expr` names it through a
    /// pseudo-package: the subscript spelling as the variable, a unit's or a
    /// block's caller variable as the lexical it is. The caller variable of a
    /// routine is read once first, which refuses one that is not dynamic and
    /// marks this code as reading its caller's frame.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn scope_name_step_target(&mut self, expr: &Expr) -> Option<Expr> {
        let named = match scalar_subscript_as_variable(expr) {
            Some(Expr::Var(name)) => Some(Expr::Var(self.lexical_name_to_store(name)?)),
            _ => match expr {
                Expr::Var(name) => plain_lexical_name(name)
                    .and_then(|name| self.lexical_name_to_store(name))
                    .map(Expr::Var),
                _ => None,
            },
        };
        let variable = named.as_ref().unwrap_or(expr);
        let Expr::Var(name) = variable else {
            return None;
        };
        if let Some(outer) = self.unit_name_as_outer(name) {
            return Some(Expr::Var(outer));
        }
        let Some(target) = CallerTarget::parse(name) else {
            return named;
        };
        if let Some(lexical) = self.block_caller_name(&target) {
            return Some(Expr::Var(lexical));
        }
        self.compile_expr(variable);
        self.code.emit(OpCode::Pop);
        Some(variable.clone())
    }
}

/// `name`'s spelling as a method target: see [`caller_variable_as_subscript`].
/// `VAR` and the like keep the variable form.
// Cost: O(1) besides the rewrite.
pub(super) fn method_receiver(target: &Expr, method: Symbol) -> Option<Expr> {
    if method == crate::sym!("VAR") {
        return None;
    }
    caller_variable_as_subscript(target)
}
