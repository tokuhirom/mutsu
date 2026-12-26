//! Stores through a pseudo-package under a key only the run time knows:
//! `MY::{$k} = v`, `OUTER::{$k}++` (#23434).
//!
//! The scope the pseudo-package names is known, and so is every variable it
//! declares. The store is therefore a choice between the literal stores
//! (`OUTER::<$a> = v`, `OUTER::<@b> = v`, ...), made by comparing the key: each
//! one checks types, shares cells and refuses what it would when written out.

use super::Compiler;
use crate::ast::{Expr, IndexSpelling, Literal};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;
use crate::value::Value;

/// The start of the name of a slot that holds a stash key.
pub(super) const KEY_SLOT: &str = crate::opcode::STASH_KEY_SLOT;

/// Whether `stash` starts at a caller frame.
// Cost: O(1).
pub(super) fn is_caller_stash(stash: &str) -> bool {
    stash.starts_with("CALLER::") || stash.starts_with("CALLERS::")
}

/// Whether `target{index} = v` may write any variable of a scope around the
/// code: the key is no literal, and the stash is not this scope's own.
// Cost: O(1).
pub(super) fn writes_any_variable(target: &Expr, index: &Expr) -> bool {
    let Expr::PseudoStash(stash) = target else {
        return false;
    };
    !matches!(index, Expr::Literal(_))
        && (matches!(stash.as_str(), "::" | "LEXICAL::" | "UNIT::")
            || ["OUTER::", "OUTERS::", "CALLER::", "CALLERS::"]
                .iter()
                .any(|scope| stash.starts_with(scope)))
}

/// `entry = value` for a subscript expression.
// Cost: O(n), n = size of `entry` and `value` (they are copied).
fn store_into(entry: &Expr, value: &Expr) -> Option<Expr> {
    let Expr::Index {
        target,
        index,
        is_positional,
        spelling,
    } = entry
    else {
        return None;
    };
    Some(Expr::IndexAssign {
        target: target.clone(),
        index: index.clone(),
        value: Box::new(value.clone()),
        is_positional: *is_positional,
        spelling: *spelling,
    })
}

/// Whether `expr` is a subscript chain below a pseudo-package whose keys can be
/// evaluated twice: `OUTER::<@a>[$i]`.
// Cost: O(d), d = subscripts of the chain.
fn is_repeatable_stash_chain(expr: &Expr) -> bool {
    let mut level = expr;
    while let Expr::Index { target, index, .. } = level {
        if !matches!(index.as_ref(), Expr::Literal(_) | Expr::Var(_)) {
            return false;
        }
        level = target;
    }
    matches!(level, Expr::PseudoStash(_))
}

/// The stash key of the variable a scope records as `name` (`x` is `$x`), when
/// a program can spell it.
// Cost: O(l), l = the length of the name.
pub(super) fn stash_key(name: &str) -> Option<String> {
    let bare = name.trim_start_matches(['@', '%']);
    let ident = bare.strip_prefix('*').unwrap_or(bare);
    let spelled = ident.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !ident.starts_with("__mutsu")
        && !ident.contains("::")
        && !matches!(ident, "self" | "_");
    spelled.then(|| {
        if bare.len() < name.len() {
            name.to_string()
        } else {
            format!("${name}")
        }
    })
}

impl Compiler {
    /// The keys of the variables `stash` reaches from here, sorted. `None` for
    /// a stash that names no lexical scope of this compilation.
    // Cost: O(n log n), n = names the scopes declare.
    pub(super) fn stash_variable_keys(&self, stash: &str) -> Option<Vec<String>> {
        let chain = self.full_scope_chain();
        let innermost = chain.len().checked_sub(1)?;
        let block_caller = self.in_immediate_block() && matches!(stash, "CALLER::" | "CALLERS::");
        let (from, to) = match stash {
            "MY::" => (innermost, innermost),
            "LEXICAL::" | "::" => (0, innermost),
            "OUTERS::" => (0, innermost.checked_sub(1)?),
            "UNIT::" => {
                let unit = innermost.checked_sub(self.unit_scope_depth()?)?;
                (unit, unit)
            }
            "CALLER::" if block_caller => (innermost.checked_sub(1)?, innermost.checked_sub(1)?),
            "CALLERS::" if block_caller => (0, innermost.checked_sub(1)?),
            _ => {
                let (rest, depth) = Self::parse_outer_prefix(stash)?;
                let scope = innermost.checked_sub(self.written_outer_depth("", depth))?;
                if !rest.is_empty() {
                    return None;
                }
                (scope, scope)
            }
        };
        let own = |index: usize| index == innermost;
        let mut keys: Vec<String> = chain
            .get(from..=to)?
            .iter()
            .enumerate()
            .flat_map(|(offset, scope)| {
                // This scope's own variables exist from their declaration on.
                let own = own(from + offset);
                scope
                    .all_declared_names()
                    .filter(move |name| !own || scope.contains_key(name.as_str()))
            })
            .filter_map(|name| stash_key(name))
            .collect();
        keys.sort_unstable();
        keys.dedup();
        Some(keys)
    }

    /// Keep the value of the key expression `index` in a slot of its own and
    /// answer the variable that reads it.
    // Cost: O(1), plus compiling `index`.
    pub(super) fn hold_stash_key(&mut self, index: &Expr) -> (u32, Expr) {
        let name = format!("{KEY_SLOT}{}", self.code.ops.len());
        self.note_held_key(&name, index);
        self.compile_expr(index);
        let slot = self.alloc_local(&name);
        self.code.emit(OpCode::SetLocal(slot));
        (slot, Expr::Var(name))
    }

    /// Compile `make(STASH::<key>)` for the key that `index` evaluates to, and
    /// `otherwise` when the stash has no such variable. `false` when `stash`
    /// names no scope known here.
    // Cost: O(n), n = variables the stash reaches, each compiling one `make`.
    fn compile_runtime_key_choice(
        &mut self,
        stash: &str,
        index: &Expr,
        make: impl Fn(Expr) -> Expr,
        otherwise: Expr,
    ) -> bool {
        let Some(keys) = self.stash_variable_keys(stash) else {
            return false;
        };
        self.compile_choice_of_keys(keys, index, make, |_| otherwise);
        true
    }

    /// Compile `make(key)` for the one of `keys` that `index` evaluates to,
    /// and `otherwise(variable that holds the key)` for any other.
    // Cost: O(n), n = `keys`, each compiling one `make`.
    pub(super) fn compile_choice_of_keys(
        &mut self,
        keys: Vec<String>,
        index: &Expr,
        make: impl Fn(Expr) -> Expr,
        otherwise: impl FnOnce(Expr) -> Expr,
    ) {
        self.code.names_enclosing_scope = true;
        let (slot, held) = self.hold_stash_key(index);
        let mut to_end = Vec::with_capacity(keys.len());
        for key in keys {
            self.code.emit(OpCode::GetLocal(slot));
            let key_idx = self.code.add_constant(Value::str(key.clone()));
            self.code.emit(OpCode::LoadConst(key_idx));
            self.code.emit(OpCode::StrEq);
            let to_next = self.code.emit(OpCode::JumpIfFalse(0));
            self.compile_expr(&make(Expr::Literal(Literal::str(key))));
            to_end.push(self.code.emit(OpCode::Jump(0)));
            self.code.patch_jump(to_next);
        }
        self.compile_expr(&otherwise(held));
        for jump in to_end {
            self.code.patch_jump(jump);
        }
    }

    /// `STASH::{index} = value` for a key that is no literal. `true` when it
    /// was compiled.
    // Cost: as `compile_runtime_key_choice`.
    pub(super) fn compile_runtime_key_store(
        &mut self,
        stash: &str,
        index: &Expr,
        value: &Expr,
    ) -> bool {
        // `DYNAMIC::<$*x> = v` is `$*x = v`; a plain name is looked for in the
        // callers' frames.
        let plain_dynamic = stash == "DYNAMIC::"
            && matches!(index, Expr::Literal(key) if key.as_str().is_some_and(|key| {
                key.starts_with(['$', '@', '%']) && key.as_bytes().get(1) != Some(&b'*')
            }));
        // Before 6.e no key of `DYNAMIC::` can be bound; from then on `$*x` is
        // bound where the dynamic chain finds it.
        if stash == "DYNAMIC::"
            && let Expr::IndexBindValue(bound) = value
            && (plain_dynamic
                || !matches!(index, Expr::Literal(_))
                || !super::compile_inputs::current_language_version_starts_with("6.e"))
        {
            self.compile_expr(index);
            self.compile_return_rw_arg(bound);
            let name_idx = self
                .code
                .add_constant(Value::str_from("__mutsu_dynamic_bind"));
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity: 2,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return true;
        }
        // `OUR::<@a> = v` stores to the stash entry, which is no `@a`.
        let our_aggregate = stash == "OUR::"
            && !matches!(value, Expr::IndexBindValue(_))
            && matches!(index, Expr::Literal(key) if key.as_str().is_some_and(|key| {
                key.starts_with(['@', '%']) && !key.contains("::")
            }));
        if matches!(index, Expr::Literal(_)) && !plain_dynamic && !our_aggregate {
            return false;
        }
        if !matches!(value, Expr::IndexBindValue(_))
            && self.compile_dynamic_key_choice(
                &Expr::PseudoStash(stash.to_string()),
                index,
                |entry| store_into(&entry, value).unwrap_or(entry),
            )
        {
            return true;
        }
        // The key names a variable of the package or a dynamic, which the run
        // time finds by name.
        if matches!(stash, "OUR::" | "DYNAMIC::") && !matches!(value, Expr::IndexBindValue(_)) {
            self.compile_expr(value);
            self.compile_expr(index);
            let scope_idx = self.code.add_constant(Value::str(stash.to_string()));
            self.code.emit(OpCode::SymbolicDerefStore(scope_idx));
            return true;
        }
        let store = |key: Expr| Expr::IndexAssign {
            target: Box::new(Expr::PseudoStash(stash.to_string())),
            index: Box::new(key),
            value: Box::new(value.clone()),
            is_positional: false,
            spelling: IndexSpelling::Angle,
        };
        // A key no variable has reads `Nil`, which holds no container.
        let otherwise = match value {
            Expr::IndexBindValue(_) => Expr::Call {
                name: Symbol::intern("__mutsu_no_such_lexical"),
                listop: false,
                args: vec![index.clone()],
            },
            _ => Expr::AssignExpr {
                name: "Nil".to_string(),
                expr: Box::new(value.clone()),
                is_bind: false,
            },
        };
        self.compile_runtime_key_choice(stash, index, store, otherwise)
    }

    /// `STASH::<$x> //= rhs` (and `||=`, `&&=`) as `STASH::<$x> // (STASH::<$x> =
    /// rhs)`. The general expansion opens a block for its temporaries, and
    /// `OUTER::` in there would count that block as a scope. `true` when it was
    /// compiled.
    // Cost: O(n), n = size of `target` and `rhs`; a key that is no literal, as
    // `compile_runtime_key_choice`.
    pub(super) fn compile_pseudo_stash_logical_assign(
        &mut self,
        target: &Expr,
        op: &str,
        rhs: &Expr,
    ) -> bool {
        let op = match op {
            "//=" => TokenKind::SlashSlash,
            "||=" => TokenKind::OrOr,
            "&&=" => TokenKind::AndAnd,
            _ => return false,
        };
        let logical = |entry: Expr| match store_into(&entry, rhs) {
            Some(store) => Expr::Binary {
                left: Box::new(entry),
                op: op.clone(),
                right: Box::new(store),
                form: crate::ast::BinaryForm::Infix,
            },
            // The `Nil` of a key no variable has.
            None => Expr::AssignExpr {
                name: "Nil".to_string(),
                expr: Box::new(rhs.clone()),
                is_bind: false,
            },
        };
        if self.compile_runtime_key_step(target, logical) {
            return true;
        }
        if !matches!(target, Expr::Index { .. }) || !is_repeatable_stash_chain(target) {
            return false;
        }
        self.compile_expr(&logical(target.clone()));
        true
    }

    /// `STASH::{index}++` and the like for a key that is no literal: `wrap`
    /// builds the step of its operand. `true` when it was compiled.
    // Cost: as `compile_runtime_key_choice`.
    pub(super) fn compile_runtime_key_step(
        &mut self,
        operand: &Expr,
        wrap: impl Fn(Expr) -> Expr,
    ) -> bool {
        // `($o.a = 3)++` steps the attribute it assigned to.
        if let Some(attribute) = self.assigned_accessor_source(operand) {
            self.compile_expr(&wrap(attribute));
            return true;
        }
        if let Expr::SymbolicDeref { sigil, expr } = operand {
            return self.compile_symbolic_name_store(sigil, expr, wrap);
        }
        let Expr::Index { target, index, .. } = operand else {
            return false;
        };
        let Expr::PseudoStash(stash) = target.as_ref() else {
            return false;
        };
        if matches!(index.as_ref(), Expr::Literal(_)) {
            return false;
        }
        let entry = |key: Expr| {
            wrap(Expr::Index {
                target: target.clone(),
                index: Box::new(key),
                is_positional: false,
                spelling: IndexSpelling::Angle,
            })
        };
        // The steps below read and store in turn: evaluate the key once.
        if is_caller_stash(stash) && !self.in_immediate_block() {
            if matches!(index.as_ref(), Expr::Var(name) if name.starts_with(KEY_SLOT)) {
                return false;
            }
            let (_, held) = self.hold_stash_key(index);
            self.compile_expr(&entry(held));
            return true;
        }
        let otherwise = wrap(Expr::Literal(Literal::NIL));
        self.compile_runtime_key_choice(stash, index, entry, otherwise)
    }
}
