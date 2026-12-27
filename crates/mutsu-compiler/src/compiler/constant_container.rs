//! A `constant` whose initializer names a variable (`constant C = my $x = 5`,
//! `constant @c = @x`, `constant $c = $ = 5`).
//!
//! A constant binds what its initializer answers. For a value that shows only
//! in that the constant refuses an assignment; for a variable it is an alias:
//! the constant follows the variable, and a write goes through to it. So such a
//! declaration compiles as the binding it is, `our \C := (my $x = 5)`.

use super::*;
use crate::ast::ConstantSigil;
use crate::ast::bind_decl::BindKind;
use crate::ast::var_marks::TermMark;
use crate::compiler::type_redeclaration::TypeDeclKind;

/// A constant that aliases a variable, as the statements it stands for.
pub(super) struct ConstantBind {
    /// The declaration of the variable, when the initializer is one.
    declares: Option<Stmt>,
    /// The binding of the constant's name to the variable.
    bind: Stmt,
}

/// `expr` without the parentheses around it.
// Cost: O(d), d = their depth.
fn inside_parentheses(mut expr: &Expr) -> &Expr {
    while let Expr::Grouped(inner) = expr {
        expr = inner;
    }
    expr
}

/// The variable a constant's initializer declares.
pub struct DeclaredSource {
    pub decl: Stmt,
    /// The variable's name, a new one when the program wrote none.
    pub name: String,
    /// Whether the program wrote no name.
    pub anonymous: bool,
}

impl Compiler {
    /// The binding `stmt` declares when it is a constant initialized with a
    /// variable of its own kind; `None` for every other statement.
    // Cost: O(1) for any other statement, else O(n), n = the initializer.
    pub(super) fn constant_as_variable_bind(stmt: &Stmt) -> Option<ConstantBind> {
        let Stmt::VarDecl {
            name,
            expr,
            constant: Some(sigil),
            type_constraint: None,
            where_constraint: None,
            custom_traits,
            ..
        } = stmt
        else {
            return None;
        };
        if !custom_traits.is_empty() {
            return None;
        }
        let same_kind = match (sigil, Self::variable_sigil(expr)?) {
            (ConstantSigil::Array, _) | (ConstantSigil::Hash, _)
                if Self::is_declared_source_slot(expr) =>
            {
                true
            }
            (ConstantSigil::Term | ConstantSigil::Scalar, held) => held == '$',
            (ConstantSigil::Array, held) => held == '@',
            (ConstantSigil::Hash, held) => held == '%',
            (ConstantSigil::Code, _) => false,
        };
        if !same_kind {
            return None;
        }
        // A variable the initializer declares is declared first, under a name
        // the binding can alias.
        let source = Self::declared_source(expr);
        let is_term = crate::term_names::is_term_constant_decl(name, Some(*sigil));
        let mut decl = stmt.clone();
        let Stmt::VarDecl {
            constant,
            bind,
            marks,
            has_initializer,
            expr,
            is_our,
            ..
        } = &mut decl
        else {
            return None;
        };
        *constant = None;
        // The package symbol is bound apart (`OpCode::BindPackageConstant`).
        *is_our = false;
        let declares = source.map(|source| {
            *expr = crate::ast::temporize::variable_expr(&source.name);
            source.decl
        });
        if is_term {
            marks.sigilless_decl = true;
            marks.bound = true;
            marks.term = TermMark::Bound;
        } else {
            *has_initializer = false;
            if *sigil == ConstantSigil::Scalar {
                *bind = Some(BindKind::Scalar);
            }
        }
        let bind = if is_term {
            Stmt::BindGroup(vec![decl])
        } else {
            crate::ast::bind_decl::expand(decl)
        };
        Some(ConstantBind { declares, bind })
    }

    /// The initializer of a constant whose own variable was made ahead of the
    /// program and left in the unit-level scalar `slot`.
    // Cost: O(1).
    pub fn slot_of_declared_source(slot: String) -> Expr {
        Expr::Grouped(Box::new(Expr::Var(slot)))
    }

    /// Whether `expr` is one [`Self::slot_of_declared_source`] built.
    // Cost: O(1).
    fn is_declared_source_slot(expr: &Expr) -> bool {
        matches!(expr, Expr::Grouped(slot)
            if matches!(&**slot, Expr::Var(name) if mutsu_syntax::anon_names::is_begin_value_slot(name)))
    }

    /// The sigilless constants `stmts` declares that alias a variable: a write
    /// to the name stores to it, as to `my \v`.
    // Cost: O(n), n = the statements.
    pub(super) fn aliasing_term_constants(stmts: &[Stmt]) -> impl Iterator<Item = &str> {
        crate::ast::scope_members(stmts).filter_map(|stmt| match stmt {
            Stmt::VarDecl { name, constant, .. }
                if crate::term_names::is_term_constant_decl(name, *constant)
                    && Self::constant_as_variable_bind(stmt).is_some() =>
            {
                Some(name.as_str())
            }
            _ => None,
        })
    }

    /// The declaration `expr` is when it declares a variable (`my $x = 5`,
    /// `my @ = 1, 2`), or stores to an anonymous `$` (`$ = 5`).
    // Cost: O(n), n = the declaration, which is copied.
    pub fn declared_source(expr: &Expr) -> Option<DeclaredSource> {
        let (mut decl, renamed) = match inside_parentheses(expr) {
            Expr::DoStmt(decl) => (decl.as_ref().clone(), false),
            Expr::AssignExpr {
                name,
                expr,
                is_bind: false,
            } if crate::str_scan::has_anon_marker(name) && !name.starts_with(['@', '%', '&']) => (
                Self::plain_var_decl(crate::rakuast::fresh_alias_source_name(), (**expr).clone()),
                true,
            ),
            _ => return None,
        };
        let Stmt::VarDecl {
            name,
            anonymous,
            constant: None,
            bind: None,
            marks,
            ..
        } = &mut decl
        else {
            return None;
        };
        if marks.term != TermMark::No || name.starts_with('&') {
            return None;
        }
        let anonymous = *anonymous || renamed;
        if anonymous && !renamed {
            let sigil = name.chars().next().filter(|c| matches!(c, '@' | '%'));
            let fresh = crate::rakuast::fresh_alias_source_name();
            *name = sigil.into_iter().chain(fresh.chars()).collect();
        }
        let name = name.clone();
        Some(DeclaredSource {
            decl,
            name,
            anonymous,
        })
    }

    /// Compile the binding `bind` that the constant `decl` is, leaving its
    /// value when `wants_value`. What holds for every constant holds here: one
    /// of a name per scope, and an initializer whose failure is one of the
    /// compilation.
    // Cost: O(n), n = the declaration.
    pub(super) fn compile_constant_bind(
        &mut self,
        decl: &Stmt,
        bind: &ConstantBind,
        wants_value: bool,
    ) {
        let Stmt::VarDecl {
            name,
            is_our,
            constant: Some(sigil),
            marks,
            ..
        } = decl
        else {
            return;
        };
        let first = self
            .constant_vars_current_scope
            .insert(format!("{}{name}", sigil.as_str()));
        if !first {
            self.emit_redeclaration(name.trim_start_matches(['@', '%']));
            return;
        }
        if *sigil == ConstantSigil::Term && !self.claim_type_name(name, TypeDeclKind::Constant) {
            return;
        }
        if let Some(declares) = &bind.declares {
            let start = self.code.emit(OpCode::CheckPhaserStart {
                end_ip: 0,
                is_begin: true,
                scope: 0,
                skip_on_restart: false,
            });
            self.compile_stmt(declares);
            self.code.emit(OpCode::CheckPhaserEnd);
            let after = self.code.ops.len() as u32;
            if let OpCode::CheckPhaserStart { end_ip, .. } = &mut self.code.ops[start] {
                *end_ip = after;
            }
        }
        if wants_value {
            self.compile_expr_do_stmt(&bind.bind);
        } else {
            self.compile_stmt(&bind.bind);
        }
        let storage = crate::term_names::decl_storage_name(name, Some(*sigil));
        if *is_our && let Some(slot) = self.local_map.get(storage.as_str()).copied() {
            let qualified = self.qualify_our_storage_name(name, &storage);
            let name_idx = self.code.add_constant(Value::str(qualified));
            self.code
                .emit(OpCode::BindPackageConstant { name_idx, slot });
        }
        if marks.in_package_too {
            self.publish_repeated_constant(name, Some(*sigil));
        }
    }

    /// The sigil of the variable `expr` answers: a plain lexical one, one it
    /// declares, or one it assigns to.
    // Cost: O(d), d = the parentheses around it.
    fn variable_sigil(expr: &Expr) -> Option<char> {
        fn sigil_of(name: &str) -> Option<char> {
            match name.chars().next()? {
                c @ ('@' | '%') => Some(c),
                c if c.is_alphabetic() || c == '_' => Some('$'),
                _ => None,
            }
        }
        match inside_parentheses(expr) {
            Expr::Var(name) if name != "_" => sigil_of(name),
            Expr::ArrayVar(name) => sigil_of(name).filter(|c| *c == '$').map(|_| '@'),
            Expr::HashVar(name) => sigil_of(name).filter(|c| *c == '$').map(|_| '%'),
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } => sigil_of(name),
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::VarDecl {
                    name,
                    constant: None,
                    bind: None,
                    marks,
                    ..
                } if marks.term == TermMark::No && !marks.sigilless_decl => sigil_of(name),
                _ => None,
            },
            _ => None,
        }
    }
}
