//! Compiling a `subset ... where PRED` declaration (and the anonymous subset
//! a `my $x where PRED` declaration desugars to).

use super::type_redeclaration::TypeDeclKind;
use super::*;
use crate::ast_visit::{Visit, walk_expr};

/// Whether an expression names a type (a bare `Foo`), which resolves through
/// the declaring scope's lexical imports and aliases.
struct TypeNameScan(bool);

impl<'ast> Visit<'ast> for TypeNameScan {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if matches!(expr, Expr::BareWord(_)) {
            self.0 = true;
        }
        walk_expr(self, expr);
    }
}

impl Compiler {
    /// Compile the `Stmt::SubsetDecl` `stmt`. `keep` leaves its type object on
    /// the stack: a declaration is an expression whose value is the type.
    // Cost: O(n), n = size of the declaration.
    pub(super) fn compile_subset_decl(&mut self, stmt: &Stmt, keep: bool) {
        let Stmt::SubsetDecl {
            name,
            is_my,
            decl_id,
            ..
        } = stmt
        else {
            return;
        };
        if !self.claim_type_name(&name.resolve(), TypeDeclKind::Subset(*decl_id)) {
            return;
        }
        if *is_my && *decl_id != 0 {
            // A `my subset` binds its spelling in the declaring block's
            // env like a `my $x`, so a body run in its consumer's frame
            // (an inlined `.map` callback) takes the binding back on exit
            // (#18217), as for a `my enum`.
            self.code.my_declared_sym.insert(*name);
            self.note_block_lexical_subset(*name);
            self.shadow_constant_with_enum_or_subset(&name.resolve());
            self.record_block_lexical_type_decl(*name);
            self.record_scope_type_decl(stmt);
        } else {
            self.shadow_constant_with_lexical_type(&name.resolve());
        }
        // The last statement of a chunk comes here with `keep`, past the
        // statement compiler, which does this for the other declarations.
        if keep {
            let kept = self.push_scalar_beside_type(stmt);
            self.emit_register_subset(stmt.clone(), true, false);
            self.pop_scalar_beside_type(kept, true);
        } else {
            self.emit_register_subset(stmt.clone(), false, false);
        }
    }

    /// Emit the registration of `stmt` (a `Stmt::SubsetDecl`).
    ///
    /// A `where` block that refers to outer lexicals is a closure over its
    /// declaring scope in Raku: `my $n = 0; subset C where { $n++; True }`
    /// counts every check in `$n`. So such a predicate is built here, as a
    /// closure value capturing those lexicals, and handed to the registration;
    /// the type check calls it (#10868). A predicate with no free lexical
    /// (`where * > 0`, `where { $_ %% 2 }`) depends on nothing but its
    /// argument and keeps the inline check that binds the topic and runs the
    /// body without a call.
    ///
    /// `keep` leaves the subset's type object on the stack. In a `shell` the
    /// subset is registered ahead of the code around it.
    pub(super) fn emit_register_subset(&mut self, stmt: Stmt, keep: bool, shell: bool) {
        let (with_closure, with_refinement) = match &stmt {
            Stmt::SubsetDecl {
                predicate: Some(pred),
                ..
            } => {
                let is_closure = Self::is_closure_predicate(pred);
                // A bare type name in the predicate (`where $_ ~~ Resolution`,
                // `where Class|Interface`) may be an import of the declaring
                // scope, which the checker -- running in the caller's scope --
                // cannot see; close over the declaration scope for it as well.
                // A value predicate is closed over as the `$_ ~~ PRED` lambda
                // built below, which smartmatches exactly as the checker would.
                let mut names = TypeNameScan(false);
                names.visit_expr(pred);
                // A value predicate reads outer lexicals just the same
                // (`where .starts-with($header)`), and the checker runs in the
                // caller's scope, which may be another compunit's.
                let with_closure = names.0 || !self.decl_time_expr_free_var_syms(pred).is_empty();
                // `.^refinement` needs the predicate as a callable. A code
                // literal is that already; anything else (`where /a/`) is
                // wrapped as a block that smartmatches the value, as rakudo
                // does. The registry keeps the value past this frame: it
                // escapes, so the lexicals it writes get shared cells.
                let callable = if is_closure {
                    pred.clone()
                } else {
                    Expr::Lambda {
                        param: "_".to_string(),
                        body: vec![Stmt::Expr(Expr::Binary {
                            left: Box::new(Expr::Var("_".to_string())),
                            op: crate::token_kind::TokenKind::SmartMatch,
                            right: Box::new(pred.clone()),
                            form: Default::default(),
                        })],
                        is_whatever_code: false,
                        param_sigilless: false,
                    }
                };
                self.with_escape(true, |c| c.compile_expr(&callable));
                (with_closure, true)
            }
            _ => (false, false),
        };
        let traits = match &stmt {
            Stmt::SubsetDecl {
                custom_traits,
                decl_id,
                ..
            } if !custom_traits.is_empty() => {
                let site = super::package_traits::TraitSite {
                    decl_id: *decl_id,
                    shell,
                };
                Some((custom_traits.clone(), Some(site)))
            }
            _ => None,
        };
        let idx = self.code.add_stmt(stmt);
        self.code.emit(OpCode::RegisterSubset {
            idx,
            with_closure,
            with_refinement,
            keep_target: keep || traits.is_some(),
        });
        // `subset S is foo of T`: hand the registered subset's type object to
        // a user `trait_mod:<is>` (a `$subset.HOW does Role` it performs
        // persists on the subset's metaobject).
        if let Some((traits, site)) = traits {
            self.emit_package_traits(None, &traits, site);
            if !keep {
                self.code.emit(OpCode::Pop);
            }
        }
    }

    /// A predicate written as a code literal, which evaluates to the callable
    /// the type check invokes (as opposed to a value it smartmatches against).
    fn is_closure_predicate(pred: &Expr) -> bool {
        matches!(
            pred,
            Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                | Expr::WhateverCurry(..)
        )
    }
}
