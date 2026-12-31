//! Compile attribute defaults, constraints and custom trait arguments once.

use super::Compiler;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::opcode::AttrDeclChunks;

impl Compiler {
    /// Compile the attributes of a type with `f`, in the type's own package:
    /// a default reads the type's `our $x` before that of the package the type
    /// stands in, and its `$?PACKAGE` is the type (#25054). `None` for a type
    /// whose name is computed at run time.
    /// `params` are the role's parameters, lexicals of its body.
    // Cost: O(b + l + p) as `package_chunk_lexicals`, p = `params`, plus `f`.
    pub(super) fn compile_attributes_in<R>(
        &mut self,
        body: &[Stmt],
        params: &[crate::ast::ParamDef],
        package: Option<&str>,
        f: impl FnOnce(&Self) -> R,
    ) -> R {
        let attributes = std::sync::Arc::new(Self::native_attributes_of(body));
        let around_attributes = std::mem::replace(&mut self.native_attributes, attributes);
        let result = self.compile_attributes_in_package(body, params, package, f);
        self.native_attributes = around_attributes;
        result
    }

    // Cost: as `compile_attributes_in`.
    fn compile_attributes_in_package<R>(
        &mut self,
        body: &[Stmt],
        params: &[crate::ast::ParamDef],
        package: Option<&str>,
        f: impl FnOnce(&Self) -> R,
    ) -> R {
        let Some(package) = package.map(str::to_string) else {
            return f(self);
        };
        let mut lexicals = self.package_chunk_lexicals(body);
        lexicals
            .names
            .extend(params.iter().map(|param| param.name.clone()));
        let homes = self.homes_around_type_body(&lexicals);
        let around_homes = std::mem::replace(&mut self.package_homes, homes);
        let around_own = std::mem::replace(&mut self.package_own_lexicals, lexicals.own.into());
        let around_names = std::mem::replace(&mut self.package_body_lexicals, lexicals.names);
        let around_ours = std::mem::replace(&mut self.enclosing_package_ours, lexicals.ours);
        let around = std::mem::replace(&mut self.current_package, package.clone());
        let enclosing = self.enclosing_package.replace(package);
        let result = f(self);
        self.enclosing_package = enclosing;
        self.current_package = around;
        self.enclosing_package_ours = around_ours;
        self.package_body_lexicals = around_names;
        self.package_own_lexicals = around_own;
        self.package_homes = around_homes;
        result
    }

    pub(super) fn compile_attr_decl_chunks(&self, stmt: &Stmt) -> AttrDeclChunks {
        let Stmt::HasDecl {
            default,
            where_constraint,
            is_default,
            unknown_traits,
            is_built,
            handles,
            required_reason,
            ..
        } = stmt
        else {
            unreachable!("compile_attr_decl_chunks called on a non-HasDecl statement");
        };
        AttrDeclChunks {
            is_default: is_default
                .as_ref()
                .map(|e| self.compile_decl_trait_arg(&Self::positional_arm(e))),
            default: default.as_ref().map(|expr| {
                let method = returning_default(expr);
                let expr = &*Self::positional_arm(method.as_ref().unwrap_or(expr));
                let mut arg = if *is_built == Some(crate::ast::BuiltTrait::Bind) {
                    self.compile_bound_attribute_default(expr)
                } else {
                    self.compile_decl_trait_arg(expr)
                };
                if let crate::opcode::DeclTraitArg::Compiled(chunk) = &mut arg {
                    chunk.reads_attributes = super::attr_ref_scan::may_read_attributes(expr);
                }
                arg
            }),
            where_constraint: where_constraint
                .as_deref()
                .map(|e| self.compile_decl_trait_arg(e)),
            required_reason: required_reason
                .as_deref()
                .map(|e| self.compile_decl_trait_arg(e)),
            unknown_traits: Some(
                unknown_traits
                    .iter()
                    .map(|(kind, name, argument)| {
                        (
                            kind.clone(),
                            name.clone(),
                            argument.as_ref().map(|e| self.compile_decl_trait_arg(e)),
                        )
                    })
                    .collect(),
            ),
            handle_exprs: Some(
                handles
                    .iter()
                    .filter_map(|spec| match spec {
                        crate::ast::HandleSpec::Expr(expr) => {
                            Some(self.compile_decl_trait_arg(expr))
                        }
                        _ => None,
                    })
                    .collect(),
            ),
        }
    }

    /// A bound default returns the location it evaluates to, just as an
    /// `is raw` routine tail does; the constructor decides whether to bind it.
    // Cost: O(n), n = expression size.
    fn compile_bound_attribute_default(
        &self,
        expr: &crate::ast::Expr,
    ) -> crate::opcode::DeclTraitArg {
        if let crate::ast::Expr::Literal(value) = expr {
            return crate::opcode::DeclTraitArg::Literal(crate::value::Value::from(value.clone()));
        }
        let mut compiler = self.new_decl_chunk_compiler();
        compiler.rw_tail = true;
        crate::opcode::DeclTraitArg::Compiled(Self::compile_decl_chunk(
            compiler,
            &[Stmt::Expr(expr.clone())],
        ))
    }
}

/// The call of a routine around the default `expr` when it may `return`: the
/// default of an attribute is a method, which a `return` leaves with a value.
/// `None` for every other default, which runs as the plain expression.
// Cost: O(n), n = expression size.
fn returning_default(expr: &Expr) -> Option<Expr> {
    let mut scan = ReturnScan { found: false };
    scan.visit_expr(expr);
    scan.found.then(|| Expr::CallOn {
        target: Box::new(Expr::AnonSub {
            body: vec![Stmt::Expr(expr.clone())],
            is_rw: false,
            is_raw: false,
            is_block: false,
            doc: Default::default(),
        }),
        args: Vec::new(),
    })
}

struct ReturnScan {
    found: bool,
}

impl<'ast> Visit<'ast> for ReturnScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.found |= matches!(stmt, Stmt::Return(_));
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Call { name, .. } if matches!(name.as_str(), "return" | "return-rw" | "EVAL") => {
                self.found = true;
            }
            _ if !self.found => walk_expr(self, expr),
            _ => {}
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::opcode::DeclTraitArg;

    #[test]
    fn custom_attribute_arguments_are_compiled_for_classes_and_roles() {
        let (stmts, _) = crate::parser::parse_program(
            "class C { has $.x is index[1 + 2] }; role R { has $.y is index[3] }",
        )
        .unwrap();
        let (code, _) = Compiler::new().compile(&stmts);
        let classes = code
            .class_decl_plans
            .iter()
            .flat_map(|plan| &plan.attr_decls);
        let roles = code
            .role_decl_plans
            .iter()
            .flat_map(|plan| &plan.attr_decls);
        let mut arguments = 0;
        for (_, attribute) in classes.chain(roles) {
            for (_, _, argument) in &attribute.unknown_traits {
                let Some(argument) = argument else { continue };
                assert!(
                    matches!(argument, DeclTraitArg::Compiled(_)),
                    "bracketed trait argument must execute bytecode, got {argument:?}"
                );
                arguments += 1;
            }
        }
        assert!(
            arguments >= 2,
            "both declaration families must carry compiled arguments"
        );
    }
}
