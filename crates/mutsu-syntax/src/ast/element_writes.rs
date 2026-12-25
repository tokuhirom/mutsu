//! Which plain positional parameters have a body that writes their elements.
//!
//! A `@p` or `$p` parameter bound to a slice of an array (`f(@a[1..*])`) sees
//! a `List` of the array's own element containers, so `@p[0]++`, or an
//! assignment to `@p` as a whole, reaches `@a`. mutsu hands a slice over as
//! bare values, because giving each element of the array a container costs an
//! allocation per element, and does it only for a parameter marked here
//! ([`ParamDef::elems_exposed`]). The scan looks for the writes it knows; a
//! parameter that is only passed on to another routine is not marked.

use super::{AssignOp, Expr, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Collects the variables, `@p` with its sigil and `$p` without, that have a
/// written element.
#[derive(Default)]
struct ElementWrites {
    names: Vec<String>,
}

impl ElementWrites {
    /// Note the variable a written location starts from: `@p` for `@p[0]`,
    /// `@p[0]<k>` and `@p`, `p` for `$p[0]`. A bare `$p` is no element.
    // Cost: O(n), n = nodes of the location.
    fn note(&mut self, target: &Expr) {
        let mut pending = vec![(target, false)];
        while let Some((expr, subscripted)) = pending.pop() {
            match expr.peel_parens() {
                Expr::ArrayVar(name) => self.names.push(format!("@{name}")),
                Expr::Var(name) if subscripted => self.names.push(name.clone()),
                Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } => {
                    pending.push((target, true));
                }
                Expr::ArrayLiteral(items) => {
                    pending.extend(items.iter().map(|item| (item, subscripted)));
                }
                _ => {}
            }
        }
    }
}

/// Whether one of `args` is a block that writes its topic.
// Cost: O(n), n = AST nodes of the arguments.
fn passes_topic_writer(args: &[Expr]) -> bool {
    args.iter().any(|arg| {
        matches!(arg, Expr::AnonSub { body, .. }
            if super::scalar_writes::writes_scalar(body, "_"))
    })
}

impl<'ast> Visit<'ast> for ElementWrites {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::IndexAssign { target, .. } | Expr::MultiDimIndexAssign { target, .. } => {
                // The target is what the subscript applies to.
                match target.peel_parens() {
                    Expr::Var(name) => self.names.push(name.clone()),
                    target => self.note(target),
                }
            }
            Expr::CompoundAssign { target, .. }
            | Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
                ..
            } => self.note(target),
            Expr::LvalueCall { args, .. } => {
                if let Some(target) = args.first() {
                    self.note(target);
                }
            }
            // `@p[0] ~~ s/a/b/` and `@p[0] ~~ tr/a/b/`.
            Expr::Binary {
                left,
                op: TokenKind::SmartMatch,
                right,
                ..
            } if matches!(
                right.peel_parens(),
                Expr::Subst { .. } | Expr::Transliterate { .. }
            ) =>
            {
                self.note(left);
            }
            Expr::HyperOp { op, left, .. } if op.ends_with('=') => self.note(left),
            Expr::HyperMethodCall { target, name, .. }
                if name.with_str(|n| n.ends_with("<++>") || n.ends_with("<-->")) =>
            {
                self.note(target);
            }
            // `@p[0].VAR` asks for the container itself.
            Expr::MethodCall { target, name, .. } if name.as_str() == "VAR" => self.note(target),
            Expr::MethodCall { target, args, .. } if passes_topic_writer(args) => {
                self.note(target);
            }
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            // Another name for the element.
            Stmt::VarDecl { expr, bind, .. } if bind.is_some() => self.note(expr),
            Stmt::Assign {
                expr,
                op: AssignOp::Bind,
                ..
            } => self.note(expr),
            Stmt::For {
                iterable,
                param,
                params,
                body,
                ..
            } => {
                let mut loop_vars = param.iter().chain(params).peekable();
                let writes = if loop_vars.peek().is_none() {
                    super::scalar_writes::writes_scalar(body, "_")
                } else {
                    loop_vars.any(|name| super::scalar_writes::writes_scalar(body, name))
                };
                if writes {
                    self.note(iterable);
                }
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::AssignTarget | NameKind::TempTarget) && name.starts_with('@') {
            self.names.push(name.to_string());
        }
    }
}

/// Whether `pd` is a plain positional `@p` or `$p`, which binds a slice as the
/// caller passes it. `is copy` owns its elements, and `is rw`, `is raw` and
/// `\p` get the containers for being raw.
// Cost: O(1).
fn binds_argument_elements(pd: &ParamDef) -> bool {
    !pd.is_variadic()
        && !pd.named
        && !pd.is_invocant
        && !pd.sigilless
        && pd.traits.is_empty()
        && pd.sub_signature.is_none()
        && !pd.name.is_empty()
        && !pd.name.starts_with(['%', '&'])
}

/// Set [`ParamDef::elems_exposed`] on each plain positional parameter of
/// `params` whose elements `body` writes.
///
/// The body must be in the compiler's form: the parser's own form of an
/// assignment (`ParsedExpr::Assign`) is marked once `rakuast::finalize` has
/// lowered it.
// Cost: O(b * d + p), b = size of the body, d = nesting depth of its loops, p =
// parameter count; O(p) without such a parameter.
pub(crate) fn mark_written_elements(params: &mut [ParamDef], body: &[Stmt]) {
    if !params.iter().any(binds_argument_elements) {
        return;
    }
    let mut writes = ElementWrites::default();
    for stmt in body {
        writes.visit_stmt(stmt);
    }
    if writes.names.is_empty() {
        return;
    }
    for pd in params.iter_mut().filter(|pd| binds_argument_elements(pd)) {
        pd.elems_exposed = writes.names.contains(&pd.name);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Whether `body` marks the parameter `@p` of `sub f(@p, $q)`, and `$q`.
    fn marks(body: &str) -> (bool, bool) {
        let source = format!("sub f(@p, $q) {{ {body} }}");
        let (stmts, _) = crate::parser::parse_program(&source).expect("parses");
        stmts
            .iter()
            .find_map(|stmt| match stmt {
                Stmt::SubDecl { param_defs, .. } => Some((
                    param_defs[0].takes_element_containers(),
                    param_defs[1].takes_element_containers(),
                )),
                _ => None,
            })
            .expect("a sub")
    }

    #[test]
    fn a_written_element_marks_its_parameter() {
        for body in [
            "@p[0] = 9",
            "@p[0][1] = 9",
            "@p[0]++",
            "--@p[0]",
            "@p[0] += 1",
            "@p[0] .= abs",
            "@p[0] ~~ s/a/b/",
            "@p[0; 1] = 2",
            "@p[0].VAR",
            "@p = @p.sort",
            "@p .= sort",
            "@p>>++",
            "$_++ for @p",
            "for @p -> $x is rw { $x++ }",
            "@p.map({ $_++ })",
            "my $x := @p[0]; $x = 1",
            "if 1 { { @p[0] = 9 } }",
            "(@p[0], $q) = 1, 2",
        ] {
            assert_eq!(marks(body), (true, false), "{body}");
        }
        for body in ["$q[0] = 9", "$q.[0]++", "$q[0] += 1"] {
            assert_eq!(marks(body), (false, true), "{body}");
        }
    }

    #[test]
    fn a_read_marks_nothing() {
        for body in [
            "@p[0]",
            "@p.sort",
            "my @x = @p; @x[0] = 1",
            "my $y = @p[0]; $y++",
            "for @p { say $_ }",
            "$q++",
            "@p.map({ $_ + 1 })",
            "g(@p)",
        ] {
            assert_eq!(marks(body), (false, false), "{body}");
        }
    }
}
