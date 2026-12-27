use crate::ast::{Expr, LitView, Literal};
use crate::ast_visit::{Visit, walk_expr};
use crate::token_kind::TokenKind;
use std::collections::HashMap;

/// Record an enum's value names, so later parsing knows each is a *complete*
/// nullary term rather than a possible listop head (see
/// [`is_user_declared_enum_value`](crate::parser::stmt::simple::is_user_declared_enum_value)).
///
/// The `__DYNAMIC__` placeholder the computed-body forms emit is not a value
/// name, and a value spelled like a parser keyword is left alone for the same
/// reason declaration helpers do.
///
/// A value spelled literally also records its name text, the `Str` an
/// extended name's `:sym(A)` reads (#20670): a `Str` value names itself, an
/// `Int` (or implicit) value names its key.
// Cost: O(v), v = the variants.
pub(super) fn register_enum_values(variants: &[(String, Option<Expr>)]) {
    for (name, value) in variants {
        if name == "__DYNAMIC__" || name.is_empty() {
            continue;
        }
        super::super::super::simple::register_user_enum_value(name);
        let text = match value.as_ref().map(literal_value) {
            None => Some(name.clone()),
            Some(Some(value)) => match value.view() {
                LitView::Str(s) => Some(s.to_string()),
                LitView::Int(_) | LitView::BigInt(_) => Some(name.clone()),
                _ => None,
            },
            Some(None) => None,
        };
        if let Some(text) = text {
            super::super::super::simple::register_enum_value_text(name, text);
        }
    }
}

/// Collect literal names supplied by top-level `slip` entries in a dynamic
/// parenthesized enum body. The runtime still evaluates the complete body, but
/// the parser needs these names before the following statements are parsed so
/// they are treated as complete enum-value terms.
pub(super) fn collect_dynamic_enum_value_names(body: &Expr, out: &mut Vec<String>) {
    let Expr::ArrayLiteral(items) = body.peel_parens() else {
        return;
    };
    for item in items {
        let Expr::Call { name, args, .. } = item.peel_parens() else {
            continue;
        };
        if name.resolve() != "slip" {
            continue;
        }
        for arg in args {
            let mut collector = LiteralNameCollector {
                names: out,
                depth: 0,
            };
            collector.visit_expr(arg);
        }
    }
}

// Parsing and analysis must not execute an enum's body. Enumerate only
// constant ranges and string cross products whose names are certain, with
// fixed limits for input-controlled expression depth and output size.
const STATIC_ENUM_NAME_LIMIT: usize = 4096;
const STATIC_ENUM_BYTE_LIMIT: usize = 1_000_000;
const STATIC_ENUM_DEPTH_LIMIT: usize = 16;

fn literal_value(expr: &Expr) -> Option<&Literal> {
    match expr.peel_parens() {
        Expr::Literal(value) | Expr::LiteralSrc(value, _) => Some(value),
        _ => None,
    }
}

fn range_names(left: &Expr, right: &Expr) -> Option<Vec<String>> {
    let start = literal_value(left)?;
    let end = literal_value(right)?;
    if let (LitView::Int(start), LitView::Int(end)) = (start.view(), end.view()) {
        let count = usize::try_from(end.checked_sub(start)?.checked_add(1)?.max(0)).ok()?;
        if count > STATIC_ENUM_NAME_LIMIT {
            return None;
        }
        let names: Vec<String> = (start..=end).map(|n| n.to_string()).collect();
        return (names.iter().map(String::len).sum::<usize>() <= STATIC_ENUM_BYTE_LIMIT)
            .then_some(names);
    }
    let (LitView::Str(start), LitView::Str(end)) = (start.view(), end.view()) else {
        return None;
    };
    if start.len() != 1 || end.len() != 1 {
        return None;
    }
    let (Some(&start), Some(&end)) = (start.as_bytes().first(), end.as_bytes().first()) else {
        return None;
    };
    if start.is_ascii_alphabetic()
        && end.is_ascii_alphabetic()
        && start.is_ascii_uppercase() == end.is_ascii_uppercase()
    {
        return Some((start..=end).map(|c| (c as char).to_string()).collect());
    }
    None
}

fn cross_names(left: Vec<String>, right: Vec<String>, reverse: bool) -> Option<Vec<String>> {
    let count = left.len().checked_mul(right.len())?;
    if count > STATIC_ENUM_NAME_LIMIT {
        return None;
    }
    let mut names = Vec::with_capacity(count);
    let mut bytes = 0usize;
    for l in &left {
        for r in &right {
            bytes = bytes.checked_add(l.len().checked_add(r.len())?)?;
            if bytes > STATIC_ENUM_BYTE_LIMIT {
                return None;
            }
            names.push(if reverse {
                format!("{r}{l}")
            } else {
                format!("{l}{r}")
            });
        }
    }
    Some(names)
}

struct StaticNameVisitor {
    values: HashMap<usize, Vec<String>>,
    depth: usize,
}

impl StaticNameVisitor {
    fn take(&mut self, expr: &Expr) -> Option<Vec<String>> {
        self.values.remove(&(expr as *const Expr as usize))
    }
}

impl<'ast> Visit<'ast> for StaticNameVisitor {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        let supported = matches!(
            expr,
            Expr::Literal(_)
                | Expr::LiteralSrc(_, _)
                | Expr::Grouped(_)
                | Expr::Spelled(_)
                | Expr::Binary {
                    op: TokenKind::DotDot,
                    ..
                }
                | Expr::MetaOp { .. }
                | Expr::ArrayLiteral(_)
                | Expr::ArrayVar(_)
                | Expr::BareWord(_)
        );
        if !supported || self.depth >= STATIC_ENUM_DEPTH_LIMIT {
            return;
        }
        self.depth += 1;
        walk_expr(self, expr);
        self.depth -= 1;
        let names = match expr {
            Expr::Literal(value) | Expr::LiteralSrc(value, _) => {
                let name = match value.view() {
                    crate::ast::LitView::Int(n) => n.to_string(),
                    crate::ast::LitView::Str(s) => s.to_string(),
                    _ => return,
                };
                (name.len() <= STATIC_ENUM_BYTE_LIMIT).then_some(vec![name])
            }
            Expr::Grouped(inner) => self.take(inner),
            Expr::Spelled(spelled) => self.take(&spelled.expr),
            Expr::Binary {
                left,
                op: TokenKind::DotDot,
                right,
                ..
            } => {
                self.take(left);
                self.take(right);
                range_names(left, right)
            }
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } if meta == "X" && (op == "~" || op == "R~") => self
                .take(left)
                .zip(self.take(right))
                .and_then(|(left, right)| cross_names(left, right, op == "R~")),
            // `<a b> Z=> ...` and `<a b> X=> ...` name the keys on the left;
            // a shorter right side of `Z=>` leaves some of them out, which only
            // makes the list of names too long.
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } if (meta == "Z" || meta == "X") && op == "=>" => {
                self.take(right);
                self.take(left)
            }
            // A word list: every element must be static.
            Expr::ArrayLiteral(items) => {
                let mut names = Vec::new();
                let mut all = true;
                for item in items {
                    match self.take(item) {
                        Some(item_names) if all => names.extend(item_names),
                        _ => all = false,
                    }
                }
                (all && names.len() <= STATIC_ENUM_NAME_LIMIT).then_some(names)
            }
            // A constant bound to a static word list (#22121).
            Expr::ArrayVar(name) => {
                super::super::super::simple::lookup_static_list_constant(&format!("@{name}"))
            }
            Expr::BareWord(name) => super::super::super::simple::lookup_static_list_constant(name),
            _ => None,
        };
        if let Some(names) = names {
            self.values.insert(expr as *const Expr as usize, names);
        }
    }
}

pub(super) fn static_enum_strings(expr: &Expr) -> Option<Vec<String>> {
    let mut visitor = StaticNameVisitor {
        values: HashMap::new(),
        depth: 0,
    };
    visitor.visit_expr(expr);
    visitor.take(expr)
}

struct LiteralNameCollector<'a> {
    names: &'a mut Vec<String>,
    depth: usize,
}

impl<'ast> Visit<'ast> for LiteralNameCollector<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Literal(value) | Expr::LiteralSrc(value, _) => {
                if let Some(name) = value.as_str()
                    && !self.names.iter().any(|existing| existing == name)
                {
                    self.names.push(name.to_string());
                }
            }
            Expr::Grouped(_)
            | Expr::Spelled(_)
            | Expr::ArrayLiteral(_)
            | Expr::BracketArray(_, _)
                if self.depth < STATIC_ENUM_DEPTH_LIMIT =>
            {
                self.depth += 1;
                walk_expr(self, expr);
                self.depth -= 1;
            }
            _ => {}
        }
    }
}
