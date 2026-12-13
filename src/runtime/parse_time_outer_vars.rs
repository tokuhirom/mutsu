//! The mint side of `crate::outer_frame_vars` (ADR-19959 §7.2, mechanism A).
//!
//! A block or routine a slang action builds from the unit's code at parse
//! time (`.meta-object`) names variables an enclosing scope of the
//! production declares. Its body starts by binding each such scalar to the
//! container the declaration's latest run published
//! (`__mutsu_outer_var(file, from)`), so every call reads and writes the
//! variable of the outer scope's latest frame, as rakudo's un-cloned code
//! object does.

use super::*;
use crate::ast::{Expr, Stmt};

impl Interpreter {
    /// The variables `node` uses without declaring them that an enclosing
    /// scope of the running in-process slang production declares, each with
    /// its declaration (`(sigiled name, file, from)`), skipping those
    /// `visible` says the code already sees. Each is asked for
    /// (`outer_frame_vars::request`), so the unit's compile publishes it.
    // TODO: an `@`/`%` variable keeps the static copy `as_closure_statement`
    // declares: binding the aggregate itself needs its own prologue form.
    // Cost: O(n + u), n = nodes of `node`, u = the names it uses.
    pub(crate) fn parse_position_outer_vars(
        node: &crate::rakuast::RakuAstNode,
        visible: &dyn Fn(&str) -> bool,
    ) -> Vec<(String, Symbol, u32)> {
        // Nothing to ask for outside an in-process production.
        if !crate::runtime::slang_host_inline::in_process_hook_running() {
            return Vec::new();
        }
        let mut used = Vec::new();
        let mut declared = std::collections::HashSet::new();
        crate::rakuast::collect_lexicals(node, &mut used, &mut declared);
        used.into_iter()
            .filter(|name| name.starts_with('$') && !declared.contains(name) && !visible(name))
            .filter_map(|name| {
                let (file, from) = Self::parse_position_outer_var(&name)?;
                crate::outer_frame_vars::request(file, from, &name);
                Some((name, file, from))
            })
            .collect()
    }

    /// The statements that bind each of `vars` (from
    /// [`Self::parse_position_outer_vars`]) to its declaration's current
    /// container: `my $x := __mutsu_outer_var(file, from)`.
    // Cost: O(v), v = `vars`.
    pub(crate) fn outer_var_prologue(vars: &[(String, Symbol, u32)]) -> Vec<Stmt> {
        vars.iter()
            .map(|(name, file, from)| Stmt::VarDecl {
                name: name.trim_start_matches('$').to_string(),
                anonymous: false,
                expr: Expr::Call {
                    name: Symbol::intern("__mutsu_outer_var"),
                    args: vec![
                        Expr::Literal(crate::ast::Literal::from(Value::str(file.resolve().to_string()))),
                        Expr::Literal(crate::ast::Literal::from(Value::int(i64::from(*from)))),
                    ],
                    listop: false,
                },
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: Some(crate::ast::bind_decl::BindKind::Scalar),
                marks: Default::default(),
                where_constraint: None,
            })
            .collect()
    }

    /// Put `prologue` ahead of the body of the closure `stmts` evaluate to:
    /// the last statement's block or routine (`item({ ... })`, a bare
    /// closure, an anonymous routine).
    // Cost: O(s + p), s = top-level statements, p = prologue statements.
    pub(super) fn inject_closure_prologue(stmts: &mut [Stmt], prologue: &[Stmt]) {
        // The closure itself, or the one `item(...)` wraps: one level, not
        // a walk of the tree.
        fn body_of(expr: &mut Expr) -> Option<&mut Vec<Stmt>> {
            let closure = if matches!(expr, Expr::Call { args, .. } if args.len() == 1) {
                let Expr::Call { args, .. } = expr else {
                    return None;
                };
                &mut args[0]
            } else {
                expr
            };
            match closure {
                Expr::AnonSub { body, .. }
                | Expr::AnonSubParams { body, .. }
                | Expr::Lambda { body, .. }
                | Expr::Block(body) => Some(body),
                _ => None,
            }
        }
        for stmt in stmts.iter_mut().rev() {
            if let Stmt::Expr(expr) = stmt
                && let Some(body) = body_of(expr)
            {
                body.splice(0..0, prologue.iter().cloned());
                return;
            }
        }
    }

    /// `__mutsu_outer_var(file, from)`: the container the declaration at
    /// `from` in `file` stands for on this thread (`outer_frame_vars::current`),
    /// handed over as the container itself, for a `:=` to bind.
    // Cost: O(n) expected, n = length of `file` (interned).
    pub(crate) fn builtin_outer_var(args: &[Value]) -> Value {
        let file = Symbol::intern(&args.first().map(Value::to_string_value).unwrap_or_default());
        let from = args.get(1).and_then(Value::as_int).unwrap_or(0) as u32;
        crate::outer_frame_vars::current(file, from, || {
            Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                Value::package(crate::symbol::wk::any()),
            )))
        })
    }
}
