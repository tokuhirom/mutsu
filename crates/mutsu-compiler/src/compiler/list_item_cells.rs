//! A list a program writes the items of: the source of a `for` loop
//! (`.++ for @a.rotate(1)`, `.++ for @a.map({ $_ })`) or the target of a
//! subscript used as an lvalue (`@a.skip(1)[0] = 9`).
//!
//! In rakudo every method that hands an element out hands out its container,
//! so such a write reaches the array. Most of mutsu's rows for these methods take
//! the elements' values, which is all a reader needs. For a write the
//! list is rewritten to run the same methods over the element containers:
//!
//! * the array at the bottom of the chain is read as `@a.values`, whose items
//!   are the containers, and the methods in between keep the items they get;
//! * a `.map` block whose value is a container (`$_`, `.value`, an element)
//!   answers a one-item list literal of it, slipped: a list literal holds the
//!   container of a variable (#23107), where a block's value is decontainerized.
//!
//! The walks below follow one path (a method chain, a block's value position)
//! and rebuild it, which `ast_visit`'s every-child recursion cannot express.

use crate::ast::{Expr, ParamDef, Stmt};
use crate::ast_visit::{Visit, walk_expr};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The runtime routine answering the element containers of an Array, as a lazy
/// `.values` does, and any other value itself: `.sort` on a native array has to
/// answer a native array.
const CELLS: &str = "__mutsu_array_cells";
/// [`CELLS`], as a List.
const CELL_LIST: &str = "__mutsu_array_cell_list";

/// The hyper method a subscript operator `op` becomes when its results are
/// written: `@a»[0]»++` steps the elements the subscripts name.
// Cost: O(1).
fn subscript_cells(op: &str) -> Option<&'static str> {
    match op {
        "postcircumfix:<[ ]>" => Some("__mutsu_cells:postcircumfix:<[ ]>"),
        "postcircumfix:<{ }>" => Some("__mutsu_cells:postcircumfix:<{ }>"),
        _ => None,
    }
}

/// `iterable` rewritten to hand out containers, or `None` when it already does
/// or is no chain this module knows.
// Cost: O(n), n = AST nodes of `iterable`.
pub(super) fn containers_source(iterable: &Expr) -> Option<Expr> {
    link_source(iterable, false)
}

/// [`containers_source`]; `inner` when another method of the chain takes the
/// list.
// Cost: O(n), n = AST nodes of `iterable`.
fn link_source(iterable: &Expr, inner: bool) -> Option<Expr> {
    match iterable {
        Expr::Grouped(list) => Some(Expr::Grouped(Box::new(link_source(list, inner)?))),
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
            sugar,
        } => {
            let method = name.as_str();
            let args_fit = match method {
                "map" => matches!(args.as_slice(), [block] if is_block(block)),
                // `.sort(&by)` hands out copies.
                "sort" => args.is_empty(),
                _ => true,
            };
            if !args_fit || !(takes_values(method) || keeps_containers(method)) {
                return None;
            }
            check_root(target)?;
            // An Array's `.List` holds the values, and its `.list`, `.eager`
            // and `.cache` are the Array itself, not a list of its elements.
            if matches!(method, "List" | "list" | "eager" | "cache") && is_array_itself(target) {
                return None;
            }
            let new_target = if is_array_itself(target) {
                // The other rows already read the containers of a variable.
                // These do so only for a caller that asks for them, which the
                // next method of a chain does not.
                (takes_values(method) || matches!(method, "reverse" | "sort")).then(|| {
                    // A Seq is not rotated in place of its Array: a List is.
                    let helper = if method == "rotate" { CELL_LIST } else { CELLS };
                    call_helper(helper, array_behind(target).clone())
                })
            } else {
                link_source(target, true)
            };
            // A `.map` block that computes its value hands out no container,
            // whatever it was given.
            let new_args = match (method, args.as_slice()) {
                ("map", [block]) => Some(vec![container_block(block)?]),
                _ => None,
            };
            if new_target.is_none() && new_args.is_none() {
                return None;
            }
            let call = Expr::MethodCall {
                target: new_target.map_or_else(|| target.clone(), Box::new),
                name: *name,
                args: new_args.unwrap_or_else(|| args.clone()),
                modifier: None,
                quoted: false,
                sugar: *sugar,
            };
            // The next method of the chain takes the values of a rotated List,
            // and the containers of the `.values` of one.
            Some(if inner && method == "rotate" {
                call_helper(CELL_LIST, call)
            } else {
                call
            })
        }
        Expr::HyperMethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
        } => Some(Expr::HyperMethodCall {
            target: target.clone(),
            name: Symbol::intern(subscript_cells(name.as_str())?),
            args: args.clone(),
            modifier: None,
            quoted: false,
        }),
        // One of the Lists `.rotor` and `.batch` cut: `@a.rotor(2)[0][1] = 9`.
        Expr::Index {
            target,
            index,
            is_positional: true,
            spelling,
        } if cuts_lists(target) => Some(Expr::Index {
            target: Box::new(containers_source(target)?),
            index: index.clone(),
            is_positional: true,
            spelling: *spelling,
        }),
        // A user's routine of the same name is an `Expr::UserRoutineCall`.
        Expr::Call { name, args, listop } => {
            let args = match (name.as_str(), args.as_slice()) {
                ("reverse" | "sort" | "unique" | "squish", [list]) => vec![containers_arg(list)?],
                ("map", [block, list]) if is_block(block) => {
                    check_root(list)?;
                    let new_list = containers_arg(list);
                    vec![
                        container_block(block)?,
                        new_list.unwrap_or_else(|| list.clone()),
                    ]
                }
                _ => return None,
            };
            Some(Expr::Call {
                name: *name,
                args,
                listop: *listop,
            })
        }
        // `for (do for @a { $_ }) { ... }`: the inner loop's values.
        Expr::DoStmt(stmt) => {
            let Stmt::For {
                iterable: inner,
                param_def,
                params_def,
                body,
                rw_block,
                ..
            } = stmt.as_ref()
            else {
                return None;
            };
            check_root(inner)?;
            let defs: Vec<&ParamDef> = param_def.iter().chain(params_def.iter()).collect();
            let body = container_body(body, &defs, *rw_block)?;
            let mut stmt = stmt.clone();
            if let Stmt::For {
                iterable: inner,
                body: old,
                ..
            } = stmt.as_mut()
            {
                *old = body;
                if let Some(cells) = containers_source(inner) {
                    *inner = cells;
                }
            }
            Some(Expr::DoStmt(stmt))
        }
        _ => None,
    }
}

/// The list `value` stored in the variable `name`, handing out containers:
/// `$r = @a.map({ $_ })` keeps the elements' containers where an `@` or `%`
/// variable copies the values. A binding keeps them whatever the sigil.
// Cost: O(n), n = AST nodes of `value`.
pub(super) fn stored_containers(name: &str, bind: bool, value: &Expr) -> Option<Expr> {
    if !bind && name.starts_with(['@', '%', '&']) {
        return None;
    }
    containers_source(value)
}

/// The subscript `element` with its target rewritten by [`containers_source`].
// Cost: O(n), n = AST nodes of `element`.
pub(super) fn element_of_containers(element: &Expr) -> Option<Expr> {
    let Expr::Index {
        target,
        index,
        is_positional: true,
        spelling,
    } = element
    else {
        return None;
    };
    Some(Expr::Index {
        target: Box::new(containers_source(target)?),
        index: index.clone(),
        is_positional: true,
        spelling: *spelling,
    })
}

/// `Some` when every call of the chain `expr` keeps the items it gets, and its
/// bottom holds containers: an Array, a hash, whose Pairs carry them, or a list
/// literal, which holds those of its variables.
// Cost: O(d), d = length of the chain.
fn check_root(expr: &Expr) -> Option<()> {
    match expr {
        Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::ArrayLiteral(_) => Some(()),
        Expr::Grouped(inner) => check_root(inner),
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
            ..
        } if (keeps_containers(name.as_str()) || takes_values(name.as_str()))
            && (name.as_str() != "sort" || args.is_empty()) =>
        {
            check_root(target)
        }
        _ => None,
    }
}

/// The methods whose row over an Array takes the elements' values.
// Cost: O(1).
fn takes_values(method: &str) -> bool {
    matches!(
        method,
        "map"
            | "unique"
            | "squish"
            | "rotate"
            | "skip"
            | "Slip"
            | "lazy"
            | "toggle"
            | "rotor"
            | "batch"
    )
}

/// Whether the items of the chain `expr` are Lists `.rotor` or `.batch` cut from
/// the items of an array.
// Cost: O(d), d = length of the chain.
pub(super) fn cuts_lists(expr: &Expr) -> bool {
    let mut link = expr.peel_parens();
    while let Expr::MethodCall { target, name, .. } = link {
        match name.as_str() {
            "rotor" | "batch" => return true,
            method if keeps_containers(method) || takes_values(method) => {
                link = target.peel_parens();
            }
            _ => return false,
        }
    }
    false
}

/// Whether `body` steps or assigns an element of the variable `name`, given
/// without its sigil (`$p[0]++`, `@p[1] = 9`).
// Cost: O(n), n = AST nodes of the body.
pub(super) fn writes_element_of(body: &[Stmt], name: &str) -> bool {
    struct Writes<'a> {
        name: &'a str,
        found: bool,
    }
    impl Writes<'_> {
        fn is_element(&self, expr: &Expr) -> bool {
            matches!(expr.peel_parens(), Expr::Index { .. }) && self.is_named(expr)
        }
        fn is_named(&self, expr: &Expr) -> bool {
            matches!(expr.index_root(), Expr::Var(n) | Expr::ArrayVar(n) if n == self.name)
        }
    }
    impl<'ast> Visit<'ast> for Writes<'_> {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.found |= match expr {
                Expr::IndexAssign { target, .. } => self.is_named(target),
                Expr::CompoundAssign { target, .. } => self.is_element(target),
                Expr::Unary { op, expr: e, .. } | Expr::PostfixOp { op, expr: e } => {
                    matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) && self.is_element(e)
                }
                _ => false,
            };
            if !self.found {
                walk_expr(self, expr);
            }
        }
    }
    let mut writes = Writes { name, found: false };
    for stmt in body {
        writes.visit_stmt(stmt);
    }
    writes.found
}

/// Whether `expr` is an array variable, also through the methods that answer
/// their invocant (`@a.list`).
// Cost: O(n), n = methods of the chain.
fn is_array_itself(expr: &Expr) -> bool {
    matches!(array_behind(expr), Expr::ArrayVar(_))
}

/// `expr` without the methods that answer an Array itself: `@a` of `@a.list`.
// Cost: O(n), n = methods of the chain.
fn array_behind(expr: &Expr) -> &Expr {
    let mut expr = expr.peel_parens();
    while let Expr::MethodCall { target, name, .. } = expr
        && matches!(name.as_str(), "list" | "eager" | "cache")
    {
        expr = target.peel_parens();
    }
    expr
}

/// The methods whose row hands on the containers of the items it gets.
// Cost: O(1).
fn keeps_containers(method: &str) -> bool {
    matches!(
        method,
        "values"
            | "list"
            | "List"
            | "Seq"
            | "grep"
            | "head"
            | "tail"
            | "reverse"
            | "sort"
            | "eager"
            | "cache"
            | "pairs"
    )
}

/// `name(list)`, for the runtime routine `name`.
// Cost: O(1).
fn call_helper(name: &str, list: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern(name),
        args: vec![list],
        listop: false,
    }
}

/// The list argument of `reverse(@a)`, reading containers.
// Cost: O(n), n = AST nodes of `list`.
fn containers_arg(list: &Expr) -> Option<Expr> {
    match list {
        _ if is_array_itself(list) => Some(call_helper(CELLS, array_behind(list).clone())),
        _ => containers_source(list),
    }
}

fn is_block(expr: &Expr) -> bool {
    matches!(
        expr,
        // `*[0]`: the element of the item it is given.
        Expr::WhateverCurry(..)
            | Expr::AnonSub { is_block: true, .. }
            | Expr::AnonSubParams {
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::PointyBlock,
                ..
            }
    )
}

/// The `.map` block `block` with its value handed out as a container, or `None`
/// when its value is not one.
// Cost: O(n), n = AST nodes of the block.
fn container_block(block: &Expr) -> Option<Expr> {
    let mut block = match block {
        Expr::WhateverCurry(body, _) if matches!(body.as_ref(), Expr::Index { .. }) => {
            crate::whatever_curry::build_closure(body)
        }
        _ => block.clone(),
    };
    match &mut block {
        Expr::Lambda { body, .. } => *body = container_body(body, &[], true)?,
        Expr::AnonSub { body, is_rw, .. } => *body = container_body(body, &[], *is_rw)?,
        Expr::AnonSubParams {
            body,
            param_defs,
            is_rw,
            ..
        } => {
            let defs: Vec<&ParamDef> = param_defs.iter().collect();
            *body = container_body(body, &defs, *is_rw)?;
        }
        _ => return None,
    }
    Some(block)
}

/// `body` with the value of its last statement handed out as a container.
// Cost: O(n), n = AST nodes of `body`.
fn container_body(body: &[Stmt], params: &[&ParamDef], rw_block: bool) -> Option<Vec<Stmt>> {
    let (last, front) = body.split_last()?;
    let last = match last {
        Stmt::Expr(value) => Stmt::Expr(container_value(value, params, rw_block)?),
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => {
            let new_then = container_body(then_branch, params, rw_block);
            let new_else = container_body(else_branch, params, rw_block);
            if new_then.is_none() && new_else.is_none() {
                return None;
            }
            let mut last = last.clone();
            if let Stmt::If {
                then_branch,
                else_branch,
                ..
            } = &mut last
            {
                if let Some(new) = new_then {
                    *then_branch = new;
                }
                if let Some(new) = new_else {
                    *else_branch = new;
                }
            }
            last
        }
        _ => return None,
    };
    Some(front.iter().cloned().chain(std::iter::once(last)).collect())
}

/// `value` as `|(value,)` when it denotes a container the block did not make:
/// the topic, a writable parameter, an element, a Pair's value.
// Cost: O(n), n = AST nodes of `value`.
fn container_value(value: &Expr, params: &[&ParamDef], rw_block: bool) -> Option<Expr> {
    match value {
        Expr::Var(name) => {
            let holds_container = match params.iter().find(|def| def.name == *name) {
                Some(def) => rw_block || def.traits.iter().any(|t| t == "rw" || t == "raw"),
                None => name == "_",
            };
            if !holds_container {
                return None;
            }
        }
        Expr::Index { index, .. } if is_plain_index(index) => {}
        Expr::MethodCall {
            name,
            args,
            modifier: None,
            quoted: false,
            ..
        } if args.is_empty() && name.as_str() == "value" => {}
        Expr::Grouped(inner) => return container_value(inner, params, rw_block),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => {
            let new_then = container_value(then_expr, params, rw_block);
            let new_else = container_value(else_expr, params, rw_block);
            if new_then.is_none() && new_else.is_none() {
                return None;
            }
            return Some(Expr::Ternary {
                cond: cond.clone(),
                then_expr: new_then.map_or_else(|| then_expr.clone(), Box::new),
                else_expr: new_else.map_or_else(|| else_expr.clone(), Box::new),
            });
        }
        _ => return None,
    }
    Some(Expr::Unary {
        op: TokenKind::Pipe,
        expr: Box::new(Expr::Grouped(Box::new(Expr::ArrayLiteral(vec![
            value.clone(),
        ])))),
        word: false,
    })
}

/// Whether the subscript `index` names elements without running code: a literal,
/// a variable, or a list of these.
// Cost: O(n), n = items of the list.
fn is_plain_index(index: &Expr) -> bool {
    let names_one = |item: &Expr| matches!(item, Expr::Literal(_) | Expr::Var(_));
    names_one(index) || matches!(index, Expr::ArrayLiteral(items) if items.iter().all(names_one))
}
