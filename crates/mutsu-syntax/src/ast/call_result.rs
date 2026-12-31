//! The temporary that holds what a call returned while `call() OP= v` reads it
//! and stores back into it (#23584).
//!
//! `l() += 3` runs `l` once: the container it returns is bound to a temporary
//! (`my $t := l()`), the operator reads the temporary, and the result is stored
//! through it. An assignment to such a temporary is compiled to
//! `OpCode::AssignThroughLocal`, not to an ordinary variable store.

use super::{DoBlockOrigin, Expr, Stmt};

/// The name prefix of the temporaries, which no source variable can have.
const PREFIX: &str = "__mutsu_call_result_";

/// Whether `name` is a temporary bound to a call's result.
// Cost: O(1).
pub fn is_call_result_name(name: &str) -> bool {
    name.starts_with(PREFIX)
}

/// The name prefix of the temporaries that hold the root of an element that
/// `++`/`--` steps (`$o.a[1]++`), when the root is no plain variable.
const STEP_ROOT_PREFIX: &str = "__mutsu_incdec_root_";

/// The temporary for the root of a stepped element. `n` tells the temporaries
/// of a chunk apart.
// Cost: O(1).
pub fn step_root_name(n: usize) -> String {
    format!("{STEP_ROOT_PREFIX}{n}")
}

/// Whether `name` is a temporary that holds what an expression returned while
/// something under it is changed.
// Cost: O(1).
pub fn is_result_temporary(name: &str) -> bool {
    is_call_result_name(name) || name.starts_with(STEP_ROOT_PREFIX)
}

/// The start of a name [`step_name`] makes.
const STEP_PREFIX: &str = "__mutsu_call_result_step_";

/// The temporary that holds the value `operator` (`postfix:<++>`) stepped to,
/// while a method stores it. `n` tells the temporaries of a chunk apart.
// Cost: O(l), l = the operator's length.
pub fn step_name(operator: &str, n: usize) -> String {
    format!("{STEP_PREFIX}{n}_{operator}")
}

/// The operator of a name [`step_name`] made.
// Cost: O(l), l = the name's length.
pub fn step_operator(name: &str) -> Option<&str> {
    let (_, operator) = name.strip_prefix(STEP_PREFIX)?.split_once('_')?;
    Some(operator)
}

/// Whether `expr` binds an element (`@a[0] := $x`): its value is the container
/// that was bound.
// Cost: O(1).
pub fn binds_element(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::IndexAssign { value, .. } | Expr::MultiDimIndexAssign { value, .. }
            if matches!(value.as_ref(), Expr::IndexBindValue(_))
    )
}

/// Whether `stmt` declares a name without a sigil (`my \y = $x`). The name is
/// no assignment target, so `(my \y = $x) += 4` stores through the container
/// that the declaration answers.
// Cost: O(1).
// ast-walkers: allow -- it looks at the one declaration a group starts with
fn declares_term(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::VarDecl { marks, .. } => marks.term != super::var_marks::TermMark::No,
        crate::ast::sequence!(parts) => {
            matches!(parts.first(), Some(decl @ Stmt::VarDecl { .. }) if declares_term(decl))
        }
        _ => false,
    }
}

/// Whether `expr` is a call that may return a container: a routine, a callable
/// or a method, or a block run in place (`do { $x }`, `try { $x }`), whose last
/// statement answers one, as a statement in parentheses does (`($x if $c)`), or
/// the bind of an element. A `__mutsu_*` call is a lowering and an `nqp::` op is no
/// routine; each has its own rule.
// Cost: O(1).
pub fn is_container_call(expr: &Expr) -> bool {
    match expr {
        Expr::Call { name, .. } => {
            // `nqp::atposref_i(@a, $i)` answers a reference to the element.
            !name.with_str(|n| {
                n.starts_with("__mutsu_")
                    || (n.starts_with("nqp::") && !n.starts_with("nqp::atposref_"))
            })
        }
        Expr::CallOn { .. }
        | Expr::MethodCall { .. }
        | Expr::DynamicMethodCall { .. }
        | Expr::Try { .. }
        | Expr::DoBlock {
            origin: DoBlockOrigin::SourceBlock,
            ..
        } => true,
        Expr::DoStmt(stmt) => {
            matches!(
                stmt.as_ref(),
                Stmt::Expr(_) | Stmt::If { .. } | Stmt::Given { .. }
            ) || declares_term(stmt)
        }
        expr => binds_element(expr),
    }
}

/// `my $tmp := call`, and the variable that names the temporary. The number is
/// minted by the compile session, because the compiler calls this too: a name
/// from a process-wide counter would differ between a cached and a fresh
/// compile of one module.
// Cost: O(1) (`call` is moved).
pub fn bind_call_result(call: Expr) -> (Stmt, Expr) {
    bind_to_name(format!("{PREFIX}{}", crate::compile_session::mint()), call)
}

/// `my $tmp := $_`, or a sigilless variable: the temporary is an alias of the
/// variable like one the program declares, which a `__mutsu_` name is not. The
/// space keeps the name out of the program's reach.
// Cost: O(1) (`variable` is moved).
pub fn bind_variable(variable: Expr) -> (Stmt, Expr) {
    bind_to_name(
        format!("alias {}", crate::compile_session::mint()),
        variable,
    )
}

/// `my $tmp := choice`, and the variable that names the temporary, for the
/// root of a subscript chain that is a conditional, a block or a statement.
/// The name is one that is read only through its own slot, which keeps the
/// token of an element that does not exist yet.
// Cost: O(1) (`choice` is moved).
pub fn bind_chosen_root(choice: Expr) -> (Stmt, Expr) {
    bind_to_name(
        format!("__mutsu_idx_chosen_{}", crate::compile_session::mint()),
        choice,
    )
}

/// Bind the temporary `result` to `call` again.
// Cost: O(n), n = length of the temporary's name (`call` is moved).
pub fn rebind_call_result(result: &Expr, call: Expr) -> Option<Stmt> {
    match result {
        Expr::Var(name) if is_call_result_name(name) => Some(bind_to_name(name.clone(), call).0),
        _ => None,
    }
}

/// `my $name := call`, and the variable.
// Cost: O(1) (`call` is moved).
fn bind_to_name(name: String, call: Expr) -> (Stmt, Expr) {
    let decl = Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name: name.clone(),
        expr: call,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: Some(super::bind_decl::BindKind::Scalar),
        where_constraint: None,
    };
    (super::var_marks::with_bound_mark(decl), Expr::Var(name))
}

/// The sigil of a contextualizer, `@$r` or `%($r)`.
// Cost: O(1).
pub fn contextualized_sigil(expr: &Expr) -> Option<&'static str> {
    match expr {
        Expr::MethodCall {
            name,
            args,
            sugar: true,
            ..
        } if args.is_empty() && *name == crate::sym!("list") => Some("@"),
        Expr::MethodCall {
            name,
            args,
            sugar: true,
            ..
        } if args.is_empty() && *name == crate::sym!("hash") => Some("%"),
        Expr::Contextualizer { kind, .. } => match kind {
            super::ContextKind::List => Some("@"),
            super::ContextKind::Hash => Some("%"),
            _ => None,
        },
        _ => None,
    }
}

/// `my $tmp := entry` for an expression that names a container which is no
/// call's: the temporary has the sigil of the variable `entry` reads.
// Cost: O(1) (`entry` is moved).
pub fn bind_container(entry: Expr) -> (Stmt, Expr) {
    let sigil = match entry.peel_parens() {
        Expr::ArrayVar(_) => "@",
        Expr::HashVar(_) => "%",
        Expr::Index { target, index, .. } if matches!(target.as_ref(), Expr::PseudoStash(_)) => {
            match index.as_ref() {
                Expr::Literal(key) => match key.as_str() {
                    Some(key) if key.starts_with('@') => "@",
                    Some(key) if key.starts_with('%') => "%",
                    _ => "",
                },
                _ => "",
            }
        }
        Expr::SymbolicDeref { sigil, .. } if sigil == "@" => "@",
        Expr::SymbolicDeref { sigil, .. } if sigil == "%" => "%",
        entry => contextualized_sigil(entry).unwrap_or_default(),
    };
    let (mut decl, held) = bind_call_result(entry);
    let (Stmt::VarDecl { name, bind, .. }, Expr::Var(held_name)) = (&mut decl, &held) else {
        return (decl, held);
    };
    let held = match sigil {
        "@" => Expr::ArrayVar(held_name.clone()),
        "%" => Expr::HashVar(held_name.clone()),
        _ => return (decl, held),
    };
    *name = format!("{sigil}{held_name}");
    *bind = None;
    (decl, held)
}

/// The statements that run `call` and bind its result, and the variable that
/// names the result. A method's invocant is bound first unless reading it twice
/// is the same: the compiler reads it again when the method returned no
/// container ([`crate::ast::call_result`]'s store falls back to assigning
/// through the method).
// Cost: O(1) (`call` is moved).
pub fn bind_call(mut call: Expr) -> (Vec<Stmt>, Expr) {
    let mut body = Vec::with_capacity(3);
    body.extend(bind_invocant(&mut call));
    let (decl, result) = bind_call_result(call);
    body.push(decl);
    (body, result)
}

/// Bind the invocant of the method call `call` to a temporary, which takes its
/// place, unless reading it twice is the same.
// Cost: O(1) (the invocant is moved).
pub fn bind_invocant(call: &mut Expr) -> Option<Stmt> {
    if let Expr::MethodCall { target, .. } | Expr::DynamicMethodCall { target, .. } = call
        && !matches!(
            target.as_ref(),
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::BareWord(_)
        )
    {
        let invocant = std::mem::replace(target.as_mut(), Expr::Literal(crate::ast::Literal::NIL));
        let (decl, name) = bind_call_result(invocant);
        **target = name;
        return Some(decl);
    }
    None
}

/// For an element of what a call returns (`l()[0]`, `$o.h<a><b>`): the binding
/// of the call's result to a temporary, and the same element below that
/// temporary, so the call runs once for the read and the store. Any other
/// expression comes back unchanged.
// Cost: O(d), d = subscript depth.
pub fn hoist_call_root(mut element: Expr) -> Result<(Stmt, Expr), Expr> {
    fn root(mut expr: &mut Expr) -> &mut Expr {
        while matches!(expr, Expr::Index { .. } | Expr::MultiDimIndex { .. }) {
            let (Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. }) = expr else {
                unreachable!("just matched");
            };
            expr = target;
        }
        expr
    }
    if !matches!(element, Expr::Index { .. } | Expr::MultiDimIndex { .. }) {
        return Err(element);
    }
    let call = root(&mut element);
    if !is_container_call(call) {
        return Err(element);
    }
    let call = std::mem::replace(call, Expr::Literal(super::Literal::NIL));
    let (decl, result) = bind_call_result(call);
    *root(&mut element) = result;
    Ok((decl, element))
}

/// For the expansion of `call() OP= v`, the temporary its leading
/// declarations bind last: the container that expression yields.
// Cost: O(1).
pub fn bound_temporary(expr: &Expr) -> Option<Expr> {
    let Expr::DoBlock {
        body,
        origin: DoBlockOrigin::Desugar,
        ..
    } = expr
    else {
        return None;
    };
    let result = body.iter().map_while(|stmt| match stmt {
        Stmt::VarDecl { name, .. } if is_call_result_name(name) => Some(name),
        _ => None,
    });
    result.last().map(|name| Expr::Var(name.clone()))
}
