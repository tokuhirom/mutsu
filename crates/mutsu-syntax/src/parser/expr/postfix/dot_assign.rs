use super::call_method::{QuotedMethodName, parse_called_quoted_method_name};
use crate::ast::Expr;
use crate::parser::expr::listop_arg_expr_list_infix;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PResult, parse_char};
use crate::parser::primary::{colonpair_expr, parse_call_arg_list, primary};
use crate::symbol::Symbol;

pub fn atomic_var_name(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Var(name) => Some(name.clone()),
        _ => None,
    }
}

/// `@arr[i]` / `%h{k}` as the target of an atomic update (`@a[0]⚛++`,
/// `++⚛@a[0]`): such an update parses to the atomic routine call
/// (`atomic-fetch-inc(@a[0])`), which the compiler lowers onto the element's
/// atomic cell (#11812).
pub fn is_atomic_elem_target(expr: &Expr) -> bool {
    matches!(expr, Expr::Index { target, .. }
        if target.container_var_key().is_some_and(|k| k.starts_with(['@', '%'])))
}

/// The atomic update `routine(expr)` for an element target, else `None`.
pub fn atomic_elem_update(routine: &str, expr: &Expr) -> Option<Expr> {
    is_atomic_elem_target(expr).then(|| Expr::Call {
        name: Symbol::intern(routine),
        args: vec![expr.clone()],
        listop: false,
    })
}

/// An integer-atomic operator applied to a variable or an array/hash element:
/// the call of Rakudo's own routine for it (`postfix:<⚛++>($x)`,
/// `prefix:<--⚛>(@a[0])`), else `None`.
///
/// The operator keeps its real routine name, so a refused target is reported
/// under the spelling the program used, and the AST stays an ordinary call that
/// round-trips through RakuAST (an internal `__mutsu_*` marker would not,
/// #11834). The compiler lowers it onto the one atomic implementation.
pub fn atomic_operator_call(operator: &str, expr: &Expr) -> Option<Expr> {
    (atomic_var_name(expr).is_some() || is_atomic_elem_target(expr)).then(|| Expr::Call {
        name: Symbol::intern(operator),
        args: vec![expr.clone()],
        listop: false,
    })
}

/// Parse `.=` mutating method call after the `=` has been identified.
/// `input` starts after the `=` character. `expr` is the target expression.
/// Kept as a separate function to avoid bloating the postfix loop's stack frame.
#[inline(never)]
/// Consume colonpair adverbs trailing a `.= method(...)` argument list and
/// append them to `args`: `%h<k> .= subst('a', 'b'):g` passes `:g` to
/// `.subst`, exactly as the postfix loop binds `$s.subst('a', 'b'):g`.
pub fn parse_trailing_call_adverbs<'a>(mut rest: &'a str, args: &mut Vec<Expr>) -> PResult<'a, ()> {
    loop {
        let (r_adv, _) = ws(rest)?;
        if r_adv.starts_with(':')
            && !r_adv.starts_with("::")
            && !r_adv.starts_with(":(")
            && let Ok((r_next, adverb)) = crate::parser::primary::colonpair_expr(r_adv)
        {
            args.push(adverb);
            rest = r_next;
            continue;
        }
        return Ok((rest, ()));
    }
}

pub fn parse_dot_assign<'a>(input: &'a str, expr: Expr) -> PResult<'a, Expr> {
    let (r, _) = ws(input)?;
    // Parse quoted method name
    if let Some((r_after, qname)) = parse_called_quoted_method_name(r)? {
        let (r_after, _) = ws(r_after)?;
        let (r_final, args) = if r_after.starts_with('(') {
            let (r2, _) = parse_char(r_after, '(')?;
            let (r2, _) = ws(r2)?;
            let (r2, a) = parse_call_arg_list(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, _) = parse_char(r2, ')')?;
            (r2, a)
        } else {
            (r_after, vec![])
        };
        let result = match qname {
            QuotedMethodName::Static(mname) => {
                let mname_sym = Symbol::intern(&mname);
                written_dotty(expr, |target| Expr::MethodCall {
                    target: Box::new(target),
                    name: mname_sym,
                    args: args.clone(),
                    modifier: None,
                    quoted: true,
                    sugar: false,
                })
            }
            QuotedMethodName::Dynamic(name_expr) => {
                written_dotty(expr, |target| Expr::DynamicMethodCall {
                    target: Box::new(target),
                    name_expr: Box::new(name_expr.clone()),
                    args: args.clone(),
                    modifier: None,
                    quoted: true,
                })
            }
        };
        return Ok((r_final, result));
    }
    // `.= &sub` / `.= $meth` — mutating method-call-via-sub or dynamic method
    // name (`$x .= &f` means `$x = $x.&f`). The name is a sigiled expression.
    if r.starts_with('&') || r.starts_with('$') || r.starts_with('@') || r.starts_with('%') {
        let (r_name, name_expr) = primary(r)?;
        let (r_after, _) = ws(r_name)?;
        let (r_final, args) = if r_after.starts_with('(') {
            let (r2, _) = parse_char(r_after, '(')?;
            let (r2, _) = ws(r2)?;
            let (r2, a) = parse_call_arg_list(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, _) = parse_char(r2, ')')?;
            (r2, a)
        } else if r_name.starts_with(':') && !r_name.starts_with("::") {
            // `$x .= &f: 3` -- colon arguments, as after a method name.
            parse_colon_arg_list(&r_name[1..])?
        } else {
            (r_name, vec![])
        };
        let result = written_dotty(expr, |target| Expr::DynamicMethodCall {
            target: Box::new(target),
            name_expr: Box::new(name_expr.clone()),
            args: args.clone(),
            modifier: None,
            quoted: false,
        });
        return Ok((r_final, result));
    }
    // `@a .= [1]` / `%h .= {1}` / `%h .= <a>` / `$s .= (1)`: a postcircumfix
    // as the call, `@a = @a[1]` (#22962).
    if r.starts_with(['[', '{', '<', '(']) && !r.starts_with("<<") && !r.starts_with("<=") {
        let (r_final, call) = crate::parser::expr::postfix_expr_continue(r, expr.clone())?;
        return Ok((
            r_final,
            crate::parser::stmt::assign::written_dotty_assignment(expr, call),
        ));
    }
    // Parse regular method name; `$x .= Int::abs` calls a qualified one, as
    // `$x.Int::abs` does (#22962).
    let (r, method_name) = crate::parser::primary::var::parse_ident_with_hyphens(r)?;
    let (r, method_name) = match r.strip_prefix("::") {
        Some(after) if after.starts_with(crate::parser::helpers::is_raku_identifier_start) => {
            let (r2, tail) =
                crate::parser::primary::var::parse_qualified_ident_with_hyphens(after)?;
            (r2, format!("{method_name}::{tail}"))
        }
        _ => (r, method_name.to_string()),
    };
    let method_name = method_name.as_str();
    let r_before_ws = r;
    let (r, _) = ws(r)?;
    let (r_final, args) = if r.starts_with('(') {
        let (r2, _) = parse_char(r, '(')?;
        let (r2, _) = ws(r2)?;
        let (r2, mut a) = parse_call_arg_list(r2)?;
        let (r2, _) = ws(r2)?;
        let (r2, _) = parse_char(r2, ')')?;
        let (r2, ()) = parse_trailing_call_adverbs(r2, &mut a)?;
        (r2, a)
    } else if r_before_ws.starts_with(':')
        && !r_before_ws.starts_with("::")
        && !r_before_ws.starts_with(":(")
    {
        // Colon-arg syntax: .=method: arg (no space before colon).
        parse_colon_arg_list(&r[1..])?
    } else if r.starts_with(':') && !r.starts_with("::") && !r.starts_with(":(") {
        // Fake-infix adverb form (space before ':'): .=method :key<val>
        let mut args = Vec::new();
        let mut r_inner = r;
        while r_inner.starts_with(':') && !r_inner.starts_with("::") && !r_inner.starts_with(":(") {
            if let Ok((r2, arg)) = colonpair_expr(r_inner) {
                args.push(arg);
                let (r3, _) = ws(r2)?;
                r_inner = r3;
            } else {
                break;
            }
        }
        (r_inner, args)
    } else {
        (r, vec![])
    };
    let method_sym = Symbol::intern(method_name);
    let result = written_dotty(expr, |target| Expr::MethodCall {
        target: Box::new(target),
        name: method_sym,
        args: args.clone(),
        modifier: None,
        quoted: false,
        sugar: false,
    });
    Ok((r_final, result))
}

/// `EXPR .= call` as the typed `.=` node over the method call `call_fn`
/// builds for `EXPR` (ADR-10723 Stage 2, #14948).
// Cost: O(n), n = size of the target and the call.
fn written_dotty(expr: Expr, call_fn: impl Fn(Expr) -> Expr) -> Expr {
    let call = call_fn(expr.clone());
    crate::parser::stmt::assign::written_dotty_assignment(expr, call)
}

/// The arguments after the `:` of a colon-arg call (`.=method: a, b`,
/// `.= &f: a`), `input` starting right after the colon. The arg list is a
/// comma-list at listop precedence, so each element stops before the loose
/// word-logical ops (`andthen`/`and`/`or`): `$x .=new: 1 andthen $y` is
/// `($x .=new: 1) andthen $y`, not `$x .=new(1 andthen $y)`.
fn parse_colon_arg_list(input: &str) -> PResult<'_, Vec<Expr>> {
    let (r2, _) = ws(input)?;
    // An empty colon-arg list is a plain zero-argument call: `$s .= uc:  ;`
    // means `$s .= uc`. The list is empty whenever the next token cannot
    // start a term (statement terminator, closing bracket, end of input).
    let mut args = Vec::new();
    let r2 = if r2.is_empty() || r2.starts_with([';', '}', ')', ']']) {
        r2
    } else {
        let (r2, first_arg) = listop_arg_expr_list_infix(r2)?;
        args.push(first_arg);
        r2
    };
    let mut r_inner = r2;
    loop {
        let (r3, _) = ws(r_inner)?;
        if r3.starts_with(':')
            && !r3.starts_with("::")
            && let Ok((r4, arg)) = colonpair_expr(r3)
        {
            args.push(arg);
            r_inner = r4;
            continue;
        }
        if !r3.starts_with(',') {
            r_inner = r3;
            break;
        }
        let r3 = &r3[1..];
        let (r3, _) = ws(r3)?;
        if r3.starts_with(';') || r3.starts_with('}') || r3.is_empty() {
            r_inner = r3;
            break;
        }
        let (r3, next) = listop_arg_expr_list_infix(r3)?;
        args.push(next);
        r_inner = r3;
    }
    Ok((
        r_inner,
        crate::parser::primary::lift_list_infix_in_arg_list(args),
    ))
}

/// Parse a hyper `.=` (`@a».=abs`, `($a, $b)>>.=round(2)`, `@a».=&f(2)`) once
/// its operator is read: `input` follows the `=`. Each result is written back
/// through the target.
#[inline(never)]
pub fn parse_hyper_dot_assign<'a>(input: &'a str, expr: Expr) -> PResult<'a, Expr> {
    let (r, _) = ws(input)?;
    let routine = r.starts_with('&');
    let (r, name) = if routine {
        let (r, name_expr) = primary(r)?;
        (r, Err(name_expr))
    } else {
        let (r, name) = crate::parser::primary::var::parse_qualified_ident_with_hyphens(r)?;
        (r, Ok(Symbol::intern(&name)))
    };
    let (r, args) = if let Some(after) = r.strip_prefix('(') {
        let (after, _) = ws(after)?;
        let (after, args) = parse_call_arg_list(after)?;
        let (after, _) = ws(after)?;
        let (after, _) = parse_char(after, ')')?;
        (after, args)
    } else if r.starts_with(':') && !r.starts_with("::") && !r.starts_with(":(") {
        parse_colon_arg_list(&r[1..])?
    } else {
        (r, Vec::new())
    };
    let target = Box::new(expr.clone());
    let call = match name {
        Ok(name) => Expr::HyperMethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
        },
        Err(name_expr) => Expr::HyperMethodCallDynamic {
            target,
            name_expr: Box::new(name_expr),
            args,
            modifier: None,
        },
    };
    Ok((
        r,
        crate::parser::stmt::assign::written_dotty_assignment(expr, call),
    ))
}
