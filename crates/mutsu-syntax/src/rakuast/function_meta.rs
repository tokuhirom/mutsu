//! A metaoperator over a routine used as an infix: `@a Z[&op] @b`,
//! `$x R[&op] $y`, `@a X[&op]= 3` (#23821).
//!
//! The application is the [`Expr::MetaOp`] every metaoperator is, with the
//! routine's name as the operator (`&op`), so the comma lists around `Z` and
//! `X`, a chain and a priming `*` are read the same way. The compiler turns it
//! into the calls it stands for with [`apply`], where the routine is the `&op`
//! the scope resolves; the AST walk reports that name as a `&` variable.
//!
//! A term that is no plain name (`Z[&($code)]`) has no such spelling; the
//! parser builds the calls directly with [`apply`].

use super::RakuAstClass;
use super::RakuAstNode;
use super::view::{node_field, var_lexical};
use crate::ast::{AssignOp, Expr, Literal, ParamDef, RoutineDeclarator, Stmt};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

const TARGET: &str = "__mutsu_infix_target";
const SOURCE: &str = "__mutsu_infix_source";
const ROUTINE: &str = "__mutsu_infix_routine";

/// The operator of a metaoperator application over a routine: the
/// metaoperators under the outermost one, the routine's name (no `&`), and
/// whether it assigns (`X[&op]=`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RoutineInfix<'o> {
    pub metas: &'o str,
    pub name: &'o str,
    pub assigns: bool,
}

/// Reads the `op` of an [`Expr::MetaOp`]: `&op`, `R&op=`, `&infix:<+>`. `None` for an
/// operator, the infixes `&` and `&&` included.
// Cost: O(k), k = length of `op`.
pub fn routine_infix(op: &str) -> Option<RoutineInfix<'_>> {
    let rest = op.trim_start_matches(['R', 'X', 'Z']);
    let metas = &op[..op.len() - rest.len()];
    let name = rest.strip_prefix('&')?;
    if !name.starts_with(|c: char| c.is_alphabetic() || matches!(c, '_' | '*' | '?' | '!')) {
        return None;
    }
    let (name, assigns) = match name.strip_suffix('=') {
        Some(name) => (name, true),
        None => (name, false),
    };
    Some(RoutineInfix {
        metas,
        name,
        assigns,
    })
}

/// Whether the operator `op` under a metaoperator is an assignment (`+=`,
/// `min=`, `&op=`). A comparison that ends in `=` (`==`, `=~=`) is none.
// Cost: O(k), k = length of `op`.
pub fn is_assignment_op(op: &str) -> bool {
    op.ends_with('=')
        && op.len() > 1
        // `XR==`: a metaoperator over a comparison is no assignment.
        && !matches!(
            op.trim_start_matches('R'),
            "==" | "!=" | "<=" | ">=" | "===" | "!==" | "<=>" | "=~=" | "=:=" | "!=:="
        )
}

/// The call of `routine` as an infix under the metaoperators `metas`,
/// outermost first (`XR` for `XR[&op]`). With `assigns` it stores each result
/// in the operand on the routine's left.
// Cost: O(n), n = size of the operands and `routine`.
// ast-walkers: allow -- recurses over the metaoperators' spelling, never into
// an operand.
pub fn apply(metas: &str, routine: &Expr, assigns: bool, left: Expr, right: Expr) -> Expr {
    match metas.chars().next() {
        None => Expr::CallOn {
            target: Box::new(applied(routine, assigns)),
            args: vec![left, right],
        },
        Some('R') => apply(&metas[1..], routine, assigns, right, left),
        // `X` / `Z` over a callable are `cross` / `zip` with `:with`.
        Some(list) => {
            let with = Expr::Binary {
                left: Box::new(Expr::Literal(Literal::str_from("with"))),
                op: TokenKind::FatArrow,
                right: Box::new(pair_callable(&metas[1..], routine, assigns)),
                form: Default::default(),
            };
            Expr::Call {
                name: Symbol::intern(list_routine(list)),
                args: vec![left, right, with],
                listop: false,
            }
        }
    }
}

/// The routine a list metaoperator (`X`, `Z`) stands for.
// Cost: O(1).
pub fn list_routine(meta: char) -> &'static str {
    if meta == 'X' { "cross" } else { "zip" }
}

/// The `:with` callable of the `cross` or `zip` call that applies `routine`
/// under the metaoperators `metas` to each pair of operands.
// Cost: O(n), n = size of `routine`.
// ast-walkers: allow -- recurses over the metaoperators' spelling, never into
// an operand.
pub fn pair_callable(metas: &str, routine: &Expr, assigns: bool) -> Expr {
    if metas.is_empty() {
        return applied(routine, assigns);
    }
    let body = apply(
        metas,
        routine,
        assigns,
        Expr::BareWord(TARGET.to_string()),
        Expr::BareWord(SOURCE.to_string()),
    );
    pointy(&[TARGET, SOURCE], Stmt::Expr(body))
}

/// The value `TARGET [&routine]= SOURCE` stores: the routine called with both,
/// where an undefined target reads as what the routine answers without
/// arguments, as in rakudo's `METAOP_ASSIGN`. `target` is written three times:
/// the caller names a container, not a computation.
// Cost: O(n), n = size of the operands and `routine`.
pub fn assigned_value(routine: &Expr, target: &Expr, source: Expr) -> Expr {
    let call = |args| Expr::CallOn {
        target: Box::new(routine.clone()),
        args,
    };
    let current = Expr::Ternary {
        cond: Box::new(Expr::MethodCall {
            target: Box::new(target.clone()),
            name: Symbol::intern("DEFINITE"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        }),
        then_expr: Box::new(target.clone()),
        else_expr: Box::new(call(Vec::new())),
    };
    call(vec![current, source])
}

/// [`assigned_value`] over a target that must be evaluated once
/// (`@a[f()] [&op]= 3`).
// Cost: O(n), n = size of the operands and `routine`.
pub fn assigned_value_of(routine: &Expr, target: Expr, source: Expr) -> Expr {
    let body = assigned_value(
        routine,
        &Expr::BareWord(TARGET.to_string()),
        Expr::BareWord(SOURCE.to_string()),
    );
    Expr::CallOn {
        target: Box::new(pointy(&[TARGET, SOURCE], Stmt::Expr(body))),
        args: vec![target, source],
    }
}

/// The callable that takes one pair of operands: `routine`, or for an
/// assignment the block that stores its result, `-> \target, \source {
/// target = routine(target, source) }` ([`assigned_value`]).
// Cost: O(n), n = size of `routine`.
fn applied(routine: &Expr, assigns: bool) -> Expr {
    if !assigns {
        return routine.clone();
    }
    // A term other than a name is evaluated once.
    let named = matches!(routine, Expr::CodeVar(_));
    let callable = if named {
        routine.clone()
    } else {
        Expr::BareWord(ROUTINE.to_string())
    };
    let store = pointy(
        &[TARGET, SOURCE],
        Stmt::Assign {
            name: TARGET.to_string(),
            expr: assigned_value(
                &callable,
                &Expr::BareWord(TARGET.to_string()),
                Expr::BareWord(SOURCE.to_string()),
            ),
            op: AssignOp::Assign,
            target_is_sigilless: true,
        },
    );
    if named {
        return store;
    }
    Expr::CallOn {
        target: Box::new(pointy(&[ROUTINE], Stmt::Expr(store))),
        args: vec![routine.clone()],
    }
}

/// `-> \a, \b { BODY }` over the sigilless parameters `names`.
// Cost: O(k), k = length of `names`.
fn pointy(names: &[&str], body: Stmt) -> Expr {
    Expr::AnonSubParams {
        params: names.iter().map(|name| name.to_string()).collect(),
        param_defs: names
            .iter()
            .map(|name| {
                let mut param = ParamDef::blank(name.to_string());
                param.sigilless = true;
                param.block_param = true;
                param
            })
            .collect(),
        return_type: None,
        body: vec![body],
        is_rw: false,
        is_raw: false,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator: RoutineDeclarator::PointyBlock,
    }
}

/// The name (no `&`) under which an operator node names `routine`, and the
/// right operand to use with it. A term that is no plain name (`&($code)`) is
/// declared under a name of its own, in front of the right operand.
// Cost: O(1).
pub fn named_routine(routine: Expr, right: Expr) -> (String, Expr) {
    static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    if let Expr::CodeVar(name) = routine {
        return (name, right);
    }
    let id = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let name = format!("{ROUTINE}_{id}");
    let declaration = Stmt::VarDecl {
        marks: Default::default(),
        anonymous: true,
        name: format!("&{name}"),
        expr: routine,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: true,
        constant: None,
        bind: None,
        where_constraint: None,
    };
    let right = Expr::desugar_block(vec![declaration, Stmt::Expr(right)]);
    (name, right)
}

/// The term that [`named_routine`] declared for the operator `op`, and the
/// right operand it stands in front of; `None` when `op` names a routine of
/// the program.
// Cost: O(k), k = length of `op`.
pub fn declared_routine<'e>(op: &str, right: &'e Expr) -> Option<(&'e Expr, &'e Expr)> {
    let routine = routine_infix(op.trim_start_matches('\\'))?.name;
    let Expr::DoBlock { body, .. } = right else {
        return None;
    };
    match body.as_slice() {
        [Stmt::VarDecl { name, expr, .. }, Stmt::Expr(right)]
            if routine.starts_with(ROUTINE) && name.strip_prefix('&') == Some(routine) =>
        {
            Some((expr, right))
        }
        _ => None,
    }
}

/// `[[&(TERM)]] LIST` with the declaration that [`named_routine`] put in front
/// of the list around the whole reduction, which then has its list as written;
/// `None` for the reduction of a named operator.
// Cost: O(n), n = size of the term and the list.
pub fn declared_around_reduction(op: &str, expr: &Expr) -> Option<Expr> {
    let (_, list) = declared_routine(op, expr)?;
    let reduction = Expr::Reduction {
        op: op.to_string(),
        expr: Box::new(list.clone()),
    };
    Some(declare_before(expr.clone(), reduction))
}

/// `declaring`, the right operand [`named_routine`] built, with `right` as the
/// operand it holds.
// Cost: O(1).
pub(super) fn declare_before(mut declaring: Expr, right: Expr) -> Expr {
    if let Expr::DoBlock { body, .. } = &mut declaring
        && let Some(operand) = body.last_mut()
    {
        *operand = Stmt::Expr(right);
    }
    declaring
}

/// `FunctionInfix(Var::Lexical("&op"))`, the infix node of the routine `name`.
// Cost: O(k), k = length of `name`.
pub(super) fn infix_node(name: &str) -> RakuAstNode {
    infix_over(var_lexical("&", name))
}

/// `FunctionInfix(TERM)`, the infix node of the routine that `term` is.
// Cost: O(1).
pub(super) fn infix_over(term: RakuAstNode) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::FunctionInfix,
        fields: vec![node_field(None, term)],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_routine_infix_is_told_from_the_ampersand_infixes() {
        let read = |op| routine_infix(op).map(|i| (i.metas, i.name, i.assigns));
        assert_eq!(read("&op"), Some(("", "op", false)));
        assert_eq!(read("R&infix:<+>="), Some(("R", "infix:<+>", true)));
        assert_eq!(read("&"), None);
        assert_eq!(read("&&"), None);
        assert_eq!(read("&="), None);
        assert_eq!(read("R-"), None);
    }
}
