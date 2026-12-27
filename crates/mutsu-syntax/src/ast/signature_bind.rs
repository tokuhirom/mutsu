//! Source form and executable expansion for binding a signature literal.

use std::sync::atomic::{AtomicU64, Ordering};

use super::{AssignOp, Expr, Stmt};

static NEXT_TEMP: AtomicU64 = AtomicU64::new(0);

/// Head of the name [`expand`] holds the bound value under.
const TEMP_PREFIX: &str = "__sig_bind_tmp_";

use crate::parse_hooks::SignatureParam as ParamInfo;

/// The statements that execute a signature literal bind: the one lowering of
/// `ParsedStmt::SignatureBind`.
// Cost: O(p + e), p = signature parameters, e = expression nodes in RHS.
pub fn expand(signature: Expr, rhs: Expr) -> Option<Stmt> {
    let params = param_infos(&signature)?;
    let static_named = static_named_map(&rhs);
    let names: Vec<String> = params
        .iter()
        .filter(|param| !param.sigiled_name.is_empty())
        .map(bound_key)
        .collect();
    let (mut statements, bound_name) = bind_to_temporary(signature, &names, rhs);
    for param in params {
        if param.sigiled_name.is_empty() {
            continue;
        }
        let name = bind_var_name(&param);
        let static_source = if param.is_named {
            let key = param
                .named_keys
                .first()
                .cloned()
                .unwrap_or_else(|| name.clone());
            static_named.as_ref().and_then(|map| map.get(&key).cloned())
        } else {
            None
        };
        let value = static_source.unwrap_or_else(|| bound_value(&bound_name, &bound_key(&param)));
        statements.push(Stmt::Assign {
            name,
            expr: value,
            op: AssignOp::Bind,
            // `\a` binds the term `a`.
            target_is_sigilless: is_term(&param),
        });
    }
    Some(Stmt::SyntheticBlock(statements))
}

/// The statements that bind `rhs` to `signature` under temporaries, and the name
/// of the one that holds what each of `names` bound to ([`bound_value`]).
// Cost: O(v), v = `names`.
pub fn bind_to_temporary(signature: Expr, names: &[String], rhs: Expr) -> (Vec<Stmt>, String) {
    let id = NEXT_TEMP.fetch_add(1, Ordering::Relaxed);
    let temp_name = format!("{TEMP_PREFIX}{id}");
    let bound_name = format!("{temp_name}_bound");
    let decl = |name: String, expr: Expr| Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name,
        expr,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    };
    let names = names
        .iter()
        .map(|name| Expr::Literal(crate::ast::Literal::str(name.clone())))
        .collect();
    let bound = Expr::Call {
        name: crate::symbol::Symbol::intern("__mutsu_sig_bind"),
        args: vec![
            signature,
            Expr::Var(temp_name.clone()),
            Expr::ArrayLiteral(names),
        ],
        listop: false,
    };
    (
        vec![decl(temp_name, rhs), decl(bound_name.clone(), bound)],
        bound_name,
    )
}

/// What the variable `name` bound to, read from [`bind_to_temporary`]'s result.
// Cost: O(|name|).
pub fn bound_value(bound_name: &str, name: &str) -> Expr {
    Expr::Index {
        target: Box::new(Expr::Var(bound_name.to_string())),
        index: Box::new(Expr::Literal(crate::ast::Literal::str(name.to_string()))),
        is_positional: false,
        spelling: Default::default(),
    }
}

/// `-> params {}.signature`: the signature built when the expression runs,
/// in the scope it is written in. A block's, because an untyped parameter of
/// a signature literal is a `Mu`, which a routine's is not.
// Cost: O(p), p = the parameters.
pub fn signature_of_routine(
    param_defs: Vec<crate::ast::ParamDef>,
    return_type: Option<String>,
) -> Expr {
    let params = param_defs.iter().map(|p| p.name.clone()).collect();
    let routine = Expr::AnonSubParams {
        params,
        param_defs,
        return_type,
        body: Vec::new(),
        is_rw: false,
        is_raw: false,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator: crate::ast::RoutineDeclarator::Block,
    };
    Expr::MethodCall {
        target: Box::new(routine),
        name: crate::symbol::Symbol::intern("signature"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// Whether `stmts` are what [`expand`] built. Its binds store what the
/// signature bound, so they are not `:=` as a program writes it.
// Cost: O(1).
pub fn is_expansion(stmts: &[Stmt]) -> bool {
    matches!(stmts.first(), Some(Stmt::VarDecl { name, .. }) if name.starts_with(TEMP_PREFIX))
}

/// Whether an expression is a signature literal with binding metadata.
// Cost: O(p), p = signature parameters.
pub fn supports(expr: &Expr) -> bool {
    param_infos(expr).is_some()
}

/// The declared parameters and return type of a `:(...)` literal the parser
/// builds at run time from an empty routine (`AnonSubParams.signature`):
/// one whose parameters carry code or custom traits
/// (`parser::primary::misc::colonpair`, #18570). `None` for any other
/// expression.
// Cost: O(1).
pub fn run_time_signature_literal(
    expr: &Expr,
) -> Option<(&[crate::ast::ParamDef], Option<&String>)> {
    let Expr::MethodCall {
        target, name, args, ..
    } = expr
    else {
        return None;
    };
    let Expr::AnonSubParams {
        param_defs,
        return_type,
        body,
        ..
    } = target.as_ref()
    else {
        return None;
    };
    (name.resolve() == "signature" && args.is_empty() && body.is_empty())
        .then_some((param_defs.as_slice(), return_type.as_ref()))
}

/// Extract parameter names and named-argument metadata from a signature
/// literal; the runtime reads them off the `Signature` object (`None` with no
/// runtime).
// Cost: O(p), p = signature parameters.
fn param_infos(expr: &Expr) -> Option<Vec<ParamInfo>> {
    use crate::parse_hooks::SignatureSource;
    let source = match run_time_signature_literal(expr) {
        Some((defs, return_type)) => SignatureSource::Params(defs, return_type),
        None => match expr {
            Expr::Literal(lit) => SignatureSource::Host(lit.host()?),
            Expr::Host(host) => SignatureSource::Host(host),
            _ => return None,
        },
    };
    crate::parse_hooks::signature_params(source).or_else(|| declared_param_infos(expr))
}

/// [`param_infos`] of a tool that only parses, which has no `Signature` object
/// to read: what the declared parameters say.
// Cost: O(p), p = signature parameters.
fn declared_param_infos(expr: &Expr) -> Option<Vec<ParamInfo>> {
    if crate::parse_hooks::installed() {
        return None;
    }
    let (params, _) = run_time_signature_literal(expr)?;
    let info = |param: &crate::ast::ParamDef| {
        // `:foo($f)` binds `$f`.
        let variable = match param.sub_signature.as_deref() {
            Some([inner]) if param.named => inner,
            _ => param,
        };
        let anonymous = crate::ast::is_anonymous_param_name(&variable.name);
        ParamInfo {
            sigiled_name: match variable.name.starts_with(['@', '%', '&']) {
                _ if anonymous => String::new(),
                true => variable.name.clone(),
                false if variable.sigilless => variable.name.clone(),
                false => format!("${}", variable.name),
            },
            is_named: param.named,
            named_keys: vec![
                param
                    .name
                    .trim_start_matches(['$', '@', '%', '&'])
                    .to_string(),
            ],
        }
    };
    Some(params.iter().map(info).collect())
}

/// Extract a static key-to-value map from literal named arguments, if present.
// Cost: O(n), n = RHS expression nodes.
fn static_named_map(rhs: &Expr) -> Option<std::collections::HashMap<String, Expr>> {
    use std::collections::HashMap;
    let items = match rhs {
        Expr::CaptureLiteral(items, _) | Expr::ArrayLiteral(items) => items,
        _ => return None,
    };
    let mut map = HashMap::new();
    for item in items {
        match item {
            Expr::Binary {
                left,
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } => {
                let key = match left.as_ref() {
                    Expr::Literal(literal) => match literal.view() {
                        crate::ast::LitView::Str(key) => key.to_string(),
                        _ => return None,
                    },
                    Expr::BareWord(key) => key.clone(),
                    _ => return None,
                };
                map.insert(key, (**right).clone());
            }
            Expr::Literal(literal) => {
                if let crate::ast::LitView::Pair(key) = literal.view() {
                    map.insert(key.to_string(), Expr::Literal(literal.pair_value()?));
                } else {
                    return None;
                }
            }
            _ => return None,
        }
    }
    Some(map)
}

/// The binder's key for one variable: scalars omit `$`, other sigils stay.
// Cost: O(n), n = variable-name length.
fn bind_var_name(info: &ParamInfo) -> String {
    info.sigiled_name
        .strip_prefix('$')
        .unwrap_or(&info.sigiled_name)
        .to_string()
}

/// Whether the parameter is a term (`\a`).
// Cost: O(1).
fn is_term(info: &ParamInfo) -> bool {
    !info.sigiled_name.starts_with(['$', '@', '%', '&'])
}

/// The key the binder keeps the variable under: that of a term is apart from
/// the scalar's of its name.
// Cost: O(n), n = variable-name length.
fn bound_key(info: &ParamInfo) -> String {
    match is_term(info) {
        true => crate::term_names::term_key(&info.sigiled_name),
        false => bind_var_name(info),
    }
}
