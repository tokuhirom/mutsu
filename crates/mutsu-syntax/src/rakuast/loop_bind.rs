//! The pointy parameter of a `while` / `until` / `repeat` loop: the loop
//! expansion `rakuast::lower` runs over a written `PointyBlock`.

use crate::ast::closure_literals::{creates_closure, needs_one_block};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, ParamDef, PhaserKind, Stmt};
use crate::symbol::Symbol;

use super::pointy_bind::{
    is_fixed_param, is_plain_topic, pointy_param_bind_decl, simple_pointy_bind,
};

/// The one expansion of a written while/until clause (`rakuast` lowers the
/// loop family through it).
// Cost: O(n), n = size of the condition, parameter and body.
pub fn loop_pointy_clause(
    mut cond: Expr,
    defs: Option<Vec<ParamDef>>,
    body: Vec<Stmt>,
    is_until: bool,
    label: Option<String>,
) -> Result<Stmt, ParseFailure> {
    let hoisted = if defs.is_some() || creates_closure(&body) {
        crate::ast::loop_cond_decl::hoist_initialized(&mut cond)
    } else {
        Default::default()
    };
    let stmt = pointy_clause(cond, defs, body, is_until, label, !hoisted.incomplete)?;
    if hoisted.declarations.is_empty() {
        return Ok(stmt);
    }
    let mut stmts = hoisted.declarations;
    stmts.push(stmt);
    Ok(Stmt::LoopCondDeclGroup(stmts))
}

/// [`loop_pointy_clause`] behind the declarations of its condition. Without
/// `keeps_block` the loop's block is made anew on each pass: what the condition
/// declares is another variable then.
// Cost: O(n), n = size of the condition, parameter and body.
fn pointy_clause(
    cond: Expr,
    defs: Option<Vec<ParamDef>>,
    body: Vec<Stmt>,
    is_until: bool,
    label: Option<String>,
    keeps_block: bool,
) -> Result<Stmt, ParseFailure> {
    if let Some(defs) = defs.as_ref().filter(|defs| takes_no_positional(defs)) {
        let block = LoopBlock::new(keeps_block);
        let body = block.loop_body(defs.clone(), body, Vec::new());
        return Ok(block.around(expand_loop(cond, None, body, is_until, label)));
    }
    // The compiler binds a placeholder that is only read to the condition.
    let defs = defs.filter(|defs| match defs.as_slice() {
        [def] => !def.name.starts_with('^') || writes_readonly_param(def, &body),
        _ => true,
    });
    // `while COND -> $_ { }` whose body only reads its topic: no call is
    // needed, as for `given`.
    if let Some([def]) = defs.as_deref()
        && is_plain_topic(def)
        && !has_loop_phaser(&body)
        && !creates_closure(&body)
        && !needs_one_block(&body)
        && !writes_readonly_param(def, &body)
    {
        let tmp = while_arg();
        let mut param = super::lower::positional_param(&tmp);
        if is_until {
            param.traits.push("rw".to_string());
        }
        let topical = Stmt::Given {
            topic: Expr::Var(tmp),
            body: super::pointy_bind::given_pointy_body(def.clone(), body, false),
            is_statement_modifier: false,
            with_kind: None,
        };
        return Ok(expand_loop(
            cond,
            Some(param),
            vec![topical],
            is_until,
            label,
        ));
    }
    // `while COND -> $a, $b? { }`: the block is called with the condition
    // value alone, and its own signature binds it.
    // So is a block that writes its read-only parameter: the binder refuses that.
    if let Some(defs) = defs.as_ref().filter(|defs| match defs.as_slice() {
        [def] => {
            collects(def)
                // `while COND -> $_ { }`: the block's own topic.
                || (is_topic_param(def) || checks_its_value(def)) && !has_loop_phaser(&body)
                || writes_readonly_param(def, &body)
        }
        _ => defs.len() > 1,
    }) {
        let tmp = while_arg();
        let block = LoopBlock::new(keeps_block);
        let value = vec![Expr::Var(tmp.clone())];
        let body = if has_loop_phaser(&body) && defs.iter().all(is_named_plainly) {
            bind_by_block(defs, body, value)
        } else {
            block.loop_body(defs.clone(), body, value)
        };
        let mut param = super::lower::positional_param(&tmp);
        // Bound, not assigned: a List a slurpy collects is not itemized.
        if is_until || !matches!(defs.as_slice(), [def] if takes_item(def)) {
            param.traits.push("rw".to_string());
        }
        return Ok(block.around(expand_loop(cond, Some(param), body, is_until, label)));
    }
    let mut body = body;
    let mut param = defs.and_then(|mut defs| defs.pop());
    // The loop runs the phasers of a body it holds itself: only the check of a
    // type or a `where` clause is a call then.
    if let Some(def) = param.as_ref().filter(|def| checks_its_value(def)) {
        let mut check = def.clone();
        check.traits.clear();
        let value = Expr::Var(def.name.clone());
        body.splice(0..0, call_pointy(vec![check], Vec::new(), vec![value]));
    }
    // A closure in the body keeps the parameter of its own iteration, so the
    // body declares it. So does one with a `LAST`, which reads what the last
    // pass had. Without either the loop assigns a single variable.
    if let Some(def) = param.as_ref().filter(|def| {
        !def.sigilless
            && (is_plain_scalar_param(def) || is_plain_copy(def))
            && (creates_closure(&body) || has_phaser(&body, PhaserKind::Last))
    }) {
        let tmp = while_arg();
        body.insert(0, pointy_param_bind_decl(def, &Expr::Var(tmp.clone())));
        param = Some(super::lower::positional_param(&tmp));
    }
    Ok(expand_loop(cond, param, body, is_until, label))
}

/// Whether `def` takes a copy of what it is given, as one item: an assignment
/// may hand it over, which costs less than a bind. (A true value is no `Nil`.)
// Cost: O(t), t = traits of the parameter.
fn takes_item(def: &ParamDef) -> bool {
    !def.name.starts_with(['@', '%', '&'])
        && !def.sigilless
        && !def.slurpy
        && !def.named
        && def.sub_signature.is_none()
        && !def.traits.iter().any(|t| t == "rw" || t == "raw")
}

/// The prefix of the names [`while_arg`] makes.
const WHILE_ARG: &str = "mutsu-while-arg-";

/// A fresh name for the hidden lexical that holds a loop's condition value.
// Cost: O(1).
fn while_arg() -> String {
    format!("{WHILE_ARG}{}", next_call_arg())
}

/// The block of a loop that calls it with the condition's value. It is made
/// once, on the first pass: its `state` variables and its `once` last as long
/// as the loop, and what the condition declares is there to capture.
pub(super) struct LoopBlock {
    name: String,
    kept: bool,
}

impl LoopBlock {
    // Cost: O(1).
    fn new(kept: bool) -> Self {
        Self {
            name: format!("mutsu-loop-block-{}", next_call_arg()),
            kept,
        }
    }

    /// The loop's body: a call of `body`, a pointy block with `defs`.
    // Cost: as `call_pointy`.
    fn loop_body(&self, defs: Vec<ParamDef>, body: Vec<Stmt>, args: Vec<Expr>) -> Vec<Stmt> {
        let mut stmts = call_pointy(defs, body, args);
        if self.kept
            && let Some(Stmt::Expr(Expr::CallOn { target, .. })) = stmts.last_mut()
        {
            let name = || Box::new(Expr::Var(self.name.clone()));
            let made = std::mem::replace(target, name());
            let make = Expr::Binary {
                left: name(),
                op: crate::token_kind::TokenKind::SlashSlash,
                right: Box::new(Expr::AssignExpr {
                    name: self.name.clone(),
                    expr: made,
                    is_bind: false,
                }),
                form: Default::default(),
            };
            **target = make;
        }
        stmts
    }

    /// `stmt`, the loop, in the scope that holds the block.
    // Cost: O(1) (`stmt` is moved).
    pub(super) fn around(&self, stmt: Stmt) -> Stmt {
        let decl = loop_variable(self.name.clone(), false);
        match stmt {
            Stmt::Block(mut stmts) => {
                stmts.insert(0, decl);
                Stmt::Block(stmts)
            }
            stmt => Stmt::Block(vec![decl, stmt]),
        }
    }
}

/// Whether `name` is one [`while_arg`] made.
// Cost: O(1).
pub fn is_while_arg(name: &str) -> bool {
    name.starts_with(WHILE_ARG)
}

/// Whether a block with the parameters `defs` takes no positional argument:
/// a statement that would hand it a value calls it without one, and only a
/// `for` or a `given` passes it all the same.
// Cost: O(p), p = parameters.
pub(super) fn takes_no_positional(defs: &[ParamDef]) -> bool {
    !defs.is_empty()
        && defs
            .iter()
            .all(|p| p.named || (p.name.starts_with('%') && (p.slurpy || p.double_slurpy)))
}

/// The hidden parameter and the body a `repeat` loop runs a block with
/// several parameters by: a call of the block with the loop's value.
// Cost: O(p), p = parameters (the body is moved).
pub(super) fn repeat_call(
    defs: Vec<ParamDef>,
    body: Vec<Stmt>,
) -> (Option<String>, Vec<Stmt>, Option<LoopBlock>) {
    let block = LoopBlock::new(true);
    if takes_no_positional(&defs) {
        return (None, block.loop_body(defs, body, Vec::new()), Some(block));
    }
    let tmp = while_arg();
    let value = vec![Expr::Var(tmp.clone())];
    let body = if has_loop_phaser(&body) && defs.iter().all(is_named_plainly) {
        bind_by_block(&defs, body, value)
    } else {
        block.loop_body(defs, body, value)
    };
    (Some(tmp), body, Some(block))
}

/// Whether `def` is one variable: it has a name and takes nothing apart.
// Cost: O(1).
fn is_named_plainly(def: &ParamDef) -> bool {
    !def.name.is_empty()
        && !def.name.starts_with("__")
        && def.sub_signature.is_none()
        && !is_topic_param(def)
        && !super::for_capture::is_capture(def)
}

/// `body` behind declarations of its parameters `defs`, for a loop that has
/// to hold the body itself, as it runs the phasers in it. A block with the
/// signature binds `args` and answers its parameters in a capture, which
/// keeps their containers.
// Cost: O(p + n), p = parameters, n = statements (moved).
fn bind_by_block(defs: &[ParamDef], body: Vec<Stmt>, args: Vec<Expr>) -> Vec<Stmt> {
    let bound = format!("mutsu-loop-params-{}", next_call_arg());
    let own = |def: &ParamDef| match (def.sigilless, def.name.as_bytes().first()) {
        (true, _) => Expr::BareWord(def.name.clone()),
        (_, Some(b'@')) => Expr::ArrayVar(def.name[1..].to_string()),
        (_, Some(b'%')) => Expr::HashVar(def.name[1..].to_string()),
        (_, Some(b'&')) => Expr::CodeVar(def.name[1..].to_string()),
        _ => Expr::Var(def.name.clone()),
    };
    let capture = Expr::CaptureLiteral(defs.iter().map(own).collect(), false);
    let mut stmts = call_pointy(defs.to_vec(), vec![Stmt::Expr(capture)], args);
    if let Some(Stmt::Expr(call)) = stmts.pop() {
        stmts.push(bound_variable(&bound, call, false));
    }
    for (at, def) in defs.iter().enumerate() {
        let one = Expr::Index {
            target: Box::new(Expr::Var(bound.clone())),
            index: Box::new(Expr::Literal(crate::ast::Literal::int(at as i64))),
            is_positional: true,
            spelling: Default::default(),
        };
        stmts.push(bound_variable(&def.name, one, def.sigilless));
    }
    stmts.extend(body);
    stmts
}

/// `my NAME := expr`, or `my \NAME := expr` for a `sigilless` one.
// Cost: O(|name|).
fn bound_variable(name: &str, expr: Expr, sigilless: bool) -> Stmt {
    let mut decl = loop_variable(name.to_string(), false);
    if let Stmt::VarDecl {
        marks,
        expr: source,
        has_initializer,
        bind,
        ..
    } = &mut decl
    {
        *marks = Default::default();
        marks.sigilless_decl = sigilless;
        if sigilless {
            marks.term = crate::ast::var_marks::TermMark::Bound;
        }
        *source = expr;
        *has_initializer = true;
        *bind = (!sigilless && crate::ast::bind_decl::is_scalar_bind_name(name))
            .then_some(crate::ast::bind_decl::BindKind::Scalar);
    }
    crate::ast::bind_decl::expand(decl)
}

/// Whether `def` collects the value it is passed, which only the signature
/// binder does.
// Cost: O(1).
pub(super) fn collects(def: &ParamDef) -> bool {
    def.slurpy || def.double_slurpy || def.onearg
}

/// Whether the `Mu` a `repeat` loop passes on its first pass may not bind to
/// `def`, which the signature binder then refuses.
// Cost: O(1).
fn refuses_first_pass(def: &ParamDef) -> bool {
    def.type_constraint.is_some() || def.name.starts_with(['@', '%', '&'])
}

/// Whether `body` may write its parameter `def`, a read-only scalar.
// Cost: O(n), n = AST nodes of the body.
fn writes_readonly_param(def: &ParamDef, body: &[Stmt]) -> bool {
    !def.sigilless
        && def.sub_signature.is_none()
        && !def
            .traits
            .iter()
            .any(|t| t == "rw" || t == "raw" || t == "copy")
        && crate::ast::scalar_writes::writes_scalar(body, &def.name)
}

/// The parameter and body a `repeat` loop runs with: a body that may write its
/// read-only parameter becomes a call of the pointy block on a hidden one, and
/// one that only reads a plain scalar declares it from the hidden one.
// Cost: O(n), n = AST nodes of the body.
pub(super) fn repeat_pointy_body(
    param: Option<String>,
    def: Option<ParamDef>,
    body: Vec<Stmt>,
) -> (Option<String>, Vec<Stmt>, Option<LoopBlock>) {
    if let Some(def) = def.as_ref().filter(|def| {
        collects(def)
            || refuses_first_pass(def)
            || is_topic_param(def) && !has_loop_phaser(&body)
            || writes_readonly_param(def, &body)
    }) {
        return repeat_call(vec![def.clone()], body);
    }
    let (param, body) = match def {
        // A plain scalar is the body's own lexical, declared from a hidden
        // one: the loop's condition and whatever follows the loop see an
        // enclosing variable of that name (#23436).
        Some(def) if def.sigilless => {
            let tmp = format!("mutsu-repeat-raw-{}", next_call_arg());
            let mut body = body;
            body.insert(0, sigilless_bind(&def.name, &tmp));
            (Some(tmp), body)
        }
        Some(def) if is_plain_scalar_param(&def) => {
            let tmp = while_arg();
            let mut own = Vec::with_capacity(body.len() + 1);
            own.push(simple_pointy_bind(
                &def.name,
                &Expr::Var(tmp.clone()),
                false,
            ));
            own.extend(body);
            (Some(tmp), own)
        }
        _ => (param, body),
    };
    (param, body, None)
}

/// Whether `def` is a `$_`, whatever its type and traits.
// Cost: O(1).
fn is_topic_param(def: &ParamDef) -> bool {
    def.name.trim_start_matches('$') == "_"
        && !def.sigilless
        && !def.named
        && !collects(def)
        && def.sub_signature.is_none()
}

/// Whether `def` is a `$name` with a type or a `where` clause, which the
/// signature binder checks.
// Cost: O(1).
fn checks_its_value(def: &ParamDef) -> bool {
    !def.name.starts_with(['@', '%', '&'])
        && !def.sigilless
        && def.sub_signature.is_none()
        && (def.where_constraint.is_some() || def.type_constraint.is_some())
}

/// Whether a loop over `body` runs phasers of it: only those of a body that
/// the loop holds itself, not of a block it calls.
// Cost: O(n), n = statements of the body.
fn has_loop_phaser(body: &[Stmt]) -> bool {
    [PhaserKind::First, PhaserKind::Next, PhaserKind::Last]
        .into_iter()
        .any(|kind| has_phaser(body, kind))
}

/// Whether a statement of `body` is a phaser of the given kind.
// Cost: O(n), n = statements of the body.
fn has_phaser(body: &[Stmt], wanted: PhaserKind) -> bool {
    body.iter()
        .any(|stmt| matches!(stmt, Stmt::Phaser { kind, .. } if *kind == wanted))
}

/// Whether `def` is a `$name is copy` with nothing else to its signature.
// Cost: O(1).
fn is_plain_copy(def: &ParamDef) -> bool {
    def.traits.as_slice() == ["copy"] && {
        let mut plain = def.clone();
        plain.traits.clear();
        is_plain_scalar_param(&plain)
    }
}

/// Whether `def` is a `$name` with nothing else to its signature.
// Cost: O(1).
fn is_plain_scalar_param(def: &ParamDef) -> bool {
    !def.name.starts_with(['@', '%', '&'])
        && def.name.trim_start_matches('$') != "_"
        && super::if_branch::is_simple_if_binding(def)
}

fn next_call_arg() -> usize {
    static COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// `body` as a pointy block with `defs`, called with `args`: a control block
/// whose signature has more than the one parameter the statement binds. A
/// declared return type stays with the statement, which knows if it is sunk.
// Cost: O(p + n), p = parameters, n = statements (the parts are moved).
pub(super) fn call_pointy(
    mut defs: Vec<ParamDef>,
    mut body: Vec<Stmt>,
    args: Vec<Expr>,
) -> Vec<Stmt> {
    let returns = crate::ast::block_return::take(&mut body);
    // The parameters are written ones, not the `@_` of a block without a
    // signature.
    for def in &mut defs {
        def.block_param = false;
    }
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut defs, &body);
    let call = Stmt::Expr(Expr::CallOn {
        target: Box::new(Expr::AnonSubParams {
            params: defs.iter().map(|p| p.name.clone()).collect(),
            param_defs: defs,
            return_type: None,
            body,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
        }),
        args,
    });
    returns.into_iter().chain([call]).collect()
}

fn expand_loop(
    cond: Expr,
    param_def: Option<ParamDef>,
    mut body: Vec<Stmt>,
    is_until: bool,
    label: Option<String>,
) -> Stmt {
    let param_binding = param_def.as_ref().map(|def| def.name.clone());
    if let Some(def) = &param_def
        && let Some(sub_params) = &def.sub_signature
    {
        let mut binds = Vec::new();
        crate::param_destructure::destructure_binds(&def.name, sub_params, &mut binds);
        crate::param_destructure::mark_readonly_targets(sub_params, &mut binds);
        binds.append(&mut body);
        body = binds;
    }
    // Test the condition value itself before assigning an aggregate: a
    // Failure or an empty list must not become a truthy one-element array. A
    // `&` parameter refuses such a value, but only when the body is entered.
    let aggregate_tmp = param_binding
        .as_deref()
        .filter(|p| p.starts_with(['@', '%', '&']))
        .map(|_| "mutsu-while-cond".to_string());
    // The parameter binds the iteration's value afresh, as a signature's
    // `-> %r` does: a declaration in the body, bound to the temporary, so a
    // `take %r` / `push(%r)` keeps that iteration's aggregate instead of one
    // shared container the next iteration overwrites (#21365, DBIish's
    // `while self.row(:hash) -> %r { take %r }`).
    if let (Some(param), Some(tmp)) = (&param_binding, &aggregate_tmp) {
        body.insert(
            0,
            Stmt::VarDecl {
                marks: crate::ast::var_marks::VarMarks {
                    bound: true,
                    pointy_readonly: param_def.as_ref().is_some_and(is_fixed_param),
                    ..Default::default()
                },
                anonymous: false,
                name: param.clone(),
                expr: Expr::Var(tmp.clone()),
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
            },
        );
    }
    let sigilless_tmp = sigilless_loop_tmp(
        &param_binding,
        param_def.as_ref().is_some_and(|def| def.sigilless),
        &mut body,
    );
    let (hoisted_decl, cond) = if param_binding.is_none() {
        crate::ast::loop_cond_decl::split_loop_cond_decl(cond)
    } else {
        (None, cond)
    };
    // A plain `-> $_` holds the condition's value as one item (#24172).
    let cond = match (&param_binding, &param_def) {
        (Some(param), Some(def))
            if param.trim_start_matches('$') == "_" && super::pointy_bind::holds_one_item(def) =>
        {
            Expr::Itemize(Box::new(cond))
        }
        _ => cond,
    };
    let cond = if let Some(param) = &param_binding {
        Expr::AssignExpr {
            name: aggregate_tmp
                .clone()
                .or_else(|| sigilless_tmp.clone())
                .unwrap_or_else(|| param.clone()),
            expr: Box::new(cond),
            // An `is rw` (or `<->`) parameter binds the condition's container,
            // so writing it writes the source (#20643).
            // So does a sigilless one, which takes a value without itemizing it.
            is_bind: aggregate_tmp.is_some()
                || sigilless_tmp.is_some()
                || param_def
                    .as_ref()
                    .is_some_and(|def| def.traits.iter().any(|t| t == "rw" || t == "raw")),
        }
    } else {
        cond
    };
    let stmt = Stmt::While {
        cond: if is_until {
            cond.negated_condition()
        } else {
            cond
        },
        body,
        label,
        is_statement_modifier: false,
        is_until,
        is_bare_term: false,
    };
    if let Some(decl) = hoisted_decl {
        return crate::ast::loop_cond_decl::expand(decl, stmt);
    }
    let Some(param) = param_binding else {
        return stmt;
    };
    let readonly = aggregate_tmp.is_none()
        && param_def
            .as_ref()
            .is_some_and(|def| is_fixed_param(def) && !def.traits.iter().any(|t| t == "raw"));
    let declared = if let Some(tmp) = sigilless_tmp {
        vec![tmp]
    } else if let Some(tmp) = aggregate_tmp {
        // The aggregate parameter itself is declared in the body (above).
        vec![tmp]
    } else {
        vec![param]
    };
    Stmt::Block(
        declared
            .into_iter()
            .map(|name| loop_variable(name, readonly))
            .chain(std::iter::once(stmt))
            .collect(),
    )
}

/// The declaration of a variable that lasts as long as its loop.
// Cost: O(1).
fn loop_variable(name: String, readonly: bool) -> Stmt {
    Stmt::VarDecl {
        marks: crate::ast::var_marks::VarMarks {
            pointy_readonly: readonly,
            loop_param: true,
            ..Default::default()
        },
        anonymous: false,
        name,
        expr: Expr::Literal(crate::ast::Literal::NIL),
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
    }
}

/// The name of the scalar temporary a `while`/`until COND -> \r` loop binds
/// its condition to, when the parameter is sigilless; the body then starts
/// with the per-iteration binding `my \r = $tmp`. `None` for any other
/// parameter, which the loop assigns directly.
// Cost: O(b), b = statements of the loop body (one insertion at its head).
fn sigilless_loop_tmp(
    param_binding: &Option<String>,
    sigilless: bool,
    body: &mut Vec<Stmt>,
) -> Option<String> {
    let param = param_binding.as_ref().filter(|_| sigilless)?;
    // A name of its own: a nested loop binds its own condition.
    let tmp = while_arg();
    body.insert(0, sigilless_bind(param, &tmp));
    Some(tmp)
}

/// `my \param := $tmp`: a sigilless loop parameter is the condition's
/// container, so assigning it writes the source.
// Cost: O(|param| + |tmp|).
fn sigilless_bind(param: &str, tmp: &str) -> Stmt {
    let mut decl = simple_pointy_bind(param, &Expr::Var(tmp.to_string()), true);
    if let Stmt::VarDecl {
        marks,
        has_initializer,
        ..
    } = &mut decl
    {
        marks.term = crate::ast::var_marks::TermMark::Bound;
        marks.sigilless_decl = true;
        marks.pointy_param = false;
        *has_initializer = true;
    }
    crate::ast::var_marks::bound_decl_group(decl)
}

/// The `init`/`step` pair a `repeat while/until COND -> $param { }` loop keeps
/// its pointy parameter in: the parameter starts as Mu; the compiler binds the
/// raw condition value between passes. A parameter that `collects` its argument
/// is an array, whose element without a value is `Any`. Shared with the RakuAST
/// lowerer, which rebuilds the loop from the `PointyBlock` the view writes for it.
// Cost: O(|name|).
pub fn repeat_param_clause(
    param: Option<String>,
    collects: bool,
) -> (Option<Box<Stmt>>, Option<Expr>) {
    let first = if collects { "Any" } else { "Mu" };
    let init = param.as_ref().map(|name| {
        Box::new(Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: name.clone(),
            expr: Expr::Literal(crate::ast::Literal::package(Symbol::intern(first))),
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
        })
    });
    (init, None)
}
