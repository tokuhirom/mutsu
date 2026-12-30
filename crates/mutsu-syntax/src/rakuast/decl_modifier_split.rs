//! Splitting a `my`/`our` declaration out of a statement modifier: the
//! declaration takes effect unconditionally, only its initializer is gated.

use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, SignatureDecl, Stmt};
use crate::symbol::Symbol;

/// Split a declaration under `if` / `unless` into its unconditional
/// declaration and gated initializer (`rakuast::modifier_lower`).
// Cost: O(n), n = declaration and condition nodes.
pub fn conditional_declaration(
    stmt: &Stmt,
    condition: &Expr,
    is_unless: bool,
) -> Result<Option<Stmt>, ParseFailure> {
    let constant = crate::ast::decl_tail::constant_and_tail(stmt);
    if constant.is_none() && !is_declaration(stmt) {
        return Ok(None);
    }
    crate::parser::check_source_body(condition, &[], std::slice::from_ref(stmt))?;
    let effective = if is_unless {
        Expr::Unary {
            op: crate::token_kind::TokenKind::Bang,
            expr: Box::new(condition.clone()),
            word: false,
        }
    } else {
        condition.clone()
    };
    if let Some((declaration, tail)) = constant {
        return Ok(Some(Stmt::SyntheticBlock(vec![
            declaration.clone(),
            Stmt::If {
                cond: effective,
                then_branch: vec![tail.clone()],
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: true,
                is_unless,
                with_kind: None,
            },
        ])));
    }
    try_split_decl_modifier(stmt, &effective, is_unless)
}

/// Topicalize only a declaration's initializer, preserving list binding and
/// keeping all declared names available even when the condition is undefined.
// Cost: O(n), n = declaration and topic nodes.
pub fn topical_declaration(
    stmt: &Stmt,
    topic: &Expr,
    is_without: bool,
) -> Result<Option<Stmt>, ParseFailure> {
    let constant = crate::ast::decl_tail::constant_and_tail(stmt);
    if constant.is_none() && !is_declaration(stmt) {
        return Ok(None);
    }
    crate::parser::check_source_body(topic, &[], std::slice::from_ref(stmt))?;
    let split = match constant {
        Some((declaration, tail)) => Some((declaration.clone(), Some(tail.clone()))),
        None => split_decl_for_topic_modifier(stmt)?,
    };
    let Some((decl, assignment)) = split else {
        return Ok(None);
    };
    let defined = Expr::MethodCall {
        target: Box::new(Expr::Var("_".into())),
        name: Symbol::intern("defined"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    };
    let cond = if is_without {
        Expr::Unary {
            op: crate::token_kind::TokenKind::Bang,
            expr: Box::new(defined),
            word: false,
        }
    } else {
        defined
    };
    let expanded = Stmt::SyntheticBlock(vec![
        decl,
        Stmt::Given {
            topic: topic.clone(),
            body: vec![Stmt::If {
                cond,
                then_branch: assignment.into_iter().collect(),
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: true,
                is_unless: false,
                with_kind: None,
            }],
            is_statement_modifier: true,
            with_kind: Some(if is_without {
                crate::ast::GivenWithKind::Without
            } else {
                crate::ast::GivenWithKind::With
            }),
        },
    ]);
    Ok(Some(expanded))
}

/// Split a variable declaration under `for` / `while` / `until` / `given` into
/// its declaration and the assignment the modifier runs (`None` without an
/// initializer). `None` for every other statement: the list, compound and
/// bind groups are split by `ast::modifier_decl_hoist`.
// Cost: O(n), n = declaration nodes.
// ast-walkers: allow -- it peels the one node that wraps a declaration; any other statement declares nothing
pub fn repeated_declaration(stmt: &Stmt) -> Result<Option<(Stmt, Option<Stmt>)>, ParseFailure> {
    // A constant has its value at compile time, whatever the modifier says.
    if matches!(stmt, Stmt::VarDecl { constant, .. } if constant.is_some()) {
        return Ok(Some((stmt.clone(), None)));
    }
    if matches!(stmt, Stmt::VarDecl { .. }) || written_signature_declaration(stmt).is_some() {
        return split_decl_for_topic_modifier(stmt);
    }
    // `my @x := $_ for T`: the modifier runs the bind of the declared name.
    if let Some(decl) = bound_declaration(stmt) {
        return split_decl_for_topic_modifier(decl);
    }
    // `(my $x = $_ for T)`: the value of each pass is the one variable.
    if let Stmt::Expr(Expr::DoStmt(inner)) = stmt {
        return repeated_declaration_value(inner);
    }
    // `my $x = $_ or f() for T`: each pass runs the assignment and the tail.
    if let Some((head, tail)) = crate::ast::decl_tail::lowered_parts(stmt) {
        return Ok(
            repeated_declaration(head)?.map(|(declaration, assignment)| {
                let run = crate::ast::decl_tail::run_with_tail(assignment, tail.clone());
                (declaration, Some(run))
            }),
        );
    }
    // `my \x = $_ given T`: the modifier runs the bind.
    Ok(crate::parser::later_vars::split_sigilless(stmt, |_| true)
        .map(|(declaration, bind)| (declaration, Some(bind))))
}

/// [`repeated_declaration`] of a declaration in expression position: the
/// second half is an expression whose value is the declared variable.
// Cost: O(n), n = size of `decl` (it is cloned).
fn repeated_declaration_value(decl: &Stmt) -> Result<Option<(Stmt, Option<Stmt>)>, ParseFailure> {
    let split = match decl {
        Stmt::VarDecl { constant: None, .. } => split_decl_for_topic_modifier(decl)?,
        Stmt::DeclCompoundGroup(parts) => match parts.as_slice() {
            [declaration @ Stmt::VarDecl { .. }, assignment] => {
                Some((declaration.clone(), Some(assignment.clone())))
            }
            _ => None,
        },
        _ => None,
    };
    Ok(split.map(|(declaration, assignment)| {
        let value = match assignment {
            Some(assignment) => assignment_value(assignment),
            None => declared_variable(&declaration),
        };
        (declaration, value.map(Stmt::Expr))
    }))
}

/// The declaration in the lowered form of `my $x := EXPR` that takes more than
/// one statement (`ast::bind_decl::expand`); a sigilless one is split apart by
/// `later_vars::split_sigilless`.
// Cost: O(1).
fn bound_declaration(stmt: &Stmt) -> Option<&Stmt> {
    match stmt {
        Stmt::BindGroup(_) | Stmt::ReadonlyBindGroup(_) => crate::ast::bind_decl::declared(stmt)
            .filter(|decl| matches!(decl, Stmt::VarDecl { marks, .. } if !marks.sigilless_decl)),
        _ => None,
    }
}

/// The expression form of the one assignment a split left behind.
// Cost: O(1).
fn assignment_value(assignment: Stmt) -> Option<Expr> {
    let assignment = match assignment {
        crate::ast::sequence!(parts) => parts.into_iter().next()?,
        other => other,
    };
    match assignment {
        Stmt::Assign { name, expr, op, .. } => Some(Expr::AssignExpr {
            name,
            expr: Box::new(expr),
            is_bind: matches!(op, crate::ast::AssignOp::Bind),
        }),
        Stmt::Expr(value) => Some(value),
        _ => None,
    }
}

/// A read of the variable `decl` declares.
// Cost: O(1).
fn declared_variable(decl: &Stmt) -> Option<Expr> {
    match decl {
        Stmt::VarDecl { name, .. } => Some(crate::ast::temporize::variable_expr(name)),
        _ => None,
    }
}

/// The declaration of a signature declaration the parser holds as written
/// (`rakuast::signature_expand::pending`).
// Cost: O(1).
fn written_signature_declaration(stmt: &Stmt) -> Option<&SignatureDecl> {
    match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            crate::ast::parsed::ParsedStmt::SignatureDecl(decl) => Some(decl),
            _ => None,
        },
        _ => None,
    }
}

fn is_declaration(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::VarDecl { .. })
        || written_signature_declaration(stmt).is_some()
        || written_method_assign_declaration(stmt).is_some()
        || lowered_method_assign_declaration(stmt).is_some()
        || lowered_compound_declaration(stmt).is_some()
        || bound_declaration(stmt).is_some()
}

/// A compound declaration as its lowering left it (`ast::decl_compound_assign::
/// expand`): `my $x += 1` is `my $x; $x = $x + 1`. Under `if`, the declaration
/// still happens and only the assignment is gated, as for `my $x = 1 if C`.
// Cost: O(1).
fn lowered_compound_declaration(stmt: &Stmt) -> Option<&[Stmt]> {
    let Stmt::DeclCompoundGroup(parts) = stmt else {
        return None;
    };
    match parts.as_slice() {
        [
            Stmt::VarDecl {
                is_state: false,
                constant: None,
                ..
            },
            Stmt::Assign { .. },
        ] => Some(parts),
        _ => None,
    }
}

/// A `.=` declaration as its lowering left it (`ast::method_assign_decl::
/// expand`): the one declaration `my T $x = T.m(...)`, or the untyped
/// `my $x; $x = $x.m(...)`.
// Cost: O(1).
fn lowered_method_assign_declaration(stmt: &Stmt) -> Option<&[Stmt]> {
    // `my \x .= new` is a typed `.=` too.
    let (Stmt::MethodAssignGroup(parts) | Stmt::TermDeclGroup(parts)) = stmt else {
        return None;
    };
    match parts.as_slice() {
        [
            Stmt::VarDecl {
                marks,
                is_state: false,
                ..
            },
        ] if marks.method_assign_decl || is_method_call_initializer(&parts[0]) => Some(parts),
        [
            Stmt::VarDecl {
                name,
                has_initializer: false,
                is_state: false,
                ..
            },
            Stmt::Assign {
                name: assigned,
                op: crate::ast::AssignOp::Assign,
                expr: Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. },
                ..
            },
        ] if name == assigned => Some(parts),
        _ => None,
    }
}

/// Whether a declaration's initializer is the `T.m(...)` call a typed `.=`
/// lowers to.
// Cost: O(1).
fn is_method_call_initializer(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::VarDecl {
            has_initializer: true,
            expr: Expr::MethodCall { target, .. } | Expr::DynamicMethodCall { target, .. },
            ..
        } if matches!(target.as_ref(), Expr::BareWord(_))
    )
}

/// A written `my [T] $x .= method(...)` the split applies to: not `state`
/// (once-only initialization), without a postfix chain or a shape, which
/// keep the generic modifier wrapping.
// Cost: O(1).
fn written_method_assign_declaration(
    stmt: &Stmt,
) -> Option<&crate::ast::method_assign_decl::MethodAssignDecl> {
    match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            crate::ast::parsed::ParsedStmt::MethodAssignDecl(form)
                if !form.is_state && form.chain.is_none() && form.shape.is_none() =>
            {
                Some(form)
            }
            _ => None,
        },
        _ => None,
    }
}

/// [`split_method_assign_decl`] over the lowered statements of a `.=` or a
/// compound declaration: the declaration, then the gated assignment.
// Cost: O(n), n = size of the call.
fn split_lowered_decl_assign(
    parts: &[Stmt],
    effective_cond: &Expr,
    is_unless: bool,
) -> Option<Stmt> {
    match parts {
        [decl] => split_simple_declaration(decl, effective_cond, is_unless),
        [decl, assign] => Some(Stmt::SyntheticBlock(vec![
            decl.clone(),
            Stmt::If {
                cond: effective_cond.clone(),
                then_branch: vec![assign.clone()],
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: true,
                is_unless,
                with_kind: None,
            },
        ])),
        _ => None,
    }
}

/// `my T $x .= new(...) if COND` declares `$x` (holding `T`) whatever COND
/// is; only the call is gated (CSS::Specification::Compiler: `my
/// RakuAST::ArgList $args .= new(|@args) if @args`).
// Cost: O(n), n = size of the call.
fn split_method_assign_decl(
    form: &crate::ast::method_assign_decl::MethodAssignDecl,
    effective_cond: &Expr,
    is_unless: bool,
) -> Option<Stmt> {
    let mut stmts = crate::ast::method_assign_decl::expanded_declaration(form);
    match stmts.len() {
        1 => split_simple_declaration(&stmts[0], effective_cond, is_unless),
        2 => {
            let assign = stmts.pop()?;
            let decl = stmts.pop()?;
            Some(Stmt::SyntheticBlock(vec![
                decl,
                Stmt::If {
                    cond: effective_cond.clone(),
                    then_branch: vec![assign],
                    else_branch: Vec::new(),
                    binding_var: None,
                    is_statement_modifier: true,
                    is_unless,
                    with_kind: None,
                },
            ]))
        }
        _ => None,
    }
}

/// A `my`/`our` declaration carrying a conditional statement modifier
/// (`my $x = 5 if COND`, `my $x unless COND`) keeps its *declaration* lexically
/// unconditional — in Raku declarations take effect at compile time regardless
/// of the runtime modifier; only the *initializer* is gated. So split such a
/// declaration into an always-run declaration plus a conditional assignment:
///
///   `my $x = INIT if COND`  ->  `my $x; ($x = INIT) if COND`
///   `my $x if COND`         ->  `my $x`            (no init to gate)
///
/// `effective_cond` is the condition the surrounding modifier would test (already
/// negated for `unless`). Returns `None` for anything that is not a hoistable
/// scalar/array/hash `my`/`our` declaration (e.g. `state`, routines), leaving the
/// generic modifier wrapping in place.
///
/// `is_unless` is whether the modifier was written `unless`; the gated
/// assignment keeps it, as the generic modifier wrapping does, so the
/// RakuAST conversion can tell `unless C` from `if !C`.
// Cost: O(n), n = size of the declaration's initializer (it is cloned).
fn try_split_decl_modifier(
    stmt: &Stmt,
    effective_cond: &Expr,
    is_unless: bool,
) -> Result<Option<Stmt>, ParseFailure> {
    if let Some(decl) = written_signature_declaration(stmt) {
        return split_signature_decl(decl, effective_cond, is_unless);
    }
    if let Some(form) = written_method_assign_declaration(stmt) {
        return Ok(split_method_assign_decl(form, effective_cond, is_unless));
    }
    if let Some(parts) =
        lowered_method_assign_declaration(stmt).or_else(|| lowered_compound_declaration(stmt))
    {
        return Ok(split_lowered_decl_assign(parts, effective_cond, is_unless));
    }
    let decl = bound_declaration(stmt).unwrap_or(stmt);
    Ok(split_simple_declaration(decl, effective_cond, is_unless))
}

fn split_simple_declaration(stmt: &Stmt, effective_cond: &Expr, is_unless: bool) -> Option<Stmt> {
    let Stmt::VarDecl {
        marks,
        anonymous,
        name,
        expr,
        type_constraint,
        is_state,
        is_our,
        is_dynamic,
        is_export,
        export_tags,
        custom_traits,
        bind,
        constant,
        has_initializer,
        where_constraint,
    } = stmt
    else {
        return None;
    };
    // `state` has once-only initialization semantics that this split would
    // break, so leave it to the generic modifier wrapping.
    if *is_state {
        return None;
    }
    // A `constant` binding is resolved at compile time and does not respect a
    // runtime statement modifier at all -- `raku` evaluates `constant $w = 11
    // if False;` unconditionally (confirmed against real raku: `$w` reads back
    // `11` even under a `False` condition, with no warning). So drop the
    // modifier entirely rather than gating the initializer like a normal `my`
    // variable would: keep the original declaration (with its real
    // initializer) as-is.
    if constant.is_some() {
        return Some(stmt.clone());
    }
    // Only sigil'd variables are hoistable here; a sigilless `\x` or other form
    // is left untouched.
    let is_array = name.starts_with('@');
    let is_hash = name.starts_with('%');
    // A `:=` declaration (`my $x := EXPR with $t`) carries its bound
    // expression the way an `=` one carries its initializer.
    let is_bind = marks.bound || bind.is_some();
    let has_init = is_bind || *has_initializer;
    let mut marks = marks.clone();
    marks.bound = false;
    let decl = Stmt::VarDecl {
        marks,
        anonymous: *anonymous,
        name: name.clone(),
        expr: crate::parser::default_decl_expr(
            is_array,
            is_hash,
            None,
            crate::parser::seed_type(type_constraint.as_deref(), custom_traits),
        ),
        type_constraint: type_constraint.clone(),
        is_state: false,
        is_our: *is_our,
        is_dynamic: *is_dynamic,
        is_export: *is_export,
        export_tags: export_tags.clone(),
        custom_traits: custom_traits.clone(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: where_constraint.clone(),
    };
    if !has_init {
        // No initializer to gate: the declaration is simply unconditional.
        return Some(decl);
    }
    let init = Stmt::If {
        cond: effective_cond.clone(),
        then_branch: vec![Stmt::Assign {
            name: name.clone(),
            expr: expr.clone(),
            op: if is_bind {
                crate::ast::AssignOp::Bind
            } else {
                crate::ast::AssignOp::Assign
            },
            target_is_sigilless: false,
        }],
        else_branch: Vec::new(),
        binding_var: None,
        is_statement_modifier: true,
        is_unless,
        with_kind: None,
    };
    Some(Stmt::SyntheticBlock(vec![decl, init]))
}

/// [`try_split_decl_modifier`] for the topicalizing modifiers (`with`,
/// `without`): `my @a = .list with $x` declares `@a` unconditionally and
/// runs only the initializer under `given $x { if .defined { … } }`, so
/// the declaration is split into the always-run declaration and the
/// statement that belongs in the modifier's body (the gated assignment, or
/// `None` when there is no initializer). `None` for anything the split
/// does not apply to.
fn split_decl_for_topic_modifier(
    stmt: &Stmt,
) -> Result<Option<(Stmt, Option<Stmt>)>, ParseFailure> {
    if matches!(stmt, Stmt::VarDecl { constant, .. } if constant.is_some()) {
        return Ok(None);
    }
    let always = Expr::Literal(crate::ast::Literal::TRUE);
    Ok(match try_split_decl_modifier(stmt, &always, false)? {
        None => None,
        Some(Stmt::SyntheticBlock(mut parts)) if parts.len() == 2 => {
            let Some(Stmt::If { then_branch, .. }) = parts.pop() else {
                return Ok(None);
            };
            let Some(decl) = parts.pop() else {
                return Ok(None);
            };
            Some((decl, Some(Stmt::SyntheticBlock(then_branch))))
        }
        Some(decl @ Stmt::VarDecl { .. }) => Some((decl, None)),
        _ => None,
    })
}

/// `my ($a, @b) = RHS if COND`: the list declaration is unconditional, only the
/// list assignment is gated. Only a declarator list of plain `$`/`@`/`%`
/// elements is split; anything else keeps the generic modifier wrapping.
fn split_signature_decl(
    decl: &SignatureDecl,
    effective_cond: &Expr,
    is_unless: bool,
) -> Result<Option<Stmt>, ParseFailure> {
    let Some(init) = decl.init.as_ref() else {
        return Ok(None);
    };
    if decl.is_state
        || decl.is_our
        || decl.has_nested_group
        || decl.type_constraint.is_some()
        || decl.group_default.is_some()
        || !decl.vars.iter().all(|v| {
            !v.is_slurpy
                && !v.is_optional
                && v.default.is_none()
                && v.per_var_type_constraint.is_none()
                && v.where_constraint.is_none()
                && !v.sigilless
                && v.literal_value.is_none()
                && v.param_trait.is_none()
                && v.complaint.is_none()
        })
    {
        return Ok(None);
    }
    let bare = SignatureDecl {
        init: None,
        ..decl.clone()
    };
    // A `:=` list declaration is gated whole: its binding statements must run
    // as written (aliasing the elements, arity checks, read-only marks), after
    // the unconditional bare declaration. A statement modifier opens no scope,
    // so the names declared inside the gated body are the declared ones.
    if init.is_binding {
        let Some(then_branch) = rebind_staged_decls(decl)? else {
            return Ok(None);
        };
        let gated = Stmt::If {
            cond: effective_cond.clone(),
            then_branch,
            else_branch: Vec::new(),
            binding_var: None,
            is_statement_modifier: true,
            is_unless,
            with_kind: None,
        };
        return Ok(Some(Stmt::SyntheticBlock(vec![
            crate::rakuast::signature_expand::signature_decl(bare)?,
            gated,
        ])));
    }
    let targets = decl
        .vars
        .iter()
        .map(|v| match v.name.split_at(1) {
            ("@", n) => Expr::ArrayVar(n.to_string()),
            ("%", n) => Expr::HashVar(n.to_string()),
            _ => Expr::Var(v.name.clone()),
        })
        .collect();
    let rhs = Expr::Call {
        name: Symbol::intern("__mutsu_list_assign_rhs"),
        args: vec![init.rhs.clone()],
        listop: false,
    };
    let assign = Stmt::Expr(crate::rakuast::callable_lvalue_assign_expr(
        Expr::ArrayLiteral(targets),
        Vec::new(),
        rhs,
    ));
    let gated = Stmt::If {
        cond: effective_cond.clone(),
        then_branch: vec![assign],
        else_branch: Vec::new(),
        binding_var: None,
        is_statement_modifier: true,
        is_unless,
        with_kind: None,
    };
    Ok(Some(Stmt::SyntheticBlock(vec![
        crate::rakuast::signature_expand::signature_decl(bare)?,
        gated,
    ])))
}

/// The statements of an initialized `:=` list declaration with every element
/// declaration turned into a plain (re)bind of the already declared name, so
/// that gating them behind a statement modifier leaves the unconditional bare
/// declaration as the only one. Only the staging temp keeps its declaration.
/// `None` for an element form this rewrite does not cover (sigilless or
/// `is rw` binds), which keeps the generic modifier wrapping.
fn rebind_staged_decls(decl: &SignatureDecl) -> Result<Option<Vec<Stmt>>, ParseFailure> {
    let Stmt::DestructureGroup(stmts) =
        crate::rakuast::signature_expand::signature_decl(decl.clone())?
    else {
        return Ok(None);
    };
    let mut out = Vec::new();
    let mut staged = false;
    let last = stmts.len().saturating_sub(1);
    for (i, stmt) in stmts.into_iter().enumerate() {
        match stmt {
            // The block's trailing result expression: the gated statement is
            // sunk, and the staged list would only warn as a useless use.
            Stmt::Expr(_) if i == last => {}
            Stmt::VarDecl {
                name,
                expr,
                custom_traits,
                ..
            } if crate::ast::signature_decl::is_staging_name(&name) => {
                staged = true;
                out.push(Stmt::VarDecl {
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
                    custom_traits,
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                });
            }
            // The staged capture of a list bound through a signature
            // (`my (:$w) := ...`), and the bindings made from it.
            decl @ Stmt::VarDecl { .. } if matches!(&decl, Stmt::VarDecl { name, .. } if name.starts_with("__sig_bind_tmp_")) =>
            {
                staged = true;
                out.push(decl);
            }
            // A target declared ahead of the right-hand side: the bare
            // declaration outside the gate is that one.
            Stmt::VarDecl { .. } if !staged => {}
            Stmt::VarDecl {
                name,
                expr,
                custom_traits,
                constant: None,
                bind: None,
                marks,
                ..
            } if custom_traits.is_empty() && marks.is_plain() => {
                out.push(Stmt::Assign {
                    name,
                    expr,
                    op: crate::ast::AssignOp::Assign,
                    target_is_sigilless: false,
                });
            }
            Stmt::BindGroup(inner) => match inner.as_slice() {
                [
                    Stmt::VarDecl {
                        name,
                        expr,
                        custom_traits,
                        constant: None,
                        marks,
                        ..
                    },
                ] if custom_traits.is_empty() && marks.is_plain() && marks.bound => {
                    staged = true;
                    out.push(Stmt::Assign {
                        name: name.clone(),
                        expr: expr.clone(),
                        op: crate::ast::AssignOp::Bind,
                        target_is_sigilless: false,
                    });
                }
                _ => return Ok(None),
            },
            other @ (Stmt::MarkReadonly(..) | Stmt::If { .. } | Stmt::Assign { .. }) => {
                out.push(other)
            }
            _ => return Ok(None),
        }
    }
    Ok(staged.then_some(out))
}
