//! The expansion of a signature declaration (`my ($a, @b) = …`) into
//! ordinary declarations reading a staging temporary. One implementation,
//! shared by the parser and by `rakuast::lower` (ADR-10723 Stage 2): the
//! parser keeps the declaration as `ParsedStmt::SignatureDecl`, which lowers
//! through [`signature_decl`], and `.AST` renders the node.

use crate::ast::parse_failure::ParseFailure;
mod bind_arity;
mod binding_result;
mod captures;
mod named;
mod predeclare;
mod staged_paths;

use crate::ast::parsed::ParsedStmt;
use crate::ast::var_marks::TermMark;
use crate::ast::{Expr, ParamTrait, SignatureDecl, SignatureInit, Stmt};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;
use bind_arity::{
    native_type_default, optional_param_default, push_bind_arity_check, staged_exists,
};
pub use captures::{captured_names, unbound_capture};
use staged_paths::{staged_container, staged_element, staging_plan};

/// A declaration as written, not yet lowered: the statement the parser hands
/// to the statement modifiers and loose tails that split or wrap it, which read
/// the declaration itself. `settle` (the parser's finalizer) lowers it once nothing else will. The
/// size check is the only way the lowering fails, so it runs here.
// Cost: O(n), n = nodes of the declaration.
pub fn pending(decl: SignatureDecl) -> Result<Stmt, ParseFailure> {
    crate::parser::check_signature(&decl)?;
    Ok(Stmt::Ast(Box::new(ParsedStmt::SignatureDecl(Box::new(
        decl,
    )))))
}

/// A statement from [`pending`] lowered to its expansion, whatever the parse
/// keeps. Any other statement is returned as is.
// Cost: O(n), n = size of the declaration.
pub fn lower_pending(stmt: Stmt) -> Result<Stmt, ParseFailure> {
    match stmt {
        Stmt::Ast(node) if matches!(node.as_ref(), ParsedStmt::SignatureDecl(_)) => {
            let ParsedStmt::SignatureDecl(decl) = *node else {
                unreachable!()
            };
            signature_decl(*decl)
        }
        other => Ok(other),
    }
}

/// The list of the variables `vars`, nested as `shape`.
// Cost: O(n), n = `vars`.
fn nested_reads(shape: &[crate::ast::SignatureGroup], vars: &[crate::ast::SignatureVar]) -> Expr {
    Expr::ArrayLiteral(
        shape
            .iter()
            .filter_map(|item| match item {
                // `my ($a, $b ($c, $d))` answers `(Any, Any)`.
                crate::ast::SignatureGroup::Var(at)
                | crate::ast::SignatureGroup::Destructured(at, _) => vars
                    .get(*at)
                    .map(|var| crate::ast::signature_decl::declared_var_read(&var.name)),
                crate::ast::SignatureGroup::Group(items)
                | crate::ast::SignatureGroup::Array(items) => Some(nested_reads(items, vars)),
            })
            .collect(),
    )
}

/// The whole expansion of `decl`.
pub fn signature_decl(decl: SignatureDecl) -> Result<Stmt, ParseFailure> {
    crate::parser::check_signature(&decl)?;
    Ok(match &decl.init {
        // `my ($x, ($y, $z))` answers `(Any, (Any, Any))`.
        None if let Some(shape) = &decl.group_shape => {
            let mut stmts = expand_bare(&decl);
            stmts.push(Stmt::Expr(nested_reads(shape, &decl.vars)));
            crate::ast::signature_decl::destructure_group(stmts)
        }
        None => crate::ast::signature_decl::group_declaration(expand_bare(&decl)),
        // `my ($a, $b) .= new`: rakudo parses it but supports no such
        // initializer yet, and dies with this message.
        Some(init) if init.call_assign => {
            let mut stmts = expand_bare(&decl);
            stmts.push(Stmt::Expr(Expr::Call {
                name: crate::symbol::Symbol::intern("die"),
                args: vec![Expr::Literal(crate::ast::Literal::str(
                    "Not yet supported signature initializer: RakuAST::Initializer::CallAssign"
                        .to_string(),
                ))],
                listop: false,
            }));
            crate::ast::signature_decl::group_declaration(stmts)
        }
        Some(_) => {
            let (mut stmts, result) = expand_with_rhs(&decl)?;
            stmts.push(Stmt::Expr(result));
            crate::ast::signature_decl::destructure_group(stmts)
        }
    })
}

/// The statements of an initialized declaration and the expression its block
/// yields. The caller appends the expression (a parser may first fold a
/// trailing word-logical into it).
pub fn expand_with_rhs(decl: &SignatureDecl) -> Result<(Vec<Stmt>, Expr), ParseFailure> {
    crate::parser::check_signature(decl)?;
    if named::needs_binder(decl)
        && let Some(init) = &decl.init
        && init.is_binding
    {
        return Ok((
            named::expand(decl, init.rhs.clone()),
            binding_result::binding_result(decl),
        ));
    }
    Ok(match &decl.init {
        Some(init) => expand_assigned(decl, init),
        None => (expand_bare(decl), Expr::Literal(crate::ast::Literal::NIL)),
    })
}

/// The variable trait of an element's `will complain`.
// Cost: O(n), n = size of the block.
fn complaint_entry(var: &crate::ast::SignatureVar) -> Option<(String, Option<Expr>)> {
    let block = var.complaint.clone()?;
    Some(crate::ast::routine_trait::will_entry(
        crate::ast::will_complain::COMPLAIN,
        block,
    ))
}

/// `my ($a, @b);` -- one declaration per element, holding its default.
fn expand_bare(decl: &SignatureDecl) -> Vec<Stmt> {
    let vars = &decl.vars;
    let is_state = decl.is_state;
    let type_constraint = &decl.type_constraint;
    let group_default_expr = &decl.group_default;
    let mut stmts: Vec<Stmt> = captures::unbound_captures(decl).collect();
    for dvar in vars {
        let effective_tc = dvar
            .per_var_type_constraint
            .clone()
            .or_else(|| type_constraint.clone());
        // The group's trait is applied last, so it wins, as in rakudo.
        let container_default = group_default_expr
            .as_ref()
            .or(dvar.container_default.as_ref());
        let expr = if let Some(def_expr) = container_default {
            // A computed default is evaluated once, by the trait (#23939).
            let computed = !matches!(def_expr, Expr::Literal(_));
            dvar.default.clone().unwrap_or_else(|| {
                if computed && !dvar.name.starts_with(['@', '%', '&']) {
                    Expr::Literal(crate::ast::Literal::NIL)
                } else {
                    def_expr.clone()
                }
            })
        } else if let Some(default) = &dvar.default {
            default.clone()
        } else if dvar.name.starts_with('@') {
            Expr::Literal(crate::ast::Literal::empty_array())
        } else if dvar.name.starts_with('%') {
            Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer)
        } else {
            native_type_default(&effective_tc)
        };
        let mut traits = Vec::new();
        if let Some(def_expr) = container_default {
            traits.push(("default".to_string(), Some(def_expr.clone())));
        }
        traits.extend(complaint_entry(dvar));
        traits.extend(decl.group_traits.custom.iter().cloned());
        stmts.push(Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                signature_element: true,
                type_in_signature: dvar.per_var_type_constraint.is_some(),
                declared_at: decl.declared_at,
                ..Default::default()
            },
            anonymous: false,
            name: dvar.name.clone(),
            expr,
            type_constraint: effective_tc,
            is_state,
            // `our (...)` declares package variables, as `our $x` does.
            is_our: decl.is_our,
            is_dynamic: decl.group_traits.is_dynamic,
            is_export: decl.group_traits.is_export,
            export_tags: decl.group_traits.export_tags.clone(),
            custom_traits: traits,
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        });
    }
    stmts
}

/// `my (…) = RHS` / `my (…) := RHS` (positional elements).
fn expand_assigned(decl: &SignatureDecl, init: &SignatureInit) -> (Vec<Stmt>, Expr) {
    let vars = &decl.vars;
    let is_state = decl.is_state;
    let is_our = decl.is_our;
    let type_constraint = &decl.type_constraint;
    let has_nested_group = decl.has_nested_group;
    let is_binding = init.is_binding;
    let raw_rhs = init.rhs.clone();
    // List-assignment iterates the RHS with one level of decont (Rakudo
    // List.STORE): `my ($a, $b) = $row` where `$row` holds an itemized Array
    // flattens into its elements, while `= $row,` (a comma list) keeps the
    // itemized value whole. `__mutsu_list_assign_rhs` deitemizes exactly the
    // single-itemized-container shape and passes everything else through —
    // unlike `.list`, it leaves a Failure RHS intact (`my ($x) = @e.shift`
    // on an empty array stores the Failure, it does not throw). Binding
    // (`:=`) keeps its historical `.list` wrap; named destructuring keeps
    // the raw value (it subscripts it).
    let rhs = if is_binding {
        Expr::MethodCall {
            target: Box::new(raw_rhs),
            name: Symbol::intern("list"),
            args: vec![],
            modifier: None,
            quoted: false,
            sugar: false,
        }
    } else {
        list_assign_rhs(raw_rhs)
    };

    // Positional destructuring
    let array_bare = "__destructure_tmp__".to_string();
    // NOTE: this staging temp is NOT a user `Array` -- it IS the RHS list, and
    // every target below reads a VALUE out of it. ADR-0040 slice 2's
    // element-itemization is therefore deliberately suppressed for it; see
    // `Interpreter::is_destructure_staging_temp`.
    // The right side of a `state` group runs once, as its targets do.
    let stage_once = is_state && !is_binding;
    let tmp_decl = staging_decl(&array_bare, rhs, stage_once);
    // In BINDING mode the staging temp must keep the RHS elements' CONTAINERS,
    // not copies of their values: `my (\a, \b) := ($x, $y)` makes `a` an alias
    // of `$x`, so `a = 10` has to reach `$x`. Declaring the temp as a bound declaration
    // (the same marker `my @t := (...)` uses) keeps the element cells the RHS
    // list already carries; a plain assigning declaration deitemizes them away.
    // Targets that read a VALUE out of the temp are unaffected -- a `$` target
    // in binding mode is a read-only COPY in raku too (`my ($a,$b) := ($x,$y);
    // $x = 7` leaves `$a` at its original value).
    let mut stmts: Vec<Stmt> = captures::unbound_captures(decl).collect();
    // The plain targets are declared before the RHS runs, which already sees
    // them (`predeclare`); their element step below assigns into them.
    let predeclared = predeclare::predeclared_names(decl);
    stmts.extend(predeclare::predeclarations(&predeclared, decl.declared_at));
    if is_binding {
        stmts.push(crate::ast::var_marks::bound_decl_group(tmp_decl));
    } else {
        stmts.push(tmp_decl);
    }
    // A declarator list bound with `:=` is a signature: a positional count
    // outside its required..max range dies before anything is bound, exactly
    // as a routine call does (`my ($p, $q) := (1,)` is "Too few positionals
    // passed"). Assignment (`=`) stays lenient. A nested group is skipped:
    // its leaves are flattened into `vars`, so their count is not the arity.
    if is_binding && !has_nested_group {
        push_bind_arity_check(&mut stmts, vars, &array_bare);
    }
    // List ASSIGNMENT (`=`) and signature BINDING (`:=`) differ here:
    //  - assignment: the FIRST `@`/`%` target is greedy — it slurps all
    //    remaining RHS values, and every target after it receives an empty
    //    container / Nil (`my ($a, @b, $c) = 1..4` → `@b` = `[2,3,4]`, `$c` = Any).
    //  - binding: a plain `@`/`%` binds ONE positional argument; only an
    //    explicit `*@rest` is slurpy (`my ($x, @y, *@r) := (42,[13,17],5,6,7)`
    //    → `@y` = `[13,17]`, `@r` = `[5,6,7]`).
    // So the greedy behaviour applies only in assignment mode. In binding mode a
    // trailing `@x` is NOT slurpy: `my (@a, @b) := (@x, @y)` binds `@b` to `@y`,
    // not to `(@y,)`. (Rakudo type-checks each element as Positional, so the
    // shapes where the distinction is invisible are the ones it rejects outright.)
    let plan = staging_plan(decl, &array_bare);
    let mut stages = plan.stages.into_iter().peekable();
    for (i, dvar) in vars.iter().enumerate() {
        while let Some(stage) = stages.next_if(|stage| stage.before == i) {
            stmts.push(staging_decl(
                &stage.array,
                list_assign_rhs(stage.source),
                stage_once,
            ));
        }
        let staged_paths::Leaf {
            array: array_bare,
            path,
            exhausted: seen_slurpy,
        } = &plan.leaves[i];
        let Some((position, parent)) = path.split_last() else {
            continue;
        };
        let (position, seen_slurpy) = (*position, *seen_slurpy);
        if let Some(lit) = &dvar.literal_value {
            // A bare literal element (`my ("foo") = ...`) is a postconstraint: the
            // i-th assigned value must smartmatch the literal, else
            // X::TypeCheck::Assignment. Emit a throwaway declaration whose
            // where-constraint IS the literal (identical to `$ where "foo"`, which
            // already enforces this), reading the i-th temp element. (subtypes.t 90)
            let read = staged_element(array_bare, path);
            stmts.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: format!("__destructure_lit_{i}"),
                expr: read,
                type_constraint: dvar
                    .per_var_type_constraint
                    .clone()
                    .or_else(|| type_constraint.clone()),
                is_state,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: Some(Box::new(lit.clone())),
            });
            continue;
        }

        let is_array = dvar.name.starts_with('@');
        let is_hash = dvar.name.starts_with('%');
        let is_implicit_slurpy = !is_binding && !seen_slurpy && (is_array || is_hash);

        let effective_tc = dvar
            .per_var_type_constraint
            .clone()
            .or_else(|| type_constraint.clone());
        let expr = if !is_binding && seen_slurpy {
            // A target after a greedy slurp (assignment mode) gets an empty
            // container / Nil.
            if is_array {
                Expr::ArrayLiteral(Vec::new())
            } else if is_hash {
                Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer)
            } else {
                Expr::Literal(crate::ast::Literal::NIL)
            }
        } else if dvar.is_slurpy || is_implicit_slurpy {
            Expr::Index {
                target: Box::new(staged_container(array_bare, parent)),
                index: Box::new(Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::int(position as i64))),
                    op: TokenKind::DotDot,
                    right: Box::new(Expr::Whatever),
                    form: Default::default(),
                }),
                is_positional: true,
                spelling: Default::default(),
            }
        } else {
            let read = staged_element(array_bare, path);
            // `$a is default(D)`: the `Nil` it is assigned resets it to `D`,
            // so it must not turn into the type's own default here.
            let has_default = dvar.container_default.is_some() || decl.group_default.is_some();
            // A *typed* element whose RHS ran out of values gets the type's
            // DEFAULT, not the `Any` an out-of-range Array read now yields
            // (`my Str ($a) = ()` → `$a` is `Str`, not the un-assignable `Any`).
            // Untyped vars keep the raw `Any`. A type object is a value like any
            // other (`my Cool ($c) = Int` leaves `Int`), so an undefined read
            // asks whether the element is there before it takes the default.
            // A `&` element is a `Callable` one.
            let typed = effective_tc.is_some() || dvar.name.starts_with('&');
            let read = if typed && !has_default {
                let present = staged_exists(staged_container(array_bare, parent), position);
                Expr::Binary {
                    left: Box::new(read.clone()),
                    op: TokenKind::SlashSlash,
                    right: Box::new(Expr::Ternary {
                        cond: Box::new(present),
                        then_expr: Box::new(read),
                        else_expr: Box::new(native_type_default(&effective_tc)),
                    }),
                    form: Default::default(),
                }
            } else {
                read
            };
            // A bound optional element (`$y?`, `$y = 5`) the RHS did not
            // reach takes its default, as an optional parameter does: the
            // default expression, else the constraint's type object (`Mu`
            // when untyped). The arity check above already refused a short
            // RHS for every required element.
            if is_binding && (dvar.is_optional || dvar.default.is_some()) {
                let fallback = dvar
                    .default
                    .clone()
                    .unwrap_or_else(|| optional_param_default(&effective_tc));
                Expr::Ternary {
                    cond: Box::new(staged_exists(
                        staged_container(array_bare, parent),
                        position,
                    )),
                    then_expr: Box::new(read),
                    else_expr: Box::new(fallback),
                }
            } else if has_default {
                // An element the RHS did not reach is `Nil` to the assignment,
                // which resets the container to its `is default` value.
                Expr::Ternary {
                    cond: Box::new(staged_exists(
                        staged_container(array_bare, parent),
                        position,
                    )),
                    then_expr: Box::new(read),
                    else_expr: Box::new(Expr::Literal(crate::ast::Literal::NIL)),
                }
            } else {
                read
            }
        };
        // In BINDING mode a non-slurpy `@`/`%` target BINDS the staged element
        // rather than assigning it: `my @x = 1, 2; my (@a,) := (@x,);
        // @a.push(3)` writes through to `@x` in raku, so `@a` must be the
        // element itself and not a copy. `VarMarks::bound` is the same mark the
        // plain `my @a := expr` declaration uses.
        //
        // A slurpy `*@rest` is excluded: its read is a SLICE of the staging
        // temp (a freshly built `List`), and raku gives `@rest` an `Array`
        // there (`my ($x, @y, *@rest) := (42, [13,17], 5, 6, 7)` leaves
        // `@rest.raku` as `[5, 6, 7]`), which is what the assigning form's
        // `coerce_to_array` produces.
        // Pinned by `t/list-bind-trailing-array.t` and
        // `roast/S02-names-vars/signature.t`.
        //
        // A SIGILLESS target binds the same way for the same reason: `my (\a,
        // \b) := ($x, $y)` aliases `$x`/`$y`, exactly as the single-variable
        // `my \a := $x` does. That form emits the bound declaration +
        // `TermMark::Bound` (see `rakuast::sigilless_lower::build_sigilless_bind_stmt`),
        // which leaves writability to the runtime `MarkSigillessBind` check --
        // so a non-container element (`my (\a) := (5,)`) still stays immutable.
        //
        // A `$` target carrying `is rw` / `is raw` (`my ($a is rw) := ($x,)`)
        // is a signature parameter that binds the argument's container too, so
        // it aliases the staged element like a sigilless target does; the
        // element's own writability then decides whether `$a = 5` succeeds.
        // TODO: rakudo refuses `is rw` against a non-container at BIND time
        // (X::Parameter::RW); here the refusal only comes at the first write.
        let binds_container_trait =
            matches!(dvar.param_trait, Some(ParamTrait::Rw | ParamTrait::Raw));
        let binds_element = is_binding
            && !dvar.is_slurpy
            && !is_implicit_slurpy
            && (dvar.sigilless || binds_container_trait || dvar.name.starts_with(['@', '%']));
        // An `@` target of a signature bind takes a `Seq` the way an `@`
        // parameter does -- through its `.cache` List -- while a plain `my @a :=
        // SEQ` still refuses it.
        let expr = if binds_element && is_array {
            Expr::Call {
                name: Symbol::intern("__mutsu_bind_positional_element"),
                args: vec![expr],
                listop: false,
            }
        } else {
            expr
        };
        let effective_where = dvar.where_constraint.clone().map(Box::new);
        // A `$` target that binds its element (`is rw` / `is raw`) is the
        // same scalar bind `my $a := EXPR` lowers to, and carries the same
        // `__scalar_bind` marker, so an immutable element (`my ($a is rw) :=
        // (5,)`) stays immutable instead of getting a fresh container.
        let bind = (binds_element && !dvar.sigilless && !dvar.name.starts_with(['@', '%']))
            .then_some(crate::ast::bind_decl::BindKind::Scalar);
        let mut custom_traits = Vec::new();
        // `my ($a, $b) is default(D) = ...`: the group trait applies to every
        // element, through the same variable trait the bare form uses.
        if let Some(def_expr) = decl
            .group_default
            .as_ref()
            .or(dvar.container_default.as_ref())
        {
            custom_traits.push(("default".to_string(), Some(def_expr.clone())));
        }
        custom_traits.extend(complaint_entry(dvar));
        custom_traits.extend(decl.group_traits.custom.iter().cloned());
        let decl = Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                sigilless_decl: binds_element && dvar.sigilless,
                signature_element: true,
                type_in_signature: dvar.per_var_type_constraint.is_some(),
                declared_at: decl.declared_at,
                // The same marks `my \a := $x` carries
                // (`rakuast::sigilless_lower::build_sigilless_bind_stmt`): the compiler learns
                // before compiling the declaration that this bind's target is
                // sigilless.
                term: match (dvar.sigilless, binds_element) {
                    (false, _) => TermMark::No,
                    (true, true) => TermMark::Bound,
                    (true, false) => TermMark::Readonly,
                },
                ..Default::default()
            },
            anonymous: false,
            name: dvar.name.clone(),
            expr,
            type_constraint: effective_tc,
            is_state,
            is_our,
            is_dynamic: decl.group_traits.is_dynamic,
            is_export: decl.group_traits.is_export,
            export_tags: decl.group_traits.export_tags.clone(),
            custom_traits,
            has_initializer: false,
            constant: None,
            bind,
            where_constraint: effective_where,
        };
        let decl = if binds_element {
            predeclare::bind_predeclared(decl, &predeclared)
        } else {
            predeclare::assign_into_predeclared(decl, &predeclared)
        };
        stmts.push(decl);
        // `is copy` is a writable copy, every other element a read-only one.
        if is_binding
            && !binds_element
            && !matches!(dvar.param_trait, Some(ParamTrait::Copy))
            && dvar.name.starts_with(|c: char| c != '@' && c != '%')
        {
            stmts.push(Stmt::MarkReadonly(
                dvar.name.clone(),
                crate::ast::ReadonlyKind::Immutable,
            ));
        }
    }
    // Yield the assigned list as the block's value (`(my ($a,$b) = 1,2)` is `(1 2)`,
    // not the last element). This also keeps the per-element check declarations off
    // the block-final position, so a postconstraint (`where`/literal) on the LAST
    // element still enforces in value context — e.g. an EVAL'd `my (\b, "foo") =
    // ...`, whose constrained declaration would otherwise be block-final and
    // skip its check. (subtypes.t 90)
    //
    // In ASSIGNMENT mode the value is the LHS after the assignment -- the
    // declared targets themselves, as Rakudo's `List.STORE` returns its
    // invocant: `(my ($x, $y) = 1, 2, 3)` is `$(1, 2)`, and an infinite RHS
    // (`my ($x, $y) = 1 xx *`) must not leak out, since sinking it would force
    // it (#9342). A literal postconstraint element yields its staged value, a
    // nested group the value it destructures.
    // Binding a declaring signature yields the signature itself.
    let result = if is_binding {
        binding_result::binding_result(decl)
    } else {
        Expr::ArrayLiteral(plan.values)
    };
    (stmts, result)
}

/// The list a list assignment gives its targets from `rhs`.
// Cost: O(1).
fn list_assign_rhs(rhs: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern("__mutsu_list_assign_rhs"),
        args: vec![rhs],
        listop: false,
    }
}

/// The declaration of the staging array `bare`, holding the list `expr`.
// Cost: O(1).
fn staging_decl(bare: &str, expr: Expr, is_state: bool) -> Stmt {
    Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name: format!("@{bare}"),
        expr,
        type_constraint: None,
        is_state,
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

#[cfg(test)]
mod destructure_group_tests {
    use crate::ast::{Expr, SignatureDecl, SignatureInit, SignatureVar, Stmt};

    fn decl(init: Option<SignatureInit>) -> SignatureDecl {
        SignatureDecl {
            params: None,
            vars: vec![SignatureVar::plain("$a"), SignatureVar::plain("$b")],
            group_shape: None,
            is_state: false,
            is_our: false,
            type_constraint: None,
            group_default: None,
            has_nested_group: false,
            init,
            group_traits: Default::default(),
            declared_at: Default::default(),
        }
    }

    #[test]
    fn an_initialized_declarator_list_is_a_destructure_group() {
        for is_binding in [false, true] {
            let init = SignatureInit {
                is_binding,
                rhs: Expr::ArrayLiteral(Vec::new()),
                call_assign: false,
            };
            let expanded = super::signature_decl(decl(Some(init))).unwrap();
            assert!(
                matches!(expanded, Stmt::DestructureGroup(_)),
                "binding {is_binding}: {expanded:?}"
            );
        }
        // `my ($a, $b);` declares and destructures nothing.
        let bare = super::signature_decl(decl(None)).unwrap();
        assert!(matches!(bare, Stmt::GroupDecl(_)), "{bare:?}");
    }
}
