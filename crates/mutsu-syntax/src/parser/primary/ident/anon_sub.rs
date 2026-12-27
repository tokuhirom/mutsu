use crate::ast::Expr;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PResult, parse_char};
use crate::parser::primary::misc::{
    parse_block_body_routine, parse_block_body_routine_with_params,
};

pub fn invocant_param_def() -> crate::ast::ParamDef {
    crate::ast::ParamDef {
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        spans: Default::default(),
        trait_host: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: "self".to_string(),
        default: None,
        multi_invocant: true,
        required: false,
        named: false,
        named_alias: false,
        slurpy: false,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        implicit_invocant: true,
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: true,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

/// Build a bodied `method { ... }` / `submethod { ... }` literal — the form
/// with no parameter list, whose only parameter is the implicit invocant.
pub fn make_anon_method(
    body: Vec<crate::ast::Stmt>,
    declarator: crate::ast::RoutineDeclarator,
) -> Expr {
    crate::parser::stmt::sub::anon_routine_with_also(anon_method_expr(
        Vec::new(),
        None,
        body,
        declarator,
    ))
}

/// `literal` with the name its declarator wrote (`anon method m { }`).
// Cost: O(n), n = length of the name.
pub fn named_routine_literal(mut literal: Expr, name: Option<&str>) -> Expr {
    if let (Expr::AnonSubParams { custom_traits, .. }, Some(name)) = (&mut literal, name) {
        custom_traits.set_routine_name(crate::symbol::Symbol::intern(name));
    }
    literal
}

/// Whether `receiver` is the synthetic `self` a method literal carries for an
/// invocant without a name. At most the declared type and default were folded
/// into it (`method (Foo:D: $a)`).
// Cost: O(1).
pub fn is_synthetic_receiver(receiver: &crate::ast::ParamDef) -> bool {
    receiver.is_invocant
        && receiver.name == "self"
        && receiver.traits.is_empty()
        && receiver.implicit_invocant
        && receiver.where_constraint.is_none()
        && receiver.type_capture.is_none()
        && receiver.sub_signature.is_none()
        && receiver.code_signature.is_none()
}

/// A method literal whose invocant was declared without a name: the type and
/// default moved onto the receiver. For the RakuAST lowering.
pub fn anon_method_expr_declared(
    type_constraint: Option<String>,
    default: Option<Expr>,
    rest: Vec<crate::ast::ParamDef>,
    return_type: Option<String>,
    body: Vec<crate::ast::Stmt>,
    declarator: crate::ast::RoutineDeclarator,
) -> Expr {
    let mut expr = anon_method_expr(rest, return_type, body, declarator);
    if let Expr::AnonSubParams { param_defs, .. } = &mut expr
        && let Some(receiver) = param_defs.first_mut()
    {
        receiver.type_constraint = type_constraint;
        receiver.default = default;
    }
    expr
}

/// A method literal (`method ($a) { … }`) over its written parameters `rest`:
/// the synthetic receiver comes first, because the invocant reaches the
/// closure binder as the first positional argument. A declared invocant that
/// names itself is the receiver already ([`names_receiver`]).
pub fn anon_method_expr(
    rest: Vec<crate::ast::ParamDef>,
    return_type: Option<String>,
    body: Vec<crate::ast::Stmt>,
    declarator: crate::ast::RoutineDeclarator,
) -> Expr {
    let mut param_defs = rest;
    if !param_defs.first().is_some_and(names_receiver) {
        param_defs.insert(0, invocant_param_def());
    }
    Expr::AnonSubParams {
        params: param_defs.iter().map(|p| p.name.clone()).collect(),
        param_defs,
        return_type,
        body,
        is_rw: false,
        is_raw: false,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator,
    }
}

pub fn parse_anon_method_with_params(
    input: &str,
    declarator: crate::ast::RoutineDeclarator,
) -> PResult<'_, Expr> {
    let (r, _) = parse_char(input, '(')?;
    let (r, _) = ws(r)?;
    let signature = r;
    let (r, (param_defs, return_type)) = crate::parser::stmt::sub::parse_routine_params(r)?;
    crate::parser::stmt::sub::validate_signature_params(&param_defs, signature)?;
    // A method literal carries its receiver in a leading synthetic `self`
    // parameter, because the invocant reaches the closure binder as the first
    // positional argument. An *explicitly declared* invocant (`method ($x: $p)`,
    // `method (List:D:)`) names that same receiver -- it is NOT an extra
    // positional. Keeping both in the list made the signature one parameter too
    // long ("Too few positionals passed; expected 3 arguments but got 2"), so
    // the declaration takes the place of the synthetic one, or is folded into
    // it when it has no name (`method_literal_params`).
    let param_defs = method_literal_params(param_defs);
    let params = param_defs.iter().map(|pd| pd.name.clone()).collect();
    parse_anon_sub_rest(r, params, param_defs, return_type, declarator)
}

/// Whether the leading parameter `pd` of a method literal stays the receiver
/// as it was written: an invocant that declares a name. The frame takes its
/// `self` from it, and the binder gives the name what the declaration says
/// (`is rw`, `is copy`, `\SELF:`, `::T $s:`). A nameless one (`Foo:D:`) is
/// folded into the synthetic `self`.
// Cost: O(1).
pub fn names_receiver(pd: &crate::ast::ParamDef) -> bool {
    pd.is_invocant && !pd.implicit_invocant && !pd.name.is_empty()
}

/// The parameters of a method literal with its receiver first: the declared
/// invocant that names itself, or the synthetic `self` with the type, `where`
/// constraint and default of a nameless one.
// Cost: O(p), p = parameters.
pub fn method_literal_params(
    mut param_defs: Vec<crate::ast::ParamDef>,
) -> Vec<crate::ast::ParamDef> {
    if param_defs.first().is_some_and(names_receiver) {
        return param_defs;
    }
    let mut receiver = invocant_param_def();
    let folds = |pd: &crate::ast::ParamDef| {
        pd.is_invocant || (pd.name == "self" && !pd.declares_self_lexical())
    };
    if param_defs.first().is_some_and(folds) {
        let declared = param_defs.remove(0);
        receiver.default = declared.default;
        receiver.optional_marker = declared.optional_marker;
        receiver.required = declared.required;
        receiver.type_constraint = declared.type_constraint;
        receiver.where_constraint = declared.where_constraint;
    }
    param_defs.insert(0, receiver);
    param_defs
}

/// The shared tail of a parenthesised anonymous routine literal: the closing
/// `)`, its traits, and its block body. `declarator` records which declarator
/// the source wrote — `sub (...)`, `method (...)`, `submethod (...)`, or none
/// of them — which selects the compile path and the closure's runtime type as
/// well as the node the RakuAST converter emits.
pub fn parse_anon_sub_rest(
    input: &str,
    params: Vec<String>,
    param_defs: Vec<crate::ast::ParamDef>,
    return_type: Option<String>,
    declarator: crate::ast::RoutineDeclarator,
) -> PResult<'_, Expr> {
    let (r, _) = ws(input)?;
    let (r, _) = parse_char(r, ')')?;
    let (r, _) = ws(r)?;
    let at = r;
    let (r, mut traits) = crate::parser::stmt::parse_sub_traits_pub(at)?;
    crate::parser::stmt::decl::warn_repeated_routine(&traits.source_traits, at);
    let declaring = match declarator {
        crate::ast::RoutineDeclarator::Method => "method",
        crate::ast::RoutineDeclarator::Submethod => "submethod",
        _ => "sub",
    };
    crate::parser::stmt::sub::refuse_on_non_operator(&traits, declaring, "", at)?;
    // An anonymous routine can declare its return constraint as a trait after
    // the signature (`sub (..) returns Str { ... }`), just like a named sub.
    // The signature parser only sees the `-->` form inside the parentheses,
    // so preserve the trait form on the closure node as well. Otherwise the
    // runtime signature reports the default `Mu` and drops return-type checks.
    let return_type = return_type.or(traits.return_type.take());
    crate::parser::stmt::sub::require_routine_block(ws(r)?.0)?;
    // The literal's own parameters have to be in scope for its body parse — see
    // `parse_block_body_routine_with_params`.
    let (r, mut body) = parse_block_body_routine_with_params(r, &param_defs)?;
    traits.take_also(&mut body);
    let mut param_defs = param_defs;
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
    crate::ast::routine_trait::attach(&mut body, traits.source_traits);
    Ok((
        r,
        Expr::AnonSubParams {
            params,
            param_defs,
            return_type,
            body,
            is_rw: traits.is_rw,
            is_raw: traits.is_raw,
            custom_traits: traits.custom_traits.into(),
            is_whatever_code: false,
            declarator,
        },
    ))
}

/// The rest of a `sub ::` without a signature: its traits and its block.
// Cost: the parse of the routine.
pub(super) fn parse_null_named_sub(input: &str) -> PResult<'_, Expr> {
    let (r, mut traits) = crate::parser::stmt::parse_sub_traits_pub(input)?;
    crate::parser::stmt::decl::warn_repeated_routine(&traits.source_traits, input);
    crate::parser::stmt::sub::refuse_on_non_operator(&traits, "sub", "", input)?;
    if !r.starts_with('{') {
        return Err(super::identifier_call::missing_block_error(r));
    }
    let return_type = traits.return_type.take();
    let (r, mut body) = parse_block_body_routine(r)?;
    traits.take_also(&mut body);
    crate::ast::routine_trait::attach(&mut body, std::mem::take(&mut traits.source_traits));
    // Without a signature the block has its own `@_`, which `AnonSubParams`
    // (an empty signature) would refuse.
    let plain = return_type.is_none() && traits.custom_traits.is_empty();
    Ok((
        r,
        if plain {
            Expr::AnonSub {
                body,
                is_rw: traits.is_rw,
                is_raw: traits.is_raw,
                is_block: false,
                doc: Default::default(),
            }
        } else {
            Expr::AnonSubParams {
                params: Vec::new(),
                param_defs: Vec::new(),
                return_type,
                body,
                is_rw: traits.is_rw,
                is_raw: traits.is_raw,
                custom_traits: traits.custom_traits.into(),
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::Sub,
            }
        },
    ))
}

/// Parse anonymous sub with params: sub ($x, $y) { ... }
pub fn parse_anon_sub_with_params(input: &str) -> PResult<'_, Expr> {
    let (r, _) = parse_char(input, '(')?;
    let (r, _) = ws(r)?;
    let signature = r;
    let (r, (param_defs, return_type)) = crate::parser::stmt::sub::parse_routine_params(r)?;
    crate::parser::stmt::sub::validate_signature_params(&param_defs, signature)?;
    crate::parser::stmt::sub::reject_invocant_in_sub(&param_defs)
        .map_err(|error| error.or_at(r))?;
    let params: Vec<String> = param_defs.iter().map(|p| p.name.clone()).collect();
    let (rest, routine) = parse_anon_sub_rest(
        r,
        params,
        param_defs,
        return_type,
        crate::ast::RoutineDeclarator::Sub,
    )?;
    if let Expr::AnonSubParams {
        return_type,
        custom_traits,
        ..
    } = &routine
    {
        crate::parser::heredoc_timing::check_routine(
            input,
            rest,
            return_type.as_deref(),
            custom_traits,
        )?;
    }
    Ok((rest, routine))
}
