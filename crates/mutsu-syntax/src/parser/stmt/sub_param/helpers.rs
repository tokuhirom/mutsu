use crate::ast::{Expr, ParamDef};
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

/// Fold a parenthesised pointy parameter list into what `-> (...)` actually
/// declares.
///
/// In Raku `-> ($a, $b)` is ONE parameter that binds a single argument and
/// unpacks it -- not two parameters, which is `-> $a, $b`. A lone *named*
/// sub-parameter is a destructure too: `-> (:$k)` pulls the `k` key out of the
/// one argument it is handed, where `-> :$k` declares a named parameter the
/// caller must pass.
///
/// A lone positional (`-> ($a)`) is a destructure as well: rakudo binds the
/// one argument and unpacks it (`-> ($x) { }` called with `21` dies "Cannot
/// unpack or Capture").
pub fn fold_parenthesised_pointy_params(sub_params: Vec<ParamDef>) -> Vec<ParamDef> {
    if sub_params.is_empty() {
        sub_params
    } else {
        vec![ParamDef::destructure(sub_params, false)]
    }
}

/// Helper to construct a default ParamDef with only required fields.
pub fn make_param(name: String) -> ParamDef {
    ParamDef::blank(name)
}

/// Build an `X::Parameter::AfterDefault` error for a trait or post-constraint
/// that appears after the parameter's default value (e.g. `$x = 60 is rw` or
/// `$x = 60 where Int`). `kind` is `"trait"` or `"post constraint"`; `modifier`
/// is the offending source fragment (`is rw`, `where Int`); `default` is the
/// default value source (`60`).
pub fn after_default_error(kind: &str, modifier: &str, default: &str) -> PError {
    let msg = format!(
        "The {kind} '{modifier}' came after the default value.  Did you mean: ...{modifier} = {default} ?"
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    attrs.insert(
        "type",
        crate::ast::compile_error::ErrAttr::str(kind.to_string()),
    );
    attrs.insert(
        "modifier",
        crate::ast::compile_error::ErrAttr::str(modifier.to_string()),
    );
    attrs.insert(
        "default",
        crate::ast::compile_error::ErrAttr::str(default.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Parameter::AfterDefault"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// The default of a parameter: rakudo's `EXPR('i=')`, an expression tighter
/// than item assignment, so `sub f($x = 1 ... 5)` and `sub f($x = 1 => 2)` are
/// malformed.
// Cost: O(n), n = length of the expression.
pub fn parse_param_default_expr(input: &str) -> PResult<'_, Expr> {
    let _guard = ParamDefaultGuard::enter();
    // `sub f($a = ) { }`: rakudo stops in front of the `=`.
    if input.is_empty() || input.starts_with([')', ';', ']']) {
        let mut error = PError::malformed("parameter", input);
        error.remaining_len = Some(input.len() + crate::parser::primary::gap_before(input) + 1);
        return Err(error);
    }
    if let Some(refused) = crate::parser::dangling_prefix::error_at(input, 0) {
        return Err(refused);
    }
    match crate::parser::expr::tighter_than_assignment(input) {
        // The expression's own compile error says what is wrong with it.
        Err(error) if !error.is_fatal() => {
            if let Some(refused) = crate::parser::broken_list::of_failure(error, input) {
                return Err(refused);
            }
        }
        // `sub f($a = 1 +) { }`.
        Ok((rest, _)) if crate::parser::stmt::dangling_infix(rest.trim_start()).is_some() => {
            let refused = crate::parser::broken_list::after_term(rest);
            return Err(refused.unwrap_or_else(|| PError::expected("parameter default expression")));
        }
        read => return read,
    }
    if let Some(after_my) = input.strip_prefix("my ")
        && let Ok((rest, expr)) = crate::parser::expr::tighter_than_assignment(after_my)
    {
        return Ok((rest, expr));
    }
    Err(PError::expected("parameter default expression"))
}

thread_local! {
    static PARAM_DEFAULT_DEPTH: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

/// Marks a parameter default expression as being parsed. In a signature,
/// `-->` is the return-type arrow, so `:$clone = True-->Foo` ends the
/// default at `True` instead of reading a postfix `--` followed by `>`.
struct ParamDefaultGuard;

impl ParamDefaultGuard {
    fn enter() -> Self {
        PARAM_DEFAULT_DEPTH.with(|d| d.set(d.get() + 1));
        ParamDefaultGuard
    }
}

impl Drop for ParamDefaultGuard {
    fn drop(&mut self) {
        PARAM_DEFAULT_DEPTH.with(|d| d.set(d.get().saturating_sub(1)));
    }
}

/// Whether a parameter default expression is being parsed (see
/// [`ParamDefaultGuard`]).
pub fn in_param_default() -> bool {
    PARAM_DEFAULT_DEPTH.with(|d| d.get() > 0)
}

pub fn is_anonymous_sigil_param(param: &ParamDef) -> bool {
    matches!(
        param.name.as_str(),
        "__ANON_STATE#" | "__ANON_ARRAY__" | "__ANON_HASH__" | "__ANON_CODE__"
    )
}

pub fn starts_with_sigil_param(input: &str) -> bool {
    matches!(input.as_bytes().first(), Some(b'$' | b'@' | b'%' | b'&'))
}

/// The optional tail a parameter may carry after a destructuring sub-signature:
/// `is` traits, a `where` post-constraint, and a default value.
pub struct SubsigTail {
    pub traits: Vec<String>,
    pub trait_args: Vec<(String, Expr)>,
    pub where_constraint: Option<Box<Expr>>,
    pub default: Option<Expr>,
}

impl SubsigTail {
    /// Set what the tail says on the parameter it follows.
    // Cost: O(1).
    pub fn apply(self, p: &mut ParamDef) {
        p.traits = self.traits;
        p.trait_args = self.trait_args;
        p.where_constraint = self.where_constraint;
        p.default = self.default;
    }
}

/// Parse whatever follows a parameter's sub-signature.
///
/// A parameter may carry a sub-signature *and* a post-constraint at once —
/// `sub f($x ($a, $b) where { ... })`, `:$x! (*@a) where { ... }` — with the
/// `where` testing the parameter's own value while the sub-signature unpacks it.
/// Each sub-signature branch in `param_inner` used to stop after its `is` trait
/// loop, so the `where` was left unconsumed and the signature failed to parse at
/// the closing paren. Sharing one tail parser keeps the four branches (bare
/// `(...)`, `$x (...)`, `&cb (...)`, `@a [...]`) in step.
pub fn parse_subsig_tail(input: &str) -> PResult<'_, SubsigTail> {
    use crate::parser::helpers::ws;

    let (rest, (traits, trait_args)) = param_traits(input)?;
    let (rest, where_constraint) = if let Some(r) = super::super::keyword("where", rest) {
        let (r, _) = ws(r)?;
        let (r, constraint) = super::where_constraint::parse_where_constraint_expr(r)?;
        (r, Some(Box::new(constraint)))
    } else {
        (rest, None)
    };
    let (rest, _) = ws(rest)?;
    let (rest, default) = if rest.starts_with('=') && !rest.starts_with("==") {
        let (r, _) = ws(&rest[1..])?;
        let (r, expr) = crate::parser::expr::expression(r)?;
        (r, Some(expr))
    } else {
        (rest, None)
    };
    Ok((
        rest,
        SubsigTail {
            traits,
            trait_args,
            where_constraint,
            default,
        },
    ))
}

/// Refuses a `!`, `?` or trait behind the sub-signature `rest` follows
/// (`$x ($a) is copy`): a variable's marker and traits come before its parts.
// Cost: O(n), n = length of the white space.
pub fn refuse_after_sub_signature(rest: &str) -> Result<(), PError> {
    let (after, _) = crate::parser::helpers::ws(rest)?;
    let trait_follows = ["is", "will", "does"]
        .iter()
        .any(|word| super::super::keyword(word, after).is_some());
    if !trait_follows && !after.starts_with(['!', '?']) {
        return Ok(());
    }
    Err(PError::malformed("parameter", rest))
}

/// A parameter's trait names and the arguments of the traits that take one.
pub type ParamTraits = (Vec<String>, Vec<(String, crate::ast::Expr)>);

/// The traits of a parameter (`is copy is mine(5)`, `will complain { … }`),
/// with the arguments of the ones that take one, and the space around them.
// Cost: O(n), n = length of the traits.
pub fn param_traits(input: &str) -> PResult<'_, ParamTraits> {
    use crate::parser::helpers::{ws, ws1};
    let (mut rest, _) = ws(input)?;
    let mut traits = Vec::new();
    let mut args = Vec::new();
    loop {
        if let Some(r) = super::super::keyword("is", rest) {
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(r)?;
            let (r, _) = ws1(r)?;
            let (r, name) = super::super::ident(r)?;
            let (r, arg) = super::super::sub::param_trait_argument(r)?;
            if let Some(arg) = arg {
                args.push((name.clone(), arg));
            }
            traits.push(name);
            rest = ws(r)?.0;
        } else if let Some((r, block)) = super::super::will_complain::clause(rest, "a parameter")? {
            let (name, block) = crate::ast::will_complain::entry(block);
            traits.push(name.clone());
            args.push((name, block));
            rest = r;
        } else if let Some((r, phase, block)) = super::super::sub::will_trait(rest)? {
            let (name, block) = crate::ast::routine_trait::will_entry(&phase, block);
            traits.push(name.clone());
            args.extend(block.map(|block| (name, block)));
            rest = ws(r)?.0;
        } else if let Some((r, name, role)) = super::super::sub::does_clause(rest)? {
            let (name, role) = crate::ast::routine_trait::does_entry(name, role);
            traits.push(name.clone());
            args.extend(role.map(|role| (name, role)));
            rest = ws(r)?.0;
        } else {
            return Ok((rest, (traits, args)));
        }
    }
}

/// The `is` traits and `where` clause that may come BETWEEN a parameter's
/// variable and its destructuring sub-signature. Rakudo's parameter grammar is
/// `param_var trait* post_constraint*`, where a post-constraint is either a
/// `where` clause or a `(...)` / `[...]` sub-signature, so both
/// `@command is copy [$cmd, *@args]` (Proc::Feed) and
/// `:$fuzzed! where Map|List (:$returns, :&test)` (Test::Fuzz) unpack the
/// argument. Returns `None` -- consuming nothing -- unless a sub-signature
/// actually follows; the ordinary trait/where/default parse then runs as before.
pub fn parse_pre_subsig_constraints(input: &str) -> PResult<'_, Option<SubsigTail>> {
    use crate::parser::helpers::ws;
    let (rest, (traits, trait_args)) = match param_traits(input) {
        Ok(read) => read,
        Err(e) if e.is_fatal() => return Err(e),
        Err(_) => return Ok((input, None)),
    };
    let (rest, where_constraint) = if let Some(r) = super::super::keyword("where", rest) {
        let Ok((r, _)) = ws(r) else {
            return Ok((input, None));
        };
        match super::where_constraint::parse_where_constraint_expr(r) {
            Ok((r, constraint)) => (r, Some(Box::new(constraint))),
            Err(_) => return Ok((input, None)),
        }
    } else {
        (rest, None)
    };
    if traits.is_empty() && where_constraint.is_none() {
        return Ok((input, None));
    }
    let (rest, _) = ws(rest)?;
    if !(rest.starts_with('(') || rest.starts_with('[')) {
        return Ok((input, None));
    }
    Ok((
        rest,
        Some(SubsigTail {
            traits,
            trait_args,
            where_constraint,
            default: None,
        }),
    ))
}

/// Fold the constraints [`parse_pre_subsig_constraints`] read before a
/// sub-signature into the parameter built after it.
pub fn merge_pre_subsig_constraints(p: &mut ParamDef, pre: Option<SubsigTail>) {
    let Some(pre) = pre else { return };
    let mut traits = pre.traits;
    traits.append(&mut p.traits);
    p.traits = traits;
    let mut trait_args = pre.trait_args;
    trait_args.append(&mut p.trait_args);
    p.trait_args = trait_args;
    if p.where_constraint.is_none() {
        p.where_constraint = pre.where_constraint;
    }
}

/// An anonymous parameter that is nothing but a type — `multi infix:<->(e1, e2)`,
/// `sub f(Int)`, `multi prefix:<-->(::?CLASS)` — together with the `is` traits and
/// `where` clause it may still carry. `input` starts right after the type.
pub fn type_only_param(
    input: &str,
    type_constraint: String,
    named: bool,
    slurpy: bool,
) -> PResult<'_, ParamDef> {
    use crate::parser::helpers::ws;
    let mut p = ParamDef::type_only();
    p.type_constraint = Some(type_constraint);
    p.named = named;
    p.slurpy = slurpy;
    let (mut r, (param_traits, param_trait_args)) = param_traits(input)?;
    p.traits = param_traits;
    p.trait_args = param_trait_args;
    if let Some(r2) = crate::parser::stmt::keyword("where", r) {
        let (r2, _) = ws(r2)?;
        let (r2, constraint) = super::where_constraint::parse_where_constraint_expr(r2)?;
        p.where_constraint = Some(Box::new(constraint));
        r = r2;
    }
    if r.starts_with('=') && !r.starts_with("==") && !r.starts_with("=>") {
        let (r2, _) = ws(&r[1..])?;
        let (r2, default) = parse_param_default_expr(r2)?;
        p.default = Some(default);
        r = r2;
    }
    Ok((r, p))
}

/// A literal-value parameter (`multi sub foo(0)`, `foo(-١)`, `foo(Inf)`, `foo("x")`).
///
/// Two passes, because the two grammars disagree about `-->`. The broad pass runs the
/// full expression parser, which is what recognizes every literal spelling mutsu
/// supports; but nothing stops its postfix layer from lexing the `--` of a signature's
/// `-->` onto the literal it just read, so `norm(M:D: 'column-sum'--> Numeric)`
/// (Math::Matrix, #7954) came back as `('column-sum'--) > Numeric` — not a literal, and
/// the whole parameter list then failed. The narrow pass is the literal-parameter
/// grammar itself: an optional sign and one primary term, matching exactly what
/// [`literal_value_from_expr`](crate::parser::stmt::sub::literal_value_from_expr)
/// accepts. It structurally cannot reach an infix or postfix operator, so the `-->`
/// survives for the caller to read.
/// Whether `rest` starts a parameter a literal value written before it
/// constrains: a named (`:$m`) or positional (`$x`, `@a`) variable.
// Cost: O(1).
pub fn literal_constrains_param(rest: &str) -> bool {
    let r = rest.strip_prefix(':').unwrap_or(rest);
    let mut chars = r.chars();
    matches!(chars.next(), Some('$' | '@' | '%' | '&'))
        && chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// The kind of parameter a slurpy marker with an `@` or `%` sigil at `input`
/// makes, as `X::Parameter::TypedSlurpy` names it.
// Cost: O(1).
pub fn array_or_hash_slurpy(input: &str) -> Option<&'static str> {
    let r = input
        .strip_prefix("**")
        .or_else(|| input.strip_prefix(['*', '+']))?;
    match r.chars().next()? {
        '@' => Some("positional"),
        '%' => Some("named"),
        _ => None,
    }
}

/// The type of a parameter that is the literal `value`.
// Cost: O(1).
pub fn literal_param_type(value: &crate::ast::Literal) -> Option<&'static str> {
    use crate::ast::LitView;
    Some(match value.view() {
        LitView::Int(_) | LitView::BigInt(_) => "Int",
        LitView::Num(_) => "Num",
        LitView::Rat(..) | LitView::FatRat | LitView::BigRat => "Rat",
        LitView::Str(_) => "Str",
        LitView::Bool(_) => "Bool",
        LitView::Complex(..) => "Complex",
        _ => return None,
    })
}

/// The literal a term constant `name` holds: the program's own, or a core
/// numeric constant no declaration shadows.
// Cost: O(s), s = open scopes.
pub fn constant_literal(name: &str) -> Option<crate::ast::Literal> {
    use crate::parser::stmt::simple;
    if let Some(value) = simple::lookup_literal_constant(name) {
        return Some(value);
    }
    let value = match name {
        "Inf" => f64::INFINITY,
        "NaN" => f64::NAN,
        "pi" | "\u{03C0}" => std::f64::consts::PI,
        "tau" | "\u{03C4}" => std::f64::consts::TAU,
        "e" | "\u{1D452}" => std::f64::consts::E,
        _ => return None,
    };
    let shadowed = simple::binds_term_name(name);
    (!shadowed).then(|| crate::ast::Literal::num(value))
}

/// Read what may follow a literal parameter's value into `p`: traits, a `where`
/// clause and a default (`1 is copy where 2 = 1`).
// Cost: O(n), n = length of the clauses.
pub fn literal_param_tail<'a>(input: &'a str, p: &mut ParamDef) -> Result<&'a str, PError> {
    let (rest, (traits, args)) = param_traits(input)?;
    p.traits = traits;
    p.trait_args = args;
    let (rest, constraint) = super::where_constraint::parse_optional_where(rest)?;
    p.where_constraint = constraint;
    if starts_param_default(rest) {
        let (rest, _) = crate::parser::helpers::ws(&rest[1..])?;
        let (rest, default) = parse_param_default_expr(rest)?;
        p.default = Some(default);
        return Ok(rest);
    }
    Ok(rest)
}

/// Whether `rest` starts a parameter's default value.
// Cost: O(1).
pub fn starts_param_default(rest: &str) -> bool {
    rest.starts_with('=') && !rest.starts_with("==") && !rest.starts_with("=>")
}

/// What follows a bare `+` at `input`: the anonymous slurpy parameter of the
/// one-argument rule. `None` when the `+` belongs to a name or a value.
// Cost: O(w), w = white space behind the `+`.
pub fn after_bare_plus(input: &str) -> Option<&str> {
    let after = input.strip_prefix('+')?;
    let tail = after.trim_start();
    let ends = tail.is_empty()
        || tail.starts_with([')', ',', ';', '{', ']'])
        || tail.starts_with("-->")
        || starts_param_default(tail)
        || (tail.len() < after.len()
            && ["where", "is"]
                .iter()
                .any(|word| crate::parser::stmt::keyword(word, tail).is_some()));
    ends.then_some(after)
}

pub fn parse_literal_param_value(input: &str) -> Option<(&str, crate::ast::Literal)> {
    fn finish<'a>(lit_rest: &'a str, expr: &Expr) -> Option<(&'a str, crate::ast::Literal)> {
        let v = crate::parser::stmt::sub::literal_value_from_expr(expr)?;
        let (after_lit, _) = crate::parser::helpers::ws(lit_rest).ok()?;
        // `5 +`: as in Rakudo, the literal alone is the parameter.
        if let Some(after) = after_bare_plus(after_lit) {
            let (after, _) = crate::parser::helpers::ws(after).ok()?;
            return (!starts_param_default(after)).then_some((after, v));
        }
        let at_param_end = after_lit.starts_with([')', ',', ';', ']', '{'])
            || after_lit.starts_with("-->")
            || after_lit.is_empty()
            // `1 where 1`, `1 = 1` (#23182).
            || crate::parser::stmt::keyword("where", after_lit).is_some()
            || starts_param_default(after_lit)
            // `1 is copy` (#23261).
            || crate::parser::stmt::keyword("is", after_lit).is_some()
            // The literal constrains the parameter that follows it
            // (`'multi' :$multiness!`, #20466).
            || (after_lit.len() < lit_rest.len() && literal_constrains_param(after_lit));
        at_param_end.then_some((after_lit, v))
    }
    // `$?LINE` has a value the parser knows, but as a parameter it is a
    // variable with a twigil no parameter takes.
    if matches!(input.as_bytes(), [b'$' | b'@' | b'%' | b'&', b'?', c, ..] if c.is_ascii_alphabetic())
    {
        return None;
    }
    if let Ok((lit_rest, lit_expr)) = crate::parser::expr::expression(input)
        && let Some(found) = finish(lit_rest, &lit_expr)
    {
        return Some(found);
    }
    let (signed, sign) = match input.as_bytes().first() {
        Some(b'-') => (&input[1..], Some(crate::token_kind::TokenKind::Minus)),
        Some(b'+') => (&input[1..], Some(crate::token_kind::TokenKind::Plus)),
        _ => (input, None),
    };
    let (lit_rest, term) = crate::parser::primary::primary(signed).ok()?;
    let expr = match sign {
        Some(op) => Expr::Unary {
            op,
            expr: Box::new(term),
            word: false,
        },
        None => term,
    };
    finish(lit_rest, &expr)
}

/// Returns (rest, required, optional_marker).
/// `!` → required=true, optional_marker=false
/// `?` → required=false, optional_marker=true
/// neither → required=false, optional_marker=false
pub fn parse_required_suffix(input: &str) -> (&str, bool, bool) {
    if let Some(rest) = input.strip_prefix('!') {
        (rest, true, false)
    } else if let Some(rest) = input.strip_prefix('?') {
        (rest, false, true)
    } else {
        (input, false, false)
    }
}

/// An anonymous `$` parameter is read by the bare-`$` term parser, which mints
/// an anonymous `state` variable of the enclosing block. A parameter is no such
/// variable: forget that name, so a routine whose signature (or a nested pointy
/// block's: `.tap(-> $ { ... })`) has one does not declare a phantom `state`.
/// Anonymous states of a default expression stay. `before` is the scope's
/// anonymous-state count taken before the parameter was parsed.
///
/// A pointy block's anonymous `%` / `@` parameter (`-> % ( :@rgb ) { }`) is
/// read by the bare-`%` / bare-`@` term parser the same way, and its minted
/// name is forgotten too (#22022).
// Cost: O(k), k = anonymous states the parameter's parse recorded.
pub fn forget_anonymous_param_state(before: usize, p: &crate::ast::ParamDef) {
    let minted_prefix = match p.name.as_str() {
        "__ANON_STATE#" => None,
        crate::ast::ANON_HASH_PARAM => Some("%__ANON_HASH_"),
        crate::ast::ANON_ARRAY_PARAM => Some("@__ANON_ARRAY_"),
        _ => return,
    };
    let mut minted = crate::parser::stmt::simple::current_scope_anon_state_names_from(before);
    let own = match minted_prefix {
        None => (!minted.is_empty()).then_some(0),
        Some(prefix) => minted.iter().position(|name| name.starts_with(prefix)),
    };
    let Some(own) = own else {
        return;
    };
    minted.remove(own);
    crate::parser::stmt::simple::truncate_current_scope_anon_states(before);
    for name in &minted {
        crate::parser::stmt::simple::record_anon_state_name(name);
    }
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take_cell(&PARAM_DEFAULT_DEPTH, 0);
}
