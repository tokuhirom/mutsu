use super::super::super::expr::expression;
use super::super::super::helpers::{ws, ws1};
use super::super::super::parse_result::{PError, PResult, opt_char, parse_char, take_while1};
use super::super::assign::{parse_assign_expr_or_comma, parse_compound_assign_op};
use super::super::{ident, keyword};
use super::handles::parse_handle_specs;
use super::helpers::{shaped_array_new_expr, shaped_array_new_with_data_expr};
use super::method_decl_body;
use super::parse_decl_type_constraint;
use super::refused_variable::{refuse_match_variable, refuse_reserved_shape};
use crate::ast::attr_trait::AttrTrait;
use crate::ast::{Expr, Stmt};
use crate::symbol::Symbol;

use super::super::sub::parse_type_constraint_expr;

/// Parse parenthesized list form of `has`: `has ($a, $.b, $!c)`,
/// `has Int ($a, $.b, $!c)` or `has (Int $!a, Str $.b is default("x") = "y")`.
/// Each member is an attribute declaration of its own, without the `has`.
/// Builds the typed `ParsedStmt::AttributeGroup` over the listed `HasDecl` statements.
fn has_decl_list<'a>(
    input: &'a str,
    group_type: Option<(String, Option<String>)>,
    is_embedded: bool,
) -> PResult<'a, Stmt> {
    let (mut rest, _) = parse_char(input, '(')?;
    let mut stmts = Vec::new();
    // Where each attribute's name is written, for the worries about its traits.
    let mut declared = Vec::new();
    loop {
        let (r, _) = ws(rest)?;
        rest = r;
        if let Some(after) = rest.strip_prefix(')') {
            rest = after;
            break;
        }
        let (r, member) = attribute(rest, rest, is_embedded, Place::Member(group_type.as_ref()))?;
        crate::parser::decl_doc::attach_listed_attribute(rest, r, &member);
        declared.push(rest);
        stmts.push(member);
        let (r, _) = ws(r)?;
        rest = match r.strip_prefix(',') {
            Some(after) => after,
            // `has ($.a; $.b)`: a signature's other separator.
            None if r.starts_with(';') && !r.starts_with(";;") => &r[1..],
            None if r.starts_with(')') => r,
            None => return Err(PError::expected_at("',' or ')' in has list", r)),
        };
    }
    let list_end = rest;
    let (mut rest, _) = ws(rest)?;

    // Parse optional traits on grouped has declaration: `is rw`, `is default(expr)`, etc.
    loop {
        let (r, _) = ws(rest)?;
        if let Some(r) = keyword("is", r)
            && let Ok((r, _)) = ws1(r)
        {
            if let Some(r) = keyword("rw", r) {
                // Apply `is rw` to all attributes in the list
                for (stmt, declared) in stmts.iter_mut().zip(&declared) {
                    if let Stmt::HasDecl {
                        is_rw, trait_order, ..
                    } = stmt
                    {
                        if std::mem::replace(is_rw, true) {
                            super::duplicate_trait::warn("rw", declared);
                        }
                        trait_order.push(AttrTrait::Rw);
                    }
                }
                rest = r;
            } else if let Some(r) = keyword("readonly", r) {
                // Apply `is readonly` to all attributes in the list
                for (stmt, declared) in stmts.iter_mut().zip(&declared) {
                    if let Stmt::HasDecl {
                        is_readonly,
                        trait_order,
                        ..
                    } = stmt
                    {
                        if std::mem::replace(is_readonly, true) {
                            super::duplicate_trait::warn("readonly", declared);
                        }
                        trait_order.push(AttrTrait::Readonly);
                    }
                }
                rest = r;
            } else if let Some(r) = keyword("default", r) {
                let written = super::default_trait::written_trait(r)?;
                let (after, default_expr) = super::default_trait::attribute_argument(
                    r,
                    declared.first().copied().unwrap_or(rest),
                )?;
                // Apply the default to all attributes in the list
                for (stmt, declared) in stmts.iter_mut().zip(&declared) {
                    if let Stmt::HasDecl {
                        default,
                        is_default,
                        default_is_trait,
                        trait_order,
                        ..
                    } = stmt
                    {
                        *default = Some(default_expr.clone());
                        if is_default.replace(default_expr.clone()).is_some() {
                            super::duplicate_trait::warn("default", declared);
                        }
                        *default_is_trait = true;
                        trait_order.push(written);
                    }
                }
                rest = after;
            } else {
                break;
            }
        } else {
            break;
        }
    }

    let (after, _) = ws(rest)?;
    let assigns = after.starts_with(".=")
        || after.starts_with('=') && !after.starts_with("==") && !after.starts_with("=>");
    if assigns && !after.starts_with("=:=") {
        return Err(PError::comp_adhoc_at(
            "Cannot assign to a list of 'has' scoped declarations".to_string(),
            input,
        ));
    }

    crate::parser::decl_doc::note_declared_list(input, list_end, rest, None, false);
    let (rest, _) = opt_char(rest, ';');
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_total(
            crate::ast::parsed::ParsedStmt::AttributeGroup {
                common_type: group_type.map(|(name, smiley)| match smiley {
                    Some(smiley) => format!("{name}:{smiley}"),
                    None => name,
                }),
                members: stmts,
            },
        ),
    ))
}

/// rakudo's `X::Declaration::Scope`: `scope` does not apply to a `decl`.
// Cost: O(1).
fn scope_error(scope: &str, decl: &str) -> PError {
    let text = |s: &str| crate::ast::compile_error::ErrAttr::str(s.to_string());
    let message = format!("Cannot use '{scope}' with {decl} declaration");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert("scope", text(scope));
    attrs.insert("declaration", text(decl));
    attrs.insert("message", text(&message));
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Declaration::Scope"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(ex))
}

/// Refuses `anon $x` and `anon Int $x`, given the source after `anon`: a
/// variable has no anonymous declaration.
// Cost: O(n), n = the length of the type name.
pub fn refuse_anon_variable(rest: &str) -> Result<(), PError> {
    let is_variable = |source: &str| {
        source
            .strip_prefix(['$', '@', '%', '&'])
            .is_some_and(|name| name.starts_with(|c: char| c.is_alphabetic() || c == '_'))
    };
    let after_type = crate::parser::stmt::qualified_ident(rest)
        .and_then(|(after, _)| ws(after))
        .map_or(rest, |(after, _)| after);
    if is_variable(rest) || is_variable(after_type) {
        return Err(scope_error("anon", "variable"));
    }
    Ok(())
}

/// Detect `<scope> <declaration>` combinations that are illegal in Raku, e.g.
/// `has sub`, `has package`. Returns a fatal `X::Declaration::Scope` (or
/// `X::Declaration::Scope::Multi` for `multi`) parse error when `rest` begins
/// with such a declarator keyword.
pub(in crate::parser::stmt) fn scope_declaration_error(scope: &str, rest: &str) -> Option<PError> {
    // `proto` is reported by Rakudo as a `sub` declaration.
    const DECLARATORS: &[(&str, &str)] = &[
        ("sub", "sub"),
        ("proto", "sub"),
        ("package", "package"),
        ("class", "class"),
        ("module", "module"),
        ("role", "role"),
        ("grammar", "grammar"),
        ("constant", "constant"),
        ("subset", "subset"),
        ("enum", "enum"),
    ];

    if keyword("multi", rest).is_some() {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "scope",
            crate::ast::compile_error::ErrAttr::str(scope.to_string()),
        );
        let message = format!("Cannot use '{}' with a multi declaration", scope);
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Declaration::Scope::Multi"),
            attrs,
        );
        return Some(PError::fatal_with_exception(message, Box::new(ex)));
    }

    for (kw, decl) in DECLARATORS {
        if keyword(kw, rest).is_some() {
            return Some(scope_error(scope, decl));
        }
    }

    None
}

/// If `tc` is a coercion type constraint (`Int()`, `Int(Str)`), return its
/// target type name (`Int`).
fn coercion_target_type(tc: &str) -> Option<&str> {
    crate::type_smiley::split_coercion(tc).map(|(target, _)| target)
}

/// Raku spells a no-argument coercion type as `Type(Any)` in declaration
/// metadata, even when the source uses the shorter `Type()` form.
fn normalize_empty_coercion_type(tc: String) -> String {
    crate::type_smiley::name_empty_coercions(tc)
}

/// The auto-default for an uninitialized typed scalar attribute: the
/// declared type's own type object, except a native type (`int`, `num`,
/// `str`, ...) which defaults to zero/empty, and a coercion type (`Int()`)
/// which defaults to its *target* type object rather than a bareword of the
/// whole coercion spec. Shared by the single-attribute `has $.x` path and the
/// parenthesized list form `has T ($.x, $.y)`, where an explicit `= EXPR` in
/// the list is parsed but ignored (rakudo does the same), so a listed
/// attribute needs this same auto-default rather than staying uninitialized.
pub fn auto_default_expr_for_type(tc: &str) -> Expr {
    if tc == "::?CLASS" {
        Expr::Var("?CLASS".to_string())
    } else if tc == "::?ROLE" {
        Expr::Var("?ROLE".to_string())
    } else if let Some(target) = coercion_target_type(tc) {
        Expr::BareWord(target.to_string())
    } else {
        match tc {
            "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8" | "uint16"
            | "uint32" | "uint64" | "byte" | "atomicint" => {
                Expr::Literal(crate::ast::Literal::int(0))
            }
            "num" | "num32" | "num64" => Expr::Literal(crate::ast::Literal::num(0.0)),
            "str" => Expr::Literal(crate::ast::Literal::str("".to_string())),
            _ => Expr::BareWord(crate::type_smiley::name_empty_coercions(tc.to_string())),
        }
    }
}

/// The implicit default of a typed attribute with no initializer: only a scalar
/// that is not `is required` has one -- its type object (a native type's zero,
/// an `is box_target` attribute's allocated body). A typed `@` / `%` attribute
/// is an empty container of that element type instead. Shared by the parser and
/// RakuAST lowering.
// Cost: O(|tc|).
pub fn attribute_type_seed(
    sigil: char,
    tc: &str,
    is_required: bool,
    is_box_target: bool,
) -> Option<Expr> {
    if sigil != '$' || is_required {
        return None;
    }
    Some(if is_box_target {
        box_target_default_expr(tc)
    } else {
        auto_default_expr_for_type(tc)
    })
}

/// The seed of an `is box_target` attribute declared with type `tc`.
///
/// MoarVM inlines the box target's body into the object, so the object is
/// created with that body already allocated: upstream NativeCall's
/// `has Callsite $!call is box_target` reads back as a concrete `Callsite`
/// before anything is built. A native type keeps its zero seed; a class type
/// is allocated by its REPR (`Type.CREATE`, no `BUILD`), once per object.
fn box_target_default_expr(tc: &str) -> Expr {
    match auto_default_expr_for_type(tc) {
        Expr::BareWord(type_name) => Expr::MethodCall {
            target: Box::new(Expr::BareWord(type_name)),
            name: Symbol::intern("CREATE"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        },
        seed => seed,
    }
}

/// Whether a `HAS`-scoped attribute of this declared type inlines nothing.
///
/// `HAS` exists to store a member *by value* inside the enclosing struct, which
/// only means something for a type C holds by value: another `CStruct`, a
/// `CUnion`, a `CArray`. A native scalar is already stored inline by a plain
/// `has`, so rakudo accepts the declaration and warns "Useless use of HAS scope
/// on `<type>` typed attribute." rather than failing — and so does mutsu.
///
/// The declared name may be written qualified (`NativeCall::Types::bool`), so
/// the match is on its last `::` component.
fn is_native_scalar_type(type_constraint: &str) -> bool {
    matches!(
        type_constraint
            .rsplit("::")
            .next()
            .unwrap_or(type_constraint),
        "int8"
            | "int16"
            | "int32"
            | "int64"
            | "int"
            | "long"
            | "longlong"
            | "uint8"
            | "uint16"
            | "uint32"
            | "uint64"
            | "uint"
            | "ulong"
            | "ulonglong"
            | "byte"
            | "size_t"
            | "ssize_t"
            | "num32"
            | "num64"
            | "num"
            | "bool"
    )
}

/// Parse `has` attribute declaration.
pub(in crate::parser::stmt) fn has_decl(input: &str) -> PResult<'_, Stmt> {
    let place = if super::has_tail::is_term_at(input) {
        Place::Term
    } else {
        Place::Statement
    };
    // `HAS` is NativeCall's *embedded* attribute declarator: the same
    // declaration syntax as `has`, but the member's storage is inlined into the
    // enclosing `is repr('CStruct')` class instead of being a pointer to it
    // (`HAS gsl_vector $.vector` in `Math::Libgsl::Raw::Matrix`). Without it the
    // line parsed as a call to a function named `HAS`, so the whole module
    // failed to load.
    let (scope_kw, is_embedded) = if keyword("has", input).is_some() {
        ("has", false)
    } else {
        ("HAS", true)
    };
    let rest = keyword(scope_kw, input).ok_or_else(|| PError::expected("has declaration"))?;
    let (rest, _) = ws1(rest)?;
    super::super::sub_param::refuse_unknown_pseudo_type(rest)?;

    // `has` cannot be used as the scope for a routine/package-style declaration.
    // `has sub`, `has package`, `has class`, etc. are X::Declaration::Scope.
    // (`has method`/`has submethod` are valid and not rejected here.)
    if let Some(err) = scope_declaration_error(scope_kw, rest) {
        return Err(err);
    }
    // `has method m() { ... }` is an ordinary method declaration. Leaving the
    // `has` behind as a statement of its own was "Two terms in a row" (#10257).
    if !is_embedded {
        if keyword("method", rest).is_some() {
            return crate::parser::stmt::sub::method_decl(rest);
        }
        if keyword("submethod", rest).is_some() {
            return crate::parser::stmt::sub::submethod_decl(rest);
        }
    }

    // Handle parenthesized list form: has ($a, $.b, $!c), including a common
    // type constraint such as `has Int ($a, $.b)`.
    // This desugars into a Block containing multiple HasDecl statements.
    if rest.starts_with('(') {
        return has_decl_list(rest, None, is_embedded);
    }
    attribute(input, rest, is_embedded, place)
}

/// What an attribute declaration is written as.
#[derive(Clone, Copy)]
enum Place<'t> {
    /// A statement: a modifier and the terminator belong to it.
    Statement,
    /// The leading operand of an expression: the declaration alone.
    Term,
    /// A member of a parenthesized list (`has Int ($.a, $.b)`), with the
    /// list's type and its smiley: the next comma ends it.
    Member(Option<&'t (String, Option<String>)>),
}

/// One attribute declaration from its type on: `rest` follows the declarator,
/// which starts at `input`.
fn attribute<'a>(
    input: &'a str,
    rest: &'a str,
    is_embedded: bool,
    place: Place<'_>,
) -> PResult<'a, Stmt> {
    let term = !matches!(place, Place::Statement);
    let member = matches!(place, Place::Member(_));

    // Optional type constraint.
    let (rest, type_constraint, type_smiley) = {
        let saved = rest;
        if let Some((r, tc)) = parse_decl_type_constraint(rest) {
            let (r2, _) = ws(r)?;
            if !member && (r2.starts_with("method") || r2.starts_with("submethod")) {
                return has_type_method_decl(r2, &tc);
            }
            // `has foo(3)`: tight behind a type, the brackets hold the type it
            // coerces from, and it was not read as one.
            if r.starts_with('(') && !member {
                return Err(super::unreadable::unreadable_declaration("has", rest));
            }
            if r2.starts_with('(') && !member {
                super::unreadable::refuse_undeclared_type("has", rest)?;
            }
            if (r2.starts_with('(') && !member) || r2.starts_with(['$', '@', '%', '&']) {
                if crate::parser::stmt::sub_param::smiley_after_type_arguments(rest, r).is_some() {
                    return Err(super::my_decl::malformed_scope("has", rest));
                }
                crate::parser::stmt::sub_param::check_invalid_type_smiley(&tc, rest)?;
                // Extract smiley suffix and strip it for the type_constraint name
                let (base, smiley) = if let Some(b) = tc.strip_suffix(":D") {
                    (b.to_string(), Some("D".to_string()))
                } else if let Some(b) = tc.strip_suffix(":U") {
                    (b.to_string(), Some("U".to_string()))
                } else if let Some(b) = tc.strip_suffix(":_") {
                    (b.to_string(), Some("_".to_string()))
                } else {
                    (tc, None)
                };
                if r2.starts_with('(') {
                    return has_decl_list(r2, Some((base, smiley)), is_embedded);
                }
                (r2, Some(base), smiley)
            } else {
                (saved, None, None)
            }
        } else {
            (saved, None, None)
        }
    };
    // A member of a typed list has the list's type (rakudo refuses its own).
    let (type_constraint, type_smiley) = match (place, type_constraint) {
        (Place::Member(Some((name, _))), Some(own)) => {
            return Err(PError::fatal_at(
                format!("{own} not allowed here; variable list already declared with type {name}"),
                rest,
            ));
        }
        (Place::Member(Some((name, smiley))), None) => (Some(name.clone()), smiley.clone()),
        (_, own) => (own, type_smiley),
    };
    let mut type_constraint = type_constraint;
    let mut hash_key_type: Option<String> = None;
    let mut hash_key_type_expr = None;

    let declared = rest;
    if !rest.starts_with(['$', '@', '%', '&']) {
        return Err(if member || rest.starts_with("=>") {
            PError::expected("sigil ($, @, %, &)")
        } else {
            super::unreadable::unreadable_declaration(if is_embedded { "HAS" } else { "has" }, rest)
        });
    }
    refuse_match_variable(rest)?;
    super::refused_variable::refuse_nameless_attribute(rest, member)?;
    let sigil = rest.as_bytes().first().copied().unwrap_or(0);
    let (rest, _) = if sigil == b'$' || sigil == b'@' || sigil == b'%' || sigil == b'&' {
        (&rest[1..], ())
    } else {
        return Err(PError::expected("sigil ($, @, %, &)"));
    };

    // `has $!` and `has $/` declare an attribute named like the variable. Its
    // methods still read the variable.
    let special = match rest.as_bytes() {
        [mark @ (b'!' | b'/'), next @ ..]
            if sigil == b'$'
                && next
                    .first()
                    .is_none_or(|c| c.is_ascii_whitespace() || b";})=,".contains(c)) =>
        {
            Some(if *mark == b'!' { "!" } else { "/" })
        }
        _ => None,
    };

    // Check for public accessor marker '.'
    let (rest, is_public, is_alias) = if special.is_some() {
        (rest, false, false)
    } else if let Some(stripped) = rest.strip_prefix('.') {
        (stripped, true, false)
    } else if let Some(stripped) = rest.strip_prefix('!') {
        (stripped, false, false)
    } else {
        // No twigil: `has $x` creates a private attribute with an alias
        (rest, false, true)
    };

    // `has $.a'b`: an apostrophe joins the name's parts, as in any
    // identifier (#22962).
    let (rest, name) = match special {
        Some(name) => (&rest[1..], name),
        None => crate::parser::primary::var::parse_ident_with_hyphens(rest)?,
    };
    // An extended name (`has $.b:<x>`, App::Platform::Output's `$.box:<│>`),
    // canonicalized as a lexical's is (#20465). `has $.x: ARGLIST` keeps its
    // space after the colon, which no colonpair starts with.
    let (rest, name) = crate::parser::stmt::declared_name_colonpairs(rest, name.to_string())?;
    if !member {
        crate::parser::expr::precedence::term_adverb::refuse_signature(input, rest)?;
    }

    // A list of attributes is a signature: `has ($.a!, $.b?)`.
    let (rest, marked_required) = match rest.as_bytes().first() {
        Some(mark @ (b'!' | b'?')) if matches!(place, Place::Member(_)) => {
            (&rest[1..], *mark == b'!')
        }
        _ => (rest, false),
    };

    // `has $.x: ARGLIST` -- see `parse_colon_arglist`. When present, the rest
    // of this declaration is parsed from an empty statement (`;`) and the real
    // remainder is returned at the end.
    let (rest, colon_arglist) = if is_public && let Some((after, tail)) = parse_colon_arglist(rest)?
    {
        (";", Some((after, tail)))
    } else {
        (rest, None)
    };

    // Only a *scalar* `HAS` is useless: `HAS num32 @.mat[16] is CArray` is an
    // inline array of 16 native floats, which is exactly what HAS is for, and
    // rakudo does not warn about it either.
    if is_embedded
        && sigil == b'$'
        && let Some(tc) = type_constraint.as_deref()
        && is_native_scalar_type(tc)
    {
        crate::parser::add_parse_warning(
            format!(
                "Potential difficulties:\n    Useless use of HAS scope on {tc} typed attribute."
            ),
            crate::parser::primary::current_line_number(input),
        );
    }

    // Optional shaped-array declaration suffix: has @.a[3, 3]
    let (rest, shape_dims) = if sigil == b'@' && rest.starts_with('[') {
        super::shape_suffix::array_shape(rest)?
    } else {
        (rest, None)
    };

    // Optional object-hash key-type suffix: has %.a{Str:D}. Keep the key type
    // separate until all postfix `of` clauses have been parsed, just like a
    // lexical `my %h{Str:D}` (see my_decl.rs). Otherwise `Any{Str}` makes the
    // later `of Int` look like a duplicate value type and it is silently lost.
    let rest = if sigil == b'%'
        && let (after, Some(key_type)) = super::shape_suffix::hash_key_types(declared, rest)?
    {
        if let Some(subset_source) = key_type.strip_prefix("subset")
            && let Ok((remaining, subset_expr)) = super::inline_subset_term(subset_source)
            && remaining.trim().is_empty()
        {
            hash_key_type_expr = Some(Box::new(subset_expr));
        }
        hash_key_type = Some(key_type);
        after
    } else {
        rest
    };

    // A parenthesized suffix right after the name (`has Code %.behaviors(Str)`,
    // Test::Lab): rakudo accepts it on an attribute of any sigil and
    // discards it (`%.b(Int)` keeps the `Str(Any)` key type). It is still
    // parsed as an expression list, so its brackets and quotes balance
    // (#20552).
    // One without a twigil is refused as a lexical's.
    if is_alias || !rest.starts_with('(') {
        refuse_reserved_shape(declared, rest)?;
    }
    let rest = match rest.strip_prefix('(') {
        Some(inner) => super::attr_paren_suffix::end(inner)?,
        None => rest,
    };

    let (mut rest, _) = ws(rest)?;

    // `of` type constraint can appear before `is` traits: `has $.a of Int is rw`
    let mut trait_order: Vec<AttrTrait> = Vec::new();
    if type_constraint.is_none()
        && let Some(r) = keyword("of", rest)
        && let Ok((r, _)) = ws1(r)
        && let Some((r, tc)) = parse_type_constraint_expr(r)
    {
        let (r, _) = ws(r)?;
        type_constraint = Some(normalize_empty_coercion_type(tc));
        trait_order.push(AttrTrait::Of);
        rest = r;
    }

    // `is` traits (may have multiple: `is rw is required`)
    // Traits come before default value: `has $.x is rw = 42`
    let traits_start = rest;
    let mut is_rw = false;
    let mut is_readonly = false;
    let mut is_required: Option<Option<String>> = marked_required.then_some(None);
    let mut required_reason: Option<Box<Expr>> = None;
    let mut is_default_trait: Option<Expr> = None;
    let mut is_type: Option<String> = None;
    let mut deprecated_message: Option<String> = None;
    let mut is_built: Option<crate::ast::BuiltTrait> = None;
    let mut unknown_traits: Vec<(String, String, Option<Expr>)> = Vec::new();
    // `trait_order` holds the kinds of the traits in the order they were
    // written (`ast::attr_trait`).
    let mut handles = Vec::new();
    // The written term of each `handles` clause; `None` once a clause's
    // spelling is not one the term rebuilds the specs from.
    let mut handles_terms: Option<Vec<Expr>> = Some(Vec::new());
    // Attribute traits (`is`, `will`, `does`, `handles`, `of`) may appear in any order
    // and any number, e.g. `has $.x handles <a b> is required` (TAP). Loop over
    // all the trait kinds until a full pass consumes nothing more.
    loop {
        let trait_pass_start = rest.as_ptr();
        while let Some(r) = keyword("is", rest) {
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(r)?;
            let (r, _) = ws1(r)?;
            let (r, trait_name) = ident(r)?;
            // A localized trait word (`is lasīt-rakstīt`, an L10N role's
            // `trait-is2ast` map) names the canonical trait.
            let trait_name =
                crate::parser::stmt::simple::l10n_alias(&trait_name).unwrap_or(trait_name);
            // `is rw()`: an empty argument list is no argument (#22962).
            let r = match trait_name.as_str() {
                "rw" | "readonly" => r.strip_prefix("()").unwrap_or(r),
                _ => r,
            };
            // `is default` without its argument is a no-op, and so is no trait.
            let is_container_type = (sigil == b'@' || sigil == b'%')
                && super::helpers::names_attribute_container(&trait_name, r);
            trait_order.extend(match trait_name.as_str() {
                "rw" => Some(AttrTrait::Rw),
                "readonly" => Some(AttrTrait::Readonly),
                "default" => Some(super::default_trait::written_trait(r)?),
                "required" => Some(AttrTrait::Required),
                "DEPRECATED" => Some(AttrTrait::Deprecated),
                "built" => Some(AttrTrait::Built),
                _ if is_container_type => Some(AttrTrait::Type),
                _ => Some(AttrTrait::Custom),
            });
            if trait_name == "rw" {
                if std::mem::replace(&mut is_rw, true) {
                    super::duplicate_trait::warn("rw", declared);
                }
            } else if trait_name == "readonly" {
                if std::mem::replace(&mut is_readonly, true) {
                    super::duplicate_trait::warn("readonly", declared);
                }
            } else if trait_name == "default" {
                // `is default(expr)` — set the attribute's default value
                let (after, default_expr) = super::default_trait::attribute_argument(r, declared)?;
                if is_default_trait.replace(default_expr).is_some() {
                    super::duplicate_trait::warn("default", declared);
                }
                rest = after;
                continue;
            } else if trait_name == "required" {
                // An optional reason: `is required("reason")`, any quoting
                // (`‘reason’`, `q{reason}`) or expression (#22962).
                let (r_ws, _) = ws(r)?;
                if let Some(inner) = r_ws.strip_prefix('(') {
                    let (inner, _) = ws(inner)?;
                    let (after, reason) = expression(inner)?;
                    let (after, _) = ws(after)?;
                    let after = after
                        .strip_prefix(')')
                        .ok_or_else(|| PError::expected("closing paren in is required"))?;
                    // rakudo runs a trait's argument at compile time: a
                    // reason that is no constant string (`is required("x
                    // $y")`) is a `BEGIN` of it, run now when the loader
                    // takes it, else when the class is composed (#23015).
                    // Its text stays as the reason's spelling.
                    let text = constant_string(&reason).unwrap_or_else(|| {
                        let text = inner[..inner.len() - after.len() - 1].trim();
                        text.strip_prefix('"')
                            .and_then(|t| t.strip_suffix('"'))
                            .unwrap_or(text)
                            .to_string()
                    });
                    if constant_string(&reason).is_none() {
                        let target = super::default_trait::attribute_target(declared);
                        let run = || {
                            crate::parser::primary::ident::begin_value(
                                inner,
                                after,
                                vec![Stmt::Expr(reason)],
                                true,
                                |body| Expr::PhaserExpr {
                                    kind: crate::ast::PhaserKind::Begin,
                                    body,
                                },
                            )
                        };
                        let (_, value) = crate::parser::stmt::simple::for_trait_of(target, run)?;
                        match constant_string(&value) {
                            Some(folded) => is_required = Some(Some(folded)),
                            None => {
                                required_reason = Some(Box::new(value));
                                is_required = Some(Some(text));
                            }
                        }
                    } else {
                        is_required = Some(Some(text));
                    }
                    rest = after;
                    let (r2, _) = ws(rest)?;
                    rest = r2;
                    continue;
                }
                is_required = Some(None);
            } else if trait_name == "DEPRECATED" {
                // `is DEPRECATED` or `is DEPRECATED("message")`
                let (r_ws, _) = ws(r)?;
                if let Some(inner) = r_ws.strip_prefix('(') {
                    let (inner, _) = ws(inner)?;
                    // Parse the message string
                    if let Some(double_quoted) = inner.strip_prefix('"') {
                        let end = double_quoted.find('"').ok_or_else(|| {
                            PError::expected("closing quote in is DEPRECATED message")
                        })?;
                        let msg = double_quoted[..end].to_string();
                        let after = &double_quoted[end + 1..];
                        let (after, _) = ws(after)?;
                        let after = after
                            .strip_prefix(')')
                            .ok_or_else(|| PError::expected("closing paren in is DEPRECATED"))?;
                        deprecated_message = Some(msg);
                        rest = after;
                        let (r2, _) = ws(rest)?;
                        rest = r2;
                        continue;
                    } else if let Some(single_quoted) = inner.strip_prefix('\'') {
                        let end = single_quoted.find('\'').ok_or_else(|| {
                            PError::expected("closing quote in is DEPRECATED message")
                        })?;
                        let msg = single_quoted[..end].to_string();
                        let after = &single_quoted[end + 1..];
                        let (after, _) = ws(after)?;
                        let after = after
                            .strip_prefix(')')
                            .ok_or_else(|| PError::expected("closing paren in is DEPRECATED"))?;
                        deprecated_message = Some(msg);
                        rest = after;
                        let (r2, _) = ws(rest)?;
                        rest = r2;
                        continue;
                    }
                    // Non-string expression in parens — find closing paren
                    let mut depth = 1u32;
                    let mut idx = 0;
                    for (i, ch) in inner.char_indices() {
                        match ch {
                            '(' => depth += 1,
                            ')' => {
                                depth -= 1;
                                if depth == 0 {
                                    idx = i;
                                    break;
                                }
                            }
                            _ => {}
                        }
                    }
                    let after = &inner[idx + 1..];
                    deprecated_message = Some(String::new());
                    rest = after;
                    let (r2, _) = ws(rest)?;
                    rest = r2;
                    continue;
                }
                deprecated_message = Some("something else".to_string());
            } else if trait_name == "built" {
                // `is built` or `is built(False)`
                let (r_ws, _) = ws(r)?;
                if let Some(inner) = r_ws.strip_prefix('(') {
                    let (inner, _) = ws(inner)?;
                    if let Some(after) = inner.strip_prefix("False") {
                        let (after, _) = ws(after)?;
                        let after = after
                            .strip_prefix(')')
                            .ok_or_else(|| PError::expected("closing paren in is built"))?;
                        is_built = Some(crate::ast::BuiltTrait::No);
                        let (r2, _) = ws(after)?;
                        rest = r2;
                        continue;
                    } else if let Some(after) = inner.strip_prefix("True") {
                        let (after, _) = ws(after)?;
                        let after = after
                            .strip_prefix(')')
                            .ok_or_else(|| PError::expected("closing paren in is built"))?;
                        is_built = Some(crate::ast::BuiltTrait::Yes);
                        let (r2, _) = ws(after)?;
                        rest = r2;
                        continue;
                    }
                    // `is built(:bind)` binds the named argument to the
                    // attribute instead of assigning it; `:!bind` is plain.
                    let bind = bind_adverb(inner);
                    // Skip unknown content in parens
                    let mut depth = 1u32;
                    let mut idx = 0;
                    for (i, ch) in inner.char_indices() {
                        match ch {
                            '(' => depth += 1,
                            ')' => {
                                depth -= 1;
                                if depth == 0 {
                                    idx = i;
                                    break;
                                }
                            }
                            _ => {}
                        }
                    }
                    let after = &inner[idx + 1..];
                    is_built = Some(if bind == Some(true) {
                        crate::ast::BuiltTrait::Bind
                    } else {
                        crate::ast::BuiltTrait::Yes
                    });
                    let (r2, _) = ws(after)?;
                    rest = r2;
                    continue;
                }
                is_built = Some(crate::ast::BuiltTrait::Yes);
            } else if is_container_type {
                // The name of a type: `is Buf`, `is buf8`, `is BagHash`,
                // `is Array[Int]`, `is G::A`, etc. This is a container type trait
                // for `@`/`%` attributes only — gated on sigil so a `$`/`&`
                // attribute's uppercase custom trait (ASN::BER's `is
                // UTF8String`/`is OctetString`) falls through to the generic
                // `unknown_traits` dispatch below instead, exactly like a
                // lowercase one. That dispatch already resolves the trait name
                // against real types itself (`apply_attribute_traits`'s
                // `resolve_type_object`), so an uppercase name that IS a real
                // type still reaches its `trait_mod:<is>` candidate positionally
                // — this branch existing at all is a native shortcut for the
                // `@`/`%` container-shape idiom, not the only path to one.
                // `ident` only captured the first segment of the name.
                let (full, tr) = super::helpers::attribute_container_type(&trait_name, r);
                is_type = Some(full);
                let (r2, _) = ws(tr)?;
                rest = r2;
                continue;
            } else {
                // Custom attribute trait arguments share the ordinary expression parsers.
                let (after, argument) = super::has_trait_argument::parse(r)?;
                unknown_traits.push(("is".to_string(), trait_name.to_string(), argument));
                rest = ws(after)?.0;
                continue;
            }
            let (r, _) = ws(r)?;
            rest = r;
        }

        // Parse `will` traits on has declarations
        while let Some(r) = keyword("will", rest) {
            if let Some((r, block)) = super::super::will_complain::clause(rest, "an attribute")? {
                trait_order.push(AttrTrait::Custom);
                unknown_traits.push((
                    "will".to_string(),
                    crate::ast::will_complain::COMPLAIN.to_string(),
                    Some(block),
                ));
                rest = r;
                continue;
            }
            let Ok((r, _)) = ws1(r) else { break };
            let Ok((r, trait_name)) = ident(r) else { break };
            trait_order.push(AttrTrait::Custom);
            // A `will` trait's block is a positional Callable argument to
            // `trait_mod:<will>`, followed by the named trait marker. For
            // example, `will lazy { ... }` dispatches as
            // `trait_mod:<will>($attr, { ... }, :lazy)`. Keep the block
            // expression so class registration can evaluate it as a closure;
            // without this it was silently discarded and the handler saw only
            // `:lazy`.
            let (r_ws, _) = ws(r)?;
            if r_ws.starts_with('{') {
                let (after_block, trait_arg) = super::super::will_complain::trait_block(r_ws)?;
                unknown_traits.push(("will".to_string(), trait_name.to_string(), Some(trait_arg)));
                let (r2, _) = ws(after_block)?;
                rest = r2;
            } else {
                unknown_traits.push(("will".to_string(), trait_name.to_string(), None));
                let (r2, _) = ws(r)?;
                rest = r2;
            }
        }

        // `does Role` trait on an attribute, e.g. `has $.x does Foo` — mixes the role
        // into the attribute's container. Parsed here as an attribute trait (recorded
        // in `unknown_traits` as `("does", role, None)`); without this it is left for
        // the statement parser, which mis-reads it as a class-level `does Foo`
        // composition. Applied to the attribute's value at construction.
        while let Some(r) = keyword("does", rest) {
            super::malformed_declarator::require_role_name(r)?;
            let Ok((r, _)) = ws1(r) else { break };
            let Ok((r, role_name)) = ident(r) else { break };
            trait_order.push(AttrTrait::Custom);
            unknown_traits.push(("does".to_string(), role_name.to_string(), None));
            let (r, _) = ws(r)?;
            rest = r;
        }

        // `handles` trait, e.g. `has $.x handles <a b>` or `has $.x handles<a b>`
        // (no space before the angle-word list is legal, so only optional
        // whitespace is required after the keyword — `keyword` already guards the
        // word boundary, so `handlesfoo` never matches here).
        while let Some(r) = keyword("handles", rest) {
            let (r, _) = ws(r)?;
            let before = handles.len();
            trait_order.push(AttrTrait::Handles);
            parse_handle_specs(r, &mut handles, &mut rest)?;
            handles_terms = handles_terms.and_then(|mut terms| {
                let term = super::handles::handles_clause_term(r, rest, &handles[before..])?;
                terms.push(term);
                Some(terms)
            });
            let (r, _) = ws(rest)?;
            rest = r;
        }

        // Postfix container typing (`has @.a of Int`) is one more trait in
        // the same any-order list: `has @.p is required of Int handles<elems>`
        // puts it between two others.
        if type_constraint.is_none()
            && let Some(r) = keyword("of", rest)
        {
            let (r, _) = ws1(r)?;
            let (r, tc) = parse_type_constraint_expr(r).ok_or_else(|| PError::expected("type"))?;
            let (r, _) = ws(r)?;
            type_constraint = Some(normalize_empty_coercion_type(tc));
            trait_order.push(AttrTrait::Of);
            rest = r;
        }

        // A full pass over all the trait kinds consumed nothing more: done.
        if std::ptr::eq(rest.as_ptr(), trait_pass_start) {
            break;
        }
    }

    // `is rw` on a private attribute generates no accessor, so the trait does
    // nothing — rakudo reports "Potential difficulties: useless use of 'is rw'".
    if is_rw && !is_public && !is_alias {
        crate::parser::add_parse_warning(
            format!(
                "Potential difficulties:\n    useless use of 'is rw' on {}!{}",
                sigil as char, name
            ),
            crate::parser::primary::current_line_number(traits_start),
        );
    }

    // Optional `where` constraint
    let (rest, where_constraint) = if let Some(r) = keyword("where", rest) {
        let (r, _) = ws(r)?;
        // Use the no-assign parser so a trailing `= DEFAULT` introduces the
        // attribute default rather than being consumed as an assignment to the
        // constraint expression (`has $.b where *.so = $!a + 1`). Mirrors the
        // signature `where` constraint (`expression_no_assign`).
        let (r, pred) = crate::parser::expr::expression_no_assign(r)?;
        crate::parser::stmt::sub_param::where_constraint::refuse_double_closure(&pred)?;
        let (r, _) = ws(r)?;
        (r, Some(Box::new(pred)))
    } else {
        (rest, None)
    };

    // `has $.x := ...` is a compile-time refusal in rakudo: a per-instance
    // attribute's container is built by the constructor, so there is nothing
    // for `:=` to bind at declaration time. Only the class-level spellings
    // (`my $.x := ...`, `our $.x := ...`) name an already-existing container,
    // and `try_dot_twigil_attr` parses those. Without this the `:=` fell
    // through as unconsumed input and the whole compilation unit failed with a
    // generic "Confused".
    if rest.starts_with(":=") {
        return Err(super::helpers::attribute_bind_initializer_error());
    }

    // A trailing infix operator that is not one of the four recognized
    // initializer spellings (`=`, `:=`, `::=`, `.=`) means the declaration
    // itself is being used as a TERM and the infix applies to that term —
    // see the comment on the `parse_compound_assign_op` branch below (#8441
    // gap 2). Stashed here and spliced onto the declaration statement once
    // it is fully built.
    let mut compound_assign_after_decl: Option<(super::super::assign::CompoundAssignOp, Expr)> =
        None;

    // Default value
    let mut default_is_trait = false;
    let (rest, mut default) = if let Some(stripped) = rest.strip_prefix(".=") {
        let (rest, _) = ws(stripped)?;
        let (rest, method_name) =
            take_while1(rest, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
        let method_name = method_name.to_string();
        let (rest, args) = if rest.starts_with('(') {
            let (r, _) = parse_char(rest, '(')?;
            let (r, _) = ws(r)?;
            let (r, args) = super::super::super::primary::parse_call_arg_list(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            (r, args)
        } else if rest.starts_with(':') && !rest.starts_with("::") {
            crate::parser::stmt::assign::parse_colon_args(rest)?
        } else {
            (rest, Vec::new())
        };
        let target_expr = super::call_assign_target::call_assign_invocant(
            type_constraint.clone().unwrap_or_else(|| name.clone()),
        );
        let call = Expr::MethodCall {
            target: Box::new(target_expr),
            name: Symbol::intern(&method_name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        (
            rest,
            Some(Expr::spelled(call, || {
                crate::ast::spelled::Spelling::AttributeCallAssign
            })),
        )
    } else if rest.starts_with('=') && !rest.starts_with("==") {
        let rest = &rest[1..];
        let (rest, _) = ws(rest)?;
        let (rest, expr) = expression(rest)?;
        let expr = if sigil == b'$' {
            crate::parser::stmt::assign::item_initializer(expr)
        } else {
            expr
        };
        // For @ and % sigils, parse comma-separated list of expressions.
        //
        // This is a comma list like any other, so it obeys the same two rules the
        // shared splitter in `stmt::assign::comma` implements: a comma with
        // nothing after it is a TRAILING comma (an empty list slot), not a
        // missing element (`has @.a = 1, 2,;`), and operators looser than the
        // comma have to be re-lifted over the split elements
        // (`has @.a = 1, 2 ... 6`).
        let (rws, _) = ws(rest)?;
        if !member && (sigil == b'@' || sigil == b'%') && rws.starts_with(',') {
            let mut items = vec![expr];
            let mut r = rws;
            let mut trailing_comma = false;
            while r.starts_with(',') {
                let (r2, _) = ws(&r[1..])?;
                if crate::parser::stmt::assign::comma_list_ends_here(r2) {
                    trailing_comma = true;
                    r = r2;
                    break;
                }
                let (r2, next_expr) = expression(r2)?;
                items.push(next_expr);
                let (r2, _) = ws(r2)?;
                r = r2;
            }
            // A single element followed by a trailing comma is a one-slot list,
            // and that slot stays unflattened: `has @.a = 1..5,` is `[1..5,]`,
            // not `[1, 2, 3, 4, 5]`.
            let list = if trailing_comma && items.len() == 1 {
                Expr::ArrayLiteral(items)
            } else {
                let items = crate::parser::stmt::assign::normalize_comma_list_items(items);
                if items.len() == 1 {
                    items.into_iter().next().unwrap()
                } else {
                    Expr::ArrayLiteral(items)
                }
            };
            (r, Some(list))
        } else {
            (rest, Some(expr))
        }
    } else if let Some(default_expr) = is_default_trait.clone() {
        // `is default(expr)` was used (no `=` initializer). For a `$`/`&` scalar
        // attribute the value doubles as the initializer (an unassigned scalar
        // reads back as its default). For an `@`/`%` container the value is the
        // *element* default, NOT the container itself — leave the initializer
        // empty so the container is built empty and gets its `.default` tagged
        // from the `is_default` trait at construction time.
        if sigil == b'@' || sigil == b'%' {
            (rest, None)
        } else {
            default_is_trait = true;
            (rest, Some(default_expr))
        }
    } else if sigil == b'$'
        && let Some((stripped, op)) = parse_compound_assign_op(rest)
    {
        // `has $!g //= EXPR;` — rakudo's `has` initializers are `=`, `:=`,
        // `::=` and `.=`; `//=` is none of them, so the declaration compiles
        // as a plain declaration (no initializer) and `//=` applies to the
        // declared variable as an ordinary compound assignment written right
        // after it — exactly as if the source had said `has $!g; $!g //=
        // EXPR;` (#8441 gap 2). Treating `//=` as a fifth initializer
        // spelling instead would be a private dialect: rakudo's own
        // semantics here come precisely from the declaration NOT being an
        // initializer (e.g. `has $.g //= 7` dies at runtime with "Cannot
        // modify an immutable Nil value" when `.g` has no `is rw`, because
        // `//=` is compiling to a normal assignment through the accessor).
        let (r, _) = ws(stripped)?;
        let (r, rhs) = parse_assign_expr_or_comma(r)?;
        compound_assign_after_decl = Some((op, rhs));
        // As for `=`: a postfix modifier is recognized after the whitespace.
        let (r, _) = ws(r)?;
        (r, None)
    } else {
        (rest, None)
    };

    // Track whether user provided an explicit default (before auto-default)
    let has_explicit_default = default.is_some();

    // A placeholder variable (`$^b`, `%_`, ...) used directly in an attribute
    // initializer cannot be captured by any signature -> X::Placeholder::Attribute.
    // `@_` may be one of a routine around the class: `ast::stray_placeholders`
    // judges it over the whole unit.
    if let Some(def) = default.as_ref()
        && let Some(ph) = crate::ast::collect_unattached_placeholders(std::slice::from_ref(
            &Stmt::Expr(def.clone()),
        ))
        .into_iter()
        .find(|ph| ph != "@_")
    {
        let message = format!(
            "Cannot use placeholder parameter {} in an attribute initializer",
            ph
        );
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert("placeholder", crate::ast::compile_error::ErrAttr::str(ph));
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Placeholder::Attribute"),
            attrs,
        );
        return Err(PError::fatal_with_exception(message, Box::new(ex)));
    }

    // A virtual accessor call (`$.y`) in an attribute initializer dereferences the
    // partially-constructed invocant -> X::Syntax::VirtualCall.
    if let Some(def) = default.as_ref()
        && let Some(call) = crate::ast::first_virtual_call_in_expr(def)
    {
        // suggest the $!attr direct-access form (e.g. `$.y` -> `$!y`)
        let direct = format!("{}!{}", &call[..1], &call[2..]);
        let message = format!(
            "Virtual method call {} may not be used on partially constructed object (maybe you mean {} for direct attribute access here?)",
            call, direct
        );
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert("call", crate::ast::compile_error::ErrAttr::str(call));
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Syntax::VirtualCall"),
            attrs,
        );
        return Err(PError::fatal_with_exception(message, Box::new(ex)));
    }

    super::refused_variable::refuse_native_hash(declared, type_constraint.as_deref())?;

    // Apply `use attributes :D/:U/:_` pragma if no explicit smiley on the type
    let has_type = type_constraint.is_some() || hash_key_type.is_some();
    let smiley_from_pragma = type_smiley.is_none() && has_type && {
        let pragma = super::super::simple::current_attributes_pragma();
        matches!(pragma.as_str(), ":D" | ":U")
    };
    let type_smiley = if type_smiley.is_none() && has_type {
        let pragma = super::super::simple::current_attributes_pragma();
        match pragma.as_str() {
            ":D" => Some("D".to_string()),
            ":U" => Some("U".to_string()),
            _ => type_smiley, // ":_" or empty - no change
        }
    } else {
        type_smiley
    };

    // Enforce type smiley constraints at parse time. A `:D` smiley on an array
    // (`@`) or hash (`%`) attribute constrains the ELEMENTS, not the container —
    // the container itself defaults to an empty (defined) Array/Hash, so it needs
    // no initializer. Only scalar-like attributes (`$`, `&`) must be initialized.
    let effective_smiley = type_smiley.as_deref().unwrap_or("_");
    // `Int:D(Str:D)` stores an `Int:D`.
    let coerces_to_definite = type_constraint.as_deref().filter(|tc| {
        crate::type_smiley::split_coercion(tc).is_some_and(|(target, source)| {
            // `Int:D()` is not asked for one, unlike `Int:D(Any:D)`.
            target.ends_with(":D") && !matches!(source, "" | "Any")
        })
    });
    if (effective_smiley == "D" || coerces_to_definite.is_some())
        && sigil != b'@'
        && sigil != b'%'
        && !has_explicit_default
        && is_required.is_none()
        // rakudo reads `has Str:D $.x where ...` as a constrained subtype and
        // does not demand an initializer for it.
        && where_constraint.is_none()
        // A custom trait runs before Rakudo checks (it may mark the attribute
        // required, as AttrX::Mooish does for `:lazy`); class registration
        // repeats this check once the traits have been applied.
        && unknown_traits.is_empty()
        && !type_constraint
            .as_deref()
            .is_some_and(crate::parser::stmt::class::role_decl::is_role_type_capture)
    {
        // :D attribute without a default or `is required` → X::Syntax::Variable::MissingInitializer
        let tc_display = if let Some(tc) = coerces_to_definite {
            crate::type_smiley::name_empty_coercions(tc.to_string())
        } else if let Some(ref tc) = type_constraint {
            format!("{}:D", tc)
        } else {
            "Any:D".to_string()
        };
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        let message = format!(
            "Attribute definition of type {tc_display} needs to be marked as required or given an initializer"
        );
        attrs.insert(
            "what",
            crate::ast::compile_error::ErrAttr::str("Attribute".to_string()),
        );
        attrs.insert(
            "maybe",
            crate::ast::compile_error::ErrAttr::str("marked as required or".to_string()),
        );
        attrs.insert("type", crate::ast::compile_error::ErrAttr::str(tc_display));
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str(format!("$!{}", name)),
        );
        if smiley_from_pragma {
            attrs.insert(
                "implicit",
                crate::ast::compile_error::ErrAttr::str(":D by pragma".to_string()),
            );
        }
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Syntax::Variable::MissingInitializer"),
            attrs,
        );
        return Err(PError::fatal_with_exception(message, Box::new(ex)));
    }

    // Auto-default: typed scalar attribute with no explicit default → use type object
    // Native types (int, atomicint, num, str, etc.) get zero/empty defaults.
    let mut default_is_seed = false;
    if !has_explicit_default
        && let Some(ref tc) = type_constraint
        && let Some(seed) = attribute_type_seed(
            sigil as char,
            tc,
            is_required.is_some(),
            unknown_traits
                .iter()
                .any(|(kind, name, _)| kind == "is" && name == "box_target"),
        )
    {
        default = Some(seed);
        default_is_seed = true;
    }

    // A shaped array attribute (`has @.a[3, 3]`) still builds its container at
    // parse time. The UNSHAPED case deliberately does nothing: `has @.x = EXPR`
    // is a list assignment, exactly as `my @x = EXPR` is, and only the runtime
    // knows whether EXPR produces a list. Wrapping a non-array-*shaped*
    // expression in `Expr::ArrayLiteral(vec![expr])` here turned a `Range`,
    // `Seq`, `List`, `Hash` or list-returning call into a single element
    // (`has @.w = 1..3` stored `[1..3,]`); `coerce_attr_value_by_sigil` applies
    // the real rule to the evaluated value instead.
    if sigil == b'@'
        && let Some(dims) = shape_dims
    {
        default = Some(match default.take() {
            Some(data_expr) => shaped_array_new_with_data_expr(dims, data_expr),
            None => shaped_array_new_expr(dims),
        });
    }
    let pre_ws_rest = rest;
    let (rest, _) = ws(rest)?;

    // An attribute declaration is a complete statement: after the name, its
    // optional type / traits / `of` / `where` / default, the only things that may
    // follow are a statement terminator (`;`), the end of the enclosing block
    // (`}`), or end of input. A bare term here (`has $.a syntax error`,
    // `has $.a\nhas $.b` with no `;`) is "two terms in a row", exactly as raku
    // reports it — not a fresh statement. Without this guard mutsu silently
    // starts a new statement, so `has $.a garbage` parses instead of failing.
    //
    // Exception: a statement whose last consumed token is a block-closing `}`
    // (e.g. a block/closure default `has $.cl = { self.foo }`) is implicitly
    // terminated in Raku, so a following declaration on the next line is a new
    // statement, not a second term. Only fire when the preceding token is NOT `}`.
    let consumed = input.len().saturating_sub(pre_ws_rest.len());
    let block_terminated = consumed > 0 && input[..consumed].trim_end().ends_with('}');
    if !term
        && !block_terminated
        && let Some(result) = super::has_tail::parse(input, rest)?
    {
        return Ok(result);
    }
    if !term
        && !block_terminated
        && !super::super::modifier::is_stmt_modifier_keyword(rest)
        && let Some(first) = rest.chars().next()
        && (first.is_alphabetic() || first == '_' || matches!(first, '$' | '@' | '%' | '&'))
    {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str("Two terms in a row".to_string()),
        );
        attrs.insert(
            "reason",
            crate::ast::compile_error::ErrAttr::str("Two terms in a row".to_string()),
        );
        if let Some((pre, post)) = crate::parser::primary::source_span_at(rest) {
            attrs.insert("pre", crate::ast::compile_error::ErrAttr::str(pre));
            attrs.insert("post", crate::ast::compile_error::ErrAttr::str(post));
        }
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Syntax::Confused"),
            attrs,
        );
        return Err(PError::fatal_with_exception_at(
            "Confused. Two terms in a row".to_string(),
            Box::new(ex),
            rest,
        ));
    }

    // An attribute is installed when the class body is composed, so a *runtime*
    // statement modifier cannot gate the declaration: rakudo keeps the attribute,
    // its traits and its default whatever the condition says (`has $.x = 5 if 0`
    // still reads back 5, and Test::Declare's `has $.class is required when
    // !*.DEFINITE` is still required). The modifier is kept as written
    // (`rakuast::modifier_lower` lowers it): the declaration stays
    // unconditional and the modifier only evaluates its operand, once, as the
    // class body runs. (`try_split_decl_modifier` makes the same compile-time-
    // versus-runtime split for a `my $x = INIT if COND` declaration.)
    let has_modifier = !term && super::super::modifier::is_stmt_modifier_keyword(rest);
    let handles_terms = handles_terms.unwrap_or_default();
    let decl = Stmt::HasDecl {
        name: Symbol::intern(&name),
        is_public,
        default,
        handles,
        handles_terms,
        is_rw,
        is_readonly,
        type_constraint,
        hash_key_type,
        hash_key_type_expr,
        type_smiley,
        is_required,
        required_reason,
        sigil: sigil as char,
        where_constraint,
        is_alias,
        is_embedded,
        is_our: false,
        is_my: false,
        is_default: is_default_trait,
        is_type,
        deprecated_message,
        is_built,
        unknown_traits,
        // As above: only the `my`/`our` class-level spellings can bind.
        default_is_bind: false,
        default_is_seed,
        default_is_trait,
        trait_order,
    };
    // Splice `has $!g //= EXPR;` into `has $!g; $!g //= EXPR;` (#8441 gap 2)
    // — the declared variable's own read expression, matching exactly how
    // the ordinary variable parser represents each twigil form, feeds
    // `compound_assigned_value_expr` (the same short-circuiting
    // `//=`/`||=`/`&&=`/... expansion an ordinary compound-assignment
    // statement gets), and the combined value is written back through the
    // ordinary assignment shape for that twigil — `Stmt::Assign` for a
    // private/alias attribute, `Expr::AssignExpr` (the dedicated dot-attr
    // assignment node) for a public one, so a `$.g` target still goes
    // through the real accessor and dies the same way rakudo's does when it
    // isn't `is rw`.
    // The declaration keeps the written compound node RakuAST makes of
    // `has $.g //= EXPR` (`rakuast::decl_compound_assign` expands it).
    let decl = match compound_assign_after_decl {
        Some((op, rhs)) => crate::parser::stmt::control::parsed_block::finish(
            crate::ast::parsed::ParsedStmt::DeclCompound {
                decl: Box::new(decl),
                op: op.symbol().trim_end_matches('=').to_string(),
                source: rhs,
            },
        )
        .map_err(PError::from_runtime)?,
        None => decl,
    };
    let (rest, stmt) = if has_modifier {
        super::super::modifier::parse_statement_modifier(rest, decl)?
    } else {
        (rest, decl)
    };
    if term {
        return Ok((pre_ws_rest, stmt));
    }
    let (rest, _) = opt_char(rest, ';');
    let Some((colon_rest, tail)) = colon_arglist else {
        return Ok((rest, stmt));
    };
    // Kept as ONE flat block for the class-body attribute-discovery walk. A
    // nested declaration comes first: rakudo finishes it while still parsing
    // this one's arglist, so it is the earlier attribute in `.^attributes`.
    let mut stmts = match tail {
        // A parse that keeps the written nodes holds the nested group as one.
        Some(Stmt::Ast(node)) => match *node {
            crate::ast::parsed::ParsedStmt::AttributeGroup {
                members: attributes,
                ..
            }
            | crate::ast::parsed::ParsedStmt::AttributeColonArglist(attributes) => attributes,
            other => vec![Stmt::Ast(Box::new(other))],
        },
        Some(s) => vec![s],
        None => Vec::new(),
    };
    // `has Int $.a: has Str $.b = "q" if 1;`: the nested declaration is the
    // arglist of the first, so a modifier written after it governs the whole
    // statement (rakudo shows it on the first declaration).
    let stmt = if has_modifier {
        stmt
    } else {
        match take_nested_modifiers(&mut stmts) {
            Some(moved) => {
                let node = crate::ast::parsed::ParsedStmt::Modified(crate::ast::parsed::Modified {
                    stmt: Box::new(stmt),
                    condition: moved.condition,
                    loop_: moved.loop_,
                    // Only the end is recorded; the statement parser places the start.
                    body: crate::ast::SrcSpan {
                        from: moved.body.to,
                        ..moved.body
                    },
                });
                crate::parser::stmt::control::finish(node).map_err(PError::from_runtime)?
            }
            None => stmt,
        }
    };
    stmts.push(stmt);
    Ok((
        colon_rest,
        crate::parser::stmt::control::parsed_block::finish_total(
            crate::ast::parsed::ParsedStmt::AttributeColonArglist(stmts),
        ),
    ))
}

/// `has $.x: ARGLIST` -- rakudo's `variable` token lets a `.`-twigil variable
/// take a colon arglist (`$.meth: args`, the colon-call form), and a
/// declarator reuses that token, so `has Int $.gid:` followed by a newline
/// and `has Str @.m;` parses the second declaration AS the first one's
/// arglist (POSIX::PWDENT's `has Int $.gid:` typo).  The arglist's value is
/// discarded (`has $.x: 42` gives `$.x` no default), but a declaration inside
/// it still declares, so both attributes exist.
///
/// The `:` must be adjacent to the name and followed by whitespace, as in
/// rakudo (`has $.x :1` and `has $.x:1` are both "Confused").  Returns the
/// input after the arglist (and its terminating `;`) and the nested
/// declaration, if the arglist was one.
// TODO: an arbitrary expression arglist is parsed and discarded here, so a
// `my` declared inside it (`has $.x: my $q = 5`) is not declared, while rakudo
// declares it (unassigned).  Only a nested `has` is kept.
fn parse_colon_arglist(input: &str) -> Result<Option<(&str, Option<Stmt>)>, PError> {
    let Some(after_colon) = input.strip_prefix(':') else {
        return Ok(None);
    };
    if !after_colon.starts_with(char::is_whitespace) {
        return Ok(None);
    }
    let (r, _) = ws(after_colon)?;
    if keyword("has", r).is_some() || keyword("HAS", r).is_some() {
        let (r, nested) = has_decl(r)?;
        return Ok(Some((r, Some(nested))));
    }
    let r = if r.is_empty() || r.starts_with(';') || r.starts_with('}') {
        r
    } else {
        let (r, _discarded) = parse_assign_expr_or_comma(r)?;
        let (r, _) = ws(r)?;
        r
    };
    let (r, _) = opt_char(r, ';');
    Ok(Some((r, None)))
}

fn has_type_method_decl<'a>(input: &'a str, has_type: &str) -> PResult<'a, Stmt> {
    let is_submethod_kw = input.starts_with("submethod");
    let kw = if is_submethod_kw {
        "submethod"
    } else {
        "method"
    };
    let rest = keyword(kw, input).ok_or_else(|| PError::expected("method or submethod"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, mut stmt) = method_decl_body(rest, false, false)?;
    if let Stmt::MethodDecl {
        ref name,
        ref mut return_type,
        ref mut is_submethod,
        ..
    } = stmt
    {
        if let Some(existing_rt) = return_type {
            let msg = format!(
                "X::Redeclaration: Redeclaration of return type for '{}' (previous return type was {}).",
                name, existing_rt
            );
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "symbol",
                crate::ast::compile_error::ErrAttr::str(name.to_string()),
            );
            attrs.insert(
                "what",
                crate::ast::compile_error::ErrAttr::str("return type".to_string()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Redeclaration"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }
        *return_type = Some(has_type.to_string());
        if is_submethod_kw {
            *is_submethod = true;
        }
    }
    Ok((rest, stmt))
}

/// The `:bind` adverb at the start of an `is built(...)` argument list:
/// `Some(true)` for `:bind` / `:bind(True)`, `Some(false)` for `:!bind` /
/// `:bind(False)`, `None` when the list does not start with it.
// Cost: O(1).
fn bind_adverb(inner: &str) -> Option<bool> {
    let word_end = |rest: &str| {
        !rest
            .chars()
            .next()
            .is_some_and(|c| c.is_alphanumeric() || c == '_' || c == '-')
    };
    if let Some(rest) = inner.strip_prefix(":!bind") {
        return word_end(rest).then_some(false);
    }
    let rest = inner.strip_prefix(":bind")?;
    if let Some(value) = rest.strip_prefix("(False)") {
        return word_end(value).then_some(false);
    }
    if let Some(value) = rest.strip_prefix("(True)") {
        return word_end(value).then_some(true);
    }
    word_end(rest).then_some(true)
}

/// The statement modifiers of a nested attribute declaration, taken off it:
/// the declaration stays in place, plain.
struct MovedModifiers {
    condition: Option<crate::ast::parsed::StatementModifier>,
    loop_: Option<crate::ast::parsed::StatementModifier>,
    body: crate::ast::SrcSpan,
}

// Cost: O(a), a = nested declarations.
fn take_nested_modifiers(stmts: &mut [Stmt]) -> Option<MovedModifiers> {
    for slot in stmts.iter_mut() {
        let Stmt::Ast(node) = slot else { continue };
        let crate::ast::parsed::ParsedStmt::Modified(m) = node.as_mut() else {
            continue;
        };
        if !matches!(m.stmt.peel_parsed(), Stmt::HasDecl { .. }) {
            continue;
        }
        let moved = MovedModifiers {
            condition: m.condition.take(),
            loop_: m.loop_.take(),
            body: m.body,
        };
        let inner = (*m.stmt).clone();
        *slot = inner;
        return Some(moved);
    }
    None
}

/// The value of a constant string expression: a string literal or a `~`
/// concatenation of them (`is required("a" ~ "b")`, #22962).
// Cost: O(n), n = size of the expression.
fn constant_string(expr: &Expr) -> Option<String> {
    let mut out = String::new();
    let mut pending = vec![expr];
    while let Some(next) = pending.pop() {
        if let Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::Tilde,
            right,
            ..
        } = next
        {
            pending.push(right);
            pending.push(left);
        } else if let Expr::Literal(lit) = next {
            out.push_str(lit.as_str()?);
        } else {
            return None;
        }
    }
    Some(out)
}
