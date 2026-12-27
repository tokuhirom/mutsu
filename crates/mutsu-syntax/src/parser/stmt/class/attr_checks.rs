use crate::ast::attr_twigils::{attr_twigil_in_expr, attr_twigil_in_stmt};
use crate::ast::routine_trait::{self, ParentKind, RoutineTrait, TraitArgument};
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};
use crate::parser::parse_result::PError;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

pub fn no_self_error(variable: &str) -> PError {
    let msg = format!("Variable {variable} used where no 'self' is available");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "variable",
        crate::ast::compile_error::ErrAttr::str(variable.to_string()),
    );
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::NoSelf"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// `X::Syntax::Regex::NullRegex` — an empty `token`/`regex`/`rule` body (e.g.
/// `regex foo { }`) is a null regex, rejected by Raku at parse time.
pub fn null_regex_error() -> PError {
    let msg = "Null regex not allowed. Please use .comb if you wanted to produce a\nsequence of characters from a string."
        .to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Regex::NullRegex"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Refuse `has @.l is List = 1, 2`: rakudo has no default for an attribute
/// whose container type a trait names (`X::Comp::NYI`). A name that is no known
/// type is left to the class registration, which reports or runs the trait.
// Cost: O(b), b = statements of `body`.
pub fn reject_compound_type_defaults(class: &str, body: &[Stmt]) -> Result<(), PError> {
    for stmt in body {
        let Stmt::HasDecl {
            name,
            sigil,
            is_type: Some(container),
            default: Some(_),
            default_is_trait: false,
            default_is_seed: false,
            is_our: false,
            is_my: false,
            ..
        } = stmt
        else {
            continue;
        };
        let base = container
            .split_once('[')
            .map_or(container.as_str(), |(base, _)| base);
        if !crate::known_types::is_known_type_constraint(base)
            && !crate::parser::stmt::simple::is_user_declared_type(base)
        {
            continue;
        }
        let shown = crate::anon_names::anon_marker_display(class);
        let class = shown.as_deref().unwrap_or(class);
        let feature = "Defaults on compound attribute types";
        let variable = format!("{sigil}!{name}");
        let workaround = format!(
            "Create/Adapt TWEAK method in class {class}, e.g:\n\n    method TWEAK() {{\n        \
             {variable} := (initial values) unless {variable};\n    }}"
        );
        let msg = format!("{feature} not yet implemented. Sorry.\nWorkaround: {workaround}");
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        for (key, text) in [
            ("feature", feature.to_string()),
            ("workaround", workaround),
            ("message", msg.clone()),
        ] {
            attrs.insert(key, crate::ast::compile_error::ErrAttr::str(text));
        }
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Comp::NYI"),
            attrs,
        );
        return Err(PError::fatal_with_exception(msg, Box::new(ex)));
    }
    Ok(())
}

pub fn expr_is_bare_ident(expr: &Expr, ident: &str) -> bool {
    matches!(expr, Expr::Var(name) | Expr::BareWord(name) if name == ident)
}

pub fn stmt_is_also_is_rw(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Expr(Expr::InfixFunc {
            name, left, right, ..
        }) => {
            name == "is"
                && expr_is_bare_ident(left, "also")
                && right.len() == 1
                && expr_is_bare_ident(&right[0], "rw")
        }
        Stmt::Expr(Expr::Binary {
            left, op, right, ..
        }) => {
            matches!(op, TokenKind::Ident(name) if name == "is")
                && expr_is_bare_ident(left, "also")
                && expr_is_bare_ident(right, "rw")
        }
        _ => false,
    }
}

/// The name and arguments of an `also is NAME` statement: the arguments are
/// those of `NAME[...]` or `NAME(...)` / `NAME<...>`.
fn also_is(stmt: &Stmt) -> Option<(&str, &[Expr])> {
    also_clause(stmt, "is")
}

/// The name and arguments of an `also KEYWORD NAME` statement (`is`, `hides`).
// Cost: O(1).
fn also_clause<'a>(stmt: &'a Stmt, keyword: &str) -> Option<(&'a str, &'a [Expr])> {
    match stmt {
        Stmt::Expr(Expr::InfixFunc {
            name, left, right, ..
        }) if name == keyword && expr_is_bare_ident(left, "also") => match right.as_slice() {
            [Expr::BareWord(name), args @ ..] => Some((name, args)),
            _ => None,
        },
        Stmt::Expr(Expr::Binary {
            left,
            op: TokenKind::Ident(op),
            right,
            ..
        }) if op == keyword && expr_is_bare_ident(left, "also") => match right.as_ref() {
            Expr::BareWord(name) => Some((name, &[])),
            _ => None,
        },
        _ => None,
    }
}

/// The value of an `also is NAME(ARG)` argument: a parenthesized one is
/// grouped, which tells `("x")` from `<x>`. A list keeps its group, as in the
/// header's `is NAME(1, 2)`.
// Cost: O(size of the argument), for the copy.
fn also_argument(arg: &Expr) -> Expr {
    match arg {
        Expr::Grouped(inner) if !matches!(**inner, Expr::ArrayLiteral(_)) => (**inner).clone(),
        other => other.clone(),
    }
}

/// The words of an argument written `<a b>`.
// Cost: O(n), n = length of the words.
fn also_words(arg: &Expr) -> Option<String> {
    let word = |e: &Expr| match e {
        Expr::Literal(literal) => literal.as_str().map(str::to_string),
        _ => None,
    };
    match arg {
        Expr::ArrayLiteral(items) => items
            .iter()
            .map(word)
            .collect::<Option<Vec<_>>>()
            .map(|words| words.join(" ")),
        other => word(other),
    }
}

/// Whether `stmt` is one `also TRAIT`.
// Cost: O(1).
fn is_also(stmt: &Stmt) -> bool {
    also_is(stmt).is_some()
        || also_clause(stmt, "hides").is_some()
        || matches!(stmt, Stmt::DoesDecl { also: true, .. })
}

/// Make a statement of each trait of an `also is A is B;`, which
/// `also_trait_stmt` reads as one group.
// Cost: O(s), s = statements of the body.
fn split_also_groups(body: &mut Vec<Stmt>) {
    let is_group = |stmt: &Stmt| matches!(stmt, crate::ast::sequence!(group) if !group.is_empty() && group.iter().all(is_also));
    if !body.iter().any(is_group) {
        return;
    }
    for stmt in std::mem::take(body) {
        match stmt {
            crate::ast::sequence!(mut group) if group.iter().all(is_also) => {
                body.append(&mut group)
            }
            other => body.push(other),
        }
    }
}

/// The `also is TRAIT;` / `also hides TYPE;` statements of a package body as
/// its written-trait record keeps them, in source order. An `also` with
/// several traits becomes a statement for each of them.
// Cost: O(s + a), s = statements of the body, a = size of the arguments.
///
/// A trait that may be the user's leaves a mark of its place, where the
/// registration of the type runs it.
pub fn written_also_traits(body: &mut Vec<Stmt>) -> Vec<RoutineTrait> {
    split_also_groups(body);
    let written = also_traits_of(body);
    if !written.is_empty() {
        for stmt in std::mem::take(body) {
            let place = stmt_also_is(&stmt)
                .filter(|(name, _)| !matches!(name.as_str(), "rw" | "hidden"))
                .and_then(|_| also_traits_of(std::slice::from_ref(&stmt)).pop());
            body.push(stmt);
            if let Some(RoutineTrait::Also(item)) = place {
                body.push(routine_trait::type_also_place(*item));
            }
        }
    }
    written
}

/// The traits the `also` statements of `body` apply.
// Cost: O(s + a), s = statements of the body, a = size of the arguments.
fn also_traits_of(body: &[Stmt]) -> Vec<RoutineTrait> {
    body.iter()
        .filter_map(|stmt| {
            if also_clause(stmt, "hides").is_some() {
                let AlsoParent { kind, name, args } = stmt_also_parent(stmt)?;
                return Some(RoutineTrait::Also(Box::new(RoutineTrait::Parent {
                    kind,
                    name,
                    args,
                })));
            }
            let (name, args) = also_is(stmt)?;
            let item = match args {
                [arg] if !name.contains('[') => RoutineTrait::Is {
                    name: name.to_string(),
                    argument: Some(match also_words(arg) {
                        Some(words) => TraitArgument::Words(words),
                        None => TraitArgument::Parentheses(also_argument(arg)),
                    }),
                },
                _ if matches!(name, "rw" | "hidden") => RoutineTrait::Is {
                    name: name.to_string(),
                    argument: None,
                },
                _ => {
                    let AlsoParent { kind, name, args } = stmt_also_parent(stmt)?;
                    RoutineTrait::Parent { kind, name, args }
                }
            };
            Some(RoutineTrait::Also(Box::new(item)))
        })
        .collect()
}

/// Take the `also is TRAIT;` statements of a `module` or `package` body, which
/// has no parent: every one of them is a trait, as in its header.
// Cost: O(s + a), s = statements of the body, a = size of the arguments.
pub fn take_package_also(body: &mut Vec<Stmt>, custom_traits: &mut Vec<(String, Option<Expr>)>) {
    let written = written_also_traits(body);
    if written.is_empty() {
        return;
    }
    body.retain(|stmt| match stmt_also_is(stmt) {
        Some(applied) => {
            // As `parse_package_is_traits`: neither is a trait to dispatch.
            if !matches!(applied.0.as_str(), "export" | "DEPRECATED") {
                custom_traits.push(applied);
            }
            false
        }
        None => true,
    });
    routine_trait::append(body, written);
}

/// A parent the body of a type names: `also is Parent`, `also hides Parent`.
pub struct AlsoParent {
    pub kind: ParentKind,
    /// As the header spells it, `Parent[ARGS]` included.
    pub name: String,
    pub args: Option<Vec<Expr>>,
}

/// The parent an `also is Parent` / `also hides Parent` statement names (not
/// `rw`), with the arguments of a `Parent[ARGS]`.
// Cost: O(a), a = size of the arguments.
pub fn stmt_also_parent(stmt: &Stmt) -> Option<AlsoParent> {
    let (kind, (name, args)) = match also_is(stmt) {
        Some(is) => (ParentKind::Is, is),
        None => (ParentKind::Hides, also_clause(stmt, "hides")?),
    };
    let parametric = name.contains('[');
    if (name == "rw" && kind == ParentKind::Is) || (!args.is_empty() && !parametric) {
        return None;
    }
    Some(AlsoParent {
        kind,
        name: name.to_string(),
        args: (parametric && !args.is_empty()).then(|| args.to_vec()),
    })
}

/// The clauses a role's body keeps for the parents its `also` statements name:
/// the ones the header's `is Parent` / `hides Parent` leaves there.
// Cost: O(p), p = parents.
pub fn role_parent_clauses(parents: Vec<AlsoParent>) -> Vec<Stmt> {
    let clause = |name: &str, args, from_is| Stmt::DoesDecl {
        name: Symbol::intern(name),
        args,
        from_is,
        also: false,
    };
    let mut clauses = Vec::with_capacity(parents.len());
    for AlsoParent { kind, name, args } in parents {
        clauses.push(clause(&name, args, kind == ParentKind::Is));
        if kind == ParentKind::Hides {
            let marker = crate::meta_ns::MetaNs::RoleHides.owned_key_for_str(&name);
            clauses.push(clause(&marker, None, false));
        }
    }
    clauses
}

/// The trait an `also is NAME(ARG)` / `also is NAME<WORDS>` statement applies,
/// as the header's `is NAME(ARG)` records it (#23182).
pub fn stmt_also_is_trait(stmt: &Stmt) -> Option<(String, Option<Expr>)> {
    let (name, args) = also_is(stmt)?;
    match args {
        [arg] if !name.contains('[') => Some((name.to_string(), Some(also_argument(arg)))),
        _ => None,
    }
}

/// The trait an `also is NAME`, `also is NAME(ARG)`, `also is NAME[ARGS]`, ...
/// statement of a routine body applies: a routine has no parent, so every
/// spelling is a trait there.
pub fn stmt_also_is(stmt: &Stmt) -> Option<(String, Option<Expr>)> {
    let (name, args) = also_is(stmt)?;
    match (name.split_once('['), args) {
        (Some((name, _)), args) => Some((
            name.to_string(),
            Some(Expr::BracketArray(args.to_vec(), false)),
        )),
        (None, [arg]) => Some((name.to_string(), Some(also_argument(arg)))),
        (None, _) => Some((name.to_string(), None)),
    }
}

/// Whether `stmt` is `also is hidden;`, the body's spelling of `is hidden`.
pub fn stmt_is_also_is_hidden(stmt: &Stmt) -> bool {
    also_is(stmt).is_some_and(|(name, args)| name == "hidden" && args.is_empty())
}

/// Record an `also is <Parent>` / `also hides <Parent>` parent on a package
/// declaration.
///
/// A `grammar` declarator with no `is` clause carries an implicit `Grammar`
/// parent. An `also is Parent` in the body **replaces** that implicit parent
/// instead of adding a second one, which is what Rakudo does:
/// `grammar G { also is Base }` linearizes as `G, Base, Grammar, ...` — exactly
/// like `grammar G is Base { }` — and never as multiple inheritance from both.
/// Keeping both would make the C3 merge inconsistent for every grammar whose
/// base is itself a grammar ("Inconsistent class hierarchy"), which is how
/// CSS::Grammar::CSS21 (`unit grammar ...; also is CSS::Grammar;`) failed to
/// load.
/// `body_parents` records the same name a second time, marking it as
/// body-positioned so registration can defer resolving it until after the body
/// has run (`Stmt::ClassDecl::body_parents`).
/// Names of the types a declaration body declares directly (`class Inner {}`,
/// `role R {}`), so an `also is Inner` in that body can be qualified to the
/// body's own scope: inside the body the bare name means the nested type, even
/// when an outer type of the same name exists.
pub fn nested_type_names(body: &[Stmt]) -> Vec<String> {
    body.iter()
        .filter_map(|stmt| match stmt {
            Stmt::ClassDecl { name, .. } | Stmt::RoleDecl { name, .. } => Some(name.resolve()),
            _ => None,
        })
        .collect()
}

pub fn push_also_is_parent(
    parents: &mut Vec<String>,
    body_parents: &mut Vec<String>,
    parent_args: &mut Vec<(String, Vec<Expr>)>,
    implicit_grammar_parent: &mut bool,
    hidden_parents: &mut Vec<String>,
    AlsoParent {
        kind,
        name: parent_name,
        args,
    }: AlsoParent,
) {
    if kind == ParentKind::Hides {
        hidden_parents.push(parent_name.clone());
    }
    if let Some(args) = args {
        parent_args.push((parent_name.clone(), args));
    }
    if *implicit_grammar_parent {
        parents.retain(|p| p != "Grammar");
        *implicit_grammar_parent = false;
    }
    body_parents.push(parent_name.clone());
    parents.push(parent_name);
}

pub fn reject_no_self_in_subs(body: &[Stmt]) -> Result<(), PError> {
    for stmt in body {
        // The whole declaration: a parameter default is evaluated without a
        // `self` too (`sub f(:$x = $!a) { }`).
        if matches!(stmt, Stmt::SubDecl { .. })
            && let Some(variable) = attr_twigil_in_stmt(stmt)
        {
            return Err(no_self_error(&variable));
        }
    }
    Ok(())
}

/// Reject attribute-twigil references (`$!a`, `$.a`, ...) inside a `where`
/// constraint on an attribute declaration. The `where` clause is evaluated as a
/// thunk that has no `self`, so such a reference is an X::Syntax::NoSelf error.
/// Note: this only applies to the `where` constraint, not to the `= default`
/// initializer (where `$!a` is allowed, since defaults run with `self`).
pub fn reject_no_self_in_attr_where(body: &[Stmt]) -> Result<(), PError> {
    for stmt in body {
        if let Stmt::HasDecl {
            where_constraint: Some(wc),
            ..
        } = stmt
            && let Some(variable) = attr_twigil_in_expr(wc)
        {
            return Err(no_self_error(&variable));
        }
    }
    Ok(())
}

/// Collect no-twigil attribute names from HasDecl statements in a class body.
pub fn collect_no_twigil_attr_names(body: &[Stmt]) -> Vec<String> {
    let mut names = Vec::new();
    for stmt in body {
        if let Stmt::HasDecl {
            name,
            is_alias: true,
            ..
        } = stmt
        {
            names.push(name.to_string());
        }
    }
    names
}

/// The walk of [`var_name_at_body_level`] (ADR-0137): does a
/// statement read one of the no-twigil attribute aliases `names` (`has $x`
/// declares `$!x` with the alias `$x`)?
struct VarNameScan<'a> {
    names: &'a [String],
    found: Option<String>,
}

impl<'ast> Visit<'ast> for VarNameScan<'_> {
    // A statement reached from the scanned expression or statement sits in a
    // nested block, which may declare a lexical of the same name
    // (`my $y = { my $x = 1; $x }` is accepted by rakudo), so it is not
    // searched.
    fn visit_stmt(&mut self, _stmt: &'ast Stmt) {}

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_none() {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::Var | NameKind::AssignTarget)
            && self.names.iter().any(|n| n == name)
        {
            self.found = Some(format!("${}", name.trim_start_matches('$')));
        }
    }
}

/// The no-twigil attribute variable that a statement at class body level uses.
// Cost: O(n * k), n = size of the statement's own expressions, k = `names.len()`.
fn var_name_at_body_level(stmt: &Stmt, names: &[String]) -> Option<String> {
    match stmt {
        // Skip method/sub/token/rule declarations — they have `self`
        Stmt::MethodDecl { .. }
        | Stmt::SubDecl { .. }
        | Stmt::TokenDecl { .. }
        | Stmt::RuleDecl { .. }
        | Stmt::ProtoDecl { .. }
        // A nested type has attributes of its own.
        | Stmt::ClassDecl { .. }
        | Stmt::RoleDecl { .. }
        | Stmt::Package { .. } => None,
        // Skip HasDecl — declaring the attr is fine, and its default runs with
        // `self`.
        Stmt::HasDecl { .. } => None,
        _ => {
            let mut scan = VarNameScan {
                names,
                found: None,
            };
            walk_stmt(&mut scan, stmt);
            scan.found
        }
    }
}

/// Reject no-twigil attribute variable usage at class body level (outside methods).
pub fn reject_no_twigil_attr_at_body_level(body: &[Stmt]) -> Result<(), PError> {
    let names = collect_no_twigil_attr_names(body);
    if names.is_empty() {
        return Ok(());
    }
    for stmt in body {
        if let Some(variable) = var_name_at_body_level(stmt, &names) {
            return Err(no_self_error(&variable));
        }
    }
    Ok(())
}
