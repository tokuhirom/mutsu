//! The anonymous variables, `$` / `@` / `%` written without a name.
//!
//! A bare `$` is a `state` variable of the block it appears in. The parser
//! mints a fresh name for each occurrence (`__ANON_STATE#<id>__`, or
//! `__ANON_STATE#PC_<id>__` below a routine body, where the block literal is
//! cloned per call) and declares it as a `state` at the top of the enclosing
//! block (`parser::stmt::simple::take_anon_state_decls`); a bare `@` is the
//! minted `__ANON_ARRAY_<id>__`, a bare `%` the shared `__ANON_HASH__` and a
//! bare `&` the minted `__ANON_CODE_<id>__`.
//!
//! Rakudo has a node for each, `VarDeclaration::Anonymous`, and none of the
//! declarations: this module says which names and which statements are the
//! parser's, so the RakuAST converter can render the node and drop the
//! declarations, and the lowering can mint and declare them again.
//!
//! Scalar storage names include `#`, which cannot appear in a source
//! identifier. Runtime state and invocant handling must never capture a legal
//! source name merely because it resembles an old anonymous-state spelling.

use super::{Expr, Stmt};

const STATE_PREFIX: &str = "__ANON_STATE#";
const STATE_PER_CALL_PREFIX: &str = "__ANON_STATE#PC_";
const ARRAY_PREFIX: &str = "__ANON_ARRAY_";
const HASH_PREFIX: &str = "__ANON_HASH_";
const CODE_PREFIX: &str = "__ANON_CODE_";

static HASH_COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
static CODE_COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

const DECLARED_PREFIX: &str = "ANON_VAR_";

static DECLARED_COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// A fresh name, without its sigil, for the variable of `my $`, `state @` or
/// `my %`. Each such declaration makes a variable of its own, and Rakudo names
/// it like this: `(my $).VAR.name` is `$ANON_VAR_2`. It is an ordinary lexical
/// from there on.
// Cost: O(1).
pub fn fresh_declared_name() -> String {
    let id = DECLARED_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("{DECLARED_PREFIX}{}", id + 1)
}

/// Whether `name` (without its sigil) is one of [`fresh_declared_name`].
// Cost: O(|name|).
pub fn is_declared(name: &str) -> bool {
    name.strip_prefix(DECLARED_PREFIX)
        .is_some_and(|id| !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()))
}

/// A fresh name for a bare `&` (each occurrence is its own anonymous
/// callable, #22962).
// Cost: O(1).
pub fn fresh_code_name() -> String {
    let id = CODE_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("{CODE_PREFIX}{id}__")
}

/// Whether `name` (without its sigil) is a minted anonymous callable.
// Cost: O(|name|).
pub fn is_code(name: &str) -> bool {
    is_minted(name, CODE_PREFIX)
}

/// Whether the variable `sigil` `name` is a bare `$`, `@`, `%` or `&`: the
/// anonymous declaration itself.
// Cost: O(|name|).
pub fn is_anonymous(sigil: &str, name: &str) -> bool {
    match sigil {
        "$" => is_scalar(name),
        "@" => is_array(name),
        "%" => is_hash(name),
        "&" => is_code(name),
        _ => false,
    }
}

/// A fresh name for a bare `%` (each occurrence is its own anonymous hash).
// Cost: O(1).
pub fn fresh_hash_name() -> String {
    let id = HASH_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("{HASH_PREFIX}{id}__")
}

fn is_minted(name: &str, prefix: &str) -> bool {
    name.strip_prefix(prefix)
        .and_then(|rest| rest.strip_suffix("__"))
        .is_some_and(|id| !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()))
}

/// The name of the anonymous scalar `name` for one that no call starts afresh:
/// the parser's name without the mark of a block below a routine body. `None`
/// for one without that mark.
// Cost: O(|name|).
pub fn across_calls(name: &str) -> Option<String> {
    is_minted(name, STATE_PER_CALL_PREFIX)
        .then(|| name.replacen(STATE_PER_CALL_PREFIX, STATE_PREFIX, 1))
}

/// Whether `name` is a minted anonymous scalar (`__ANON_STATE#<id>__`).
// Cost: O(|name|).
pub fn is_scalar(name: &str) -> bool {
    is_minted(name, STATE_PREFIX) || is_minted(name, STATE_PER_CALL_PREFIX)
}

/// Whether `name` (without its sigil) is an anonymous array: the shared
/// `__ANON_ARRAY__` of a bare `@` assigned to as a statement (`@ = 1, 2;`)
/// or in a signature, or a minted `__ANON_ARRAY_<id>__`.
// Cost: O(|name|).
pub fn is_array(name: &str) -> bool {
    name == "__ANON_ARRAY__" || is_minted(name, ARRAY_PREFIX)
}

/// Whether `name` (without its sigil) is an anonymous hash: the shared
/// `__ANON_HASH__` of a bare `%` in a signature or an undeclared position, or
/// a minted `__ANON_HASH_<id>__`.
// Cost: O(|name|).
pub fn is_hash(name: &str) -> bool {
    name == "__ANON_HASH__" || is_minted(name, HASH_PREFIX)
}

/// The `state` declaration the parser puts at the top of a block for the
/// minted anonymous variable `name` (a scalar's bare name, or an array's /
/// hash's with its sigil, as a `state @x` declaration spells it).
// Cost: O(|name|).
pub fn implicit_decl(name: String) -> Stmt {
    // The empty container a `state @x;` / `state %h;` starts as.
    let initial = match name.chars().next() {
        Some('@') => Expr::Literal(crate::ast::Literal::empty_array()),
        Some('%') => Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer),
        _ => Expr::Literal(crate::ast::Literal::NIL),
    };
    Stmt::VarDecl {
        marks: Default::default(),
        anonymous: true,
        name,
        expr: initial,
        type_constraint: None,
        is_state: true,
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

/// Whether `stmt` is such a declaration, which RakuAST does not have.
// Cost: O(|name|).
pub fn is_implicit_decl(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::VarDecl {
            anonymous: true,
            name,
            expr: Expr::Literal(_),
            is_state: true,
            custom_traits,
            marks,
            ..
        } if custom_traits.is_empty() && marks.is_plain() && is_minted_declaration(name)
    )
}

/// Whether `name` is the declared name of a minted anonymous variable: a
/// scalar's bare name, or an array's / hash's with its sigil.
// Cost: O(|name|).
fn is_minted_declaration(name: &str) -> bool {
    match name.split_at_checked(1) {
        Some(("@", rest)) => is_minted(rest, ARRAY_PREFIX),
        Some(("%", rest)) => is_minted(rest, HASH_PREFIX),
        Some(("&", rest)) => is_minted(rest, CODE_PREFIX),
        _ => is_scalar(name),
    }
}
