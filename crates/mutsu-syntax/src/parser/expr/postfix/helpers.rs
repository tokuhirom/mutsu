use crate::ast::Expr;
use crate::parser::helpers::is_non_breaking_space;
use crate::parser::parse_result::PError;
use crate::token_kind::TokenKind;

/// Does the input (which starts at a `:`) begin a bareword/variable colonpair
/// adverb — as opposed to a block/typed-hash/array/angle listop argument?
///
/// A no-space `:` right after a parenless method name is Raku's adverbial
/// colonpair (`$obj.git:so`, `.grep:Str`, `.foo:bar(3)`, `.m:$x`) and binds as a
/// named argument. But `.map:{...}` / `.method:[...]` / `.method:<...>` are
/// colon-listop calls taking a block / array / angle-word argument, so those
/// must NOT be diverted. This distinguishes the two by the character right after
/// the colon: an identifier start, `!name`, or a sigil is an adverb; a brace,
/// bracket, angle, digit, or anything else is left for the listop reading.
pub fn colonpair_adverb_follows(input: &str) -> bool {
    let Some(rest) = input.strip_prefix(':') else {
        return false;
    };
    // `::` is a package separator, never a colonpair here.
    let mut chars = rest.chars();
    match chars.next() {
        Some(c) if c.is_ascii_alphabetic() || c == '_' => true,
        // `:8degree` — a number colonpair (`.race:8degree:200batch`).
        Some('0'..='9') => rest
            .trim_start_matches(|c: char| c.is_ascii_digit())
            .starts_with(crate::parser::helpers::is_raku_identifier_start),
        // `:!name` — a negated boolean colonpair. Require an identifier char to
        // follow so a stray `:!` (prefix `!`) is not mistaken for an adverb.
        Some('!') => chars.next().is_some_and(|c| c.is_alphabetic() || c == '_'),
        // `:$var` / `:@var` / `:%var` / `:&var` — a variable colonpair. Require a
        // name char after the sigil so bare sigils are not swallowed.
        Some('$') | Some('@') | Some('%') | Some('&') => {
            chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
        }
        _ => false,
    }
}

/// Check if an expression is a negative integer literal (e.g., `-(1)` from `-1`).
/// Returns the negative value string (e.g., "-1") if so.
pub fn extract_negative_literal(expr: &Expr) -> Option<String> {
    if let Expr::Unary {
        op: TokenKind::Minus,
        expr: inner,
        ..
    } = expr
        && let Expr::Literal(lit) = inner.as_ref()
    {
        if let crate::ast::LitView::Int(n) = lit.view() {
            return Some(format!("-{}", n));
        }
        if let crate::ast::LitView::BigInt(n) = lit.view() {
            return Some(format!("-{}", *n));
        }
    }
    None
}

/// Check if an expression is a range ending in a negative literal (e.g., `0..-1`).
/// Returns the negative end value string if so.
pub fn extract_range_negative_end(expr: &Expr) -> Option<String> {
    if let Expr::Binary {
        op: TokenKind::DotDot | TokenKind::DotDotCaret,
        right,
        ..
    } = expr
    {
        return extract_negative_literal(right);
    }
    None
}

/// The refusal of Perl 5's `->` right after a term, which `rest` starts with.
// Cost: O(1).
pub fn arrow_postfix_error(rest: &str) -> PError {
    let after = &rest["->".len()..];
    let (old, replacement) = match after.as_bytes().first() {
        Some(b'[') => ("->[] as postfix dereferencer", ".[] to deref"),
        Some(b'{') => (
            "->{} as postfix dereferencer",
            ".{} to deref, or whitespace to delimit a pointy block",
        ),
        Some(b'(') => (
            "->() as postfix dereferencer",
            ".() to deref, or whitespace to delimit a pointy block",
        ),
        _ => {
            return PError::obsolete_at(
                "-> as postfix",
                "either . to call a method, or whitespace to delimit a pointy block",
                after,
            );
        }
    };
    PError::obsolete_at(old, replacement, &after[1..])
}

/// Build a fatal X::Obsolete parse error for negative subscripts.
pub fn make_negative_subscript_error(neg_val: &str) -> PError {
    PError::obsolete(
        &format!("a negative {neg_val} subscript to index from the end"),
        &format!("a function such as *{neg_val}"),
    )
}

/// Check if a character may appear in an angle *subscript* key (`%h<key>`).
///
/// `<...>` is a Q-style word quote, and rakudo validates nothing inside one: it
/// splits on whitespace and every other character is an ordinary member of a
/// word. So `%h<a, b>` is the two-key slice `'a,'`/`'b'`, `Hash<A, B, C>` is a
/// three-key slice of the type object (BigRoot writes exactly that), and
/// `%h<a|b>` is the single key `a|b`. That is the rule implemented here.
///
/// It is deliberately *not* the rule [`is_conservative_angle_key_char`] uses:
/// that one disambiguates an lvalue from a comparison, where being permissive
/// would claim source that is not a subscript at all.
pub fn is_angle_subscript_key_char(c: char) -> bool {
    // `split_angle_words` already split on whitespace, so a key cannot contain
    // any — except a non-breaking space, which is not a word separator.
    is_non_breaking_space(c) || (!c.is_whitespace() && c != '>')
}

/// Check if a character is valid inside an angle-bracket word key (`<key>`),
/// using the conservative set that tells an angle-subscript *lvalue* apart from
/// a comparison (`%h<b> := 5` vs `$a < $b`). A subscript being parsed as a
/// subscript uses [`is_angle_subscript_key_char`] instead.
pub fn is_conservative_angle_key_char(c: char) -> bool {
    c.is_alphanumeric()
        || c == '_'
        || c == '-'
        || c == '!'
        || c == '*'
        || c == '.'
        || c == ':'
        || c == '?'
        || c == '+'
        || c == '/'
        || c == '$'
        || c == '@'
        || c == '%'
        || c == '&'
        // `=` is an ordinary character inside angle-word quoting, so a subscript
        // key may contain it: `%h<=>` is the string key `=`, `%h<=foo>` is
        // `=foo` (Rakudo). The tightly-bound `<...>` is always a subscript here,
        // never the `<=`/`<=>` infix operator (which needs surrounding space).
        || c == '='
        // Parentheses are ordinary characters inside angle-word quoting, so an
        // angle *subscript* key may contain them too: `%h<(default)>` is the
        // string key `(default)` (App::Rak). The `<...>` word-list literal
        // already accepts them; this aligns the subscript path.
        || c == '('
        || c == ')'
        // `#` is likewise an ordinary character inside angle-word quoting (it is
        // NOT a comment there), so a subscript key may contain it: `%exts<#csv>`
        // is the string key `#csv` (App::Rak). Aligns with the `<...>` literal.
        || c == '#'
        || is_non_breaking_space(c)
        || (!c.is_ascii() && !c.is_whitespace())
}

/// Is `expr` a postcircumfix subscript (`%h{...}`, `%h<...>`, `@a[...]`,
/// `%h{$a;$b}`, `%h{}`)? A `}` that closes a subscript is not a block
/// boundary, so Raku's line-ending-block rule ("a `}` at end of line ends the
/// statement") must not fire on it: `%h{"a"}\n    .Str` chains `.Str` onto
/// the subscript in rakudo (#9330). The hyper form `@a>>.{...}` /
/// `@a»{...}` (parsed as a hyper `AT-KEY` call) is a subscript too: taurus
/// chains `>>.{0..4}` newline `.grep(...)`.
pub(in crate::parser) fn is_subscript_expr(expr: &Expr) -> bool {
    match expr.peel_spelled() {
        Expr::Index { .. } | Expr::MultiDimIndex { .. } | Expr::ZenSlice(_) => true,
        Expr::HyperMethodCall { name, .. } => {
            crate::sym_in!(*name, "AT-KEY" | "postcircumfix:<{ }>")
        }
        _ => false,
    }
}

/// Whether `name` is a MOP macro: written as a plain identifier method call,
/// rakudo compiles it to a primitive op, not a method call (ADR-22082).
// Cost: O(1).
pub(in crate::parser) fn is_mop_macro_name(name: &str) -> bool {
    matches!(
        name,
        "WHAT" | "HOW" | "WHO" | "WHERE" | "VAR" | "REPR" | "DEFINITE"
    )
}

/// Reject a MOP macro call that rakudo refuses at compile time (ADR-22082 D3):
/// one under a `.?`, `.+` or `.*` modifier (the macro is not a method that
/// could be missing or have candidates), and one given arguments
/// (`X::Syntax::Argument::MOPMacro`). `at` is where the method name starts.
// Cost: O(1).
pub(in crate::parser) fn reject_mop_macro_misuse(
    modifier: Option<char>,
    name: &str,
    has_args: bool,
    at: &str,
) -> Result<(), PError> {
    if !is_mop_macro_name(name) {
        return Ok(());
    }
    if let Some(m @ ('?' | '+' | '*')) = modifier {
        let message = format!("Cannot use .{m} on a non-identifier method call");
        return Err(fatal_exception(
            "X::Comp::AdHoc",
            ("payload", message.clone()),
            message,
            at,
        ));
    }
    if has_args && modifier.is_none() {
        let message = format!("Cannot give arguments to {name}");
        return Err(fatal_exception(
            "X::Syntax::Argument::MOPMacro",
            ("macro", name.to_string()),
            message,
            at,
        ));
    }
    Ok(())
}

/// A fatal parse error carrying an exception of `class` with `message` and
/// one more attribute, `extra`, reported at `at`.
// Cost: O(1).
fn fatal_exception(class: &str, extra: (&str, String), message: String, at: &str) -> PError {
    let str_value = crate::ast::compile_error::ErrAttr::str;
    let exception = crate::ast::compile_error::CompileError::make_exception(
        class,
        &[
            ("message", str_value(message.clone())),
            (extra.0, str_value(extra.1)),
        ],
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}

/// Whether the symbol `op` after a term can be a postfix operator: one is
/// declared in scope, or the unit imports a module this parse could not read,
/// which may export it.
// Cost: O(d), d = lexical scope depth.
pub(in crate::parser) fn postfix_may_be_declared(op: &str) -> bool {
    use crate::parser::stmt::simple::{is_user_declared_postfix_sub, type_index_is_complete};
    is_user_declared_postfix_sub(op) || !type_index_is_complete()
}

/// Reject the symbol at the start of `rest`, glued to the term before it, that
/// is no declared postfix: `Ok` when it is a user-declared infix (`3§ 4`). A
/// `!` with something after it is the negation metaoperator to rakudo, with no
/// infix to negate (`3! + 1`, `(3!)`).
// Cost: O(i), i = user-declared infix operators in scope.
pub(in crate::parser) fn reject_undeclared_postfix(rest: &str) -> Result<(), PError> {
    if crate::parser::stmt::simple::match_user_declared_infix_symbol_op(rest).is_some() {
        return Ok(());
    }
    let (class, extra, message, at) = match rest.strip_prefix('!') {
        Some(after) if after.starts_with(',') => (
            "X::Syntax::CannotMeta",
            ("operator", ","),
            "Cannot negate , because comma operators are not iffy enough",
            after,
        ),
        Some(after) if !after.is_empty() => {
            let message = "Negation metaoperator not followed by valid infix";
            ("X::Comp::AdHoc", ("payload", message), message, after)
        }
        _ => (
            "X::Syntax::Confused",
            ("reason", "Bogus postfix"),
            "Bogus postfix",
            rest,
        ),
    };
    Err(fatal_exception(
        class,
        (extra.0, extra.1.to_string()),
        message.to_string(),
        at,
    ))
}

/// Reject a `»` / `>>` that touches its operand when no postfix follows it:
/// an infix hyper operator needs whitespace before it (`@a »+» 1`), and a
/// method call needs its dot (`@a».abs`). `after` is the text behind the `»`,
/// where no operator and no subscript was found.
// Cost: O(1).
pub(super) fn reject_hyper_without_postfix(after: &str) -> Result<(), PError> {
    let error = |message: &str| Err(PError::fatal_at(message.to_string(), after));
    if after.starts_with("->") {
        return Err(arrow_postfix_error(after));
    }
    let mut chars = after.chars();
    let first = chars.next();
    let second = chars.next();
    match first {
        // A dot, a `!` or a bracket opens a postfix form of its own.
        Some('.') if !matches!(second, None | Some(';' | ')' | '\u{BB}')) => Ok(()),
        Some('!') if second.is_none_or(|c| c != '=') => Ok(()),
        Some('(' | '<' | '\u{AB}') => Ok(()),
        Some(c) if c.is_whitespace() => error("X::Syntax::Missing: Missing postfix"),
        // `i` is the one wordy postfix operator of the core.
        Some('i') if !second.is_some_and(|c| c.is_alphanumeric() || c == '_') => Ok(()),
        Some(c) if c.is_alphabetic() || c == '_' => {
            error("X::Syntax::Missing: Missing dot on method call")
        }
        _ => error("X::Syntax::Malformed: Malformed postfix"),
    }
}

/// Reject what follows a method-call modifier (`.+`, `.*`, `.?`, `.^`) when it
/// cannot start a method name, the way rakudo does: whitespace, a digit or the
/// end of input is `Malformed postfix call`, any other non-name character (a
/// paren, an operator symbol) is `Cannot use .+ on a non-identifier method
/// call`. A name may start with an identifier character, a quote (a quoted
/// method name), a sigil (a dynamic name) or `::` (a qualified name).
// Cost: O(1).
pub(in crate::parser) fn reject_modified_non_identifier(
    modifier: char,
    rest: &str,
) -> Result<(), PError> {
    let Some(c) = rest.chars().next() else {
        return Err(PError::malformed("postfix call", rest));
    };
    if c.is_whitespace() || c.is_ascii_digit() {
        return Err(PError::malformed("postfix call", rest));
    }
    if c.is_alphabetic()
        || c == '_'
        || matches!(c, '$' | '@' | '%' | '&' | '\'' | '"' | ':')
        || !c.is_ascii()
    {
        return Ok(());
    }
    let message = format!("Cannot use .{modifier} on a non-identifier method call");
    Err(fatal_exception(
        "X::Comp::AdHoc",
        ("payload", message.clone()),
        message,
        rest,
    ))
}
