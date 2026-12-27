use crate::token_kind::TokenKind;

/// `name` cut at its first `:<`: the category and what follows of a name such
/// as `postfix:<!>`. A plain byte loop, as the names are short and most callers
/// ask about one per operator call.
// Cost: O(n), n = length of `name`.
pub fn split_category(name: &str) -> Option<(&str, &str)> {
    let at = name.as_bytes().windows(2).position(|pair| pair == b":<")?;
    Some((&name[..at], &name[at + 2..]))
}

/// Convert a `TokenKind` to its operator name string for runtime dispatch.
pub fn token_kind_to_op_name(op: &TokenKind) -> String {
    match op {
        TokenKind::Ident(name) => name.clone(),
        TokenKind::Plus => "+".to_string(),
        TokenKind::Minus => "-".to_string(),
        TokenKind::Star => "*".to_string(),
        TokenKind::StarStar => "**".to_string(),
        TokenKind::Slash => "/".to_string(),
        TokenKind::Percent => "%".to_string(),
        TokenKind::Tilde => "~".to_string(),
        TokenKind::Bang => "!".to_string(),
        TokenKind::Question => "?".to_string(),
        TokenKind::Caret => "^".to_string(),
        TokenKind::Ampersand => "&".to_string(),
        TokenKind::Pipe => "|".to_string(),
        TokenKind::Comma => ",".to_string(),
        TokenKind::EqEq => "==".to_string(),
        TokenKind::BangEq => "!=".to_string(),
        TokenKind::Lt => "<".to_string(),
        TokenKind::Lte => "<=".to_string(),
        TokenKind::Gt => ">".to_string(),
        TokenKind::Gte => ">=".to_string(),
        TokenKind::AndAnd => "&&".to_string(),
        TokenKind::OrOr => "||".to_string(),
        TokenKind::XorXor => "^^".to_string(),
        TokenKind::SmartMatch => "~~".to_string(),
        // `!~~` compiles via the dedicated `OpCode::SmartMatchExpr` path
        // (`compiler/expr_binary.rs`'s `SmartMatch | BangTilde` arm, which
        // always returns before reaching the generic `InfixFunc` fallback
        // that calls this function), so this string is read only by
        // `RakuAST::Infix` rendering (ADR-0033 Phase 2 section 2.5) and by
        // any other operator-name display -- it must be the real raku
        // operator spelling, not mutsu's old (wrong) two-tilde name.
        TokenKind::BangTilde => "!~~".to_string(),
        TokenKind::FatArrow => "=>".to_string(),
        TokenKind::LtEqGt => "<=>".to_string(),
        TokenKind::EqEqEq => "===".to_string(),
        TokenKind::BangEqEqEq => "!===".to_string(),
        TokenKind::DotDot => "..".to_string(),
        TokenKind::DotDotDot => "...".to_string(),
        TokenKind::BitAnd => "+&".to_string(),
        TokenKind::BitOr => "+|".to_string(),
        TokenKind::BitXor => "+^".to_string(),
        TokenKind::BitShiftLeft => "+<".to_string(),
        TokenKind::BitShiftRight => "+>".to_string(),
        TokenKind::StrBitAnd => "~&".to_string(),
        TokenKind::StrBitOr => "~|".to_string(),
        TokenKind::StrBitXor => "~^".to_string(),
        TokenKind::StrShiftLeft => "~<".to_string(),
        TokenKind::StrShiftRight => "~>".to_string(),
        TokenKind::BoolBitAnd => "?&".to_string(),
        TokenKind::BoolBitOr => "?|".to_string(),
        TokenKind::BoolBitXor => "?^".to_string(),
        TokenKind::IntBitNeg => "+^".to_string(),
        TokenKind::BoolBitNeg => "?^".to_string(),
        TokenKind::StrBitNeg => "~^".to_string(),
        TokenKind::PercentPercent => "%%".to_string(),
        TokenKind::BangPercentPercent => "!%%".to_string(),
        TokenKind::SlashSlash => "//".to_string(),
        TokenKind::OrElse => "orelse".to_string(),
        TokenKind::AndThen => "andthen".to_string(),
        TokenKind::NotAndThen => "notandthen".to_string(),
        TokenKind::OrWord => "or".to_string(),
        TokenKind::AndWord => "and".to_string(),
        TokenKind::BangBang => "!!".to_string(),
        TokenKind::QuestionQuestion => "??".to_string(),
        TokenKind::SetUnion => "(|)".to_string(),
        TokenKind::SetAddition => "(+)".to_string(),
        TokenKind::SetIntersect => "(&)".to_string(),
        TokenKind::SetMultiply => "(.)".to_string(),
        TokenKind::SetDiff => "(-)".to_string(),
        TokenKind::SetSymDiff => "(^)".to_string(),
        TokenKind::SetElem => "(elem)".to_string(),
        TokenKind::SetCont => "(cont)".to_string(),
        TokenKind::SetSubset => "(<=)".to_string(),
        TokenKind::SetSuperset => "(>=)".to_string(),
        TokenKind::SetStrictSubset => "(<)".to_string(),
        TokenKind::SetStrictSuperset => "(>)".to_string(),
        TokenKind::PlusPlus => "++".to_string(),
        TokenKind::MinusMinus => "--".to_string(),
        // The exclusive range family. Without these rows they fell to the
        // `{:?}` fallback below, so `.AST` rendered `Infix.new("DotDotCaret")`
        // — a Rust variant name, not an operator anyone wrote.
        TokenKind::DotDotCaret => "..^".to_string(),
        TokenKind::CaretDotDot => "^..".to_string(),
        TokenKind::CaretDotDotCaret => "^..^".to_string(),
        TokenKind::DotDotDotCaret => "...^".to_string(),
        // A `TokenKind` with no spelling here renders its Rust variant name.
        // That is fine for runtime dispatch (the lookup simply misses), but it
        // is how an internal name leaks into `.AST` — see the range rows above.
        // Add a row rather than relying on this.
        _ => format!("{:?}", op),
    }
}

/// Reverse of [`token_kind_to_op_name`] for the common infix operators, used to
/// lower a `RakuAST::Infix("...")` back to a `TokenKind` (ADR-0011 Phase 5).
/// Returns `None` for operators not yet handled by the RakuAST lowerer.
pub fn op_name_to_token_kind(name: &str) -> Option<TokenKind> {
    Some(match name {
        "+" => TokenKind::Plus,
        "-" => TokenKind::Minus,
        "*" => TokenKind::Star,
        "**" => TokenKind::StarStar,
        "/" => TokenKind::Slash,
        "%" => TokenKind::Percent,
        "%%" => TokenKind::PercentPercent,
        "~" => TokenKind::Tilde,
        "==" => TokenKind::EqEq,
        "!=" => TokenKind::BangEq,
        "<" => TokenKind::Lt,
        "<=" => TokenKind::Lte,
        ">" => TokenKind::Gt,
        ">=" => TokenKind::Gte,
        "<=>" => TokenKind::LtEqGt,
        "===" => TokenKind::EqEqEq,
        "&&" => TokenKind::AndAnd,
        "||" => TokenKind::OrOr,
        "^^" => TokenKind::XorXor,
        "//" => TokenKind::SlashSlash,
        ".." => TokenKind::DotDot,
        "..." => TokenKind::DotDotDot,
        // The excluding range and sequence infixes have tokens of their own;
        // as an `Ident` they would lower to a call of an undeclared infix.
        "..^" => TokenKind::DotDotCaret,
        "^.." => TokenKind::CaretDotDot,
        "^..^" => TokenKind::CaretDotDotCaret,
        "...^" => TokenKind::DotDotDotCaret,
        ":=" => TokenKind::Bind,
        "!%%" => TokenKind::BangPercentPercent,
        "!===" => TokenKind::BangEqEqEq,
        // The low-precedence logicals short-circuit; as an `Ident` they would
        // lower to an eager call that runs the right-hand side unconditionally
        // (`5 < 3 and say "X"` printed X).
        "and" => TokenKind::AndWord,
        "or" => TokenKind::OrWord,
        "+&" => TokenKind::BitAnd,
        "+|" => TokenKind::BitOr,
        "+^" => TokenKind::BitXor,
        "+<" => TokenKind::BitShiftLeft,
        "+>" => TokenKind::BitShiftRight,
        "~&" => TokenKind::StrBitAnd,
        "~|" => TokenKind::StrBitOr,
        "~^" => TokenKind::StrBitXor,
        "~<" => TokenKind::StrShiftLeft,
        "~>" => TokenKind::StrShiftRight,
        "?&" => TokenKind::BoolBitAnd,
        "?|" => TokenKind::BoolBitOr,
        "?^" => TokenKind::BoolBitXor,
        "(|)" => TokenKind::SetUnion,
        "(+)" => TokenKind::SetAddition,
        "(&)" => TokenKind::SetIntersect,
        "(.)" => TokenKind::SetMultiply,
        "(-)" => TokenKind::SetDiff,
        "(^)" => TokenKind::SetSymDiff,
        "(elem)" => TokenKind::SetElem,
        "(cont)" => TokenKind::SetCont,
        "(<=)" => TokenKind::SetSubset,
        "(>=)" => TokenKind::SetSuperset,
        "(<)" => TokenKind::SetStrictSubset,
        "(>)" => TokenKind::SetStrictSuperset,
        // Prefix-only operators (`!$x`, `?$x`). The prefixes shared with an infix
        // spelling (`-`/`+`/`~`) already map above.
        "!" => TokenKind::Bang,
        "?" => TokenKind::Question,
        "~~" => TokenKind::SmartMatch,
        "!~~" => TokenKind::BangTilde,
        "=>" | "⇒" => TokenKind::FatArrow,
        // Increment / decrement, which appear as a `Prefix` (`++$x`) and as the
        // only two `Postfix` operators (`$x++`). Without these two rows they
        // fell through to the `Ident` catch-all below, and an
        // `Expr::Unary { op: Ident("++") }` is not an increment to the compiler:
        // `EVAL(Q[my $x = 1; ++$x; say $x].AST)` silently printed 1.
        "++" => TokenKind::PlusPlus,
        "--" => TokenKind::MinusMinus,
        // The `andthen` family: raku renders these as a *list* infix, but
        // mutsu's internal AST keeps them as ordinary left-nested `Binary`
        // nodes with their own token kinds. Without these rows they fell to the
        // `Ident` catch-all below, which is a different (and unhandled)
        // operator to the compiler.
        "andthen" => TokenKind::AndThen,
        "orelse" => TokenKind::OrElse,
        "notandthen" => TokenKind::NotAndThen,
        // The junction constructors. Like the `andthen` family these are list
        // infixes in raku, so the RakuAST lowerer has to map them back to a
        // real token rather than the `Ident` catch-all below.
        "|" => TokenKind::Pipe,
        "&" => TokenKind::Ampersand,
        "^" => TokenKind::Caret,
        // Any remaining operator name is a named infix (`x`, `xx`, `eq`, `ne`,
        // `lt`/`gt`/`le`/`ge`, `cmp`, `leg`, `div`, `mod`, ...), which mutsu
        // represents with a generic `Ident` token (the inverse of
        // `token_kind_to_op_name`'s `Ident(name) => name`).
        name => TokenKind::Ident(name.to_string()),
    })
}

/// Resolve a prefix spelling separately where it collides with an infix.
pub fn prefix_op_name_to_token_kind(name: &str) -> Option<TokenKind> {
    match name {
        "+^" => Some(TokenKind::IntBitNeg),
        "?^" => Some(TokenKind::BoolBitNeg),
        "~^" => Some(TokenKind::StrBitNeg),
        _ => op_name_to_token_kind(name),
    }
}

/// Every Unicode infix alias, paired with the ASCII spelling it folds to.
///
/// One table, two readers, because they have to agree: [`canonical_infix`]
/// resolves the alias at run time, and the parser's meta-operator scanner
/// (`parse_meta_op`) has to *recognize* the same spellings to read
/// `@a Z× @b` at all. The scanner kept its own ASCII-only operator list, so
/// the runtime could fold `Z×` while the parser stopped dead at the non-ASCII
/// byte (#9034). Adding an alias here now reaches both.
///
/// Set operators (`∪`, `∩`, `⊍`, `∖`, `⊖`, ...) are deliberately absent: they
/// are not aliases of an ASCII infix — their `(|)`-style spellings are a
/// separate pairing, handled by the parser's `parse_meta_set_op` and by the
/// runtime's own set-operator dispatch.
pub const UNICODE_INFIX_ALIASES: &[(&str, &str)] = &[
    ("\u{2218}", "o"),   // ∘ function composition
    ("\u{00D7}", "*"),   // × multiplication
    ("\u{00F7}", "/"),   // ÷ division
    ("\u{2212}", "-"),   // − (U+2212) subtraction
    ("\u{2264}", "<="),  // ≤
    ("\u{2265}", ">="),  // ≥
    ("\u{2260}", "!="),  // ≠
    ("\u{2A75}", "=="),  // ⩵
    ("\u{2245}", "=~="), // ≅
    ("\u{21D2}", "=>"),  // ⇒
];

/// The ASCII spelling a Unicode operator alias folds to, or `op` unchanged.
///
/// Without the fold a `[×]` reduction reaches an `infix:<×>` lookup that does
/// not exist. The table is [`UNICODE_INFIX_ALIASES`].
pub fn canonical_infix(op: &str) -> &str {
    for (alias, ascii) in UNICODE_INFIX_ALIASES {
        if op == *alias {
            return ascii;
        }
    }
    op
}

/// Strip hyper-operator delimiters (`>>op<<`, `>>op>>`, `<<op<<`, `<<op>>`)
/// and their Unicode variants, returning the inner operator if found.
pub fn strip_hyper_delimiters(s: &str) -> Option<&str> {
    let after_left = s
        .strip_prefix(">>")
        .or_else(|| s.strip_prefix("<<"))
        .or_else(|| s.strip_prefix('\u{00BB}'))
        .or_else(|| s.strip_prefix('\u{00AB}'))?;
    let inner = after_left
        .strip_suffix(">>")
        .or_else(|| after_left.strip_suffix("<<"))
        .or_else(|| after_left.strip_suffix('\u{00BB}'))
        .or_else(|| after_left.strip_suffix('\u{00AB}'))?;
    if inner.is_empty() {
        return None;
    }
    Some(inner)
}

/// Whether `op` names a builtin infix the reduction / hyper / meta machinery
/// implements itself, rather than one it must resolve as a user routine.
///
/// Recurses through the `R`/`Z`/`X` meta prefixes and the hyper delimiters, so
/// `RZ+` and `>>+<<` answer `true` as well.
///
/// A Unicode alias is folded before the table lookup, so `×` answers like `*`
/// and, through the recursion above, so does `Z×`. Without the fold `[Z×]`
/// reached an `infix:<Z×>` user-routine lookup and died "Unknown function"
/// while the identical `[Z*]` worked — the bare `[×]` escaped it only because
/// `ReductionSpec::decode` folds the *whole* spelling, which leaves the alias
/// untouched once a meta prefix is in front of it (#9034).
pub fn is_builtin_infix(op: &str) -> bool {
    if let Some(inner) = op
        .strip_prefix('R')
        .or_else(|| op.strip_prefix('Z'))
        .or_else(|| op.strip_prefix('X'))
        && !inner.is_empty()
        && is_builtin_infix(inner)
    {
        return true;
    }
    if let Some(inner) = strip_hyper_delimiters(op)
        && is_builtin_infix(inner)
    {
        return true;
    }
    matches!(
        canonical_infix(op),
        "+" | "-"
            | "*"
            | "/"
            | "%"
            | "~"
            | "||"
            | "&&"
            | "//"
            | "%%"
            | "**"
            | "^^"
            | "+&"
            | "+|"
            | "+^"
            | "+<"
            | "+>"
            | "~&"
            | "~|"
            | "~^"
            | "~<"
            | "~>"
            | "?&"
            | "?|"
            | "?^"
            | "=="
            | "!="
            | "<"
            | ">"
            | "<="
            | ">="
            | "<=>"
            | "==="
            | "=:="
            | "!=:="
            | "=~="
            | "=>"
            | "eqv"
            | "eq"
            | "ne"
            | "lt"
            | "gt"
            | "le"
            | "ge"
            | "leg"
            | "cmp"
            | "~~"
            | "min"
            | "max"
            | "div"
            | "mod"
            | "gcd"
            | "lcm"
            | "and"
            | "or"
            | "not"
            | "andthen"
            | "orelse"
            | "notandthen"
            | "xor"
            | "="
            | "minmax"
            | ","
            | "after"
            | "before"
            | "X"
            | "Z"
            | "x"
            | "xx"
            | "&"
            | "|"
            | "^"
            | "o"
            | "∘"
            | "(-)"
            | "∖"
            | "(|)"
            | "∪"
            | "(&)"
            | "∩"
            | "(^)"
            | "⊖"
            | "(.)"
            | "⊍"
            | "(+)"
            | "⊎"
            | "(==)"
            | "≡"
            | "≢"
            | "(elem)"
            | "∈"
            | "∉"
            | "(cont)"
            | "∋"
            | "∌"
            | "(<=)"
            | "⊆"
            | "⊈"
            | "(>=)"
            | "⊇"
            | "⊉"
            | "(<)"
            | "⊂"
            | "⊄"
            | "(>)"
            | "⊃"
            | "⊅"
    )
}

#[cfg(test)]
mod tests {
    use super::{op_name_to_token_kind, prefix_op_name_to_token_kind, token_kind_to_op_name};
    use crate::token_kind::TokenKind;

    /// Every infix token the parser emits lowers back from its own spelling.
    /// A spelling that fell to the `Ident` catch-all instead compiled as a
    /// call of a named infix: `..^` died "Two terms in a row" and `and`
    /// lost its short circuit under the RakuAST round trip.
    #[test]
    fn infix_spellings_round_trip() {
        use TokenKind::*;
        let infixes = [
            Plus,
            Minus,
            Star,
            StarStar,
            Slash,
            Percent,
            PercentPercent,
            BangPercentPercent,
            Tilde,
            EqEq,
            BangEq,
            Lt,
            Lte,
            Gt,
            Gte,
            LtEqGt,
            EqEqEq,
            BangEqEqEq,
            AndAnd,
            OrOr,
            XorXor,
            SlashSlash,
            SmartMatch,
            BangTilde,
            FatArrow,
            DotDot,
            DotDotDot,
            DotDotCaret,
            CaretDotDot,
            CaretDotDotCaret,
            DotDotDotCaret,
            BitAnd,
            BitOr,
            BitXor,
            BitShiftLeft,
            BitShiftRight,
            StrBitAnd,
            StrBitOr,
            StrBitXor,
            StrShiftLeft,
            StrShiftRight,
            BoolBitAnd,
            BoolBitOr,
            BoolBitXor,
            OrElse,
            AndThen,
            NotAndThen,
            OrWord,
            AndWord,
            SetUnion,
            SetAddition,
            SetIntersect,
            SetMultiply,
            SetDiff,
            SetSymDiff,
            SetElem,
            SetCont,
            SetSubset,
            SetSuperset,
            SetStrictSubset,
            SetStrictSuperset,
            Pipe,
            Ampersand,
            Caret,
        ];
        for token in infixes {
            let name = token_kind_to_op_name(&token);
            assert_eq!(op_name_to_token_kind(&name), Some(token), "`{name}`");
        }
    }

    #[test]
    fn prefix_spellings_round_trip() {
        for token in [
            TokenKind::IntBitNeg,
            TokenKind::BoolBitNeg,
            TokenKind::StrBitNeg,
        ] {
            let name = token_kind_to_op_name(&token);
            assert_eq!(prefix_op_name_to_token_kind(&name), Some(token), "`{name}`");
        }
    }
}
