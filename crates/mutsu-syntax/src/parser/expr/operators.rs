use crate::token_kind::TokenKind;

use super::super::helpers::is_ident_char;
use super::super::parse_result::{PError, merge_expected_messages};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ComparisonOp {
    StrictEq,
    StrictNe,
    NumEq,
    NotDivisibleBy,
    NumNe,
    SmartNotMatch,
    SmartMatch,
    Spaceship,
    NumLe,
    NumGe,
    NumLt,
    NumGt,
    StrEq,
    StrNe,
    StrLt,
    StrGt,
    StrLe,
    StrGe,
    Leg,
    Cmp,
    Coll,
    Unicmp,
    Eqv,
    Before,
    After,
    ApproxEq,
    ContainerEq,
    ContainerNe,
}

impl ComparisonOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            ComparisonOp::StrictEq => TokenKind::EqEqEq,
            ComparisonOp::StrictNe => TokenKind::BangEqEqEq,
            ComparisonOp::NumEq => TokenKind::EqEq,
            ComparisonOp::NotDivisibleBy => TokenKind::BangPercentPercent,
            ComparisonOp::NumNe => TokenKind::BangEq,
            ComparisonOp::SmartNotMatch => TokenKind::BangTilde,
            ComparisonOp::SmartMatch => TokenKind::SmartMatch,
            ComparisonOp::Spaceship => TokenKind::LtEqGt,
            ComparisonOp::NumLe => TokenKind::Lte,
            ComparisonOp::NumGe => TokenKind::Gte,
            ComparisonOp::NumLt => TokenKind::Lt,
            ComparisonOp::NumGt => TokenKind::Gt,
            ComparisonOp::StrEq => TokenKind::Ident("eq".to_string()),
            ComparisonOp::StrNe => TokenKind::Ident("ne".to_string()),
            ComparisonOp::StrLt => TokenKind::Ident("lt".to_string()),
            ComparisonOp::StrGt => TokenKind::Ident("gt".to_string()),
            ComparisonOp::StrLe => TokenKind::Ident("le".to_string()),
            ComparisonOp::StrGe => TokenKind::Ident("ge".to_string()),
            ComparisonOp::Leg => TokenKind::Ident("leg".to_string()),
            ComparisonOp::Cmp => TokenKind::Ident("cmp".to_string()),
            ComparisonOp::Coll => TokenKind::Ident("coll".to_string()),
            ComparisonOp::Unicmp => TokenKind::Ident("unicmp".to_string()),
            ComparisonOp::Eqv => TokenKind::Ident("eqv".to_string()),
            ComparisonOp::Before => TokenKind::Ident("before".to_string()),
            ComparisonOp::After => TokenKind::Ident("after".to_string()),
            ComparisonOp::ApproxEq => TokenKind::Ident("=~=".to_string()),
            ComparisonOp::ContainerEq => TokenKind::Ident("=:=".to_string()),
            ComparisonOp::ContainerNe => TokenKind::Ident("!=:=".to_string()),
        }
    }

    /// The operator's Raku surface spelling, matching rakudo's own
    /// `X::Syntax::CannotMeta.operator` attribute value (verified against
    /// `raku -e '6 >== 2'` and friends -- see
    /// `src/parser/expr/precedence/ternary.rs::reject_diffy_assign_meta`).
    pub(super) fn source_spelling(self) -> &'static str {
        match self {
            ComparisonOp::StrictEq => "===",
            ComparisonOp::StrictNe => "!===",
            ComparisonOp::NumEq => "==",
            ComparisonOp::NotDivisibleBy => "!%%",
            ComparisonOp::NumNe => "!=",
            ComparisonOp::SmartNotMatch => "!~~",
            ComparisonOp::SmartMatch => "~~",
            ComparisonOp::Spaceship => "<=>",
            ComparisonOp::NumLe => "<=",
            ComparisonOp::NumGe => ">=",
            ComparisonOp::NumLt => "<",
            ComparisonOp::NumGt => ">",
            ComparisonOp::StrEq => "eq",
            ComparisonOp::StrNe => "ne",
            ComparisonOp::StrLt => "lt",
            ComparisonOp::StrGt => "gt",
            ComparisonOp::StrLe => "le",
            ComparisonOp::StrGe => "ge",
            ComparisonOp::Leg => "leg",
            ComparisonOp::Cmp => "cmp",
            ComparisonOp::Coll => "coll",
            ComparisonOp::Unicmp => "unicmp",
            ComparisonOp::Eqv => "eqv",
            ComparisonOp::Before => "before",
            ComparisonOp::After => "after",
            ComparisonOp::ApproxEq => "=~=",
            ComparisonOp::ContainerEq => "=:=",
            ComparisonOp::ContainerNe => "!=:=",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ConcatOp {
    Concat,
    Repeat,
    ListRepeat,
    Compose,
}

impl ConcatOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            ConcatOp::Concat => TokenKind::Tilde,
            ConcatOp::Repeat => TokenKind::Ident("x".to_string()),
            ConcatOp::ListRepeat => TokenKind::Ident("xx".to_string()),
            ConcatOp::Compose => TokenKind::Ident("o".to_string()),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum AdditiveOp {
    Add,
    Sub,
    BitOr,
    BitXor,
    StrBitOr,
    StrBitXor,
    BoolBitOr,
    BoolBitXor,
}

impl AdditiveOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            AdditiveOp::Add => TokenKind::Plus,
            AdditiveOp::Sub => TokenKind::Minus,
            AdditiveOp::BitOr => TokenKind::BitOr,
            AdditiveOp::BitXor => TokenKind::BitXor,
            AdditiveOp::StrBitOr => TokenKind::Ident("~|".to_string()),
            AdditiveOp::StrBitXor => TokenKind::Ident("~^".to_string()),
            AdditiveOp::BoolBitOr => TokenKind::Ident("?|".to_string()),
            AdditiveOp::BoolBitXor => TokenKind::Ident("?^".to_string()),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MultiplicativeOp {
    Mul,
    Div,
    Mod,
    DivisibleBy,
    IntDiv,
    IntMod,
    Gcd,
    Lcm,
    BitAnd,
    StrBitAnd,
    BoolBitAnd,
    BitShiftLeft,
    BitShiftRight,
    /// `~<` / `~>`: rakudo parses them, and dies NYI when they run.
    StrShiftLeft,
    StrShiftRight,
}

impl MultiplicativeOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            MultiplicativeOp::Mul => TokenKind::Star,
            MultiplicativeOp::Div => TokenKind::Slash,
            MultiplicativeOp::Mod => TokenKind::Percent,
            MultiplicativeOp::DivisibleBy => TokenKind::PercentPercent,
            MultiplicativeOp::IntDiv => TokenKind::Ident("div".to_string()),
            MultiplicativeOp::IntMod => TokenKind::Ident("mod".to_string()),
            MultiplicativeOp::Gcd => TokenKind::Ident("gcd".to_string()),
            MultiplicativeOp::Lcm => TokenKind::Ident("lcm".to_string()),
            MultiplicativeOp::BitAnd => TokenKind::BitAnd,
            MultiplicativeOp::StrBitAnd => TokenKind::Ident("~&".to_string()),
            MultiplicativeOp::BoolBitAnd => TokenKind::Ident("?&".to_string()),
            MultiplicativeOp::BitShiftLeft => TokenKind::BitShiftLeft,
            MultiplicativeOp::BitShiftRight => TokenKind::BitShiftRight,
            MultiplicativeOp::StrShiftLeft => TokenKind::Ident("~<".to_string()),
            MultiplicativeOp::StrShiftRight => TokenKind::Ident("~>".to_string()),
        }
    }
}

/// Parse only the pure concatenation operator (~), not x/xx/o.
pub(super) fn parse_pure_concat_op(r: &str) -> Option<(ConcatOp, usize)> {
    parse_pure_concat_op_plain(r)
        .or_else(|| crate::parser::expr::operators::sequential_meta(r, parse_pure_concat_op_plain))
}

fn parse_pure_concat_op_plain(r: &str) -> Option<(ConcatOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(r)
        && canonical == "o"
    {
        return Some((ConcatOp::Compose, len));
    }
    if r.starts_with('~')
        && !r.starts_with("~~")
        && !r.starts_with("~=")
        && !r.starts_with("~&")
        && !r.starts_with("~|")
        && !r.starts_with("~^")
        && !r.starts_with("~<")
        && !r.starts_with("~>")
    {
        Some((ConcatOp::Concat, 1))
    } else if r.starts_with('o') && word_infix_ends(&r[1..]) && !assign_meta_follows(&r[1..]) {
        Some((ConcatOp::Compose, 1))
    } else if r.starts_with('∘') && !assign_meta_follows(&r['∘'.len_utf8()..]) {
        Some((ConcatOp::Compose, '∘'.len_utf8()))
    } else {
        None
    }
}

/// Whether a word operator's spelling ends where `rest` starts: no
/// identifier character (Unicode letters included) or `-` continues it.
// Cost: O(1).
fn word_infix_ends(rest: &str) -> bool {
    !rest
        .chars()
        .next()
        .is_some_and(|c| c == '-' || crate::parser::helpers::is_raku_identifier_continue(c))
}

/// Parse replication operators (x, xx, o) — higher precedence than ~.
pub(super) fn parse_replication_op(r: &str) -> Option<(ConcatOp, usize)> {
    parse_replication_op_plain(r)
        .or_else(|| crate::parser::expr::operators::sequential_meta(r, parse_replication_op_plain))
}

fn parse_replication_op_plain(r: &str) -> Option<(ConcatOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(r) {
        return match canonical.as_str() {
            "x" => Some((ConcatOp::Repeat, len)),
            "xx" => Some((ConcatOp::ListRepeat, len)),
            _ => None,
        };
    }
    // A word operator ends at a word boundary: `0xΓαfe` is `0` followed by
    // the identifier `xΓαfe` (rakudo: Confused), not `0 x Γαfe`.
    if r.starts_with("xx") && word_infix_ends(&r[2..]) && r.as_bytes().get(2).copied() != Some(b'=')
    {
        Some((ConcatOp::ListRepeat, 2))
    } else if r.starts_with('x')
        && word_infix_ends(&r[1..])
        && r.as_bytes().get(1).copied() != Some(b'=')
    {
        Some((ConcatOp::Repeat, 1))
    } else {
        None
    }
}

/// Whether a doubled `++` / `--` in infix position is the additive infix
/// followed by a prefix operator: `(0 xx 2) ++ @a` is `(0 xx 2) + +@a` and
/// `1 -- 2` is `1 - -2` (rakudo agrees). Neither is an infix itself, and the
/// postfix `++` / `--` only attaches without whitespace, so it has already
/// been taken by the time the infix loop sees this.
fn infix_followed_by_prefix(r: &str) -> bool {
    parse_prefix_unary_op(&r[1..]).is_some()
}

pub(super) fn parse_additive_op(r: &str) -> Option<(AdditiveOp, usize)> {
    parse_additive_op_plain(r)
        .or_else(|| crate::parser::expr::operators::sequential_meta(r, parse_additive_op_plain))
}

fn parse_additive_op_plain(r: &str) -> Option<(AdditiveOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    // Unicode: − (U+2212 MINUS SIGN) subtraction
    if r.starts_with('\u{2212}') && !r.starts_with("\u{2212}=") {
        // A routine declared under this spelling is not one of `-`.
        if crate::parser::stmt::simple::is_user_defined_infix("\u{2212}") {
            return None;
        }
        return Some((AdditiveOp::Sub, '\u{2212}'.len_utf8()));
    }
    // Leave the compound-assignment forms (`+|=`, `+^=`, `~|=`, `~^=`) for the
    // assignment parser, mirroring the `+=` / `*=` guards; otherwise an indexed
    // lvalue (`@a[0] +|= 1`) reaches here as the bare operand and the operator
    // parser would eat the base op, stranding the `=`.
    if r.starts_with("+|") && !r.starts_with("+|=") {
        Some((AdditiveOp::BitOr, 2))
    } else if r.starts_with("+^") && !r.starts_with("+^=") {
        Some((AdditiveOp::BitXor, 2))
    } else if r.starts_with("~|") && !r.starts_with("~|=") {
        Some((AdditiveOp::StrBitOr, 2))
    } else if r.starts_with("~^") && !r.starts_with("~^=") {
        Some((AdditiveOp::StrBitXor, 2))
    } else if r.starts_with("?|") && !r.starts_with("?|=") {
        Some((AdditiveOp::BoolBitOr, 2))
    } else if r.starts_with("?^") && !r.starts_with("?^=") {
        Some((AdditiveOp::BoolBitXor, 2))
    } else if r.starts_with('+')
        && (!r.starts_with("++") || infix_followed_by_prefix(r))
        && !r.starts_with("+=")
        && !r.starts_with("+<")
        && !r.starts_with("+>")
        && !r.starts_with("+&")
        // `+|=` / `+^=` are guarded above (compound assign): don't let the bare
        // `+` fall through and eat the `+`, stranding the `|=` / `^=`.
        && !r.starts_with("+|")
        && !r.starts_with("+^")
    {
        Some((AdditiveOp::Add, 1))
    } else if r.starts_with('-')
        && (!r.starts_with("--") || infix_followed_by_prefix(r))
        && !r.starts_with("-=")
        && !r.starts_with("->")
    {
        Some((AdditiveOp::Sub, 1))
    } else {
        None
    }
}

/// Whether `r` starts with the word infix `kw` (`div`/`mod`/`gcd`/`lcm`) as an
/// operator: it must be a whole word (not a longer identifier) and must not be
/// the start of a compound assignment (`div=` etc.). Mirrors how the symbolic
/// multiplicative ops guard against `*=` / `%=`, so a word compound assignment
/// like `$n div= $p` — including as the operand of a looser operator such as
/// `and` — is left for the assignment parser instead of being eaten as `div`.
fn word_infix_at(r: &str, kw: &str) -> bool {
    r.starts_with(kw)
        && !is_ident_char(r.as_bytes().get(kw.len()).copied())
        && r.as_bytes().get(kw.len()).copied() != Some(b'=')
}

pub(super) fn parse_multiplicative_op(r: &str) -> Option<(MultiplicativeOp, usize)> {
    parse_multiplicative_op_plain(r).or_else(|| {
        crate::parser::expr::operators::sequential_meta(r, parse_multiplicative_op_plain)
    })
}

fn parse_multiplicative_op_plain(r: &str) -> Option<(MultiplicativeOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(r) {
        return match canonical.as_str() {
            "div" => Some((MultiplicativeOp::IntDiv, len)),
            "mod" => Some((MultiplicativeOp::IntMod, len)),
            "gcd" => Some((MultiplicativeOp::Gcd, len)),
            "lcm" => Some((MultiplicativeOp::Lcm, len)),
            _ => None,
        };
    }
    // Unicode: multiply (U+00D7) -- skip if user-defined infix exists (the caller
    // then parses it as a multiplicative-precedence `infix:<×>` call so the user
    // candidate dispatches), and (like the ASCII `*` below) leave `×=` for the
    // compound-assignment parser.
    if r.starts_with('\u{00D7}')
        && !r.starts_with("\u{00D7}=")
        && !super::super::stmt::simple::is_user_defined_infix("\u{00D7}")
    {
        return Some((MultiplicativeOp::Mul, '\u{00D7}'.len_utf8()));
    }
    // Unicode: divide (U+00F7) -- skip if user-defined infix exists, and leave
    // `÷=` for the compound-assignment parser.
    if r.starts_with('\u{00F7}')
        && !r.starts_with("\u{00F7}=")
        && !super::super::stmt::simple::is_user_defined_infix("\u{00F7}")
    {
        return Some((MultiplicativeOp::Div, '\u{00F7}'.len_utf8()));
    }
    // As with `*=`, leave every compound-assignment form (`+&=`, `~&=`, `+<=`,
    // `+>=`, `/=`) for the assignment parser so an indexed lvalue such as
    // `@a[0] /= 2` parses (the operator parser would otherwise eat the base op
    // and strand the `=`).
    if r.starts_with("+&") && !r.starts_with("+&=") {
        Some((MultiplicativeOp::BitAnd, 2))
    } else if r.starts_with("~&") && !r.starts_with("~&=") {
        Some((MultiplicativeOp::StrBitAnd, 2))
    } else if r.starts_with("?&") && !r.starts_with("?&=") {
        Some((MultiplicativeOp::BoolBitAnd, 2))
    } else if r.starts_with("+<") && !r.starts_with("+<=") {
        Some((MultiplicativeOp::BitShiftLeft, 2))
    } else if r.starts_with("+>") && !r.starts_with("+>=") {
        Some((MultiplicativeOp::BitShiftRight, 2))
    } else if r.starts_with("~<") && !r.starts_with("~<=") {
        Some((MultiplicativeOp::StrShiftLeft, 2))
    } else if r.starts_with("~>") && !r.starts_with("~>=") {
        Some((MultiplicativeOp::StrShiftRight, 2))
    } else if r.starts_with('*') && !r.starts_with("**") && !r.starts_with("*=") {
        Some((MultiplicativeOp::Mul, 1))
    } else if r.starts_with('/') && !r.starts_with("//") && !r.starts_with("/=") {
        Some((MultiplicativeOp::Div, 1))
    } else if r.starts_with('%') && !r.starts_with("%%") && !r.starts_with("%=") {
        Some((MultiplicativeOp::Mod, 1))
    } else if r.starts_with("%%") && (!r.starts_with("%%=") || r.starts_with("%%==")) {
        // `%%=` is the assignment metaoperator; the lvalue reaches it.
        Some((MultiplicativeOp::DivisibleBy, 2))
    } else if word_infix_at(r, "div") {
        Some((MultiplicativeOp::IntDiv, 3))
    } else if word_infix_at(r, "mod") {
        Some((MultiplicativeOp::IntMod, 3))
    } else if word_infix_at(r, "gcd") {
        Some((MultiplicativeOp::Gcd, 3))
    } else if word_infix_at(r, "lcm") {
        Some((MultiplicativeOp::Lcm, 3))
    } else {
        None
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PrefixUnaryOp {
    Not,
    Boolify,
    PreInc,
    PreDec,
    Negate,
    Positive,
    Stringify,
    IntBitNeg,  // +^ integer bitwise negation
    BoolBitNeg, // ?^ boolean bitwise negation
    StrBitNeg,  // ~^ string/buffer bitwise negation
}

impl PrefixUnaryOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            PrefixUnaryOp::Not => TokenKind::Bang,
            PrefixUnaryOp::Boolify => TokenKind::Question,
            PrefixUnaryOp::PreInc => TokenKind::PlusPlus,
            PrefixUnaryOp::PreDec => TokenKind::MinusMinus,
            PrefixUnaryOp::Negate => TokenKind::Minus,
            PrefixUnaryOp::Positive => TokenKind::Plus,
            PrefixUnaryOp::Stringify => TokenKind::Tilde,
            PrefixUnaryOp::IntBitNeg => TokenKind::IntBitNeg,
            PrefixUnaryOp::BoolBitNeg => TokenKind::BoolBitNeg,
            PrefixUnaryOp::StrBitNeg => TokenKind::StrBitNeg,
        }
    }

    pub(super) fn consumes_ws(self) -> bool {
        matches!(
            self,
            PrefixUnaryOp::Not
                | PrefixUnaryOp::Boolify
                | PrefixUnaryOp::Negate
                | PrefixUnaryOp::Positive
                | PrefixUnaryOp::Stringify
                | PrefixUnaryOp::IntBitNeg
                | PrefixUnaryOp::BoolBitNeg
                | PrefixUnaryOp::StrBitNeg
        )
    }

    pub(super) fn parses_postfix_target(self) -> bool {
        false
    }

    pub(super) fn prefix_symbol(self) -> Option<&'static str> {
        match self {
            PrefixUnaryOp::Not => Some("!"),
            PrefixUnaryOp::Boolify => Some("?"),
            PrefixUnaryOp::Negate => Some("-"),
            PrefixUnaryOp::Positive => Some("+"),
            PrefixUnaryOp::Stringify => Some("~"),
            PrefixUnaryOp::IntBitNeg => Some("+^"),
            PrefixUnaryOp::BoolBitNeg => Some("?^"),
            PrefixUnaryOp::StrBitNeg => Some("~^"),
            PrefixUnaryOp::PreInc | PrefixUnaryOp::PreDec => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PostfixUpdateOp {
    Inc,
    Dec,
}

impl PostfixUpdateOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            PostfixUpdateOp::Inc => TokenKind::PlusPlus,
            PostfixUpdateOp::Dec => TokenKind::MinusMinus,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::parser) enum LogicalOp {
    Or,         // or (word)
    And,        // and (word)
    OrOr,       // ||
    AndAnd,     // &&
    XorXor,     // ^^
    DefinedOr,  // //
    AndThen,    // andthen
    NotAndThen, // notandthen
    OrElse,     // orelse
    Min,        // min (infix)
    Max,        // max (infix)
    /// A declared operator at the level of the word-logicals or near it.
    Declared,
}

impl LogicalOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            LogicalOp::Or => TokenKind::OrWord,
            LogicalOp::And => TokenKind::AndWord,
            LogicalOp::OrOr => TokenKind::OrOr,
            LogicalOp::AndAnd => TokenKind::AndAnd,
            LogicalOp::XorXor => TokenKind::XorXor,
            LogicalOp::DefinedOr => TokenKind::SlashSlash,
            LogicalOp::AndThen => TokenKind::AndThen,
            LogicalOp::NotAndThen => TokenKind::NotAndThen,
            LogicalOp::OrElse => TokenKind::OrElse,
            LogicalOp::Min => TokenKind::Ident("min".to_string()),
            LogicalOp::Max => TokenKind::Ident("max".to_string()),
            // `word_logical` builds the call of a declared operator itself.
            LogicalOp::Declared => TokenKind::Ident(String::new()),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum FeedOp {
    ToRight,     // ==>
    ToLeft,      // <==
    AppendRight, // ==>>
    AppendLeft,  // <<==
}

pub(super) fn parse_prefix_unary_op(input: &str) -> Option<(PrefixUnaryOp, usize)> {
    // `sub term:<|AB|>`: the longer declared term wins over a prefix `|`.
    if !input.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && crate::parser::stmt::simple::match_user_declared_term_symbol(input)
            .is_some_and(|(_, len, _)| len > 2)
    {
        return None;
    }
    let next_non_ws = |s: &str| s.trim_start().chars().next();
    let starts_hyper_prefix_marker = |s: &str| s.starts_with('\u{00AB}') || s.starts_with("<<");
    let starts_user_prefix_op = |s: &str| {
        crate::parser::stmt::simple::match_user_declared_prefix_op(s.trim_start()).is_some()
            // A declared symbol term: `-♥` (#22962).
            || crate::parser::stmt::simple::match_user_declared_term_symbol(s.trim_start())
                .is_some()
    };
    let unary_term_start = |c: char| {
        c == '$'
            || c == '@'
            || c == '%'
            || c == '&'
            || c == '('
            || c == '['
            || c == '{'
            || c == '<'
            || c == '"'
            || c == '\''
            // Curly and corner-bracket quotes: `+“42”`, `+｢42｣` (#22962).
            || matches!(c, '‘' | '‚' | '’' | '“' | '„' | '”' | '｢')
            || c == '/'
            || c == '*'
            // A capture: `+\(1, 2)`.
            || c == '\\'
            // A radix literal or a pair: `-:16<ff>`, `+:x` (#23182).
            || c == ':'
            || c == '\u{221E}'
            || c.is_ascii_digit()
            || crate::ucd::numeric::unicode_decimal_digit_value(c).is_some()
            || c.is_alphabetic()
            || crate::ucd::numeric::unicode_rat_value(c).is_some()
            || crate::ucd::numeric::unicode_numeric_int_value(c).is_some()
    };
    // A symbolic prefix (`+`, `-`, `~`) may be followed by ANOTHER prefix
    // operator: `+!$x` is `+(!$x)`, `-?$x` is `-(?$x)`. Without this the leading
    // `+`/`-`/`~` falls through to numeric-literal parsing and fails on the `!`.
    // The atomic-fetch prefix `⚛` counts too (`+⚛$x`, `-⚛$!attr`): it is parsed
    // by `prefix_expr` itself rather than returned from here, so without naming
    // it the leading `+`/`-` fell through to numeric-literal parsing (#9324).
    let starts_another_prefix = |s: &str| {
        let s = s.trim_start();
        s.starts_with(['\u{269B}', '^']) || parse_prefix_unary_op(s).is_some()
    };
    // A word infix operator's own name (`eq`, `and`, `div`, ...) can never be
    // a term, so `!!eq`/`!!and`/`!!div` are illegal ("doubled prefix:<!>",
    // `X::Syntax::Confused`) rather than double negation of a bareword call
    // (roast/S03-metaops/not.t). Only the whole glued word matters, not a
    // longer identifier merely starting with one (`!!equals` is fine).
    // `?|@a`, `+|(1, 2)`: a symbolic prefix glued to a prefix `|` slip. In
    // term position the infix `?|` / `+|` / `~|` cannot start, so a `|`
    // followed by a term is the slip.
    let glued_slip = |s: &str| {
        s.strip_prefix('|')
            .and_then(|rest| rest.chars().next())
            .is_some_and(unary_term_start)
    };
    let glued_word_is_infix_op = |s: &str| {
        let word_len = s.bytes().take_while(|&b| is_ident_char(Some(b))).count();
        word_len > 0 && crate::parser::primary::var::is_known_word_infix(&s[..word_len])
    };
    if input.starts_with('!')
        && !input.starts_with("!~~")
        && !input.starts_with("!%%")
        && !input.starts_with("!===")
        // `!!` is ALSO the ternary's else marker (`$c ?? $a !! $b`) and the
        // start of the `!!!` fatal-stub operator (handled elsewhere as its
        // own atomic 3-char marker, matched first), so `!!` is a
        // double-negation prefix (`!!$x` == `!(!$x)`, raku's idiomatic
        // "boolify") only when glued directly onto its term with no
        // whitespace, the third character is not itself `!`, and the glued
        // word (if any) is not itself a word infix operator's name --
        // exactly the distinctions raku makes (`!!$x` is `True`; `!! $x`
        // with a space, `!!!x` with three bangs, and `!!eq` are each raku's
        // own "Confused"/"Two terms in a row" error, never double
        // negation). A ternary's `!!` marker always has a space on both
        // sides, so this glued-only check can never mistake it for one
        // (#8206).
        && (!input.starts_with("!!")
            || (!input.starts_with("!!!")
                && matches!(input[2..].chars().next(), Some(c) if unary_term_start(c) || c == '.')
                && !glued_word_is_infix_op(&input[2..])))
    {
        Some((PrefixUnaryOp::Not, 1))
    } else if input.starts_with("?^") {
        Some((PrefixUnaryOp::BoolBitNeg, 2))
    } else if input.starts_with('?')
        && !input.starts_with("??")
        && (!input.starts_with("?|") || glued_slip(&input[1..]))
    {
        Some((PrefixUnaryOp::Boolify, 1))
    } else if input.starts_with("++") {
        Some((PrefixUnaryOp::PreInc, 2))
    } else if input.starts_with("--") {
        Some((PrefixUnaryOp::PreDec, 2))
    } else if input.starts_with('-')
        && !input.starts_with("--")
        && !input.starts_with("->")
        && (starts_hyper_prefix_marker(&input[1..])
            || starts_user_prefix_op(&input[1..])
            || starts_another_prefix(&input[1..])
            || glued_slip(&input[1..])
            || (matches!(next_non_ws(&input[1..]), Some(c) if unary_term_start(c) || c == '.')))
    // topic call / ∞
    {
        Some((PrefixUnaryOp::Negate, 1))
    } else if input.starts_with('\u{2212}') {
        // − (U+2212 MINUS SIGN) as prefix negation
        Some((PrefixUnaryOp::Negate, '\u{2212}'.len_utf8()))
    } else if input.starts_with("+^") {
        Some((PrefixUnaryOp::IntBitNeg, 2))
    } else if input.starts_with('+')
        && !input.starts_with("++")
        && (starts_hyper_prefix_marker(&input[1..])
            || starts_user_prefix_op(&input[1..])
            || starts_another_prefix(&input[1..])
            || glued_slip(&input[1..])
            || matches!(next_non_ws(&input[1..]), Some(c) if unary_term_start(c) || c == '.'))
    {
        Some((PrefixUnaryOp::Positive, 1))
    } else if input.starts_with("~^") {
        Some((PrefixUnaryOp::StrBitNeg, 2))
    } else if input.starts_with('~')
        && !input.starts_with("~~")
        && (starts_hyper_prefix_marker(&input[1..])
            || starts_user_prefix_op(&input[1..])
            || starts_another_prefix(&input[1..])
            || glued_slip(&input[1..])
            || matches!(next_non_ws(&input[1..]), Some(c) if unary_term_start(c) || c == '.'))
    {
        Some((PrefixUnaryOp::Stringify, 1))
    } else {
        None
    }
}

pub(super) fn parse_feed_op(r: &str) -> Option<(FeedOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    if r.starts_with("==>>") {
        Some((FeedOp::AppendRight, 4))
    } else if r.starts_with("<<==") {
        Some((FeedOp::AppendLeft, 4))
    } else if r.starts_with("==>") {
        Some((FeedOp::ToRight, 3))
    } else if r.starts_with("<==") {
        Some((FeedOp::ToLeft, 3))
    } else {
        None
    }
}

pub(super) fn parse_postfix_update_op(input: &str) -> Option<(PostfixUpdateOp, usize)> {
    if input.starts_with("++") {
        Some((PostfixUpdateOp::Inc, 2))
    } else if input.starts_with("--") {
        // `$x = True-->Int` in a signature: `-->` is the return-type arrow.
        if input.starts_with("-->") && crate::parser::stmt::sub_param::in_param_default() {
            return None;
        }
        Some((PostfixUpdateOp::Dec, 2))
    } else {
        None
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum JunctionInfixOp {
    Any, // |
    All, // &
    One, // ^
}

impl JunctionInfixOp {
    pub(super) fn token_kind(self) -> TokenKind {
        match self {
            JunctionInfixOp::Any => TokenKind::Pipe,
            JunctionInfixOp::All => TokenKind::Ampersand,
            JunctionInfixOp::One => TokenKind::Caret,
        }
    }
}

pub(super) fn parse_junction_infix_op(input: &str) -> Option<(JunctionInfixOp, usize)> {
    parse_junction_infix_op_after(input, false)
}

/// [`parse_junction_infix_op`], told whether the operator is written GLUED to
/// the left operand (no whitespace between them).
///
/// It only changes the `&` case, and only to narrow the sigil guard below. A
/// `&name` term is what makes `f &g` pass `&g` to the listop `f` rather than
/// all-junction two calls — but a sigil opens a TERM, and a term cannot begin
/// in the middle of a token, so `f&g` has no such reading and the `&` there is
/// the infix. rakudo agrees on both: `sub f($x) {...}; f &g` binds `&g`, while
/// `f&g` is "Calling f() will never work with declared signature ($x)", i.e.
/// two operands of `&`. Without this, every glued all-junction of two barewords
/// — `Int&Str`, `A&B` over an enum's values — was a hard parse error (#7954).
pub(super) fn parse_junction_infix_op_after(
    input: &str,
    glued_left: bool,
) -> Option<(JunctionInfixOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    // | but not || or |=
    if input.starts_with('|') && !input.starts_with("||") && !input.starts_with("|=") {
        Some((JunctionInfixOp::Any, 1))
    // & but not && or &=
    } else if input.starts_with('&') && !input.starts_with("&&") && !input.starts_with("&=") {
        // Make sure it's not a sigil (e.g. &func)
        if !glued_left
            && let Some(&c) = input.as_bytes().get(1)
            && (c.is_ascii_alphabetic()
                || c == b'_'
                || c == b'?'
                || c == b'!'
                || c == b'^'
                || c == b'*'
                || c == b'['
                || c == b':')
        {
            return None;
        }
        Some((JunctionInfixOp::All, 1))
    // ^ but not ^.. or ^… or ^^ or ^= or a start-excluding flip-flop (^ff / ^fff …)
    } else if input.starts_with('^')
        && !input.starts_with("^.")
        && !input.starts_with("^\u{2026}")
        && !input.starts_with("^^")
        && !input.starts_with("^=")
        && !starts_with_caret_flipflop(input)
    {
        Some((JunctionInfixOp::One, 1))
    } else {
        None
    }
}

/// True when `input` begins with a start-excluding flip-flop operator
/// (`^ff`, `^ff^`, `^fff`, `^fff^`). These must not be mis-parsed as the
/// one-junction infix `^` followed by a bare `ff`/`fff`.
fn starts_with_caret_flipflop(input: &str) -> bool {
    for op in ["^fff^", "^fff", "^ff^", "^ff"] {
        if let Some(rest) = input.strip_prefix(op)
            && !is_ident_char(rest.as_bytes().first().copied())
        {
            return true;
        }
    }
    false
}

pub(super) fn parse_or_or_op(input: &str) -> Option<(LogicalOp, usize)> {
    parse_or_or_op_plain(input)
        .or_else(|| crate::parser::expr::operators::sequential_meta(input, parse_or_or_op_plain))
}

fn parse_or_or_op_plain(input: &str) -> Option<(LogicalOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(input) {
        return match canonical.as_str() {
            "min" => Some((LogicalOp::Min, len)),
            "max" => Some((LogicalOp::Max, len)),
            _ => None,
        };
    }
    if input.starts_with("||") && !input.starts_with("||=") {
        Some((LogicalOp::OrOr, 2))
    } else if input.starts_with("^^") && !input.starts_with("^^=") {
        Some((LogicalOp::XorXor, 2))
    } else if input.starts_with("//") && !input.starts_with("///") && !input.starts_with("//=") {
        Some((LogicalOp::DefinedOr, 2))
    // `min=` / `max=` are compound assignments, not the infix followed by `=` — the same
    // exclusion `||=` and `//=` get above. Without it, `(state $b) max= $_` eats the `max`
    // here and then fails to find a right-hand expression.
    } else if input.starts_with("min")
        && !is_ident_char(input.as_bytes().get(3).copied())
        && !input.starts_with("min=")
    {
        Some((LogicalOp::Min, 3))
    } else if input.starts_with("max")
        && !is_ident_char(input.as_bytes().get(3).copied())
        && !input.starts_with("max=")
    {
        Some((LogicalOp::Max, 3))
    } else {
        None
    }
}

pub(super) fn parse_and_and_op(input: &str) -> Option<(LogicalOp, usize)> {
    parse_and_and_op_plain(input)
        .or_else(|| crate::parser::expr::operators::sequential_meta(input, parse_and_and_op_plain))
}

fn parse_and_and_op_plain(input: &str) -> Option<(LogicalOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    if input.starts_with("&&") && !input.starts_with("&&=") {
        Some((LogicalOp::AndAnd, 2))
    } else {
        None
    }
}

/// Parse negated logical operator: `!||`, `!^^`, `!&&`
/// Returns (inner_op, total_len) where total_len includes the `!` prefix.
pub(super) fn parse_negated_logical_op(input: &str) -> Option<(LogicalOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    let inner = input.strip_prefix('!')?;
    if let Some((op, len)) = parse_or_or_op(inner) {
        // Only negate ||, ^^; not // or min/max
        if matches!(op, LogicalOp::OrOr | LogicalOp::XorXor) {
            return Some((op, len + 1));
        }
    }
    if let Some((op, len)) = parse_and_and_op(inner) {
        return Some((op, len + 1));
    }
    None
}

pub(in crate::parser) fn parse_word_logical_op(input: &str) -> Option<(LogicalOp, usize)> {
    parse_word_logical_op_plain(input)
        .or_else(|| {
            crate::parser::expr::operators::sequential_meta(input, parse_word_logical_op_plain)
        })
        .or_else(|| negated_word_logical_op(input))
        .or_else(|| {
            let (_, len) = crate::parser::stmt::simple::declared_word_level_infix(input)?;
            Some((LogicalOp::Declared, len))
        })
}

/// The negate metaoperator on a word-logical infix: `!or`, `!xor`, `!and`
/// (rakudo: `1 !or 0` is `False`). The other word-logicals return their
/// operand rather than a Bool, so they take no `!`.
// Cost: O(1).
fn negated_word_logical_op(input: &str) -> Option<(LogicalOp, usize)> {
    let inner = input.strip_prefix('!')?;
    match parse_word_logical_op_plain(inner)? {
        (op @ (LogicalOp::Or | LogicalOp::XorXor | LogicalOp::And), len) => Some((op, len + 1)),
        _ => None,
    }
}

/// `binary` negated when its word-logical infix was spelled with the negate
/// metaoperator (`!or`): `!(a or b)`.
// Cost: O(1).
pub(in crate::parser) fn negate_word_logical(
    negated: bool,
    binary: crate::ast::Expr,
) -> crate::ast::Expr {
    if negated {
        crate::ast::Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(binary),
            word: false,
        }
    } else {
        binary
    }
}

fn parse_word_logical_op_plain(input: &str) -> Option<(LogicalOp, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(input) {
        return match canonical.as_str() {
            "or" => Some((LogicalOp::Or, len)),
            "xor" => Some((LogicalOp::XorXor, len)),
            "orelse" => Some((LogicalOp::OrElse, len)),
            "and" => Some((LogicalOp::And, len)),
            "andthen" => Some((LogicalOp::AndThen, len)),
            "notandthen" => Some((LogicalOp::NotAndThen, len)),
            _ => None,
        };
    }
    // Helper: check that the keyword is followed by a word boundary AND is not
    // immediately followed by `=` (which would make it a compound assignment
    // like `or=`, `and=`, `orelse=`, etc.).
    let is_op_boundary =
        |b: Option<&u8>| -> bool { !is_ident_char(b.copied()) && b != Some(&b'=') };
    if input.starts_with("orelse") && is_op_boundary(input.as_bytes().get(6)) {
        Some((LogicalOp::OrElse, 6))
    } else if input.starts_with("or") && is_op_boundary(input.as_bytes().get(2)) {
        Some((LogicalOp::Or, 2))
    } else if input.starts_with("xor") && is_op_boundary(input.as_bytes().get(3)) {
        Some((LogicalOp::XorXor, 3))
    } else if input.starts_with("andthen") && is_op_boundary(input.as_bytes().get(7)) {
        Some((LogicalOp::AndThen, 7))
    } else if input.starts_with("notandthen") && is_op_boundary(input.as_bytes().get(10)) {
        Some((LogicalOp::NotAndThen, 10))
    } else if input.starts_with("and") && is_op_boundary(input.as_bytes().get(3)) {
        Some((LogicalOp::And, 3))
    } else {
        None
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::parser) enum ExprMode {
    Full,
    NoSequence,
    /// For listop arguments: excludes both sequence (...) and feed (==>) operators.
    NoSequenceNoFeed,
    /// For listop / colon-method argument elements: like `NoSequenceNoFeed`, but
    /// also stops before the loose word-logical operators (`and`/`or`/`andthen`/
    /// `orelse`/`notandthen`/`xor`), which are looser than the comma-list of a
    /// listop call. `f $x andthen $y` is `(f $x) andthen $y`, not `f($x andthen $y)`.
    ListopArg,
}

pub(super) fn enrich_expected_error(
    err: PError,
    context: impl Into<std::borrow::Cow<'static, str>>,
    remaining_len_fallback: usize,
) -> PError {
    // Preserve fatal errors (non-recoverable parse errors)
    if err.is_fatal() {
        return err;
    }
    PError {
        messages: merge_expected_messages(context, &err.messages),
        remaining_len: err.remaining_len.or(Some(remaining_len_fallback)),
        exception: None,
    }
}

/// rakudo's `S` (sequential) metaoperator: `S` glued to an infix (`S%%`,
/// `S..`, `Sorelse`) is that infix, evaluated without the parallelism a
/// junction or hyper operator could give it. mutsu never runs an infix in
/// parallel, so the metaoperator only has to be accepted: `parse_op` reads the
/// base operator after the `S`, and the returned length covers the `S` too.
///
/// Brackets around an infix (`1 [+] 2`, `1 [S+] 2`) change nothing either: it
/// keeps its precedence and its associativity ([`bracketed_op`]).
// Cost: O(parse_op).
pub(in crate::parser) fn sequential_meta<T>(
    r: &str,
    parse_op: impl Fn(&str) -> Option<(T, usize)>,
) -> Option<(T, usize)> {
    if r.starts_with('[') {
        return bracketed_op(r, |inner| {
            parse_op(inner).or_else(|| sequential_op(inner, &parse_op))
        });
    }
    sequential_op(r, &parse_op)
}

/// The infix in the brackets at the start of `r`, as `parse_op` reads it, with
/// the length of the operator and its brackets. `None` when anything else is in
/// them (`[&foo]`, a subscript), and for the assignment metaoperator (`[+]=`),
/// which the assignment level reads.
// Cost: O(b + parse_op), b = nesting of the brackets.
pub(in crate::parser) fn bracketed_op<T>(
    r: &str,
    parse_op: impl Fn(&str) -> Option<(T, usize)>,
) -> Option<(T, usize)> {
    let inner = r.trim_start_matches('[');
    let depth = r.len() - inner.len();
    if depth == 0 || crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    let (op, len) = parse_op(inner)?;
    let after = &inner[len..];
    let closers = after.bytes().take(depth).take_while(|&b| b == b']').count();
    (closers == depth && !assign_meta_follows(&after[depth..])).then_some((op, len + 2 * depth))
}

/// [`sequential_meta`] without the brackets.
// Cost: O(parse_op).
fn sequential_op<T>(r: &str, parse_op: impl Fn(&str) -> Option<(T, usize)>) -> Option<(T, usize)> {
    // `1 SS+ 2`: sequential twice is sequential.
    let inner = r.strip_prefix('S')?.trim_start_matches('S');
    if inner.starts_with(char::is_whitespace)
        || crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r)
    {
        return None;
    }
    parse_op(inner).map(|(op, len)| (op, len + r.len() - inner.len()))
}

/// The [`crate::ast::BinaryForm`] of the word logical `op` spelled at `r`.
// Cost: O(1).
pub(in crate::parser) fn word_logical_form(r: &str, op: LogicalOp) -> crate::ast::BinaryForm {
    match sequential_form(r) {
        crate::ast::BinaryForm::Infix if op == LogicalOp::XorXor => {
            crate::ast::BinaryForm::LooseXor
        }
        form => form,
    }
}

/// The [`crate::ast::BinaryForm`] of a word-logical infix spelled at `r`:
/// `Sequential` under the `S` metaoperator (`Sorelse`), whose operands are not
/// thunks of their own when a `*` primes (`(Any Sorelse *.succ)(41)` is 42).
// Cost: O(1).
pub(in crate::parser) fn sequential_form(r: &str) -> crate::ast::BinaryForm {
    if r.starts_with('S') {
        crate::ast::BinaryForm::Sequential
    } else {
        crate::ast::BinaryForm::Infix
    }
}

/// Whether `rest`, right after an infix, is the `=` of its assignment
/// metaoperator (`&f o= &g`, `&f ∘= &g`, #22962), not `==` or `=>`.
// Cost: O(1).
fn assign_meta_follows(rest: &str) -> bool {
    rest.starts_with('=') && !rest.starts_with("==") && !rest.starts_with("=>")
}

#[cfg(test)]
mod tests {
    use super::ComparisonOp::*;
    use super::*;

    /// `chain_compare::is_chain_op` is the RakuAST lowering's copy of "which
    /// operators does the parser chain"; it must name every comparison except
    /// the structural ones.
    #[test]
    fn chain_ops_are_the_non_structural_comparisons() {
        let all = [
            StrictEq,
            StrictNe,
            NumEq,
            NotDivisibleBy,
            NumNe,
            SmartNotMatch,
            SmartMatch,
            Spaceship,
            NumLe,
            NumGe,
            NumLt,
            NumGt,
            StrEq,
            StrNe,
            StrLt,
            StrGt,
            StrLe,
            StrGe,
            Leg,
            Cmp,
            Coll,
            Unicmp,
            Eqv,
            Before,
            After,
            ApproxEq,
            ContainerEq,
            ContainerNe,
        ];
        for op in all {
            assert_eq!(
                crate::chain_compare::is_chain_op(&op.token_kind()),
                !crate::parser::expr::precedence::is_structural_comparison_op(op),
                "{:?}: chain op and structural op must be complements",
                op
            );
        }
        assert!(!crate::chain_compare::is_chain_op(&TokenKind::Plus));
        assert!(!crate::chain_compare::is_chain_op(&TokenKind::Ident(
            "x".to_string()
        )));
    }
}
