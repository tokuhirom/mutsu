use num_bigint::BigInt as NumBigInt;
use std::hash::{Hash, Hasher};

#[derive(Debug, Clone, PartialEq, Hash, serde::Serialize, serde::Deserialize)]
pub enum DStrPart {
    Lit(String),
    Var(String),
    Block(String),
}

/// The zero-argument ("identity") meaning of an infix operator, used by the
/// assignment metaop `$x OP= $y`.
///
/// Rakudo's `METAOP_ASSIGN` never feeds an undefined container to the base
/// infix: when `$x` holds a type object it substitutes the operator's
/// zero-argument value (`infix:<+>()` is `0`, `infix:<*>()` is `1`) and applies
/// the operator to *that*. Operators with no zero-argument candidate throw
/// instead. Keeping the substitution in its own step is what lets the bare
/// infix ops stay strict — `Int + 1` throws `X::Numeric::Uninitialized` while
/// `my Int $a; $a += 1` still yields `1`.
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum MetaAssignIdentity {
    /// `infix:<+>()` / `infix:<->()` are `0`.
    Zero,
    /// `infix:<*>()` / `infix:<**>()` are `1`.
    One,
    /// `infix:<~>()` is the empty string. Seeding it is also what keeps
    /// `my $x; $x ~= "a"` from emitting the "uninitialized value in string
    /// context" warning that the bare `$x ~ "a"` still does.
    EmptyStr,
    /// `infix:</>` has no zero-argument candidate.
    NoZeroArgDiv,
    /// `infix:<%>` has no zero-argument candidate.
    NoZeroArgMod,
    /// The word infixes `mod` and `div` have no zero-argument candidate: the
    /// call dies with "Too few positionals passed; expected 2 arguments".
    TooFewPositionals,
    /// `minmax()` is `Inf..-Inf` (`$r minmax= $x`).
    EmptyMinmax,
    /// `infix:<gcd>()` has no zero-argument meaning.
    NoZeroArgGcd,
    /// `infix:<lcm>()` has none that Rakudo can pick.
    NoZeroArgLcm,
    /// `infix:<max>()` is `-Inf`: `my $x; $x max= NaN` is `-Inf max NaN`.
    NegativeInfinity,
    /// `infix:<min>()` is `Inf`.
    PositiveInfinity,
    /// `infix:<+&>()` is `-1`, all bits set: `my $x; $x +&= 4` is `4`.
    AllBits,
    /// `infix:«+<»` has no zero-argument candidate.
    NoZeroArgShiftLeft,
    /// `infix:«+>»` has no zero-argument candidate.
    NoZeroArgShiftRight,
    /// `infix:<%%>` has no zero-argument candidate.
    NoZeroArgDivisible,
    /// `infix:<x>` has no zero-argument candidate.
    NoZeroArgRepeat,
    /// `infix:<(|)>()`, `(&)`, `(-)` and `(^)` are `set()`: `my $s; $s ∪= 0`
    /// unions from the empty set.
    EmptySet,
    /// `infix:<(+)>()` and `(.)` are `bag()`.
    EmptyBag,
    /// `infix:<,>()` is `()`: `my $x; $x ,= 4` is `((), 4)`.
    EmptyList,
}

/// The JIT is the only consumer of this conversion pair: the interpreter
/// matches on the enum directly.
impl MetaAssignIdentity {
    /// Discriminant, so the JIT can pass the identity to its shim as a plain
    /// `u32` argument instead of re-reading the opcode.
    pub fn as_u32(self) -> u32 {
        match self {
            MetaAssignIdentity::Zero => 0,
            MetaAssignIdentity::One => 1,
            MetaAssignIdentity::NoZeroArgDiv => 2,
            MetaAssignIdentity::NoZeroArgMod => 3,
            MetaAssignIdentity::EmptyStr => 4,
            MetaAssignIdentity::EmptySet => 5,
            MetaAssignIdentity::EmptyBag => 6,
            MetaAssignIdentity::TooFewPositionals => 7,
            MetaAssignIdentity::NoZeroArgGcd => 8,
            MetaAssignIdentity::NoZeroArgLcm => 9,
            MetaAssignIdentity::AllBits => 10,
            MetaAssignIdentity::NoZeroArgShiftLeft => 11,
            MetaAssignIdentity::NoZeroArgShiftRight => 12,
            MetaAssignIdentity::NoZeroArgDivisible => 13,
            MetaAssignIdentity::NoZeroArgRepeat => 14,
            MetaAssignIdentity::EmptyMinmax => 15,
            MetaAssignIdentity::NegativeInfinity => 16,
            MetaAssignIdentity::PositiveInfinity => 17,
            MetaAssignIdentity::EmptyList => 18,
        }
    }

    /// Whether seeding this identity can never throw (every identity but the
    /// "no zero-argument candidate" ones). The JIT emits a void shim with
    /// no status check for these.
    pub fn is_infallible(self) -> bool {
        !matches!(
            self,
            MetaAssignIdentity::NoZeroArgDiv
                | MetaAssignIdentity::NoZeroArgMod
                | MetaAssignIdentity::TooFewPositionals
                | MetaAssignIdentity::NoZeroArgGcd
                | MetaAssignIdentity::NoZeroArgLcm
                | MetaAssignIdentity::NoZeroArgShiftLeft
                | MetaAssignIdentity::NoZeroArgShiftRight
                | MetaAssignIdentity::NoZeroArgDivisible
                | MetaAssignIdentity::NoZeroArgRepeat
        )
    }

    /// Inverse of [`Self::as_u32`]. Only ever called with a value this module
    /// produced, so an out-of-range code is treated as the harmless `Zero`.
    pub fn from_u32(v: u32) -> Self {
        match v {
            1 => MetaAssignIdentity::One,
            2 => MetaAssignIdentity::NoZeroArgDiv,
            3 => MetaAssignIdentity::NoZeroArgMod,
            4 => MetaAssignIdentity::EmptyStr,
            5 => MetaAssignIdentity::EmptySet,
            6 => MetaAssignIdentity::EmptyBag,
            7 => MetaAssignIdentity::TooFewPositionals,
            8 => MetaAssignIdentity::NoZeroArgGcd,
            9 => MetaAssignIdentity::NoZeroArgLcm,
            10 => MetaAssignIdentity::AllBits,
            11 => MetaAssignIdentity::NoZeroArgShiftLeft,
            12 => MetaAssignIdentity::NoZeroArgShiftRight,
            13 => MetaAssignIdentity::NoZeroArgDivisible,
            14 => MetaAssignIdentity::NoZeroArgRepeat,
            15 => MetaAssignIdentity::EmptyMinmax,
            16 => MetaAssignIdentity::NegativeInfinity,
            17 => MetaAssignIdentity::PositiveInfinity,
            18 => MetaAssignIdentity::EmptyList,
            _ => MetaAssignIdentity::Zero,
        }
    }
}

#[derive(Debug, Clone, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum TokenKind {
    Number(i64),
    BigNumber(NumBigInt),
    Float(f64),
    Imaginary(f64),
    Str(String),
    DStr(Vec<DStrPart>),
    Regex(String),
    Subst {
        pattern: String,
        replacement: String,
    },
    QWords(Vec<String>),
    Ident(String),
    Var(String),
    CaptureVar(String),
    HashVar(String),
    RoutineMagic,
    BlockMagic,
    ArrayVar(String),
    CodeVar(String),
    True,
    False,
    Nil,
    Plus,
    Minus,
    Star,
    StarStar,
    Percent,
    PercentPercent,
    BangPercentPercent,
    Slash,
    Tilde,
    Eq,
    EqEq,
    FatArrow,
    MatchAssign,
    Dot,
    DotDot,
    DotDotDot,
    DotDotDotCaret,
    DotDotCaret,
    CaretDotDot,
    CaretDotDotCaret,
    EqEqEq,
    BangEqEqEq,
    Arrow,
    SmartMatch,
    BangEq,
    BangTilde,
    BangBang,
    Lt,
    Lte,
    Gt,
    Gte,
    AndAnd,
    OrOr,
    XorXor, // ^^
    OrWord,
    AndWord, // loose `and` (looser than `?? !!`, unlike tight `&&`)
    OrElse,
    AndThen,
    NotAndThen,
    Bang,
    QuestionQuestion,
    Ampersand,
    Pipe,
    LParen,
    RParen,
    LBracket,
    RBracket,
    LBrace,
    RBrace,
    Comma,
    Colon,
    PlusPlus,
    MinusMinus,
    PlusEq,
    MinusEq,
    TildeEq,
    StarEq,
    SlashSlash,
    DotEq,
    Bind,
    Question,
    Caret,
    BitAnd,
    BitOr,
    BitXor,
    /// Synthetic prefix op (never lexed): wraps the LHS of a desugared
    /// `$x OP= $y` so the compiler can emit the METAOP_ASSIGN identity
    /// substitution. See [`MetaAssignIdentity`].
    MetaAssignIdentity(MetaAssignIdentity),
    IntBitNeg,  // +^ prefix integer bitwise negation
    BoolBitNeg, // ?^ prefix boolean bitwise negation
    StrBitNeg,  // ~^ prefix string/buffer bitwise negation
    BitShiftLeft,
    BitShiftRight,
    StrBitAnd,     // ~& string bitwise AND
    StrBitOr,      // ~| string bitwise OR
    StrBitXor,     // ~^ (infix) string bitwise XOR
    StrShiftLeft,  // ~< string bitwise shift left
    StrShiftRight, // ~> string bitwise shift right
    BoolBitAnd,    // ?& boolean bitwise AND
    BoolBitOr,     // ?| boolean bitwise OR
    BoolBitXor,    // ?^ (infix) boolean bitwise XOR
    LtEqGt,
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
    HyperLeft,
    HyperRight,
    VersionLiteral {
        parts: Vec<VersionPart>,
        plus: bool,
        minus: bool,
    },
    Semicolon,
    Eof,
}

/// Structural hash of a token, for the AST identity fingerprints in
/// [`crate::ast`] (`Expr` and `Stmt` embed `TokenKind`, so their derived
/// `Hash` needs one here).
///
/// Hand-written only because two variants carry an `f64`, which has no `Hash`.
/// They are hashed by bit pattern: this is a *declaration identity* hash, not a
/// numeric one, so distinguishing `NaN` payloads and `0.0` from `-0.0` is
/// correct here — two source texts that lex to different bits are different
/// declarations. `mem::discriminant` covers the ~110 unit variants, which are
/// fully identified by their tag.
impl Hash for TokenKind {
    fn hash<H: Hasher>(&self, state: &mut H) {
        std::mem::discriminant(self).hash(state);
        match self {
            TokenKind::Number(n) => n.hash(state),
            TokenKind::BigNumber(n) => n.hash(state),
            TokenKind::Float(f) | TokenKind::Imaginary(f) => f.to_bits().hash(state),
            TokenKind::Str(s)
            | TokenKind::Regex(s)
            | TokenKind::Ident(s)
            | TokenKind::Var(s)
            | TokenKind::CaptureVar(s)
            | TokenKind::HashVar(s)
            | TokenKind::ArrayVar(s)
            | TokenKind::CodeVar(s) => s.hash(state),
            TokenKind::DStr(parts) => parts.hash(state),
            TokenKind::Subst {
                pattern,
                replacement,
            } => {
                pattern.hash(state);
                replacement.hash(state);
            }
            TokenKind::QWords(words) => words.hash(state),
            TokenKind::MetaAssignIdentity(id) => id.hash(state),
            TokenKind::VersionLiteral { parts, plus, minus } => {
                parts.hash(state);
                plus.hash(state);
                minus.hash(state);
            }
            // Every remaining variant is a unit variant: the discriminant
            // hashed above already identifies it completely.
            _ => {}
        }
    }
}

pub fn lookup_unicode_char_by_name(name: &str) -> Option<char> {
    // `\c[0x0730]` / `\c[0o1460]` / `\c[0b11]`: a radix-prefixed codepoint
    // among the names, as rakudo reads it.
    if let Some((radix, digits)) = name
        .strip_prefix("0x")
        .map(|d| (16, d))
        .or_else(|| name.strip_prefix("0o").map(|d| (8, d)))
        .or_else(|| name.strip_prefix("0b").map(|d| (2, d)))
        && !digits.is_empty()
        && let Ok(code) = u32::from_str_radix(digits, radix)
    {
        return char::from_u32(code);
    }
    if let Some(c) = crate::ucd::unicode_name::char_by_name(name) {
        return Some(c);
    }
    let upper = name.to_uppercase();
    // The UCD `NameAliases.txt` list: corrected spellings (`LATIN CAPITAL
    // LETTER GHA`), control names and abbreviations, the `BYTE ORDER MARK`
    // alternate and the `VS1`..`VS256` variation selectors. The `unicode_name`
    // table only indexes the immutable `Name` property, so none of these resolve
    // through it.
    if let Some(c) = crate::ucd::unicode_name_alias_table::lookup_name_alias(&upper) {
        return Some(c);
    }
    // Algorithmically-derived names (`TANGUT IDEOGRAPH-17000`), the inverse of
    // `unicode::derived_char_name`. The `unicode_name` table resolves the
    // subset of these it enumerates, so without this the two
    // directions disagreed: `uniparse('CJK UNIFIED IDEOGRAPH-4E00')` worked
    // while `uniparse('TANGUT IDEOGRAPH-17000')` — a name `.uniname` itself
    // produces — raised "Unrecognized character name".
    if let Some(c) = crate::ucd::unicode_name::char_from_derived_name(&upper) {
        return Some(c);
    }
    match upper.as_str() {
        "NULL" | "NUL" => Some('\u{0000}'),
        "START OF HEADING" | "SOH" => Some('\u{0001}'),
        "START OF TEXT" | "STX" => Some('\u{0002}'),
        "END OF TEXT" | "ETX" => Some('\u{0003}'),
        "END OF TRANSMISSION" | "EOT" => Some('\u{0004}'),
        "ENQUIRY" | "ENQ" => Some('\u{0005}'),
        "ACKNOWLEDGE" | "ACK" => Some('\u{0006}'),
        "BELL" | "BEL" | "ALERT" => Some('\u{0007}'),
        "BACKSPACE" | "BS" => Some('\u{0008}'),
        "CHARACTER TABULATION" | "HORIZONTAL TABULATION" | "HT" | "TAB" => Some('\u{0009}'),
        "LINE FEED" | "LINE FEED (LF)" | "NEW LINE" | "END OF LINE" | "LF" | "NL" | "EOL" => {
            Some('\u{000A}')
        }
        "LINE TABULATION" | "VERTICAL TABULATION" | "VT" => Some('\u{000B}'),
        "FORM FEED" | "FORM FEED (FF)" | "FF" => Some('\u{000C}'),
        "CARRIAGE RETURN" | "CARRIAGE RETURN (CR)" | "CR" => Some('\u{000D}'),
        "SHIFT OUT" | "LOCKING-SHIFT ONE" | "SO" => Some('\u{000E}'),
        "SHIFT IN" | "LOCKING-SHIFT ZERO" | "SI" => Some('\u{000F}'),
        "DATA LINK ESCAPE" | "DLE" => Some('\u{0010}'),
        "DEVICE CONTROL ONE" | "DC1" => Some('\u{0011}'),
        "DEVICE CONTROL TWO" | "DC2" => Some('\u{0012}'),
        "DEVICE CONTROL THREE" | "DC3" => Some('\u{0013}'),
        "DEVICE CONTROL FOUR" | "DC4" => Some('\u{0014}'),
        "NEGATIVE ACKNOWLEDGE" | "NAK" => Some('\u{0015}'),
        "SYNCHRONOUS IDLE" | "SYN" => Some('\u{0016}'),
        "END OF TRANSMISSION BLOCK" | "ETB" => Some('\u{0017}'),
        "CANCEL" | "CAN" => Some('\u{0018}'),
        "END OF MEDIUM" | "EM" => Some('\u{0019}'),
        "SUBSTITUTE" | "SUB" => Some('\u{001A}'),
        "ESCAPE" | "ESC" => Some('\u{001B}'),
        "INFORMATION SEPARATOR FOUR" | "FILE SEPARATOR" | "FS" => Some('\u{001C}'),
        "INFORMATION SEPARATOR THREE" | "GROUP SEPARATOR" | "GS" => Some('\u{001D}'),
        "INFORMATION SEPARATOR TWO" | "RECORD SEPARATOR" | "RS" => Some('\u{001E}'),
        "INFORMATION SEPARATOR ONE" | "UNIT SEPARATOR" | "US" => Some('\u{001F}'),
        "SPACE" | "SP" => Some('\u{0020}'),
        "DELETE" | "DEL" => Some('\u{007F}'),
        "NEXT LINE" | "NEXT LINE (NEL)" | "NEL" => Some('\u{0085}'),
        "NO-BREAK SPACE" | "NBSP" => Some('\u{00A0}'),
        _ => None,
    }
}

/// Look up an emoji sequence by its CLDR name (e.g., "woman gesturing OK").
/// Returns the emoji string (which may contain multiple codepoints for ZWJ sequences).
/// A flag, which CLDR names `flag: Japan`, answers to the region's name alone
/// too (`"\c[united states]"`), unless another emoji has it (`turkey`).
// Cost: O(n log N), n = name length, N = table entries.
pub fn lookup_emoji_sequence(name: &str) -> Option<String> {
    use crate::ucd::emoji_name_table as t;
    let name = t::normalize_emoji_name(name);
    t::lookup_emoji_by_normalized_name(&name)
        .or_else(|| t::lookup_emoji_by_normalized_name(&format!("flag: {name}")))
        .map(str::to_string)
}

/// Resolve a `\c[NAME]` / `uniparse` name that may denote more than one
/// codepoint: a single character (including a `NameAliases.txt` alias), a UCD
/// *named character sequence* (`NamedSequences.txt`), or a CLDR emoji sequence.
pub fn lookup_unicode_name_string(name: &str) -> Option<String> {
    if let Some(c) = lookup_unicode_char_by_name(name) {
        return Some(c.to_string());
    }
    if let Some(s) =
        crate::ucd::unicode_named_sequence_table::lookup_named_sequence(&name.to_uppercase())
    {
        return Some(s.to_string());
    }
    lookup_emoji_sequence(name)
}

/// Unary operator name for the negation the precomposed negated set glyphs
/// (`\u{2209}`, `\u{2284}`, ...) apply per Junction eigenstate; see
/// `OpCode::NotThreaded`.
pub const NOT_THREADED: &str = "not-threaded";

/// One part of a version literal (`v1.2.*`).
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum VersionPart {
    Num(i64),
    Str(String),
    Whatever,
}

impl TokenKind {
    /// Whether the infix answers one of its operands, container and all: `//`,
    /// `||`, `&&` and the word forms of the last two.
    // Cost: O(1).
    pub fn is_short_circuit_choice(&self) -> bool {
        matches!(
            self,
            Self::SlashSlash | Self::OrOr | Self::OrWord | Self::AndAnd | Self::AndWord
        )
    }
}
