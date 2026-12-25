//! The binary Unicode properties.
//!
//! The ones that follow from others are derived, by the rules of UAX #44
//! (`Alphabetic` is `Uppercase` + `Lowercase` + `Lt` + `Lm` + `Lo` + `Nl` +
//! `Other_Alphabetic`); the rest are the ranges of `binary_tables`. Both that
//! table and General_Category are generated from one version of the UCD, so a
//! character is never a letter by its category and not `Alphabetic` (#23947).

use super::binary_tables as table;
use crate::builtins::unicode_gc::{GeneralCategory as Gc, general_category};

/// Whether `ch` is in one of the sorted `ranges`.
// Cost: O(log R), R = ranges.
fn listed(ranges: &[(u32, u32)], ch: char) -> bool {
    let cp = ch as u32;
    let i = ranges.partition_point(|&(_, last)| last < cp);
    ranges.get(i).is_some_and(|&(first, _)| first <= cp)
}

fn is_lowercase(ch: char) -> bool {
    general_category(ch) == Gc::Ll || listed(table::OTHER_LOWERCASE, ch)
}

fn is_uppercase(ch: char) -> bool {
    general_category(ch) == Gc::Lu || listed(table::OTHER_UPPERCASE, ch)
}

fn is_cased(ch: char) -> bool {
    general_category(ch) == Gc::Lt || is_lowercase(ch) || is_uppercase(ch)
}

fn is_case_ignorable(ch: char) -> bool {
    matches!(
        general_category(ch),
        Gc::Mn | Gc::Me | Gc::Cf | Gc::Lm | Gc::Sk
    ) || matches!(
        super::text_seg::unicode_word_break(ch),
        "MidLetter" | "MidNumLet" | "Single_Quote"
    )
}

fn is_alphabetic(ch: char) -> bool {
    const LETTERS: u32 = Gc::LETTER | Gc::Nl.mask();
    general_category(ch).in_mask(LETTERS)
        || listed(table::OTHER_ALPHABETIC, ch)
        || listed(table::OTHER_LOWERCASE, ch)
        || listed(table::OTHER_UPPERCASE, ch)
}

fn is_pattern(ch: char) -> bool {
    listed(table::PATTERN_SYNTAX, ch) || listed(table::PATTERN_WHITE_SPACE, ch)
}

fn is_id_start(ch: char) -> bool {
    const LETTERS: u32 = Gc::LETTER | Gc::Nl.mask();
    (general_category(ch).in_mask(LETTERS) || listed(table::OTHER_ID_START, ch)) && !is_pattern(ch)
}

fn is_id_continue(ch: char) -> bool {
    const MARKS: u32 = Gc::Mn.mask() | Gc::Mc.mask() | Gc::Nd.mask() | Gc::Pc.mask();
    is_id_start(ch)
        || (general_category(ch).in_mask(MARKS) || listed(table::OTHER_ID_CONTINUE, ch))
            && !is_pattern(ch)
}

/// The characters whose NFKC form does not continue an identifier
/// (UAX #31, section 5.1): the `XID_` properties leave them out.
fn breaks_nfkc_identifier(ch: char) -> bool {
    matches!(ch as u32,
        0x37A | 0x309B..=0x309C | 0xFC5E..=0xFC63 | 0xFDFA..=0xFDFB | 0xFE70 | 0xFE72 | 0xFE74 | 0xFE76 | 0xFE78 | 0xFE7A | 0xFE7C | 0xFE7E)
}

fn is_xid_start(ch: char) -> bool {
    // These continue an NFKC identifier, but do not start one.
    let only_continues = matches!(ch as u32, 0xE33 | 0xEB3 | 0xFF9E..=0xFF9F);
    is_id_start(ch) && !only_continues && !breaks_nfkc_identifier(ch)
}

fn is_xid_continue(ch: char) -> bool {
    is_id_continue(ch) && !breaks_nfkc_identifier(ch)
}

fn is_grapheme_extend(ch: char) -> bool {
    matches!(general_category(ch), Gc::Me | Gc::Mn) || listed(table::OTHER_GRAPHEME_EXTEND, ch)
}

fn is_grapheme_base(ch: char) -> bool {
    !matches!(
        general_category(ch),
        Gc::Cc | Gc::Cf | Gc::Co | Gc::Cn | Gc::Zl | Gc::Zp
    ) && !is_grapheme_extend(ch)
}

fn is_default_ignorable(ch: char) -> bool {
    (listed(table::OTHER_DEFAULT_IGNORABLE_CODE_POINT, ch)
        || general_category(ch) == Gc::Cf
        || listed(table::VARIATION_SELECTOR, ch))
        // Interlinear annotation and Egyptian hieroglyph format controls.
        && !matches!(ch as u32, 0xFFF9..=0xFFFB | 0x13430..=0x13440)
        && !listed(table::WHITE_SPACE, ch)
        && !listed(table::PREPENDED_CONCATENATION_MARK, ch)
}

/// Whether mapping the canonical decomposition of `ch`, character by
/// character, gives another string.
fn changes_when<I: Iterator<Item = char>>(ch: char, map: impl Fn(char) -> I) -> bool {
    use unicode_normalization::UnicodeNormalization;
    let nfd = || std::iter::once(ch).nfd();
    nfd().flat_map(map).ne(nfd())
}

fn changes_when_lowercased(ch: char) -> bool {
    changes_when(ch, char::to_lowercase)
}

fn changes_when_uppercased(ch: char) -> bool {
    changes_when(ch, char::to_uppercase)
}

fn changes_when_titlecased(ch: char) -> bool {
    use unicode_normalization::UnicodeNormalization;
    std::iter::once(ch).nfd().next().is_some_and(|first| {
        let title = crate::builtins::unicode::unicode_titlecase_first(first);
        !title.chars().eq(std::iter::once(first))
    })
}

fn changes_when_casefolded(ch: char) -> bool {
    use unicode_normalization::UnicodeNormalization;
    let nfd: String = std::iter::once(ch).nfd().collect();
    crate::builtins::unicode::unicode_foldcase(&nfd) != nfd
}

fn changes_when_casemapped(ch: char) -> bool {
    changes_when_lowercased(ch) || changes_when_uppercased(ch) || changes_when_titlecased(ch)
}

/// Check if NFKC case folding changes the character.
fn check_changes_when_nfkc_casefolded(ch: char) -> bool {
    use unicode_normalization::UnicodeNormalization;
    let s = ch.to_string();
    // NFKC_Casefold: fold, compose, and leave out what is ignorable.
    let folded = crate::builtins::unicode::unicode_foldcase(&s);
    folded
        .nfkc()
        .filter(|&c| !is_default_ignorable(c))
        .ne(s.chars())
}

/// Check if a character has full composition exclusion.
fn check_full_composition_exclusion(ch: char) -> bool {
    use unicode_normalization::UnicodeNormalization;
    // A character has Full_Composition_Exclusion if it decomposes canonically
    // and the decomposition is excluded from NFC composition.
    // In practice: if NFD(ch) != ch and NFC(NFD(ch)) != ch
    let s = ch.to_string();
    let nfd: String = s.nfd().collect();
    if nfd == s {
        return false; // No canonical decomposition
    }
    let nfc: String = nfd.nfc().collect();
    nfc != s
}

/// Does a character have a binary property?
pub type BinaryTest = fn(char) -> bool;

/// The test of the binary property `prop`, by its long or its short name;
/// `None` when it names none.
pub fn binary_property(prop: &str) -> Option<BinaryTest> {
    Some(match prop {
        "Alphabetic" | "Alpha" => is_alphabetic,
        "Dash" => |c| listed(table::DASH, c),
        "Diacritic" | "Dia" => |c| listed(table::DIACRITIC, c),
        "Default_Ignorable_Code_Point" | "DI" => is_default_ignorable,
        "Extender" | "Ext" => |c| listed(table::EXTENDER, c),
        "Grapheme_Base" | "Gr_Base" => is_grapheme_base,
        "Grapheme_Extend" | "Gr_Ext" => is_grapheme_extend,
        "Hex_Digit" | "Hex" => |c| listed(table::HEX_DIGIT, c),
        "ASCII_Hex_Digit" | "AHex" => |c| listed(table::ASCII_HEX_DIGIT, c),
        "ID_Continue" | "IDC" => is_id_continue,
        "ID_Start" | "IDS" => is_id_start,
        "Ideographic" | "Ideo" => |c| listed(table::IDEOGRAPHIC, c),
        "IDS_Binary_Operator" | "IDSB" => |c| listed(table::IDS_BINARY_OPERATOR, c),
        "IDS_Trinary_Operator" | "IDST" => |c| listed(table::IDS_TRINARY_OPERATOR, c),
        "Join_Control" | "Join_C" => |c| listed(table::JOIN_CONTROL, c),
        "Math" => |c| general_category(c) == Gc::Sm || listed(table::OTHER_MATH, c),
        "Radical" => |c| listed(table::RADICAL, c),
        "Soft_Dotted" | "SD" => |c| listed(table::SOFT_DOTTED, c),
        "Terminal_Punctuation" | "Term" => |c| listed(table::TERMINAL_PUNCTUATION, c),
        "Variation_Selector" | "VS" => |c| listed(table::VARIATION_SELECTOR, c),
        "White_Space" | "WSpace" | "space" => |c| listed(table::WHITE_SPACE, c),
        "Uppercase" | "Upper" => is_uppercase,
        "Lowercase" | "Lower" => is_lowercase,
        "Bidi_Control" | "Bidi_C" => |c| listed(table::BIDI_CONTROL, c),
        "Bidi_Mirrored" | "Bidi_M" => |c| listed(table::BIDI_MIRRORED, c),
        "Case_Ignorable" | "CI" => is_case_ignorable,
        "Cased" => is_cased,
        "Changes_When_Casefolded" | "CWCF" => changes_when_casefolded,
        "Changes_When_Casemapped" | "CWCM" => changes_when_casemapped,
        "Changes_When_Lowercased" | "CWL" => changes_when_lowercased,
        "Changes_When_Uppercased" | "CWU" => changes_when_uppercased,
        "Changes_When_Titlecased" | "CWT" => changes_when_titlecased,
        "Changes_When_NFKC_Casefolded" | "CWKCF" => check_changes_when_nfkc_casefolded,
        "Deprecated" | "Dep" => |c| listed(table::DEPRECATED, c),
        "Grapheme_Link" | "Gr_Link" => |c| listed(table::GRAPHEME_LINK, c),
        "Hyphen" => |c| listed(table::HYPHEN, c),
        "Quotation_Mark" | "QMark" => |c| listed(table::QUOTATION_MARK, c),
        "Sentence_Terminal" | "STerm" => |c| listed(table::SENTENCE_TERMINAL, c),
        "Full_Composition_Exclusion" | "Comp_Ex" => check_full_composition_exclusion,
        "Pattern_White_Space" | "Pat_WS" => |c| listed(table::PATTERN_WHITE_SPACE, c),
        "Pattern_Syntax" | "Pat_Syn" => |c| listed(table::PATTERN_SYNTAX, c),
        "Logical_Order_Exception" | "LOE" => |c| listed(table::LOGICAL_ORDER_EXCEPTION, c),
        "Prepended_Concatenation_Mark" | "PCM" => {
            |c| listed(table::PREPENDED_CONCATENATION_MARK, c)
        }
        "Modifier_Combining_Mark" | "MCM" => |c| listed(table::MODIFIER_COMBINING_MARK, c),
        "IDS_Unary_Operator" | "IDSU" => |c| listed(table::IDS_UNARY_OPERATOR, c),
        "ID_Compat_Math_Start" => |c| listed(table::ID_COMPAT_MATH_START, c),
        "ID_Compat_Math_Continue" => |c| listed(table::ID_COMPAT_MATH_CONTINUE, c),
        "Other_Alphabetic" | "OAlpha" => |c| listed(table::OTHER_ALPHABETIC, c),
        "Other_Lowercase" | "OLower" => |c| listed(table::OTHER_LOWERCASE, c),
        "Other_Uppercase" | "OUpper" => |c| listed(table::OTHER_UPPERCASE, c),
        "Other_Math" | "OMath" => |c| listed(table::OTHER_MATH, c),
        "Unified_Ideograph" | "UIdeo" => |c| listed(table::UNIFIED_IDEOGRAPH, c),
        "Noncharacter_Code_Point" | "NChar" => |c| listed(table::NONCHARACTER_CODE_POINT, c),
        "Other_Grapheme_Extend" | "OGr_Ext" => |c| listed(table::OTHER_GRAPHEME_EXTEND, c),
        "Other_ID_Continue" | "OIDC" => |c| listed(table::OTHER_ID_CONTINUE, c),
        "Other_ID_Start" | "OIDS" => |c| listed(table::OTHER_ID_START, c),
        "Other_Default_Ignorable_Code_Point" | "ODI" => {
            |c| listed(table::OTHER_DEFAULT_IGNORABLE_CODE_POINT, c)
        }
        "XID_Start" | "XIDS" => is_xid_start,
        "XID_Continue" | "XIDC" => is_xid_continue,
        "Emoji" => |c| listed(table::EMOJI, c),
        "Emoji_Presentation" | "EPres" => |c| listed(table::EMOJI_PRESENTATION, c),
        "Emoji_Modifier" | "EMod" => |c| listed(table::EMOJI_MODIFIER, c),
        "Emoji_Modifier_Base" | "EBase" => |c| listed(table::EMOJI_MODIFIER_BASE, c),
        "Emoji_Component" | "EComp" => |c| listed(table::EMOJI_COMPONENT, c),
        "Extended_Pictographic" | "ExtPict" => crate::grapheme_break::is_pictographic,
        "Regional_Indicator" | "RI" => |c| listed(table::REGIONAL_INDICATOR, c),
        _ => return None,
    })
}

/// Whether `ch` is a noncharacter MoarVM counts as assigned: all but the last
/// two codepoints, which it has no properties for.
// Cost: O(1).
pub(super) fn is_assigned_noncharacter(ch: char) -> bool {
    ch < '\u{10FFFE}' && crate::builtins::unicode::is_noncharacter(ch as u32)
}

/// Whether `ch` has the property `test` is of. No property holds of an
/// unassigned codepoint (one reserved as ignorable, as pictographic or as
/// syntax included), except of the noncharacters.
pub fn has_binary_property(ch: char, test: BinaryTest) -> bool {
    test(ch) && (general_category(ch) != Gc::Cn || is_assigned_noncharacter(ch))
}

/// Check a binary Unicode property by name, returning Some(bool) if it's
/// a known binary property, None otherwise.
pub fn try_binary_property(ch: char, prop: &str) -> Option<bool> {
    binary_property(prop).map(|test| has_binary_property(ch, test))
}
