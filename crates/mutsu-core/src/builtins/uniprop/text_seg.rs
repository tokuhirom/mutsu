/// Whether `ch` has the binary property `prop`.
fn has(ch: char, prop: &str) -> bool {
    super::binary_props::try_binary_property(ch, prop) == Some(true)
}

/// Grapheme_Cluster_Break property (UAX #29 GraphemeBreakProperty), from the
/// table the segmenter itself reads. An unassigned codepoint has none.
// Cost: O(log t), t = ranges in the table.
pub fn unicode_grapheme_cluster_break(ch: char) -> &'static str {
    if crate::builtins::unicode::unicode_general_category(ch) == "Cn" {
        return "Other";
    }
    crate::grapheme_break::grapheme_cluster_break(ch)
}

/// Joining_Type property (ArabicShaping.txt).
// Cost: O(log t), t = ranges in the table.
pub fn unicode_joining_type(ch: char) -> &'static str {
    use super::joining_type_table::{JOINING_TYPE_NAMES, JOINING_TYPE_RANGES};
    value_in(JOINING_TYPE_RANGES, &JOINING_TYPE_NAMES, ch).unwrap_or("U")
}

/// Joining_Group property (ArabicShaping.txt).
// Cost: O(log t), t = ranges in the table.
pub fn unicode_joining_group(ch: char) -> &'static str {
    use super::joining_group_table::{JOINING_GROUP_NAMES, JOINING_GROUP_RANGES};
    value_in(JOINING_GROUP_RANGES, &JOINING_GROUP_NAMES, ch).unwrap_or("No_Joining_Group")
}

/// Bidi_Class property.
// Cost: O(log t), t = ranges in the table.
pub fn unicode_bidi_class(ch: char) -> &'static str {
    use super::bidi_class_table::{BIDI_CLASS_NAMES, BIDI_CLASS_RANGES};
    value_in(BIDI_CLASS_RANGES, &BIDI_CLASS_NAMES, ch).unwrap_or("L")
}

/// Vertical_Orientation property.
// Cost: O(log t), t = ranges in the table.
pub fn unicode_vertical_orientation(ch: char) -> &'static str {
    use super::vertical_orientation_table::{
        VERTICAL_ORIENTATION_NAMES, VERTICAL_ORIENTATION_RANGES,
    };
    value_in(VERTICAL_ORIENTATION_RANGES, &VERTICAL_ORIENTATION_NAMES, ch).unwrap_or("R")
}

/// Decomposition_Type property.
// Cost: O(log t), t = ranges in the table.
pub fn unicode_decomposition_type(ch: char) -> &'static str {
    use super::decomposition_type_table::{DECOMPOSITION_TYPE_NAMES, DECOMPOSITION_TYPE_RANGES};
    if let Some(value) = value_in(DECOMPOSITION_TYPE_RANGES, &DECOMPOSITION_TYPE_NAMES, ch) {
        return value;
    }
    let decomposes = unicode_normalization::is_nfd_quick(std::iter::once(ch))
        != unicode_normalization::IsNormalized::Yes;
    if decomposes { "Canonical" } else { "None" }
}

/// Sentence_Break property (UAX #29 SentenceBreakProperty).
// Cost: O(log t), t = ranges in the largest property table asked.
pub fn unicode_sentence_break(ch: char) -> &'static str {
    match ch as u32 {
        0x000D => return "CR",
        0x000A => return "LF",
        0x0085 | 0x2028 | 0x2029 => return "Sep",
        0x002E | 0x2024 | 0xFE52 | 0xFF0E => return "ATerm",
        0x002C..=0x002D
        | 0x003A..=0x003B
        | 0x037E
        | 0x055D
        | 0x060C..=0x060D
        | 0x07F8
        | 0x1802
        | 0x1808
        | 0x2013..=0x2014
        | 0x3001
        | 0xFE10..=0xFE11
        | 0xFE13..=0xFE14
        | 0xFE31..=0xFE32
        | 0xFE50..=0xFE51
        | 0xFE54..=0xFE55
        | 0xFE58
        | 0xFE63
        | 0xFF0C..=0xFF0D
        | 0xFF1A..=0xFF1B
        | 0xFF64 => return "SContinue",
        // Quotation marks that are not `Pi` or `Pf`.
        0x0022
        | 0x0027
        | 0x275B..=0x2760
        | 0x2E00..=0x2E01
        | 0x2E06..=0x2E08
        | 0x2E0B
        | 0x1F676..=0x1F678 => return "Close",
        // Numeric without being a decimal digit.
        0x066B..=0x066C | 0x19DA => return "Numeric",
        // HEBREW PUNCTUATION GERESH
        0x05F3 => return "OLetter",
        // Georgian: Mtavruli are capitals for all-caps text only.
        0x10D0..=0x10FA | 0x10FD..=0x10FF | 0x1C90..=0x1CBA | 0x1CBD..=0x1CBF => return "OLetter",
        _ => {}
    }
    let gc = crate::builtins::unicode::unicode_general_category(ch);
    if gc == "Mc" || ch == '\u{200D}' || has(ch, "Grapheme_Extend") {
        return "Extend";
    }
    if gc == "Cf" {
        return if has(ch, "Prepended_Concatenation_Mark") && ch != '\u{070F}' {
            "Numeric"
        } else {
            "Format"
        };
    }
    if has(ch, "White_Space") {
        return "Sp";
    }
    if gc == "Nd" {
        return "Numeric";
    }
    if has(ch, "Sentence_Terminal") {
        return "STerm";
    }
    if matches!(gc, "Ps" | "Pe" | "Pi" | "Pf") {
        return "Close";
    }
    if gc == "Lt" || has(ch, "Uppercase") {
        return "Upper";
    }
    if has(ch, "Lowercase") {
        return "Lower";
    }
    if has(ch, "Alphabetic") {
        return "OLetter";
    }
    "Other"
}

/// The value of `ch` in a table of `(first, last, index into names)`.
// Cost: O(log t), t = ranges in the table.
fn value_in(ranges: &[(u32, u32, u8)], names: &[&'static str], ch: char) -> Option<&'static str> {
    let cp = ch as u32;
    let i = ranges.partition_point(|&(_, last, _)| last < cp);
    let &(first, _, value) = ranges.get(i)?;
    (first <= cp).then(|| names[value as usize])
}

/// Word_Break property (UAX #29 WordBreakProperty).
// Cost: O(log t), t = ranges in the table.
pub fn unicode_word_break(ch: char) -> &'static str {
    use super::word_break_table::{WORD_BREAK_NAMES, WORD_BREAK_RANGES};
    if let Some(value) = value_in(WORD_BREAK_RANGES, &WORD_BREAK_NAMES, ch) {
        return value;
    }
    // Extend: grapheme-extending marks, spacing marks and emoji modifiers.
    if crate::builtins::unicode::unicode_general_category(ch) == "Mc"
        || has(ch, "Grapheme_Extend")
        || has(ch, "Emoji_Modifier")
    {
        return "Extend";
    }
    "Other"
}

/// Line_Break property, as its short value (`AL`, `ID`, ...).
// Cost: O(log t), t = ranges in the table.
pub fn unicode_line_break(ch: char) -> &'static str {
    use super::line_break_table::{LINE_BREAK_NAMES, LINE_BREAK_RANGES};
    value_in(LINE_BREAK_RANGES, &LINE_BREAK_NAMES, ch).unwrap_or("XX")
}

/// East_Asian_Width property, as its short value (`W`, `Na`, ...).
// Cost: O(log t), t = ranges in the table.
pub fn east_asian_width_abbrev(ch: char) -> &'static str {
    use super::east_asian_width_table::{EAST_ASIAN_WIDTH_NAMES, EAST_ASIAN_WIDTH_RANGES};
    value_in(EAST_ASIAN_WIDTH_RANGES, &EAST_ASIAN_WIDTH_NAMES, ch).unwrap_or("N")
}
