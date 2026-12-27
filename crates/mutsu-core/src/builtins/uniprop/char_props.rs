use crate::value::{Value, ValueView};

/// Unicode Block lookup — delegates to the tables module.
pub fn unicode_block(ch: char) -> String {
    crate::builtins::uniprop_tables::unicode_block(ch)
}

/// Jamo short name lookup — delegates to the tables module.
pub fn unicode_jamo_short_name(ch: char) -> String {
    crate::builtins::uniprop_tables::unicode_jamo_short_name(ch)
}

/// Look up Numeric_Value for uniprop.
pub fn unicode_numeric_value(ch: char) -> Value {
    // Check if it's a digit (Nd)
    if let Some(d) = crate::builtins::unicode::unicode_decimal_digit_value(ch) {
        return Value::int(d as i64);
    }
    // Check if it's a fraction
    if let Some((n, d)) = crate::builtins::unicode::unicode_rat_value(ch) {
        return crate::value::make_rat(n, d);
    }
    // Check if it's an integer numeric
    if let Some(i) = crate::builtins::unicode::unicode_numeric_int_value(ch) {
        return Value::int(i);
    }
    Value::num(f64::NAN)
}

/// Look up Numeric_Type for uniprop.
/// UAX #44 Numeric_Type=Digit set: single-digit presentation forms that are
/// not decimal digits (gc=Nd).
fn is_numeric_type_digit(cp: u32) -> bool {
    matches!(cp,
        0x00B2..=0x00B3 | 0x00B9 | 0x1369..=0x1371 | 0x19DA | 0x2070 | 0x2074..=0x2079
        | 0x2080..=0x2089 | 0x2460..=0x2468 | 0x2474..=0x247C | 0x2488..=0x2490 | 0x24EA
        | 0x24F5..=0x24FD | 0x24FF | 0x2776..=0x277E | 0x2780..=0x2788 | 0x278A..=0x2792
        | 0x10A40..=0x10A43 | 0x10E60..=0x10E68 | 0x11052..=0x1105A | 0x1F100..=0x1F10A)
}

pub fn unicode_numeric_type(ch: char) -> String {
    use crate::builtins::unicode_gc::{GeneralCategory, general_category};
    let gc = general_category(ch);
    // Check Nd (Decimal)
    if gc == GeneralCategory::Nd {
        return "Decimal".to_string();
    }
    // Digit type: single-digit (0..9) presentation forms that are not Nd —
    // superscripts/subscripts and circled/parenthesized/dingbat digits, etc.
    // (UAX #44 Numeric_Type=Digit set).
    let cp = ch as u32;
    if is_numeric_type_digit(cp) {
        return "Digit".to_string();
    }
    // Check No (Numeric — includes fractions and other numeric chars) and
    // Nl (Letter number)
    if matches!(gc, GeneralCategory::No | GeneralCategory::Nl) {
        return "Numeric".to_string();
    }
    // Ideographs and other letters that carry a numeric value (e.g. the CJK
    // numerals 一 二 三 十 百 千 万) have Numeric_Type=Numeric even though their
    // General_Category is Lo rather than a Number category.
    if !matches!(unicode_numeric_value(ch).view(), ValueView::Num(n) if n.is_nan()) {
        return "Numeric".to_string();
    }
    "None".to_string()
}

/// Case mapping properties.
pub fn case_mapping(ch: char, prop: &str) -> String {
    use unicode_normalization::UnicodeNormalization;
    // The mapping is a `Str`, so it is composed like one.
    raw_case_mapping(ch, prop).nfc().collect()
}

fn raw_case_mapping(ch: char, prop: &str) -> String {
    match prop {
        "Lowercase_Mapping" | "lc" => ch.to_lowercase().to_string(),
        "Uppercase_Mapping" | "uc" => ch.to_uppercase().to_string(),
        "Titlecase_Mapping" | "tc" => crate::builtins::unicode::titlecase_string(&ch.to_string()),
        "Case_Folding" | "cf" => {
            // Use the same unicode_foldcase logic as .fc
            crate::builtins::unicode::unicode_foldcase(&ch.to_string())
        }
        "Simple_Uppercase_Mapping" | "suc" => {
            let uc: String = ch.to_uppercase().collect();
            // Simple mapping: only valid if it maps to exactly one char
            if uc.chars().count() == 1 {
                uc
            } else {
                ch.to_string()
            }
        }
        "Simple_Lowercase_Mapping" | "slc" => {
            let lc: String = ch.to_lowercase().collect();
            if lc.chars().count() == 1 {
                lc
            } else {
                ch.to_string()
            }
        }
        "Simple_Titlecase_Mapping" | "stc" => {
            let tc = crate::builtins::unicode::unicode_titlecase_first(ch);
            if tc.chars().count() == 1 {
                tc
            } else {
                ch.to_string()
            }
        }
        _ => ch.to_string(),
    }
}

/// Hangul_Syllable_Type property.
pub fn unicode_hangul_syllable_type(ch: char) -> String {
    let cp = ch as u32;
    match cp {
        0x1100..=0x115F | 0xA960..=0xA97C => "L",
        0x1160..=0x11A7 | 0xD7B0..=0xD7C6 => "V",
        0x11A8..=0x11FF | 0xD7CB..=0xD7FB => "T",
        0xAC00..=0xD7A3 => {
            let s_index = cp - 0xAC00;
            if s_index.is_multiple_of(28) {
                "LV"
            } else {
                "LVT"
            }
        }
        _ => "Not_Applicable",
    }
    .to_string()
}
