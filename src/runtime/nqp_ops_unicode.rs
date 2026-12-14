//! The Unicode property and character-name `nqp::` ops (#11495):
//! `unipropcode`, `unipvalcode`, `getuniprop_int` / `_str` / `_bool`,
//! `matchuniprop`, `hasuniprop`, `getuniname`, `codepointfromname` and
//! `strfromname`.
//!
//! The property *values* come from the same tables `uniprop` / `unimatch`
//! read (`builtins::unicode_gc`, `builtins::unicode_script`,
//! `builtins::uniprop::try_binary_property`); only the integer handles are
//! nqp's own, and those are MoarVM's measured numbers
//! (`nqp_uniprop_data`). A property mutsu cannot answer is an error rather
//! than a handle that would later produce a confidently wrong integer.

use super::nqp_uniprop_data::{
    BINARY_PROPERTIES, GENERAL_CATEGORY_ALIASES, GENERAL_CATEGORY_VALUES, SCRIPT_VALUES,
};
use crate::value::{RuntimeError, Value};

/// MoarVM's property code for `General_Category`.
const PROP_GENERAL_CATEGORY: i64 = 20;
/// MoarVM's property code for `Script`.
const PROP_SCRIPT: i64 = 9;
/// MoarVM's property code for `Block`.
const PROP_BLOCK: i64 = 6;
/// MoarVM's property code for `East_Asian_Width`.
const PROP_EAST_ASIAN_WIDTH: i64 = 7;
/// MoarVM's East_Asian_Width value codes: the index is the value
/// `getuniprop_int` answers; then the short alias (what `getuniprop_str`
/// answers) and the long name `unipvalcode` also takes. Read off rakudo.
const EAST_ASIAN_WIDTH_VALUES: [(&str, &str); 6] = [
    ("N", "Neutral"),
    ("A", "Ambiguous"),
    ("H", "Halfwidth"),
    ("W", "Wide"),
    ("F", "Fullwidth"),
    ("Na", "Narrow"),
];

fn iarg(args: &[Value], i: usize) -> i64 {
    args.get(i).map(crate::runtime::to_int).unwrap_or(0)
}

fn sarg(args: &[Value], i: usize) -> String {
    args.get(i).map(|v| v.to_string_value()).unwrap_or_default()
}

/// MoarVM's name rule for properties and property values: the exact
/// spelling, or that spelling lowercased (`latin` finds `Latin`, `LATIN` does
/// not -- measured).
// Cost: O(m), m = chars of `name`.
fn name_matches(input: &str, name: &str) -> bool {
    input == name
        || (input.len() == name.len()
            && input
                .bytes()
                .zip(name.bytes())
                .all(|(a, b)| a == b.to_ascii_lowercase()))
}

/// What a property code names, among the properties mutsu answers.
enum Prop {
    GeneralCategory,
    Script,
    EastAsianWidth,
    Block,
    /// A General_Category aggregate (`L`, `P`, ...), a binary property over
    /// the categories it groups.
    GcAggregate(&'static [&'static str]),
    /// A binary property, by its canonical name.
    Binary(&'static str),
}

fn prop_of(code: i64) -> Option<Prop> {
    match code {
        PROP_GENERAL_CATEGORY => Some(Prop::GeneralCategory),
        PROP_SCRIPT => Some(Prop::Script),
        PROP_EAST_ASIAN_WIDTH => Some(Prop::EastAsianWidth),
        PROP_BLOCK => Some(Prop::Block),
        _ if let Some(&(_, _, members)) = GC_AGGREGATES.iter().find(|(c, ..)| *c == code) => {
            Some(Prop::GcAggregate(members))
        }
        _ => BINARY_PROPERTIES
            .binary_search_by_key(&code, |&(c, _)| c)
            .ok()
            .map(|i| Prop::Binary(BINARY_PROPERTIES[i].1[0])),
    }
}

fn unsupported_prop(op: &str, code: i64) -> RuntimeError {
    RuntimeError::new(format!(
        "nqp::{op}: unsupported property code {code} \
         (mutsu answers General_Category, Script, East_Asian_Width, Block and the binary properties)"
    ))
}

/// MoarVM's General_Category aggregates: the property code, its names and the
/// categories it groups. Each is a binary property (measured: `C` leaves out
/// `Cn`, `LC` is `Lu`/`Ll`/`Lt`).
const GC_AGGREGATES: [(i64, &[&str], &[&str]); 8] = [
    (74, &["L", "Letter"], &["Lu", "Ll", "Lt", "Lm", "Lo"]),
    (75, &["LC", "Cased_Letter"], &["Lu", "Ll", "Lt"]),
    (78, &["M", "Mark", "Combining_Mark"], &["Mn", "Mc", "Me"]),
    (82, &["N", "Number"], &["Nd", "Nl", "No"]),
    (97, &["P", "Punctuation", "punct"], &["Pc", "Pd", "Ps", "Pe", "Pi", "Pf", "Po"]),
    (104, &["S", "Symbol"], &["Sm", "Sc", "Sk", "So"]),
    (114, &["Z", "Separator"], &["Zs", "Zl", "Zp"]),
    (38, &["C", "Other"], &["Cc", "Cf", "Cs", "Co"]),
];

/// The property code `nqp::unipropcode($name)` answers: a property's own
/// name, or -- as MoarVM's one name table has it -- the name of a value of
/// General_Category, Script or Block, which stands for its property
/// (measured: `Lu` is 20, `Greek` 9, `ASCII` 6).
// Cost: O(P * m), P = properties and values known (~900), m = chars of `name`.
fn prop_code(name: &str) -> Option<i64> {
    prop_name_code(name).or_else(|| value_name_code(name))
}

// Cost: O(V * m), V = General_Category, Script and Block values (~550).
fn value_name_code(name: &str) -> Option<i64> {
    if let Some(&(code, ..)) = GC_AGGREGATES
        .iter()
        .find(|(_, names, _)| names.iter().any(|n| name_matches(name, n)))
    {
        return Some(code);
    }
    if GENERAL_CATEGORY_VALUES
        .iter()
        .any(|&(abbrev, long)| name_matches(name, abbrev) || name_matches(name, long))
    {
        return Some(PROP_GENERAL_CATEGORY);
    }
    if SCRIPT_VALUES.iter().any(|&(long, aliases)| {
        name_matches(name, long) || aliases.iter().any(|a| name_matches(name, a))
    }) {
        return Some(PROP_SCRIPT);
    }
    (0..crate::builtins::unicode_blocks::BLOCK_COUNT)
        .any(|i| {
            crate::builtins::unicode_blocks::block_value_names(i).any(|n| name_matches(name, n))
        })
        .then_some(PROP_BLOCK)
}

// Cost: O(P * m), P = properties known (~60), m = chars of `name`.
fn prop_name_code(name: &str) -> Option<i64> {
    if name_matches(name, "General_Category") || name_matches(name, "gc") {
        return Some(PROP_GENERAL_CATEGORY);
    }
    if name_matches(name, "Script") || name_matches(name, "sc") {
        return Some(PROP_SCRIPT);
    }
    if name_matches(name, "East_Asian_Width") || name_matches(name, "ea") {
        return Some(PROP_EAST_ASIAN_WIDTH);
    }
    if name_matches(name, "Block") || name_matches(name, "blk") {
        return Some(PROP_BLOCK);
    }
    BINARY_PROPERTIES
        .iter()
        .find(|(_, names)| names.iter().any(|n| name_matches(name, n)))
        .map(|&(code, _)| code)
}

/// The General_Category abbreviation of a codepoint; a surrogate is `Cs` and
/// anything outside the codepoint space is `Cn`, as in MoarVM.
// Cost: O(1) (table lookup; astral codepoints O(log r), r = ranges).
fn gc_abbrev(cp: i64) -> &'static str {
    match u32::try_from(cp) {
        Ok(0xD800..=0xDFFF) => "Cs",
        Ok(c) => char::from_u32(c)
            .map(|ch| crate::builtins::unicode_gc::general_category(ch).as_str())
            .unwrap_or("Cn"),
        Err(_) => "Cn",
    }
}

/// The `GENERAL_CATEGORY_VALUES` index of a codepoint's category, the value
/// code `getuniprop_int` answers for General_Category. Each category's index
/// is found by name once (`GeneralCategory::ALL`); a surrogate is `Cs`.
// Cost: O(1) after the first call (the category lookup and one table load).
fn gc_value_code(cp: i64) -> i64 {
    use crate::builtins::unicode_gc::GeneralCategory;
    static CODES: std::sync::OnceLock<[i64; GeneralCategory::ALL.len()]> =
        std::sync::OnceLock::new();
    let position = |abbrev: &str| {
        GENERAL_CATEGORY_VALUES
            .iter()
            .position(|&(a, _)| a == abbrev)
            .unwrap_or(0) as i64
    };
    match u32::try_from(cp).ok().and_then(char::from_u32) {
        Some(ch) => {
            let codes = CODES.get_or_init(|| GeneralCategory::ALL.map(|gc| position(gc.as_str())));
            codes[crate::builtins::unicode_gc::general_category(ch) as usize]
        }
        None => position(gc_abbrev(cp)),
    }
}

fn char_of(cp: i64) -> Option<char> {
    u32::try_from(cp).ok().and_then(char::from_u32)
}

/// `nqp::getuniprop_int($cp, $prop)`: the property VALUE code of a codepoint.
/// `nqp::getuniprop_int($cp, $prop)` (`bool` false) or `getuniprop_bool`
/// (`bool` true) on native operands, for the VM's direct form of the op
/// (`Interpreter::exec_nqp_uniprop_op`): the same answer as the table arm
/// below, or `None` when the table arm would raise (an unsupported property
/// handle), which the general path then reports.
// Cost: as `prop_value_code`.
pub(crate) fn uniprop_int_direct(bool_result: bool, cp: i64, code: i64) -> Option<i64> {
    let value = prop_value_code("getuniprop_int", cp, code).ok()?;
    Some(if bool_result { i64::from(value != 0) } else { value })
}

// Cost: O(1) for General_Category and the binary properties (table lookups);
// O(S) for Script, S = scripts (~175), to turn the name into its code; O(log b)
// for Block, b = blocks (~350).
fn prop_value_code(op: &str, cp: i64, code: i64) -> Result<i64, RuntimeError> {
    Ok(
        match prop_of(code).ok_or_else(|| unsupported_prop(op, code))? {
            Prop::GeneralCategory => gc_value_code(cp),
            Prop::Script => char_of(cp)
                .map(crate::builtins::unicode::unicode_script_name)
                .and_then(|name| SCRIPT_VALUES.iter().position(|&(n, _)| n == name))
                .unwrap_or(0) as i64,
            Prop::EastAsianWidth => char_of(cp)
                .map(crate::builtins::uniprop::east_asian_width_abbrev)
                .and_then(|abbrev| {
                    EAST_ASIAN_WIDTH_VALUES
                        .iter()
                        .position(|&(short, _)| short == abbrev)
                })
                .unwrap_or(0) as i64,
            // An unassigned codepoint answers 0 (No_Block) although its
            // range is a block's, as MoarVM's tables have it (measured:
            // U+0378 in Greek and Coptic is 0).
            Prop::Block => match u32::try_from(cp) {
                Ok(c) if gc_abbrev(cp) != "Cn" => {
                    crate::builtins::unicode_blocks::block_index(c).map_or(0, |i| i as i64 + 1)
                }
                _ => 0,
            },
            Prop::GcAggregate(members) => i64::from(members.contains(&gc_abbrev(cp))),
            Prop::Binary(name) => char_of(cp)
                .and_then(|ch| crate::builtins::uniprop::try_binary_property(ch, name))
                .map_or(0, i64::from),
        },
    )
}

/// `nqp::unipvalcode($prop, $name)`: the value code a property value name
/// stands for, 0 for a name the property does not have. A binary property's
/// only value name is its own name (`True`, `Y`, `1` all answer 0 -- measured).
// Cost: O(V * m), V = values of the property, m = chars of `name`.
fn value_code(op: &str, code: i64, name: &str) -> Result<i64, RuntimeError> {
    Ok(
        match prop_of(code).ok_or_else(|| unsupported_prop(op, code))? {
            Prop::GeneralCategory => GENERAL_CATEGORY_VALUES
                .iter()
                .position(|&(abbrev, long)| name_matches(name, abbrev) || name_matches(name, long))
                .map(|i| i as i64)
                .or_else(|| {
                    GENERAL_CATEGORY_ALIASES
                        .iter()
                        .find(|&&(alias, _)| name_matches(name, alias))
                        .map(|&(_, c)| c)
                })
                .unwrap_or(0),
            Prop::Script => SCRIPT_VALUES
                .iter()
                .position(|&(long, aliases)| {
                    name_matches(name, long) || aliases.iter().any(|a| name_matches(name, a))
                })
                .map_or(0, |i| i as i64),
            Prop::EastAsianWidth => EAST_ASIAN_WIDTH_VALUES
                .iter()
                .position(|&(short, long)| name_matches(name, short) || name_matches(name, long))
                .map_or(0, |i| i as i64),
            Prop::Block => (0..crate::builtins::unicode_blocks::BLOCK_COUNT)
                .position(|i| {
                    crate::builtins::unicode_blocks::block_value_names(i)
                        .any(|n| name_matches(name, n))
                })
                .map_or(0, |i| i as i64 + 1),
            // A binary property's only value name is its own name (or an
            // alias of it), which is the value 1 (measured: `unipvalcode` of
            // `P` on `P` is 1, of `True` 0).
            Prop::GcAggregate(_) => GC_AGGREGATES
                .iter()
                .find(|(c, ..)| *c == code)
                .is_some_and(|(_, names, _)| names.iter().any(|n| name_matches(name, n)))
                .into(),
            Prop::Binary(_) => BINARY_PROPERTIES
                .iter()
                .find(|(c, _)| *c == code)
                .is_some_and(|(_, names)| names.iter().any(|n| name_matches(name, n)))
                .into(),
        },
    )
}

/// MoarVM's `codepointfromname` spelling rule: the exact name or alias, in
/// capitals with single inner spaces. `uniparse`'s loose matching
/// (`latin small letter a`, `LATIN_SMALL_LETTER_A`) is `strfromname`'s, not
/// this op's (measured: those answer -1 here).
// Cost: O(m), m = chars of `name`.
fn is_strict_name_spelling(name: &str) -> bool {
    !name.is_empty()
        && !name.starts_with(' ')
        && !name.ends_with(' ')
        && !name.contains("  ")
        && !name.bytes().any(|b| b.is_ascii_lowercase() || b == b'_')
}

/// Try a Unicode property / character-name `nqp::` op. `None` means "not an
/// op this table knows".
pub(super) fn call_nqp_unicode_op(op: &str, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(match op {
        // nqp::unipropcode($name) -> the property handle getuniprop_* takes.
        // Cost: O(P * m), P = properties known (~60), m = chars of $name.
        "unipropcode" => {
            let name = sarg(args, 0);
            prop_code(&name).map(Value::int).ok_or_else(|| {
                RuntimeError::new(format!(
                    "nqp::unipropcode: unsupported property '{name}' \
                     (mutsu answers General_Category, Script, East_Asian_Width, Block and the binary properties)"
                ))
            })
        }
        // nqp::unipvalcode($prop, $name) -> the value handle matchuniprop takes.
        // Cost: O(V * m), V = values of the property (<= ~175), m = chars of $name.
        "unipvalcode" => value_code(op, iarg(args, 0), &sarg(args, 1)).map(Value::int),
        // nqp::getuniprop_int($cp, $prop) -> the property VALUE code;
        // getuniprop_bool whether it is non-zero (measured: Script answers 1
        // for any assigned script); getuniprop_str the value's name, which is
        // empty for a binary property (measured).
        // Cost: O(1), O(S) for Script, S = scripts (~175).
        "getuniprop_int" => prop_value_code(op, iarg(args, 0), iarg(args, 1)).map(Value::int),
        // Cost: as getuniprop_int.
        "getuniprop_bool" => {
            prop_value_code(op, iarg(args, 0), iarg(args, 1)).map(|c| Value::int(i64::from(c != 0)))
        }
        // Cost: as getuniprop_int.
        "getuniprop_str" => {
            let (cp, code) = (iarg(args, 0), iarg(args, 1));
            prop_value_code(op, cp, code).map(|value| {
                Value::str_from(match prop_of(code) {
                    Some(Prop::GeneralCategory) => GENERAL_CATEGORY_VALUES[value as usize].0,
                    Some(Prop::Script) => SCRIPT_VALUES[value as usize].0,
                    Some(Prop::EastAsianWidth) => EAST_ASIAN_WIDTH_VALUES[value as usize].0,
                    // The block whose range holds the codepoint, assigned or
                    // not (measured: U+10FFFF answers its block's name).
                    Some(Prop::Block) => u32::try_from(cp)
                        .ok()
                        .and_then(crate::builtins::unicode_blocks::block_index)
                        .map_or("No_Block", crate::builtins::unicode_blocks::block_name),
                    _ => "",
                })
            })
        }
        // nqp::matchuniprop($cp, $prop, $pvalcode) -> whether the codepoint's
        // value of $prop is that value code.
        // Cost: as getuniprop_int.
        "matchuniprop" => prop_value_code(op, iarg(args, 0), iarg(args, 1))
            .map(|c| Value::int(i64::from(c == iarg(args, 2)))),
        // nqp::hasuniprop($str, $pos, $prop, $pvalcode): matchuniprop on the
        // codepoint `nqp::ordat` reports at grapheme $pos; 0 outside the string.
        // Cost: O(1) amortized for a flat string, O(STRIDE) otherwise, plus as getuniprop_int.
        "hasuniprop" => {
            let cp = crate::builtins::str_prim::nqp_ordat(
                args.first().unwrap_or(&Value::NIL),
                iarg(args, 1),
            );
            if cp < 0 {
                Ok(Value::int(0))
            } else {
                prop_value_code(op, cp, iarg(args, 2))
                    .map(|c| Value::int(i64::from(c == iarg(args, 3))))
            }
        }

        // -- character names --
        // nqp::getuniname($cp): the routine `uniname` uses, with its
        // `<control-000A>` / `<illegal>` / `<unassigned>` sentinels.
        // Cost: O(1) (table lookup).
        "getuniname" => crate::builtins::unicode::uniname_from_int(iarg(args, 0)).map(Value::str),
        // nqp::codepointfromname($name) -> the codepoint, or -1. Only the
        // exact spelling resolves (see is_strict_name_spelling).
        // Cost: O(m), m = chars of $name (one name-table probe).
        "codepointfromname" => {
            let name = sarg(args, 0);
            let cp = is_strict_name_spelling(&name)
                .then(|| crate::token_kind::lookup_unicode_char_by_name(&name))
                .flatten()
                .map_or(-1, |c| c as i64);
            Ok(Value::int(cp))
        }
        // nqp::strfromname($name) -> the string `uniparse` resolves one name
        // to (a character, named sequence or emoji sequence), or "".
        // Cost: O(m), m = chars of $name; a name no table knows also walks the
        // CLDR emoji list (O(E), E = emoji count).
        "strfromname" => Ok(Value::str(
            crate::token_kind::lookup_unicode_name_string(&sarg(args, 0)).unwrap_or_default(),
        )),
        _ => return None,
    })
}
