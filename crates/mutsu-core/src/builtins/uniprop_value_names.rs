//! The property a property *value* name stands for: `Latin` is a value of
//! Script, `Lu` of General_Category, `Basic_Latin` of Block. MoarVM keeps
//! property and value names in one table, so `uniprop`, `unimatch` and
//! `nqp::unipropcode` all take one where the other belongs.

use super::nqp_uniprop_data::{GENERAL_CATEGORY_VALUES, SCRIPT_VALUES};
use crate::builtins::unicode_blocks::{BLOCK_COUNT, block_value_names};
use crate::builtins::uniprop::prop_names::name_matches;

/// MoarVM's General_Category aggregates: the property code, its names and the
/// categories it groups. Each is a binary property (measured: `C` leaves out
/// `Cn`, `LC` is `Lu`/`Ll`/`Lt`).
pub const GC_AGGREGATES: [(i64, &[&str], &[&str]); 8] = [
    (74, &["L", "Letter"], &["Lu", "Ll", "Lt", "Lm", "Lo"]),
    (75, &["LC", "Cased_Letter"], &["Lu", "Ll", "Lt"]),
    (78, &["M", "Mark", "Combining_Mark"], &["Mn", "Mc", "Me"]),
    (82, &["N", "Number"], &["Nd", "Nl", "No"]),
    (
        97,
        &["P", "Punctuation", "punct"],
        &["Pc", "Pd", "Ps", "Pe", "Pi", "Pf", "Po"],
    ),
    (104, &["S", "Symbol"], &["Sm", "Sc", "Sk", "So"]),
    (114, &["Z", "Separator"], &["Zs", "Zl", "Zp"]),
    (38, &["C", "Other"], &["Cc", "Cf", "Cs", "Co"]),
];

/// The property a value name belongs to, with the value.
pub enum ValueOf {
    /// A group of categories: the categories in it.
    GcAggregate(&'static [&'static str]),
    /// A category, by its abbreviation.
    GeneralCategory(&'static str),
    /// A script, by its long name.
    Script(&'static str),
    /// A block.
    Block,
}

/// The categories the General_Category value `name` stands for: the members of
/// a group (`L`, `Letter`), or the one category (`Ll`, `Lowercase_Letter`).
// Cost: O(V * m), V = General_Category values and groups, m = chars of `name`.
pub(crate) fn category_members(name: &str) -> Option<&'static [&'static str]> {
    if let Some((_, _, members)) = GC_AGGREGATES
        .iter()
        .find(|(_, names, _)| names.iter().any(|n| name_matches(name, n)))
    {
        return Some(members);
    }
    GENERAL_CATEGORY_VALUES
        .iter()
        .find(|(abbrev, long)| name_matches(name, abbrev) || name_matches(name, long))
        .map(|(abbrev, _)| std::slice::from_ref(abbrev))
}

/// What `name` is a value of; a Script wins over a Block of the same name.
// Cost: O(V * m), V = General_Category, Script and Block values (~550),
// m = chars of `name`.
pub fn property_of_value(name: &str) -> Option<ValueOf> {
    if let Some(&(_, _, members)) = GC_AGGREGATES
        .iter()
        .find(|(_, names, _)| names.iter().any(|n| name_matches(name, n)))
    {
        return Some(ValueOf::GcAggregate(members));
    }
    if let Some(&(abbrev, _)) = GENERAL_CATEGORY_VALUES
        .iter()
        .find(|&&(abbrev, long)| name_matches(name, abbrev) || name_matches(name, long))
    {
        return Some(ValueOf::GeneralCategory(abbrev));
    }
    if let Some(&(long, _)) = SCRIPT_VALUES.iter().find(|&&(long, aliases)| {
        name_matches(name, long) || aliases.iter().any(|a| name_matches(name, a))
    }) {
        return Some(ValueOf::Script(long));
    }
    (0..BLOCK_COUNT)
        .any(|i| block_value_names(i).any(|n| name_matches(name, n)))
        .then_some(ValueOf::Block)
}
