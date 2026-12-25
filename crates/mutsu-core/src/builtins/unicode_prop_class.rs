//! The class of characters a bare name in a regex stands for: `<:Lu>`,
//! `<:Alphabetic>`, `<:Latin>`.
//!
//! A name is resolved once per thread; a character is then tested against the
//! resolved class. `uniprop::unimatch` answers the same question for one
//! character by going through the names, so a name with no class here is asked
//! there.

use super::unicode_gc::{GeneralCategory, general_category};
use super::uniprop::{BinaryTest, binary_property, has_binary_property, unimatch};
use super::uniprop_value_names::{ValueOf, property_of_value};
use std::cell::RefCell;
use std::collections::HashMap;

#[derive(Clone, Copy)]
enum PropClass {
    /// The categories in this mask.
    Categories(u32),
    Binary(BinaryTest),
    /// The script of this name.
    Script(&'static str),
    /// Anything else (a block, `Any`, `Digit`, no name at all): ask `unimatch`.
    ByName,
}

thread_local! {
    /// Thread-local, as this is asked once per character of a match.
    static CLASSES: RefCell<HashMap<String, PropClass>> = RefCell::new(HashMap::new());
}

/// The categories named by the two-letter abbreviations `names`.
fn mask_of(names: &[&str]) -> u32 {
    names
        .iter()
        .filter_map(|name| GeneralCategory::from_name(name))
        .fold(0, |mask, gc| mask | gc.mask())
}

// The order of `unimatch`: a category or a group of them, a binary property, a
// script.
fn resolve(name: &str) -> PropClass {
    let value = property_of_value(name);
    match value {
        // `C` holds the noncharacters too, which no category tells apart.
        Some(ValueOf::GcAggregate(members)) if members.contains(&"Cc") => return PropClass::ByName,
        Some(ValueOf::GcAggregate(members)) => return PropClass::Categories(mask_of(members)),
        Some(ValueOf::GeneralCategory(gc)) => return PropClass::Categories(mask_of(&[gc])),
        Some(ValueOf::Script(_) | ValueOf::Block(_)) | None => {}
    }
    let long = super::uniprop::prop_names::canonical_property_name(name);
    if let Some(test) = binary_property(long) {
        return PropClass::Binary(test);
    }
    match value {
        Some(ValueOf::Script(script)) => PropClass::Script(script),
        _ => PropClass::ByName,
    }
}

/// Does `c` belong to the class `<:name>`? A name that means nothing is a
/// class without members.
// Cost: O(1) or, for a property kept as ranges, O(log R) after the first call
// per `name`; the first call looks the name up, O(V), V = the names known.
pub fn in_property_class(name: &str, c: char) -> bool {
    let known = CLASSES.with(|classes| classes.borrow().get(name).copied());
    let class = known.unwrap_or_else(|| {
        let class = resolve(name);
        CLASSES.with(|classes| classes.borrow_mut().insert(name.to_string(), class));
        class
    });
    match class {
        PropClass::Categories(mask) => general_category(c).in_mask(mask),
        PropClass::Binary(test) => has_binary_property(c, test),
        PropClass::Script(script) => super::unicode_script::script_name(c) == script,
        PropClass::ByName => unimatch(c, name, None),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The resolved class and the lookup by name are two ways to one answer.
    #[test]
    fn a_class_agrees_with_unimatch() {
        for name in [
            "Lu",
            "L",
            "Letter",
            "Punctuation",
            "Alphabetic",
            "White_Space",
            "Emoji",
            "Latin",
            "Han",
            "Any",
            "C",
            "digit",
            "Numeric",
            "Basic_Latin",
            "No_Such_Property",
        ] {
            let probes = (0..0x600u32).chain((0x600..=0x10FFFF).step_by(97));
            for c in probes.filter_map(char::from_u32) {
                assert_eq!(
                    in_property_class(name, c),
                    unimatch(c, name, None),
                    "{name} U+{:04X}",
                    c as u32
                );
            }
        }
    }

    /// A character the General_Category table knows as a letter is one for the
    /// derived properties too, whatever version of Unicode added it (#23947).
    #[test]
    fn letters_are_alphabetic() {
        for c in (0..=0x10FFFFu32).filter_map(char::from_u32) {
            if general_category(c).in_mask(GeneralCategory::LETTER) {
                assert!(in_property_class("Alphabetic", c), "U+{:04X}", c as u32);
            }
        }
    }
}
