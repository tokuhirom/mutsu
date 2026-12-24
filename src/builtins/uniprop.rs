mod age_table;
mod binary_props;
mod char_props;
mod insc_table;
mod lookup;
pub(crate) mod prop_names;
mod text_seg;
mod value_aliases;

pub(crate) use binary_props::try_binary_property;
pub(crate) use char_props::{unicode_numeric_type, unicode_numeric_value};
pub(crate) use lookup::{
    east_asian_width_abbrev, unicode_property_value, unicode_property_value_for_codepoint,
    unimatch, unimatch_for_codepoint,
};
#[cfg(test)]
pub(crate) use text_seg::unicode_grapheme_cluster_break;
