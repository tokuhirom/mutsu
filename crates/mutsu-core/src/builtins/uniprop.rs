mod age_table;
mod binary_props;
mod binary_tables;
mod char_props;
mod east_asian_width_table;
mod insc_table;
mod line_break_table;
mod lookup;
pub mod prop_names;
mod text_seg;
mod value_aliases;
mod word_break_table;

pub use binary_props::{BinaryTest, binary_property, has_binary_property, try_binary_property};
pub use char_props::{unicode_numeric_type, unicode_numeric_value};
pub use lookup::{
    unicode_property_value, unicode_property_value_for_codepoint, unimatch, unimatch_for_codepoint,
};
pub use text_seg::{east_asian_width_abbrev, unicode_grapheme_cluster_break};
