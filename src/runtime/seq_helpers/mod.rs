mod range_helpers;
pub(in crate::runtime) mod regex_captures;
mod role_type;
mod dateish_accepts;
pub(crate) mod flip_flop;
mod junction_topic;
mod seq_arithmetic;
pub(in crate::runtime) use seq_arithmetic::allomorph_number;
mod signature_binder;
mod signature_helpers;
mod smart_match;
mod smart_match_nth;
mod smart_match_regex_single;
mod container_type_memo;
mod type_accepts_memo;
mod instance_smartmatch_memo;
mod nominal_memo_admission;

pub(crate) use smart_match::RegexClosureBinding;
