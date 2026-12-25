use crate::value::{Value, ValueView};

/// Check if a value is a named pair relevant to min/max/minmax dispatch
/// (i.e. :by, :k, :v, :kv, :p) -- these need interpreter handling.
pub(crate) fn is_extrema_named_pair(v: &Value) -> bool {
    match v.view() {
        ValueView::Pair(name, _) => matches!(name.as_str(), "by" | "k" | "v" | "kv" | "p"),
        ValueView::ValuePair(key, _) => {
            matches!(key.view(), ValueView::Str(name) if matches!(name.as_str(), "by" | "k" | "v" | "kv" | "p"))
        }
        _ => false,
    }
}
