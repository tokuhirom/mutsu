use crate::value::{Value, ValueView};
use num_bigint::BigInt as NumBigInt;

/// Compute n! as a BigInt.
pub(crate) fn factorial_bigint(n: u64) -> std::sync::Arc<NumBigInt> {
    let mut result = NumBigInt::from(1u64);
    for i in 2..=n {
        result *= NumBigInt::from(i);
    }
    std::sync::Arc::new(result)
}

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
