//! The list methods `vm_spec_map_decl` runs a pure block for, and what they
//! make of the elements and the block's values.

use super::*;

/// The method the block is the argument of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MapVerb {
    Map,
    /// The results choose among the elements.
    Grep,
    /// The first element that the block accepts.
    First,
    /// The results are the keys the elements are ordered by.
    Sort,
    Max,
    Min,
}

impl MapVerb {
    // Cost: O(1).
    pub(super) fn of(name: Symbol) -> Option<Self> {
        [
            MapVerb::Map,
            MapVerb::Grep,
            MapVerb::First,
            MapVerb::Sort,
            MapVerb::Max,
            MapVerb::Min,
        ]
        .into_iter()
        .find(|verb| verb.name() == name)
    }

    // Cost: O(1).
    pub(super) fn name(self) -> Symbol {
        match self {
            MapVerb::Map => crate::symbol::wk::map(),
            MapVerb::Grep => crate::sym!("grep"),
            MapVerb::First => crate::sym!("first"),
            MapVerb::Sort => crate::sym!("sort"),
            MapVerb::Max => crate::sym!("max"),
            MapVerb::Min => crate::sym!("min"),
        }
    }

    /// It answers one element, not a list.
    // Cost: O(1).
    pub(super) fn picks_one(self) -> bool {
        matches!(self, MapVerb::First | MapVerb::Max | MapVerb::Min)
    }

    /// The block's values are keys.
    // Cost: O(1).
    pub(super) fn has_keys(self) -> bool {
        matches!(self, MapVerb::Sort | MapVerb::Max | MapVerb::Min)
    }
}

/// Whether the order of `v` among others of its kind takes no user code and
/// is total.
// Cost: O(1).
pub(super) fn plain_key(v: &Value) -> bool {
    v.as_int().is_some()
        || v.is_str_value()
        || v.as_num().is_some_and(|f| !f.is_nan())
        || matches!(v.view(), ValueView::Rat(_, d) if d != 0)
}

/// `items` as `verb` orders them by `keys`: all of them for a sort, else the
/// one chosen, which is the first of equal ones. `None` for no items to choose
/// from.
// Cost: O(e log e), e = items; O(e) to choose one.
pub(super) fn by_key(verb: MapVerb, keys: Vec<Value>, items: Vec<Value>) -> Option<Vec<Value>> {
    let compare = |a: &Value, b: &Value| crate::value::compare::compare_values(a, b).cmp(&0);
    let wanted = match verb {
        MapVerb::Max => std::cmp::Ordering::Greater,
        MapVerb::Min => std::cmp::Ordering::Less,
        _ => {
            let mut pairs: Vec<(Value, Value)> = keys.into_iter().zip(items).collect();
            pairs.sort_by(|(a, _), (b, _)| compare(a, b));
            return Some(pairs.into_iter().map(|(_, item)| item).collect());
        }
    };
    let mut pairs = keys.into_iter().zip(items);
    let mut best = pairs.next()?;
    for pair in pairs {
        if compare(&pair.0, &best.0) == wanted {
            best = pair;
        }
    }
    Some(vec![best.1])
}
