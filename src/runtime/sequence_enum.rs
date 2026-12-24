//! `Sun ... Tue`: a sequence from one member of a numeric enum.
//!
//! It steps with the member's own `.succ` (`.pred` towards a smaller
//! endpoint), so its elements are members. The two stay at the last and first
//! member, so an endpoint outside the enum is never reached and the sequence
//! does not end, as in rakudo. Several seeds deduce an arithmetic step like any
//! numbers. A member of an enum of strings goes on with plain strings.

use crate::value::seq_gen::EndpointKind;
use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// The sequence from the enum member `seed` to `endpoint` (`None` for `*`).
    /// `None` when `seed` is no member of a numeric enum, or the endpoint is
    /// not a number.
    // Cost: O(m), m = members of the enum.
    pub(super) fn eval_enum_sequence(
        &mut self,
        seed: &Value,
        endpoint: Option<&EndpointKind>,
        exclusive: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Enum {
            enum_type,
            value,
            index,
            ..
        } = seed.view()
        else {
            return Ok(None);
        };
        if let crate::value::EnumValue::Str(from) = value {
            // Only the first element is the member; the rest are its string's
            // successors.
            let Some(EndpointKind::Value(end)) = endpoint else {
                return Ok(None);
            };
            let strings =
                self.eval_sequence(Value::str(from.clone()), end.range_endpoint(), exclusive)?;
            let mut items = Self::value_to_list(&strings);
            if let Some(first) = items.first_mut() {
                *first = seed.clone();
            }
            return Ok(Some(Value::seq(items)));
        }
        if value.marker_role() != Some("NumericEnumeration") {
            return Ok(None);
        }
        let target = match endpoint {
            None => None,
            Some(EndpointKind::Value(end)) if end.range_endpoint().is_numeric() => {
                Some(end.range_endpoint())
            }
            Some(_) => return Ok(None),
        };
        let Some(members) = self
            .types
            .registry()
            .enum_types
            .get(enum_type.as_str())
            .cloned()
        else {
            return Ok(None);
        };
        let compare = |value: &crate::value::EnumValue| {
            target.as_ref().map_or(-1, |target| {
                crate::value::compare::compare_values(&value.to_value(), target)
            })
        };
        // The side of the endpoint the sequence starts on, and stays on.
        let side = compare(value).signum();
        let member = |at: usize| {
            let (key, value) = &members[at];
            Value::enum_parts(enum_type, Symbol::intern(key), value.clone(), at)
        };
        let mut items = vec![seed.clone()];
        let mut at = index;
        let mut here = side;
        while here == side && side != 0 {
            let next = if side < 0 {
                Some(at + 1).filter(|next| *next < members.len())
            } else {
                at.checked_sub(1)
            };
            let Some(next) = next else {
                // The end of the enum before the endpoint: it goes on with
                // the same member.
                let step = if side < 0 { "*.succ" } else { "*.pred" };
                let step = crate::runtime::prelude_source::parse_prelude_source(step)?.0;
                let step = self.eval_block_value(&step)?;
                let from = Value::array(vec![seed.clone(), step]);
                return self
                    .eval_sequence(from, Value::WHATEVER, false)
                    .map(Some);
            };
            at = next;
            here = compare(&members[at].1).signum();
            if here == side || here == 0 {
                items.push(member(at));
            }
        }
        if exclusive && here == 0 {
            items.pop();
        }
        Ok(Some(Value::seq(items)))
    }
}
