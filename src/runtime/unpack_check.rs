//! `OpCode::UnpackCheck`: does a value fit a pointy block's sub-signature?
//! See `mutsu_syntax::unpack_check`, which builds the
//! call that compiles to it.

use super::*;
use crate::unpack_check::{PAIR_PARTS, TAKES_ALL};

/// Whether a pattern of unconstrained parameters that takes `min` to `max`
/// positionals certainly takes `value`; `false` leaves it to the binder. With
/// `rw` one of them takes an item's container, which any item of an Array has.
// Cost: O(e), e = elements of a list `value`.
fn plainly_fits(value: &Value, min: i32, max: i32, rw: bool) -> bool {
    match value.view() {
        ValueView::Array(data, kind) if max >= TAKES_ALL && !kind.is_lazy() => {
            let _guard =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, value);
            let count = data.items().len() as i64;
            count >= i64::from(min)
                && (max < 0 || count <= i64::from(max))
                && (max == TAKES_ALL
                    || !data
                        .items()
                        .iter()
                        .any(|v| matches!(v.view(), ValueView::Pair(..))))
                && (!rw || kind.is_real_array() || data.items().iter().all(Value::is_container_ref))
        }
        ValueView::Pair(..) | ValueView::ValuePair(..) => max == PAIR_PARTS,
        _ => false,
    }
}

/// [`plainly_fits`] of what a variable holds.
// Cost: O(e), e = elements of a list `value`.
pub(crate) fn unpack_fits(value: &Value, min: i32, max: i32, rw: bool) -> bool {
    plainly_fits(&value.unwrap_varref().deref_container(), min, max, rw)
}

impl Interpreter {
    /// `OpCode::UnpackNamed`: the named argument `name` of `value`'s Capture
    /// (`Mu` when it has none), or with `exists` whether it has one.
    // Cost: O(1) expected for a Pair or a Hash, O(a) for an object of a
    // public attributes when it has one so named; else the value's `Capture`.
    pub(crate) fn unpack_named_part(
        &mut self,
        value: &Value,
        name: &str,
        exists: bool,
    ) -> Result<Value, RuntimeError> {
        let value = value.unwrap_varref().deref_container().into_descalarized();
        let part = match value.view() {
            ValueView::Pair(key, part) => match name {
                "key" => Some(Value::str(key.clone())),
                "value" => Some(part.clone()),
                _ => None,
            },
            ValueView::ValuePair(key, part) => match name {
                "key" => Some(key.clone()),
                "value" => Some(part.clone()),
                _ => None,
            },
            ValueView::Hash(map) => map.map.get(name).cloned(),
            _ => {
                if !exists && let Some(part) = self.unpack_attribute(&value, name) {
                    return part;
                }
                types::named_part_of_capture(self, &value, name)?
            }
        };
        if exists {
            return Ok(Value::truth(part.is_some()));
        }
        Ok(part.map_or_else(
            || Value::package(crate::sym!("Mu")),
            |part| part.deref_container(),
        ))
    }

    /// The public attribute `name` of an object whose Capture is made of them
    /// (`Mu.Capture`), read alone: the other accessors are not run.
    // Cost: O(a), a = the class's attributes, plus the accessor.
    fn unpack_attribute(
        &mut self,
        value: &Value,
        name: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return None;
        };
        if class_name == crate::sym!("Match")
            || self.has_user_method(class_name.as_str(), "Capture")
            || !self
                .class_attributes_shared(class_name.as_str())
                .iter()
                .any(|attr| attr.is_public && attr.name == name)
        {
            return None;
        }
        Some(self.call_method_with_values(value.clone(), name, Vec::new()))
    }

    /// Bind `value` to the sub-signature in a scratch scope and raise what
    /// that raises.
    // Cost: O(e) for a list of e elements and a pattern of plain variables,
    // otherwise the cost of the bind.
    pub(crate) fn check_unpack(
        &mut self,
        value: &Value,
        sig: &Value,
        min: i32,
        max: i32,
        rw: bool,
    ) -> Result<(), RuntimeError> {
        let value = value.unwrap_varref().deref_container();
        if plainly_fits(&value, min, max, rw) {
            return Ok(());
        }
        let defs = crate::value::signature::extract_sig_info(sig)
            .and_then(|info| info.param_defs)
            .ok_or_else(|| RuntimeError::new("an unpack check expects a Signature"))?;
        let saved = self.env.clone();
        let fits = types::bind_sub_signature_from_value(self, &defs, &value);
        self.env = saved;
        fits.map_err(|mut error| {
            // The arity wording names the routine, which a pointy block has not.
            if error.message.contains(" positionals passed;") {
                error.message = error
                    .message
                    .replacen("positionals passed;", "positionals passed to '<anon>';", 1)
                    .into();
            }
            error
        })
    }
}
