//! Stores into the receiver's scalar attributes (`$!a = e`, `$!a++`) and
//! string interpolation (`"$a-$b"`) in a compiled body (ADR-22989).

use super::vm_spec_exec::SpecRun;
use super::vm_spec_run::SpecStores;
use super::*;

/// Whether a store into local `slot` of `body` is one into a private scalar
/// attribute (`$!a`), which a method's own class may always write.
// Cost: O(1).
pub(super) fn stores_attribute(cc: &CompiledCode, body: &CompiledCode, slot: u32) -> bool {
    let slot = slot as usize;
    matches!(cc.local_attr_key(slot), Some((_, true, '$')))
        && cc.local_sym(slot).is_some()
        && body
            .locals
            .get(slot)
            .is_some_and(|name| !crate::local_read_names::possible(name))
}

/// `$s ~= right` on the variable `local`, whose string grows in place when
/// nothing else holds it. `None`, with nothing changed, for a value the frame
/// has to convert.
// Cost: O(m) amortized, m = bytes of `right`; O(n + m) when the string is
// shared.
pub(super) fn append(local: &mut Value, right: &Value, seed: bool) -> Option<()> {
    let left = if super::vm_coerce_concat_ops::plain_concat_operand(local) {
        std::mem::replace(local, Value::NIL)
    } else if seed
        && !local.is_container_ref()
        && super::vm_arith_ops::is_meta_assign_undefined(local)
    {
        Value::str(String::new())
    } else {
        return None;
    };
    *local = crate::builtins::str_prim::concat(left, right);
    Some(())
}

impl Interpreter {
    /// `$!a = v` on the attribute behind local slot `idx`: kept in `stores`
    /// until the body's first effect (`effected`), then made at once. `None`,
    /// with nothing stored, for a value the frame has to store.
    // Cost: O(s), s = the attributes the body stores into.
    pub(super) fn spec_attr_store(
        &mut self,
        run: &SpecRun<'_>,
        idx: u32,
        v: &Value,
        stores: &mut SpecStores,
        effected: bool,
    ) -> Option<()> {
        let reset;
        let v = if v.is_nil() {
            reset = self.spec_attr_nil_reset(run.body, run.receiver, idx)?;
            &reset
        } else {
            v
        };
        // (The store asks the attribute's declared type.)
        if !super::vm_spec_attr_typed_store::attr_store_payload(v) {
            return None;
        }
        if effected {
            return self
                .spec_store_now(run.body, run.receiver, idx, v.clone())
                .then_some(());
        }
        // A store a loop repeats replaces its buffered value.
        if let Some(item) = stores.items[..stores.len]
            .iter_mut()
            .find(|(s, _)| *s == idx)
        {
            item.1 = v.clone();
            return Some(());
        }
        *stores.items.get_mut(stores.len)? = (idx, v.clone());
        stores.len += 1;
        Some(())
    }

    /// `$!a++` and its kin on a plain `Int`: the value of the expression.
    /// `None`, with nothing stored, for any other value.
    // Cost: O(s), s = the attributes the body stores into.
    pub(super) fn spec_attr_step(
        &mut self,
        run: &SpecRun<'_>,
        (slot, up, post): (u32, bool, bool),
        stores: &mut SpecStores,
        effected: bool,
    ) -> Option<Value> {
        let old = match stores.get(slot) {
            Some(v) => v.clone(),
            None => self.spec_attr_read(run, slot as usize)?,
        };
        let next = old.as_int()?.checked_add(if up { 1 } else { -1 })?;
        let next = Value::int(next);
        self.spec_attr_store(run, slot, &next, stores, effected)?;
        Some(if post { old } else { next })
    }

    /// The interpolation of `pieces`, all plain values. `None` for any other,
    /// whose `.Stringy` the frame calls.
    // Cost: O(n), n = bytes of the result.
    pub(super) fn spec_join(&mut self, pieces: &[Value]) -> Option<Value> {
        if let [text] = pieces
            && text.is_str_value()
        {
            return Some(text.clone());
        }
        let mut pieces = pieces
            .iter()
            .map(|v| self.spec_concat_operand(v))
            .collect::<Option<Vec<Value>>>()?;
        crate::builtins::str_prim::Joiner::join_plain_pieces(&mut pieces).or_else(|| {
            let mut text = crate::builtins::str_prim::Joiner::new();
            pieces.iter().for_each(|v| text.push_value(v));
            Some(text.finish())
        })
    }
}
