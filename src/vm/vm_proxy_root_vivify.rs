//! An element store through a variable bound to an empty `Proxy`.
//!
//! `$p[0] = 7` where `$p` is a `Proxy` whose FETCH answers a type object: the
//! store makes the Array or Hash, STOREs it through the `Proxy`, and writes the
//! element into what the `Proxy` holds then.
use super::*;

impl Interpreter {
    /// Give the `Proxy` the variable `name_idx` holds an aggregate when it has
    /// none yet. Any other variable is left alone.
    // Cost: O(1): one slot or env read; for a Proxy also its FETCH, and its
    // STORE when it was empty.
    pub(super) fn vivify_proxy_root(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let name = code.const_sym(name_idx);
        let unit = match slot {
            Some(_) => None,
            None => self.unit_lexical_slot(name.as_str(), Some(name)),
        };
        let held = match slot {
            Some(slot) => self.locals.get(slot as usize),
            None => unit.as_ref().or_else(|| self.env().get_sym(name)),
        };
        let Some(proxy) = held
            .filter(|held| held.with_deref(Value::is_proxy_value))
            .map(Value::deref_container)
        else {
            return Ok(());
        };
        self.vivify_proxy(&proxy, is_positional).map(drop)
    }

    /// What `proxy` holds, after giving it an empty Array or Hash when its FETCH
    /// answers a type object.
    // Cost: one FETCH; plus one STORE and one FETCH when it was empty.
    pub(super) fn vivify_proxy(
        &mut self,
        proxy: &Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        let fetched = self.auto_fetch_proxy(proxy)?;
        if !matches!(fetched.view(), ValueView::Package(_)) && !fetched.is_nil() {
            return Ok(fetched);
        }
        let fresh = if is_positional {
            Value::real_array(Vec::new())
        } else {
            Value::hash(crate::value::ValueMap::default())
        };
        self.store_proxy_lvalue(proxy, fresh)?;
        self.auto_fetch_proxy(proxy)
    }
}
