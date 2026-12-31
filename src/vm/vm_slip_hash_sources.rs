//! The element containers behind the named arguments of `f(|%h)` (#23285).
//!
//! In raku `|%h` passes the hash's elements themselves, so `%o<x> = 7` in a
//! `*%o` routine, or an `is rw` named parameter, writes `%h<x>`. mutsu's
//! `MakeSlip` passes the values, because most callees only read them. The call
//! site therefore names the hash variable it slips
//! (`ArgSourceDecode::slip_sources`), the source of each named argument out of
//! it is a marker with the slip's number, and a bind that keeps containers
//! promotes the element it needs to a cell.

use super::*;
use crate::ast::ParamDef;

/// First byte of the source of a named argument that came out of a slip. No
/// variable name starts with it.
const SLIP_MARKER: char = '|';

/// The argument source of a named argument out of the call's `n`th slip.
// Cost: O(1).
pub(super) fn slip_marker(n: usize) -> String {
    format!("{SLIP_MARKER}{n}")
}

/// Whether an argument source is a [`slip_marker`].
// Cost: O(1).
pub(super) fn is_slip_marker(source: &str) -> bool {
    source.starts_with(SLIP_MARKER)
}

impl Interpreter {
    /// Record the hashes a call site slips (into the emptied list), while the caller's frame is
    /// current: one entry per source, `Nil` for a variable that holds neither a
    /// `Hash` nor a `Map`.
    // Cost: O(s), s = the call site's `|%h` and `|$h` arguments.
    pub(super) fn record_slip_hashes(&mut self, sources: &[(usize, String, Option<u32>)]) {
        for (_, name, slot) in sources {
            let held = match slot {
                Some(slot) => self.locals.get(*slot as usize).cloned(),
                None => self.env().get(name).cloned(),
            };
            let hash = held
                .map(|value| value.into_deref().into_descalarized())
                .filter(|value| matches!(value.view(), ValueView::Hash(_)))
                .unwrap_or(Value::NIL);
            self.dispatch.call_slip_hashes.push(hash);
        }
    }

    /// Whether argument `idx` of the call being dispatched is a named one out of
    /// a slipped variable.
    // Cost: O(1).
    pub(super) fn named_arg_from_slip(&self, idx: usize) -> bool {
        self.dispatch
            .pending_call_arg_sources()
            .and_then(|sources| sources.get(idx)?.as_deref())
            .is_some_and(is_slip_marker)
    }

    /// The element cell of the named argument `key` whose source is `source`,
    /// when that is a slip marker of one of `hashes`.
    // Cost: O(k), k = key length; O(n) more for an object hash of n
    // elements when the key is no Str.
    pub(crate) fn slip_element_cell(
        hashes: &[Value],
        source: Option<&str>,
        key: &str,
    ) -> Option<Value> {
        let n: usize = source?.strip_prefix(SLIP_MARKER)?.parse().ok()?;
        let hash = hashes.get(n)?;
        let ValueView::Hash(data) = hash.view() else {
            return None;
        };
        if hash.is_immutable_map() {
            return super::vm_map_entry_store::map_entry_container(
                hash,
                &Value::str(key.to_string()),
            );
        }
        // The entries of a `*%h` are in the containers it was passed, or in none.
        if data.bare_values {
            return data
                .map
                .get(key)
                .filter(|held| held.is_container_ref())
                .cloned();
        }
        let slot = if data.has_typed_keys() {
            // An object hash stores its elements by the identity of the key,
            // and passes each under the key's string.
            let as_string = crate::runtime::utils::value_which_key(&Value::str(key.to_string()));
            let stored = if data.map.contains_key(&as_string) {
                as_string
            } else {
                let mut keys = data.original_keys.as_ref()?.iter();
                keys.find(|(slot, original)| {
                    data.map.contains_key(slot.as_str()) && original.to_string_value() == key
                })?
                .0
                .to_string()
            };
            hash.hash_slot_ref(&stored, true)
        } else {
            hash.hash_slot_ref(key, true)
        };
        slot.filter(Value::is_container_ref)
    }

    /// Whether `source` marks an argument out of a slipped `Map`, whose values
    /// are in no container.
    // Cost: O(1).
    fn slipped_from_map(hashes: &[Value], source: Option<&str>) -> bool {
        source
            .and_then(|source| source.strip_prefix(SLIP_MARKER)?.parse::<usize>().ok())
            .and_then(|n| hashes.get(n))
            .is_some_and(Value::is_immutable_map)
    }

    /// `args` with each named argument out of a `|%h` replaced by the hash
    /// element's cell where the callee binds the container: a named `is rw` /
    /// `is raw` parameter, a `*%o` slurpy or a `|c` capture. `None` when there
    /// is nothing to replace. Takes the recorded hashes.
    // Cost: O(1) without a recorded hash, O(p) when no parameter binds
    // containers, else O(a * p), a = arguments, p = parameters.
    pub(crate) fn args_with_slip_elements(
        &mut self,
        param_defs: &[ParamDef],
        args: &[Value],
        sources: Option<&[Option<String>]>,
    ) -> Option<Vec<Value>> {
        if self.dispatch.call_slip_hashes.is_empty() {
            return None;
        }
        let hashes = std::mem::take(&mut self.dispatch.call_slip_hashes);
        let sources = sources.filter(|sources| sources.len() == args.len())?;
        // A body that only reads its `*%o` needs no cells. The caller asks for
        // the implicit `%_` only when the body reads it.
        let collects = param_defs.iter().any(|pd| {
            (pd.slurpy
                && pd.name.starts_with('%')
                && (pd.elems_exposed || pd.elems_slipped || pd.name == "%_"))
                || pd.is_plain_capture()
        });
        let exposed = param_defs
            .iter()
            .any(|pd| pd.elems_exposed && pd.name.starts_with('%'));
        if !collects && !param_defs.iter().any(ParamDef::binds_caller_container) {
            return None;
        }
        let mut out: Option<Vec<Value>> = None;
        for (i, arg) in args.iter().enumerate() {
            let ValueView::Pair(key, held) = arg.view() else {
                continue;
            };
            let named = param_defs
                .iter()
                .find(|pd| Self::named_arg_consumed(std::slice::from_ref(pd), key));
            if named.is_none()
                && exposed
                && !held.is_container_ref()
                && Self::slipped_from_map(&hashes, sources[i].as_deref())
            {
                let element = Value::bound_element(held.clone());
                out.get_or_insert_with(|| args.to_vec())[i] = Value::pair(key.to_string(), element);
                continue;
            }
            let binds = match named {
                Some(pd) => pd.binds_caller_container(),
                None => collects,
            };
            if binds
                && !held.is_container_ref()
                && let Some(cell) = Self::slip_element_cell(&hashes, sources[i].as_deref(), key)
            {
                out.get_or_insert_with(|| args.to_vec())[i] = Value::pair(key.to_string(), cell);
            }
        }
        out
    }
}
