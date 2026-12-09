//! The capture node a sigil alias over a subrule call names.
//!
//! An alias on a call (`$<x>=<rule>`, `$<x>=<.rule>`, `@<x>=<&$re>`,
//! `$0=<rule>`) names the called rule's own Match -- its nested captures
//! included -- not a span-only leaf. The call has already filed that Match in
//! the store under its own key (or, for a silent call, under the hidden action
//! marker), so the alias reuses that node. Shared by the named (`$<x>=`) and
//! the numbered (`$N=`) alias, which file the node in different places.

use super::super::*;
use super::regex_trail::CapStore;
use std::sync::Arc;

impl Interpreter {
    /// The node a subrule call under `token`'s alias filed for the span
    /// `from..to`, and the hidden action marker it was taken from, if any
    /// (which [`Interpreter::drop_reused_silent_marker`] then removes).
    /// `(None, None)` when `token`'s atom is not a call, or filed no such node.
    // Cost: O(1) hash lookups; O(n) for a symbolic `<::(EXPR)>` call, n = the
    // names the level has filed.
    pub(super) fn aliased_subrule_subcap(
        store: &CapStore,
        token: &RegexToken,
        from: usize,
        to: usize,
    ) -> (Option<Arc<CapNode>>, Option<Symbol>) {
        let RegexAtom::Named(atom_name) = &token.atom else {
            return (None, None);
        };
        let spec = atom_name.spec();
        let last_node = |sym: Symbol| store.caps().named.get(&sym)?.nodes.last().cloned();
        let spans = |sc: &Arc<CapNode>| sc.from == from && sc.to == to;
        // `$<x>=<::(EXPR)>`: the call computed its rule's name, and filed its
        // Match under that name (a name written out, `<::("r")>`) or under
        // that name's hidden marker (a computed one): take the node it filed
        // for this span.
        if spec.lookup_name == "::" {
            let found = store.caps().named.iter().find_map(|(key, slot)| {
                let node = slot.nodes.last().filter(|sc| spans(sc))?;
                Some((*key, node.clone()))
            });
            return match found {
                Some((key, node)) => {
                    let marker = key
                        .as_str()
                        .starts_with(crate::value::regex_caps::SILENT_ACTION_MARKER_PREFIX)
                        .then_some(key);
                    (Some(node), marker)
                }
                None => (None, None),
            };
        }
        let own_key = spec
            .capture_name
            .clone()
            .or_else(|| (!spec.silent).then(|| spec.lookup_name.clone()));
        if let Some(node) = own_key
            .and_then(|k| last_node(Symbol::intern(&k)))
            .filter(spans)
        {
            return (Some(node), None);
        }
        // A visible alias around a silent subrule (`$<x>=<.rule>`) receives
        // the subrule's capture under the hidden action marker. Reuse that
        // node so its nested captures and `.made` value remain available to
        // the alias instead of collapsing it to a span-only leaf.
        match last_node(spec.silent_marker_sym).filter(spans) {
            Some(node) => (Some(node), Some(spec.silent_marker_sym)),
            None => (None, None),
        }
    }

    /// Remove the hidden action-marker entry `marker_sym` whose node
    /// [`Interpreter::aliased_subrule_subcap`] handed to the alias, so the
    /// silent call does not also surface under the marker.
    // Cost: O(1).
    pub(super) fn drop_reused_silent_marker(store: &mut CapStore, marker_sym: Symbol) {
        let remove_marker = store
            .caps_mut()
            .named
            .get_mut(&marker_sym)
            .is_some_and(|slot| {
                slot.nodes.pop();
                slot.nodes.is_empty()
            });
        if remove_marker {
            store.caps_mut().named.remove(&marker_sym);
        }
    }
}
