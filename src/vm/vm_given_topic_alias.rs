//! `given $x { ... }` / `with $x { ... }`: the body's `$_` is bound to `$x`'s
//! container, the way rakudo binds a topicalizer's topic (#19585).

use super::*;

impl Interpreter {
    /// The shared cell `$_` binds to for a `given`/`with` whose topic is the
    /// bare scalar variable `source` (the `TagContainerRef` name, with its
    /// compile-time `source_slot`), or `None` to keep binding the topic's
    /// value.
    ///
    /// With the cell as the topic, every write through `$_` reaches `$x`
    /// without a by-name writeback: a sigilless parameter `$_` is passed to
    /// (`bump($_)` relays the cell), a closure or a thread that captured `$_`,
    /// and a nested topicalizer. Only a plain, writable local scalar takes
    /// this route; `excluded` covers the shapes whose writeback is the
    /// element/pointy/read-only machinery's job.
    // Cost: O(1) — the slot is the compile-time one; a first promotion boxes
    // the slot's value into a cell (one allocation), later ones reuse it.
    pub(super) fn given_topic_alias_cell(
        &mut self,
        code: &CompiledCode,
        topic: &Value,
        source: Option<&str>,
        source_slot: Option<u32>,
        excluded: bool,
    ) -> Option<Value> {
        if excluded {
            return None;
        }
        let source = source?;
        // A plain `$x` lexical: no sigil other than the scalar's (the
        // compiler stores scalars bare), no twigil, not the topic itself.
        if source.is_empty()
            || source == "_"
            || source.starts_with(['@', '%', '&', '!', '.', '*', '?', '^', '='])
            || source.contains("::")
        {
            return None;
        }
        // A read-only binding (`sub f($x) { given $x { ... } }`) keeps the
        // value topic, whose read-only mark makes `$_ = ...` die as it should.
        if self.name_is_readonly_binding_for(source, None) {
            return None;
        }
        let Some(slot) = source_slot.filter(|s| *s != u32::MAX) else {
            // Not a local of this frame: an enclosing routine's lexical, seen
            // through the env. Its container is that env entry, promoted to a
            // shared cell in place (as `substr-rw` on a captured outer does).
            if self
                .get_env_with_main_alias(source)
                .is_none_or(|v| v.is_proxy_value())
            {
                return None;
            }
            return self.capture_outer_scalar_cell(source);
        };
        if code.locals.get(slot as usize).map(String::as_str) != Some(source) {
            return None;
        }
        // A topic that is not a scalar's content (a bare List/Array/Hash value
        // held without a Scalar) has no container to alias.
        let current = &self.locals[slot as usize];
        if current.is_proxy_value() {
            return None;
        }
        let cell = self.capture_rw_arg_cell(code, source, topic.clone(), Some(slot));
        cell.is_container_ref().then_some(cell)
    }
}
