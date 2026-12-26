//! `OUTER::` across a compilation-frame boundary, past a shadowing declaration
//! (#10827).
//!
//! `sub s { my $x = 3; $OUTER::x = 5 }` names the `$x` of the scope around the
//! sub, but inside the sub the plain name `x` is the sub's own `$x` -- in its
//! slot and in its env overlay alike. So the outer binding needs a key of its
//! own: the declaring frame boxes the binding into a cell right before it
//! creates the closure or sub ([`OpCode::BoxOuterRef`]) and publishes the cell
//! under `__mutsu_outer::<scope>:<name>`, which the closure capture keeps like
//! every other `__mutsu_*` key. The nested body reads through the cell
//! ([`OpCode::GetOuterCapture`]) and writes through it with an ordinary by-name
//! store of that key -- a plain write lands in the container, and a `:=`
//! reseats the binding cell (ADR-0097 §14.1), which the declaring slot shares.

use super::*;

impl Interpreter {
    /// [`OpCode::BoxOuterRef`]: give slot `slot` a shared cell and publish it
    /// under the key constant `key_idx`.
    // Cost: O(1).
    pub(super) fn exec_box_outer_ref_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        key_idx: u32,
        rebinds: bool,
        visible: bool,
    ) {
        let key = crate::vm::vm_value_helpers::const_str(code, key_idx);
        self.publish_outer_slot(code, slot, key, rebinds, visible);
    }

    /// Give slot `slot` of the running `code` a shared cell and publish it
    /// under `key`.
    // Cost: O(1).
    fn publish_outer_slot(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        key: &str,
        rebinds: bool,
        visible: bool,
    ) {
        let idx = slot as usize;
        let Some(cur) = self.locals.get(idx).cloned() else {
            return;
        };
        let name = code.locals[idx].as_str();
        // An `@`/`%` container takes a container cell exactly like the one a
        // capture gives it at its declaration (ADR-0039,
        // `box_decl_local_container_cell`): a mutating method call
        // (`@OUTER::a.push(1)`) writes its result back by name, and only a
        // cell carries that write to the slot (#10857). A native element type
        // stays bare, as there. The shapes the closure-capture boxing refuses
        // (`box_captured_lexicals`) are shared as they are: a type object other
        // than the `Any` seed, a Proxy, a Seq-family value, a Sub.
        let shareable = if name.starts_with(['@', '%']) {
            let bare = cur.deref_container();
            !matches!(bare.view(), ValueView::Array(..) | ValueView::Hash(..))
                || self
                    .container_element_type_constraint(name)
                    .is_some_and(|t| crate::vm::vm_var_assign_local_get::is_native_element_type(&t))
        } else {
            name.starts_with('&')
                || (!cur.is_any_type_object()
                    && matches!(
                        cur.view(),
                        ValueView::Proxy { .. }
                            | ValueView::Seq(..)
                            | ValueView::HyperSeq(..)
                            | ValueView::RaceSeq(..)
                            | ValueView::Slip(..)
                            | ValueView::Sub(..)
                    ))
        };
        // A rebind on either side -- the nested `$OUTER::x := $y`, or this
        // frame's own `$x := ...` after the capture -- must swap what both see,
        // which takes a binding cell (ADR-0097 §14).
        let rebinds = rebinds || code.rebound_slots.contains(&slot);
        let cell = if shareable {
            cur
        } else if cur.is_container_ref() {
            if rebinds && Self::binding_cell_of(&cur).is_none() {
                crate::vm::vm_register_ops::wrap_in_binding_cell(cur)
            } else {
                cur
            }
        } else {
            let container = cur.into_container_ref();
            if visible {
                self.register_container_cell_constraint_for_name(&container, name);
            }
            if rebinds {
                crate::vm::vm_register_ops::wrap_in_binding_cell(container)
            } else {
                container
            }
        };
        if !self.locals[idx].same_binding(&cell) {
            self.locals[idx] = cell.clone();
            // Only the binding the plain name denotes here owns the env entry
            // of that name; a shadowed slot's name belongs to its shadow.
            if visible {
                self.env_mut().insert(name.to_string(), cell.clone());
            }
        }
        // Re-publishing the same cell would still move the env tier (a
        // copy-on-write by-name store) for nothing.
        let unchanged = self
            .env()
            .get(key)
            .is_some_and(|prev| prev.same_binding(&cell));
        if !unchanged {
            self.env_mut().insert(key.to_string(), cell);
        }
    }

    /// Publish the variables of the scopes around the running `EVAL` call that
    /// `unit`, its compiled unit, reaches past a declaration nearer to it
    /// (`EVAL 'my $x; $OUTER::x'`).
    // Cost: O(c * n), c = such variables, n = names of the scopes.
    pub(crate) fn publish_eval_outer_captures(&mut self, unit: &CompiledCode) {
        if unit.outer_captures.is_empty() {
            return;
        }
        let slots: Vec<Option<u32>> = {
            let [site] = self.eval_scope_names() else {
                return;
            };
            unit.outer_captures
                .iter()
                .map(|capture| {
                    let scope = site.scopes.get(capture.scope)?;
                    let at = scope
                        .names
                        .binary_search_by(|(name, _)| name.as_str().cmp(&capture.name))
                        .ok()?;
                    scope.names[at].1
                })
                .collect()
        };
        let caller = self.current_code;
        for (capture, slot) in unit.outer_captures.iter().zip(slots) {
            if let Some(slot) = slot {
                // SAFETY: the running frame's chunk, as in `running_code`; it
                // outlives this call, which runs no code.
                let code = unsafe { &*(caller as *const CompiledCode) };
                let visible = code.local_slots_of(Symbol::intern(&capture.name)).len() == 1;
                self.publish_outer_slot(code, slot, &capture.key, capture.rebinds, visible);
                if !visible {
                    // A block around the call puts the slots its own names
                    // shadow back from the env, which has the bare value.
                    self.note_inline_slot_write(self.locals.base() + slot as usize);
                }
            } else if !self.env().contains_key(&capture.key)
                && let Some(value) = self.env().get(&capture.name).cloned()
            {
                self.env_mut().insert(capture.key.clone(), value);
            }
        }
    }

    /// [`OpCode::ShareLaterDecl`]: publish the empty container of a variable
    /// the scope being entered declares further down.
    // Cost: O(1).
    pub(super) fn exec_share_later_decl_op(
        &mut self,
        code: &CompiledCode,
        key_idx: u32,
        type_idx: u32,
        name_idx: Option<u32>,
        rebinds: bool,
    ) {
        let key = crate::vm::vm_value_helpers::const_str(code, key_idx);
        let empty = match key.as_bytes().first() {
            Some(b'@') => Value::real_array(Vec::new()),
            Some(b'%') => Value::hash(crate::value::ValueMap::default()),
            _ => code.constants[type_idx as usize].clone(),
        };
        let typed = match empty.view() {
            ValueView::Package(name) if name != crate::symbol::wk::any() => Some(name),
            _ => None,
        };
        let shared = empty.into_container_ref();
        if let (Some(ty), ValueView::ContainerRef(cell)) = (typed, shared.view()) {
            let bare = key.rsplit(':').next().unwrap_or(key);
            crate::value::register_container_constraint_named(
                &cell,
                &ty.resolve(),
                &format!("${bare}"),
            );
        }
        let shared = if rebinds {
            crate::vm::vm_register_ops::wrap_in_binding_cell(shared)
        } else {
            shared
        };
        if let Some(idx) = name_idx {
            let name = crate::vm::vm_value_helpers::const_str(code, idx).to_string();
            self.env_mut().insert(name, shared.clone());
        }
        let key = key.to_string();
        self.env_mut().insert(key, shared);
    }

    /// The declaration of `slot` ran: make the container published at the
    /// scope's entry the variable's own. What was stored in it is the
    /// variable's value, unless the declaration is `initialized`.
    // Cost: O(1).
    pub(super) fn adopt_later_decl(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        key_idx: u32,
        initialized: bool,
    ) {
        let key = crate::vm::vm_value_helpers::const_str(code, key_idx);
        let Some(shared) = self
            .env()
            .get(key)
            .filter(|v| v.is_container_ref())
            .cloned()
        else {
            return;
        };
        let Some(cur) = self.locals.get(slot as usize).cloned() else {
            return;
        };
        let stored = shared.clone().into_deref();
        let untouched = match stored.view() {
            ValueView::Array(items, ..) => items.is_empty(),
            ValueView::Hash(map) => map.is_empty(),
            // The type object a typed variable starts with is no store either;
            // the slot's own value came later.
            ValueView::Package(_) => {
                stored.is_any_type_object()
                    || !matches!(cur.clone().into_deref().view(), ValueView::Package(_))
            }
            _ => false,
        };
        let value = if initialized || untouched {
            cur.clone().into_deref()
        } else {
            stored
        };
        let ValueView::ContainerRef(ahead) = shared.view() else {
            return;
        };
        if let ValueView::ContainerRef(cell) = cur.view() {
            // The slot already has a container that a closure may share: what
            // took the one published at the entry reaches it through that.
            Self::value_cell_of(&cell).store(value);
            ahead.store(cur.clone());
        } else {
            let held = Self::value_cell_of(&ahead);
            held.store(value);
            self.locals[slot as usize] = shared.clone();
            let name = code.locals[slot as usize].as_str();
            self.register_container_cell_constraint_for_name(&Value::container_ref(held), name);
            self.env_mut().insert(name.to_string(), shared.clone());
        }
    }

    /// [`OpCode::GetOuterCapture`]: read the published cell, or resolve the
    /// name the way `GetOuterVar` does when no cell was published.
    // Cost: O(1) amortized (one env lookup; the fallback is `get_outer_var`'s).
    pub(super) fn exec_get_outer_capture_op(
        &self,
        code: &CompiledCode,
        key_idx: u32,
        name_idx: u32,
        depth: u32,
    ) -> Value {
        let key = crate::vm::vm_value_helpers::const_str(code, key_idx);
        if let Some(val) = self.env().get(key) {
            return val.clone().into_deref();
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        self.get_outer_var(code, name, depth as usize, None)
    }
}
