//! What a receiver-mutating row writes through (ADR-11276 §8.1, decided in
//! slice 3F, §9.23).
//!
//! Container identity (ADR-0013 §3) already made an array, hash or quant-hash
//! mutator write the container's shared `Gc` node in place, so every holder
//! sees the change. The place is for the rest of what a mutator needs from its
//! receiver:
//!
//! - **a name**, because the declared element type, `is default`, the
//!   thread-shared store, a compunit's unit-lexical cell, an `our` package
//!   array and a `:=`-bound cell are all found by the variable's name
//!   (`Interpreter::env_root_descended_mut`);
//! - **a replacement**, for a method that changes the value rather than the
//!   container it is in (`Str.subst-mutate`);
//! - **a detached container**, for a receiver with no name at all (the backing
//!   array of an `is Array` instance, `f().push(1)`).
//!
//! When ADR-0097's binding descriptor lands, the accessors here change and the
//! handlers do not.

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::Value;

/// The receiver of a [`Handler::Mut`](super::Handler::Mut) row.
pub(crate) enum ReceiverPlace<'a> {
    /// The call named a binding: `@a.push`, `$r.splice` where `$r` holds an
    /// array, `%h.push`, `@!items.pop`. `value` is the receiver as the call
    /// read it. `code` is the VM chunk whose local slots mirror the binding, so
    /// a write reaches both halves of the dual store; it is `None` when the
    /// call did not come through the VM. An empty `name` is a receiver that
    /// has none (the VM passes `""` for `$obj.bag.add(...)`), which behaves as
    /// a detached one.
    Var {
        name: &'a str,
        value: &'a Value,
        code: Option<&'a CompiledCode>,
        /// The local slot of `code` the call site resolved `name` to
        /// ([`Self::in_slot`]). `None` finds the slot by name, which is the
        /// outer one of two same-named variables.
        local: Option<usize>,
        /// The caller's variable behind each positional argument (`Some("$x")`
        /// for `@a.BIND-POS(0, $x)`, `None` for a literal or an expression), as
        /// the call site wrote them. Only a row that binds an element to the
        /// caller's *variable* reads them ([`Self::arg_source`]); empty when the
        /// call carried none.
        arg_sources: &'a [Option<String>],
        /// The edit of the `:=`-bound cell the binding resolves to, once
        /// [`ReceiverPlace::slot`] started one on a multi-threaded program;
        /// published when the place is dropped (see `value::cell_edit`).
        held: Option<crate::value::cell_edit::CellEdit>,
    },
    /// A container with no binding: an `is Array` instance's storage, a
    /// by-value receiver (`f().push(1)`, `[1, 2].pop`).
    Detached(&'a mut Value),
    /// A subscript element reached as a location (`@a[2].push`, `%h<k>.ASSIGN-KEY`,
    /// ADR-13823): `cell` is the element's `ContainerRef` or the deferred
    /// `HashEntryRef` of a key that does not exist yet, `value` what it holds
    /// now. It has no name and no VM slot; a row that vivifies an undefined
    /// receiver stores the fresh container through the cell
    /// ([`Self::receiver_cell`]) and then grows it on a detached place over the
    /// same shared node.
    Cell { cell: &'a Value, value: &'a Value },
}

impl<'a> ReceiverPlace<'a> {
    /// A binding named `name` whose value the call read as `value`, for a call
    /// that did not come through the VM (the interpreter's by-name entries).
    // Cost: O(1).
    pub(crate) fn var(name: &'a str, value: &'a Value) -> Self {
        ReceiverPlace::Var {
            name,
            value,
            code: None,
            local: None,
            arg_sources: &[],
            held: None,
        }
    }

    /// A binding named `name` whose value the call read as `value`, for a call
    /// that came through the VM, whose chunk `code` maps `name` to a local slot.
    // Cost: O(1).
    pub(crate) fn var_in(name: &'a str, value: &'a Value, code: &'a CompiledCode) -> Self {
        ReceiverPlace::Var {
            name,
            value,
            code: Some(code),
            local: None,
            arg_sources: &[],
            held: None,
        }
    }

    /// The same binding, read as `value` now: the place a row hands on after
    /// it replaced what the binding holds (`Any.push` autovivifying it to an
    /// `Array`). `None` for a detached receiver, which has no binding to
    /// re-read.
    // Cost: O(1).
    pub(crate) fn rebound<'b>(&'b self, value: &'b Value) -> Option<ReceiverPlace<'b>> {
        match self {
            ReceiverPlace::Var {
                name,
                code,
                local,
                arg_sources,
                ..
            } => Some(ReceiverPlace::Var {
                name,
                value,
                code: *code,
                local: *local,
                arg_sources,
                held: None,
            }),
            ReceiverPlace::Detached(_) | ReceiverPlace::Cell { .. } => None,
        }
    }

    /// The same place, whose binding lives in local slot `slot` of the chunk
    /// (`{ my $e; $e.push(4) }` inside the scope of another `$e`).
    // Cost: O(1).
    pub(crate) fn in_slot(mut self, slot: Option<u32>) -> Self {
        if let ReceiverPlace::Var { local, .. } = &mut self {
            *local = slot.map(|slot| slot as usize);
        }
        self
    }

    /// Shows `value`, just stored under the binding's name, in the local slot
    /// the call site resolved the name to.
    // Cost: O(1).
    pub(crate) fn show_in_slot(&self, interp: &mut Interpreter, value: &Value) {
        if let ReceiverPlace::Var {
            name,
            code: Some(code),
            local: Some(slot),
            ..
        } = self
        {
            interp.update_local_at_slot(code, *slot, name, value);
        }
    }

    /// The local slot of `code` that mirrors the binding `name`.
    // Cost: O(1) amortized (one probe of the chunk's name index without a
    // `local`).
    fn mirror_slot(code: &CompiledCode, local: Option<usize>, name: &str) -> Option<usize> {
        local.filter(|slot| *slot < code.locals.len()).or_else(|| {
            code.local_slots_named(name)
                .first()
                .map(|&slot| slot as usize)
        })
    }

    /// The same place, carrying the call's argument sources (see
    /// [`ReceiverPlace::Var`]). A detached place has no caller variables, so
    /// it is returned unchanged.
    // Cost: O(1).
    pub(crate) fn with_arg_sources(mut self, sources: &'a [Option<String>]) -> Self {
        if let ReceiverPlace::Var { arg_sources, .. } = &mut self {
            *arg_sources = sources;
        }
        self
    }

    /// Whether the call came through the VM (its chunk maps names to local
    /// slots), the only entry that carries argument sources.
    // Cost: O(1).
    pub(crate) fn came_through_vm(&self) -> bool {
        matches!(self, ReceiverPlace::Var { code: Some(_), .. })
    }

    /// The caller's variable that positional argument `index` was written as,
    /// if the call site named one.
    // Cost: O(1).
    pub(crate) fn arg_source(&self, index: usize) -> Option<&str> {
        match self {
            ReceiverPlace::Var { arg_sources, .. } => {
                arg_sources.get(index).and_then(|s| s.as_deref())
            }
            ReceiverPlace::Detached(_) | ReceiverPlace::Cell { .. } => None,
        }
    }

    /// Install `cell` as the container of the caller's variable `name`, in both
    /// halves of the dual store: a bind to an element promotes the source
    /// variable into the shared cell, so a later `$x = ...` writes through to
    /// the element and vice versa.
    // Cost: O(1) for the env entry, O(l) to find the local slot by name, l =
    // local slots of the chunk.
    pub(crate) fn install_source_cell(&self, interp: &mut Interpreter, name: &str, cell: Value) {
        let code = match self {
            ReceiverPlace::Var {
                code: Some(code), ..
            } => Some(*code),
            _ => None,
        };
        // The name leads to a variable that this one hides: only the slot is
        // this variable's (#25828).
        let own = code
            .filter(|code| code.local_slots_named(name).len() > 1)
            .and_then(|code| interp.slot_showing(code, name, &cell));
        let elsewhere = interp.env().get(name).is_some_and(Value::is_container_ref);
        if let Some(slot) = own {
            interp.locals[slot] = cell.clone();
            if !elsewhere {
                interp.set_env_with_main_alias(name, cell);
            }
            return;
        }
        interp.set_env_with_main_alias(name, cell.clone());
        if let Some(code) = code {
            interp.update_local_if_exists(code, name, &cell);
        }
    }

    /// An element location, read as `value` now.
    // Cost: O(1).
    pub(crate) fn cell(cell: &'a Value, value: &'a Value) -> Self {
        ReceiverPlace::Cell { cell, value }
    }

    /// The element location behind a [`ReceiverPlace::Cell`] receiver.
    // Cost: O(1).
    pub(crate) fn receiver_cell(&self) -> Option<&Value> {
        match self {
            ReceiverPlace::Cell { cell, .. } => Some(cell),
            _ => None,
        }
    }

    /// A container with no binding.
    // Cost: O(1).
    pub(crate) fn detached(value: &'a mut Value) -> Self {
        ReceiverPlace::Detached(value)
    }

    /// The binding's name, if the receiver has one.
    // Cost: O(1).
    pub(crate) fn name(&self) -> Option<&str> {
        match self {
            ReceiverPlace::Var { name, .. } if !name.is_empty() => Some(name),
            _ => None,
        }
    }

    /// The VM chunk whose local slots mirror the binding, when the call came
    /// through the VM.
    // Cost: O(1).
    pub(crate) fn code(&self) -> Option<&'a CompiledCode> {
        match self {
            ReceiverPlace::Var { code, .. } => *code,
            ReceiverPlace::Detached(_) | ReceiverPlace::Cell { .. } => None,
        }
    }

    /// The receiver as the call read it. It is a snapshot: [`Self::assign`]
    /// does not update it.
    // Cost: O(1).
    pub(crate) fn value(&self) -> &Value {
        match self {
            ReceiverPlace::Var { value, .. } | ReceiverPlace::Cell { value, .. } => value,
            ReceiverPlace::Detached(value) => value,
        }
    }

    /// The live container to write through: what the binding's name resolves to
    /// now (the interpreter's env helper finds a compunit's unit-lexical cell
    /// or an `our` package container and descends a `:=`-bound cell), or the
    /// detached value itself. `None` when a binding's name no longer resolves,
    /// which a handler answers by declining or by rebuilding from
    /// [`Self::value`].
    // Cost: O(1) for a detached value; for a binding, one env lookup plus the
    // cell descent.
    pub(crate) fn slot<'s>(&'s mut self, interp: &'s mut Interpreter) -> Option<&'s mut Value> {
        match self {
            // `self` lives in the frame's record, not in the env (ADR-14843).
            ReceiverPlace::Var { name, .. } if *name == "self" => interp.frame_invocant_mut(),
            ReceiverPlace::Var { name, held, .. } if !name.is_empty() => {
                // A second call in the same row continues the same edit, so it
                // sees what the first wrote.
                if held.is_none() {
                    match interp.env_root_descended_mut(name)?.into_edit() {
                        Err(slot) => return Some(slot),
                        Ok(edit) => *held = Some(edit),
                    }
                }
                held.as_deref_mut()
            }
            ReceiverPlace::Var { .. } | ReceiverPlace::Cell { .. } => None,
            ReceiverPlace::Detached(value) => Some(&mut **value),
        }
    }

    /// For a binding reached through a `:=`-bound cell: the address of the
    /// outermost cell, the identity two threads sharing the container have in
    /// common (ADR-0068 §2), and the container the cell holds *now*, which is
    /// what the row will mutate (it can differ from [`Self::value`], read
    /// before another thread re-seated the cell). `None` for a binding that is
    /// not celled and for a detached receiver.
    // Cost: one env lookup plus the cell descent, as [`Self::slot`].
    pub(crate) fn binding_cell(&self, interp: &mut Interpreter) -> Option<(usize, Value)> {
        let ReceiverPlace::Var { name, .. } = self else {
            return None;
        };
        if name.is_empty() {
            return None;
        }
        let mut addr = None;
        let place = interp.env_root_descended_mut_tracked(name, &mut addr)?;
        let addr = addr?;
        // A held edit is already a reference taken under the cell's mutex.
        let slot = match place.into_edit() {
            Ok(edit) => return Some((addr, (*edit).clone())),
            Err(slot) => std::ptr::from_mut(slot),
        };
        // The slot lives inside the cell and is written through this same kind
        // of pointer by a thread holding the cell's stripe, so clone it under
        // that stripe: unguarded, the clone can take a refcount on the node
        // such a writer is dropping (#13016). Released before the caller takes
        // the cell-and-node pair, so this thread waits on one stripe at a time.
        let held = {
            let _structure = crate::value::container_lock::ContainerStructGuard::acquire(addr);
            // SAFETY: `slot` points into the cell's value, which the `Gc` the
            // env entry holds keeps alive for this call; the stripe excludes
            // every other thread's write through the cell (ADR-0068 §7.4).
            unsafe { (*slot).clone() }
        };
        Some((addr, held))
    }

    /// Replace the value the receiver holds (a method that changes the value,
    /// not the container: `Str.subst-mutate`). A binding is written in both
    /// halves of the dual store when the call came through the VM; a detached
    /// container is overwritten.
    // Cost: O(1) for the env entry, O(l) to find the local slot by name, l =
    // local slots of the chunk.
    pub(crate) fn assign(&mut self, interp: &mut Interpreter, new: Value) {
        match self {
            // A receiver with no name has nowhere to be written.
            ReceiverPlace::Var { name: "", .. } => {}
            ReceiverPlace::Var {
                name, code, local, ..
            } => {
                let mirror = code.and_then(|code| Self::mirror_slot(code, *local, name));
                if *name == "self" {
                    if let Some(slot) = interp.frame_invocant_mut() {
                        *slot = new.clone();
                    }
                } else if !name.starts_with(['@', '%', '&'])
                    && Interpreter::attr_twigil_base(name).is_some()
                {
                    // A scalar attribute (`$!s.subst-mutate(...)`): the value
                    // lives in `self`'s cell, which every later read of the
                    // attribute goes to (#20951).
                    interp.write_self_attr_cell(name, new.clone());
                } else {
                    // A named rw loop parameter can hold the source element's
                    // shared cell in its local slot. Replace the cell's value,
                    // leaving both the loop parameter and the element aliased.
                    if let Some(held) = mirror.and_then(|slot| interp.locals.get(slot))
                        && let crate::value::ValueView::ContainerRef(cell) = held.view()
                    {
                        Value::store_through_cell(&cell, &new);
                        return;
                    }
                    interp.env_mut().insert((*name).to_string(), new.clone());
                }
                if let Some(held) = mirror.and_then(|slot| interp.locals.get_mut(slot)) {
                    *held = new;
                }
            }
            ReceiverPlace::Detached(slot) => **slot = new,
            // A location is written through `receiver_cell` by a row that can
            // report a failed store; there is no infallible replacement.
            ReceiverPlace::Cell { .. } => {}
        }
    }

    /// Re-seat the receiver, already mutated through its shared node, in both
    /// halves of the dual store (the env entry and the VM's local slot), so a
    /// later locals-to-env sync cannot resurrect a stale snapshot of it. Only a
    /// call that came through the VM (a place built with [`Self::var_in`]) has
    /// a dual store to re-seat; any other receiver has nothing to do.
    // Cost: O(1) for the env entry, O(l) to find the local slot by name, l =
    // local slots of the chunk.
    pub(crate) fn reseat(&self, interp: &mut Interpreter) {
        let ReceiverPlace::Var {
            name,
            value,
            code: Some(code),
            local,
            ..
        } = self
        else {
            return;
        };
        if name.is_empty() {
            return;
        }
        if *name == "self" {
            if let Some(slot) = interp.frame_invocant_mut() {
                *slot = (*value).clone();
            }
        } else {
            interp
                .env_mut()
                .insert((*name).to_string(), (*value).clone());
        }
        if let Some(slot) = Self::mirror_slot(code, *local, name) {
            interp.update_local_at_slot(code, slot, name, value);
        }
    }
}
