//! A `$` name `:=`-bound to a container that is not a Scalar (`my $x := @a`,
//! `:= 1..3`, `:= set(1)`): the binding records that on its own holder word
//! (`ContainerRefFlavor::BoundDecont`, ADR-0097 §18), which `ItemizeVar`,
//! `.VAR` and the scalar-share promotion read instead of a name-keyed marker.

use super::*;

impl Interpreter {
    /// Whether `val`, `:=`-bound to a `$` name, leaves the name bound to a
    /// container that is not a Scalar (`$x := @a` / `:= %h` / `:= (1,2,3)` /
    /// `:= 1..3` / `:= set(1)`): `@a = $bound` then flattens (`ItemizeVar`)
    /// and `$bound.VAR.^name` reflects the container type rather than
    /// `Scalar`. The binding records it on its own holder word
    /// ([`crate::vm::vm_bound_decont::bound_decont_holder`], ADR-0097 §18).
    // Cost: O(1), plus one method-table probe for an instance.
    pub(super) fn binds_without_scalar(&mut self, val: &Value) -> bool {
        match val.view() {
            ValueView::Array(_, k) => !k.is_itemized(),
            ValueView::Seq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..) => true,
            // An itemized hash (`:= $hi`, `:= $(%h)`) is held in a Scalar.
            ValueView::Hash(_) => !val.hash_is_itemized(),
            ValueView::Instance { .. } => self.instance_decomposes_on_array_assign(val),
            // A `:=` bind to a whole-container `@`/`%` variable holds a
            // shared cell whose inner value is the container. A `Scalar`
            // holder is not that: an itemized word (a `$`-scalar or an
            // `=`-shared element, ADR-0079) or a cell holding an itemized
            // aggregate (an element ADR-0040 itemized at the store) is a
            // container of its own, so `.VAR` stays `Scalar` (#11111). A
            // binding cell (`readonly_value_binding`) only ever holds a value
            // that is not list-like, so it never qualifies.
            ValueView::ContainerRef(cell) => {
                let inner = cell.load();
                !val.container_ref_is_itemized()
                    && match inner.view() {
                        ValueView::Array(_, k) => !k.is_itemized(),
                        ValueView::Hash(_) => !inner.hash_is_itemized(),
                        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => true,
                        _ => false,
                    }
            }
            _ => false,
        }
    }

    /// After a `:=` store into local slot `idx` that bound a `$` name to a
    /// non-Scalar container ([`Self::binds_without_scalar`] of the bound
    /// value), seat the slot's [`crate::vm::vm_bound_decont::bound_decont_holder`] and mirror it
    /// wherever the store mirrored the slot. The store may already have
    /// seated the value in a binding cell; the holder keeps that cell.
    // Cost: O(1), plus the slot's env mirror.
    pub(super) fn seat_bound_decont_slot(&mut self, code: &CompiledCode, idx: usize) {
        let slot = self.locals[idx].clone();
        if Self::binding_reads_bound_decont(&slot) {
            return;
        }
        let holder = bound_decont_holder(slot.clone());
        self.locals[idx] = holder.clone();
        // The store may have mirrored the bound value into the env under the
        // name even where the slot's own flush does not (a frame read by
        // name); that mirror is this binding, so it takes the holder too. An
        // entry holding anything else is another binding of the name.
        if let Some(name) = code.locals.get(idx)
            && self.env().get(name).is_some_and(|e| e.same_binding(&slot))
        {
            self.env_mut().insert(name.clone(), holder);
        }
        self.flush_local_to_env(code, idx);
    }

    /// Whether `ItemizeVar` reads the `$` variable named by constant
    /// `name_idx` as bound to a container that is not a Scalar, so its value
    /// flattens on `@`-assignment instead of staying one item.
    ///
    /// The binding's own word answers (ADR-0097 §19): a
    /// [`crate::vm::vm_bound_decont::bound_decont_holder`] seated by the bind, or an unitemized
    /// aggregate's own itemization tag (`=` itemizes an Array/Hash, `:=` does
    /// not). A variable with a slot in this frame is read there -- an env
    /// entry under the same name may be an enclosing scope's binding the slot
    /// shadows -- and a free variable reads the binding its env entry holds.
    // Cost: O(1): one slot read, or one env probe by name, plus the binding
    // cells in front of the holder.
    pub(super) fn itemize_var_reads_bound_decont(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> bool {
        if let Some(slot) = slot.map(|s| s as usize)
            && let Some(holder) = self.locals.get(slot)
        {
            return Self::binding_reads_bound_decont(holder)
                || (code.constants[name_idx as usize].as_str() == Some("_")
                    && self.topic_has_no_container());
        }
        let name = code.constants[name_idx as usize].as_str().unwrap_or("");
        self.env()
            .get(name)
            .is_some_and(Self::binding_reads_bound_decont)
            || (name == "_" && self.topic_has_no_container())
    }

    /// Whether `$_` is a value with no container of its own: the item of a
    /// literal list or a call's answer (`for 1..3, 9`, `given 1..3`), which a
    /// block refuses to assign to for the same reason.
    // Cost: O(1).
    fn topic_has_no_container(&self) -> bool {
        self.scalar_name_has_no_container("_")
    }

    /// Whether the binding `holder` (a slot word or an env entry) is a
    /// [`crate::vm::vm_bound_decont::bound_decont_holder`], looking through the binding cells a
    /// captured lexical that is rebound later sits behind
    /// ([`Self::binding_cell_of`]): a rebind re-seats the binding cell's
    /// content, so that content is the binding.
    // Cost: O(c), c = binding cells chained in front of the holder (at most
    // `MAX_BINDING_CHAIN`).
    pub(crate) fn binding_reads_bound_decont(holder: &Value) -> bool {
        const MAX_BINDING_CHAIN: usize = 64;
        // An `IterationBuffer` is not iterable: it stays one item.
        if holder.is_iteration_buffer_view() {
            return false;
        }
        if holder.is_container_ref() && holder.deref_container().is_iteration_buffer_view() {
            return false;
        }
        let mut word = holder.clone();
        for _ in 0..MAX_BINDING_CHAIN {
            if word.is_bound_decont_holder() {
                return true;
            }
            match Self::binding_cell_of(&word) {
                Some(cell) => word = cell.load(),
                None => return unitemized_aggregate_holder(&word),
            }
        }
        false
    }
}

/// The holder a `$` name `:=`-bound to a non-Scalar container keeps
/// (ADR-0097 §18): the same cell under the
/// [`Value::container_ref_bound_decont`] flavour when the bind already
/// shares one (`:= @a`), else a fresh cell around the value. A bare unitemized Array/Hash stays as it is. The fact
/// lives on the binding's own word, so it travels with every snapshot,
/// capture and env mirror of the slot, and a rebind or redeclaration
/// replaces it with the word it stores.
// Cost: O(1).
pub(crate) fn bound_decont_holder(v: Value) -> Value {
    if v.is_bound_decont_holder() || is_bare_unitemized_aggregate(&v) {
        return v;
    }
    match v.view() {
        ValueView::ContainerRef(cell) => Value::container_ref_bound_decont(cell.clone()),
        _ => Value::container_ref_bound_decont(crate::gc::Gc::new(
            crate::value::ContainerCell::new(v),
        )),
    }
}

/// A bare unitemized Array/Hash already says it has no Scalar around it
/// by its own itemization tag (`=` stores it itemized), so it stays bare:
/// a fresh cell around it would be a container that frames and stores
/// sharing the binding by name write through.
// Cost: O(1).
fn is_bare_unitemized_aggregate(v: &Value) -> bool {
    match v.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::Hash(_) => !v.hash_is_itemized(),
        _ => false,
    }
}

/// Whether a `:=` to the variable `name` can leave it without a Scalar:
/// a `$` variable the source declared (scalar local names carry no
/// sigil), not an `@`/`%`/`&` one and not an attribute, whose storage is
/// the object's own cell.
// Cost: O(1).
pub(super) fn name_takes_bound_decont_holder(name: &str) -> bool {
    !name.starts_with(['@', '%', '&', '!', '.'])
}

/// Whether a slot-authoritative local holds an aggregate without a Scalar
/// around it: an unitemized Array/Hash, or an alias cell over one, or the
/// Seq a topic is (`given @b.map(...) { my @a = $_ }`; a `$` store makes it an
/// item).
// Cost: O(1).
fn unitemized_aggregate_holder(holder: &Value) -> bool {
    match holder.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::Hash(_) => !holder.hash_is_itemized(),
        ValueView::Seq(_) => !holder.is_item_seq(),
        ValueView::LazyList(list) => !list.is_itemized(),
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            match inner.view() {
                ValueView::Array(_, kind) => {
                    !holder.container_ref_is_itemized() && !kind.is_itemized()
                }
                ValueView::Hash(_) => {
                    !holder.container_ref_is_itemized() && !inner.hash_is_itemized()
                }
                // The cell a block captured the topic in.
                ValueView::Seq(_) => !holder.container_ref_is_itemized() && !inner.is_item_seq(),
                ValueView::LazyList(list) => {
                    !holder.container_ref_is_itemized() && !list.is_itemized()
                }
                _ => false,
            }
        }
        _ => false,
    }
}
