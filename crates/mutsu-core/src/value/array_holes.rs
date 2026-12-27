//! `ArrayData`'s hole model (#10360): which slots are holes (`hole_at`), what
//! a new hole stores (`gap_fill`), and how element writes and list-assignment
//! copies keep the `initialized` record exact.

use super::{ArrayData, Value};

impl ArrayData {
    /// Whether index `i` is a hole (a deleted slot or an autovivification
    /// gap), as opposed to an explicitly-assigned element. The canonical
    /// predicate mirrored by `:exists`/`:k`/`:p`: a type-object slot (`Any`,
    /// or the element type of a typed array) is a gap unless the embedded
    /// `initialized` set records an explicit assignment (`None` means
    /// bulk-constructed — no gaps). ADR-0049 retired `Nil` as a second, less
    /// precise hole sentinel: a real `Array` element is a `Scalar` container
    /// and can never actually hold `Nil` (every element store decays a
    /// stored `Nil` to the container's own default), so `initialized` is now
    /// the SOLE hole discriminator. A completeness probe (a temporary
    /// `debug_assert!` in the now-deleted `Some(ValueView::Nil) => ...` arm)
    /// ran clean under the full local `t/` suite and a broad roast sweep
    /// before this arm was removed -- see ADR-0049 §5 open question 1 and
    /// §8's slice 5 entry.
    ///
    /// An array with an `is default(...)` value stores that value in its holes
    /// ([`Self::gap_fill`], #10360), so a slot holding the very default object
    /// is a gap candidate as well; `initialized` then decides, exactly as for
    /// the type-object marker.
    pub fn hole_at(&self, i: usize) -> bool {
        let Some(slot) = self.items[self.head..].get(i) else {
            return true;
        };
        // A slot `for @a` / `.values` aliased into an element cell is still a
        // hole until something is written through the cell (#10360): look at
        // what the cell holds.
        let deref;
        let slot = if slot.is_container_ref() {
            deref = slot.deref_container();
            &deref
        } else {
            slot
        };
        let is_gap_marker = match slot.view() {
            // `Mu` is the marker a Match's `.list` view leaves in an
            // unbound positional capture slot (`match_list_view`).
            crate::value::ValueView::Package(name) => {
                name == crate::sym!("Any")
                    || name == crate::sym!("Mu")
                    || self
                        .value_type
                        .as_deref()
                        .is_some_and(|t| name.as_str() == t)
            }
            _ => self
                .stored_default()
                .is_some_and(|d| crate::value::identity::values_same_object(slot, d)),
        };
        is_gap_marker && self.initialized.as_ref().is_some_and(|s| !s.contains(&i))
    }

    /// The `is default(...)` value a hole of this array stores, if any. A
    /// `Nil` default is not stored (a `Scalar` element never holds `Nil`), so
    /// such an array keeps the type-object marker.
    // Cost: O(1).
    pub fn stored_default(&self) -> Option<&Value> {
        self.default.as_deref().filter(|d| !d.is_nil())
    }

    /// The value a newly made hole of this array holds -- a slot `:delete`
    /// emptied, or a gap an out-of-range store grew: the `is default(...)`
    /// value when the array has one (#10360), so every whole-array view and
    /// iteration that reads the slots directly sees the default, as `@a[$i]`
    /// does; otherwise `marker`, the type-object hole marker the caller uses.
    /// Hole-ness itself is recorded by `initialized` ([`Self::hole_at`]).
    // Cost: O(1).
    pub fn gap_fill(&self, marker: Value) -> Value {
        match (self.stored_default(), self.value_type.as_deref()) {
            (Some(d), _) => d.clone(),
            // A store that did not see the element type (`my Array[Int] $a;
            // $a[2] = 5` declares none for `$a`) leaves it to the array.
            (None, Some(ty))
                if marker.is_any_type_object()
                    && !crate::native_types::is_native_array_element_type(ty) =>
            {
                self.array_hole_value()
            }
            _ => marker,
        }
    }

    /// What a hole of an `Array` reads as when its slot holds no value of
    /// its own: the `is default(...)` value, else the element type object
    /// (`Any` for an untyped array). Rakudo's `Array` reads an nqp null in
    /// its storage this way (`nqp::ifnull(..., $!descriptor.default)`).
    // Cost: O(1), plus O(n) to intern the element type's name, n = its length.
    pub fn array_hole_value(&self) -> Value {
        if let Some(d) = self.stored_default() {
            return d.clone();
        }
        match self.value_type.as_deref() {
            // A coercion type's undefined value is its target's type object.
            Some(t) => {
                let nominal = crate::type_smiley::split_coercion(t).map_or(t, |(target, _)| target);
                Value::package(crate::symbol::Symbol::intern(nominal))
            }
            None => Value::package(crate::symbol::wk::any()),
        }
    }

    /// What slot `i`, holding `v`, of a `kind` container reads as when it is
    /// an nqp null (a hole holding the `Mu` marker an `nqp::setelems` /
    /// `bindpos` past the end grows) of a real `Array`: the array's hole value
    /// ([`Self::array_hole_value`], #20085). `None` for any other slot, which
    /// reads as itself. A `List` keeps the `Mu` its iteration yields.
    // Cost: O(1) expected (one `initialized` probe).
    pub fn array_null_read(&self, kind: super::ArrayKind, i: usize, v: &Value) -> Option<Value> {
        // Tag probe first: viewing a lazy Match element would build the
        // attribute map it defers.
        if !v.is_package_value() {
            return None;
        }
        let crate::value::ValueView::Package(name) = v.view() else {
            return None;
        };
        (kind.is_real_array() && name == crate::sym!("Mu") && self.hole_at(i))
            .then(|| self.array_hole_value())
    }

    /// The live elements as an iteration or a whole-array view of a `kind`
    /// container reads them: a hole -- a `:delete`d slot or a gap an
    /// out-of-range store grew -- reads as the container's `is default(...)`
    /// value, exactly as `@a[$i]` does (`resolve_array_entry` in the VM's
    /// element read).
    ///
    /// A hole made by `:delete` or by an out-of-range store already holds the
    /// default ([`Self::gap_fill`], #10360), so this only still substitutes
    /// for a hole some other writer left holding a type-object marker. The
    /// null slots an `nqp::setelems` / `nqp::bindpos` past the end grows hold
    /// the `Mu` marker: an `Array` reads them as its hole value
    /// ([`Self::array_hole_value`], #20085), a `List` as `Mu`, as on rakudo.
    // Cost: O(1) for an array without an `initialized` set (borrowed); O(e),
    // e = elements, to look for holes (and to copy when there are any).
    pub fn items_with_default(&self, kind: super::ArrayKind) -> std::borrow::Cow<'_, [Value]> {
        let items = self.items();
        // A bulk-constructed array (`initialized == None`) has no gaps.
        if self.initialized.is_none() {
            return std::borrow::Cow::Borrowed(items);
        }
        let default = self.stored_default();
        let array = kind.is_real_array();
        // The value hole `i` reads as, when it is not the slot itself.
        let substitute = |i: usize, v: &Value| -> Option<Value> {
            let crate::value::ValueView::Package(name) = v.view() else {
                return None;
            };
            if default.is_none() && !(array && name == crate::sym!("Mu")) {
                return None;
            }
            if !self.hole_at(i) {
                return None;
            }
            Some(if array {
                self.array_hole_value()
            } else {
                default.cloned().unwrap_or_else(|| v.clone())
            })
        };
        if !items
            .iter()
            .enumerate()
            .any(|(i, v)| substitute(i, v).is_some())
        {
            return std::borrow::Cow::Borrowed(items);
        }
        std::borrow::Cow::Owned(
            items
                .iter()
                .enumerate()
                .map(|(i, v)| substitute(i, v).unwrap_or_else(|| v.clone()))
                .collect(),
        )
    }

    /// Turn a copy of an array's state into the contents a list assignment
    /// (`@b = @a`, `my @b = @a`) stores (#10360): iterating the source yields
    /// each hole as its `is default(...)` value (or the type-object marker),
    /// and the target holds a real container for every one of them, so none
    /// is a hole any more. The source's `is default` is not the target's: it
    /// is dropped here, and a target with its own default sets it again.
    ///
    /// `kind` is the source's: an `Array` source yields its nqp-grown nulls as
    /// its hole value, a `List` as `Mu` ([`Self::items_with_default`]).
    // Cost: O(1) for an array without tracked holes; O(e), e = elements,
    // otherwise.
    pub fn settle_for_list_assignment(&mut self, kind: super::ArrayKind) {
        if self.initialized.is_some() {
            let resolved = self.items_with_default(kind).into_owned();
            *self.items_mut() = resolved;
            self.initialized = None;
        }
        self.default = None;
    }

    /// Record an explicit assignment to index `i` while preserving the
    /// all-present meaning of `initialized == None` for bulk-constructed
    /// arrays. Once a bulk array receives an element-wise write, materialize
    /// its existing range before recording the write; starting with an empty
    /// set would incorrectly turn untouched explicit `Any` elements into
    /// holes.
    ///
    /// A write that leaves no gap -- into an existing slot, or one past the
    /// end -- keeps an all-present array all-present, so it records nothing;
    /// materializing the set there made every element-wise store into a
    /// bulk-built array pay O(e) once and a hash insert from then on (#17429).
    // Cost: O(1) expected; O(e) once, e = elements, when a write past the end
    // of an all-present array first opens a gap.
    pub fn mark_initialized(&mut self, i: usize) {
        let len = self.len();
        self.mark_initialized_in(i, len);
    }

    /// [`Self::mark_initialized`] for a caller that already has the length.
    // Cost: O(1) expected; O(e) when the array first records holes.
    #[inline]
    fn mark_initialized_in(&mut self, i: usize, len: usize) {
        match &mut self.initialized {
            Some(set) => {
                set.insert(i);
            }
            None if i <= len => {}
            None => {
                let mut set: rustc_hash::FxHashSet<usize> = (0..len).collect();
                set.insert(i);
                self.initialized = Some(set);
            }
        }
    }
}

impl ArrayData {
    /// Grow to `new_len` with holes holding `marker`: the null slots an
    /// `nqp::setelems` or an `nqp::bindpos` past the end leaves in a VM
    /// array's object storage (#17662). `nqp::atpos` answers null for them,
    /// a `List` view's `[i]` reads `Nil` and its iteration reads the `Mu`
    /// marker, as on rakudo. A shorter `new_len` truncates.
    // Cost: O(|new_len - e|), e = elements; O(e) once when the array first
    // records holes.
    pub fn grow_with_holes(&mut self, new_len: usize, marker: Value) {
        let len = self.len();
        if new_len > len {
            self.initialized.get_or_insert_with(|| (0..len).collect());
        }
        self.resize(new_len, marker);
    }

    /// `@a[$i] = $v`'s store into the array node, the one body the `[]=`
    /// opcode's fast lane and the `ASSIGN-POS` method share (ADR-0118):
    /// write `value` at `i`, growing the array with `Any` hole markers when
    /// `i` is past the end, and record `i` as explicitly assigned so the
    /// grown gaps -- and only they -- read as holes (`:exists` is False).
    /// `ASSIGN-POS` used to rebuild the array instead, losing that record,
    /// so every gap it grew claimed to exist.
    // Cost: O(1) amortized; O(i - e) when growing, i = index, e = elements.
    pub fn store_element(&mut self, i: usize, value: Value) {
        drop(self.replace_element(i, value));
    }

    /// [`Self::store_element`], handing back the value the store displaced
    /// (or the filler of a slot it grew), so that a caller under a container
    /// guard drops it after the guard.
    // Cost: as `store_element`.
    pub fn replace_element(&mut self, i: usize, value: Value) -> Value {
        let len = self.len();
        // Record the write BEFORE growing, or the new gaps would be
        // materialized as present.
        self.mark_initialized_in(i, len);
        if i >= len {
            let fill = self.gap_fill(Value::package(crate::symbol::wk::any()));
            self.resize(i + 1, fill);
        }
        std::mem::replace(&mut self.live_mut()[i], value)
    }
}
