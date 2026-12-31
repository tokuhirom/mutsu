//! The container an `is copy` parameter binds.
//!
//! `sub f(@b is copy)` is `my @b = arg`, and `sub f(%h is copy)` is
//! `my %h = arg`: the parameter owns a fresh container, so a mutation inside
//! the routine never reaches the caller. For `@` that container is always a
//! plain, mutable, untyped `Array`, whatever the argument was: an immutable
//! `List` (`f(<x y>)`), a typed `Array[Int]`, or a native `array[uint8]`
//! (Crypt::RC4 hands `my uint8 @buf` to `RC4(@buf is copy --> Array)`).
//! Every binder (sub, method fast path, named and default arguments) goes
//! through [`Value::into_param_copy`] so they cannot disagree.

use super::*;

impl Value {
    /// The container an `is copy` parameter spelled with `sigil` binds for
    /// this argument. A non-container argument is returned unchanged; a lazy
    /// `Seq` or `gather`, which needs the interpreter to reify, is left to the
    /// caller.
    // Cost: O(1) for an unshared argument; O(n), n = elements, when the argument
    // is shared, a `List`, typed or native (the elements are copied).
    pub fn into_param_copy(self, sigil: char) -> Value {
        if !(self.0.is_array_view() || self.0.is_hash_view()) {
            return self;
        }
        // `sub f($a is copy)` copies the Scalar `$a`, not the aggregate it
        // holds: `$a` is the caller's very `Array` / `Hash` (`$a.push(3)`
        // reaches `@x`, `$a === @x`), as in rakudo (#15429).
        // (A scalar parameter's name carries no sigil, so anything that is not
        // `@` or `%` is a scalar.)
        if !matches!(sigil, '@' | '%') {
            return self;
        }
        if sigil == '%' {
            // `%h is copy` is `my %h = arg`: a fresh, mutable `Hash` whose
            // values sit in their own Scalar containers, whatever the argument
            // was. A `Map`, a slurpy `*%h` or a Match's capture map stores its
            // values bare, so its copy is rebuilt through `Value::hash`, which
            // gives each value an element container (`sub f(*%v is copy) {
            // $_ = 0 for %v.values }` writes `%v`, Math::Symbolic, #19869).
            if let ValueView::Hash(gc) = self.view()
                && (gc.bare_values || gc.declared_type.as_deref() == Some("Map"))
            {
                let mut data = (**gc).clone();
                data.bare_values = false;
                data.value_type = None;
                data.key_by_text();
                // A slurpy keeps the caller's containers; the copy has its own.
                for value in data.map.values_mut() {
                    if value.is_container_ref() {
                        *value = value.deref_container();
                    }
                }
                if data.declared_type.as_deref() == Some("Map") {
                    data.declared_type = None;
                }
                return Value::hash(data).own_element_containers();
            }
            let mut copy = self.copy_for_list_assignment();
            copy.with_hash_mut(|data| {
                let data = Gc::make_mut(data);
                data.value_type = None;
                data.key_by_text();
            });
            return copy;
        }
        let mut copy = self.copy_for_list_assignment();
        if let ValueView::Array(gc, kind) = copy.view() {
            if matches!(kind, ArrayKind::List | ArrayKind::ItemList) {
                // Keep the element data and type metadata; only the kind
                // changes, so element assignment and `.push` work. A List may
                // hold the containers of the caller's elements (`@a.grep(...)`),
                // which the copy must not write.
                copy = Value::array_with_kind(Gc::new((**gc).clone()), ArrayKind::Array);
                return copy.settle_param_elements();
            } else if kind == ArrayKind::Array && (gc.has_native_backing() || gc.has_type_meta()) {
                copy = Value::real_array(gc.items().to_vec());
            }
        }
        copy
    }
    /// This Array, just built from the argument of an `@x is copy` parameter,
    /// with containers of its own and no `Nil` element, as `my @x = arg`
    /// leaves it. Any other value passes through.
    // Cost: O(e), e = elements.
    pub fn settle_param_elements(self) -> Value {
        let mut copy = self.own_element_containers();
        let holds_nil = matches!(copy.view(), ValueView::Array(items, ArrayKind::Array)
            if items.iter().any(Value::is_nil));
        if holds_nil {
            copy.with_array_mut(|items, kind| {
                Gc::make_mut(items)
                    .decay_nil_elems(*kind, |_| Value::package(crate::symbol::wk::any()));
            });
        }
        copy
    }
}
