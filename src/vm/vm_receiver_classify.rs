//! Receiver classification (ADR-21132 D5, G5): which value a method call is
//! made on, decided before the method table is asked.
//!
//! A call's receiver may be a container rather than the value it holds: a
//! `ContainerRef` element cell, a `.VAR` view (`ContainerView`), an itemized
//! `Scalar`, a deferred hash-entry token, a `Proxy`. Most methods see through
//! it to the value; a few see the container itself. Those few are properties
//! of the method, named once here, so the VM's call-method ops ask a named
//! question instead of testing method names inline (ADR-21132 D6 condition 2).
//! None of this is a method lookup: the row that answers is found afterwards,
//! on the classified receiver.

use super::*;

/// `.VAR`: the one method that answers the container itself, never the value
/// it holds, and never a built-in row (Rakudo compiles it specially).
// Cost: O(1).
#[inline]
pub(crate) fn reflects_container(method: &str) -> bool {
    method == "VAR"
}

/// The methods a `Proxy` receiver answers as the container, without
/// `FETCH`ing the value it stands for (its identity and its metaobject).
// Cost: O(1).
#[inline]
pub(crate) fn answers_without_fetch(method: &str) -> bool {
    matches!(
        method,
        "VAR" | "WHICH" | "WHERE" | "HOW" | "WHY" | "REPR" | "DEFINITE"
    )
}

/// The renderers, which show a receiver's `$` itemization (`$(1, 2).raku`), so
/// an itemized receiver reaches them with its `Scalar` wrapper intact.
// Cost: O(1).
#[inline]
pub(crate) fn renders_itemization(method: &str) -> bool {
    matches!(method, "raku" | "gist")
}

/// The `Range` methods that read an itemized `Range` as the `Range` itself.
// Cost: O(1).
#[inline]
fn reads_range_through_itemization(method: &str) -> bool {
    matches!(method, "ACCEPTS" | "combinations" | "int-bounds")
}

/// Whether a call on a `.VAR` view describes the `Scalar` container itself:
/// `.WHAT` / `.^name` with no argument answer the view as is.
// Cost: O(1).
#[inline]
fn describes_reflected_container(method: &str, args: &[Value]) -> bool {
    args.is_empty() && matches!(method, "WHAT" | "^name")
}

/// Whether a call on a `.VAR` view asks about the container's type: a
/// metamethod (`.^mro`) or `.isa`, which describe `Scalar`.
// Cost: O(1).
#[inline]
fn asks_reflected_container_type(method: &str) -> bool {
    method.starts_with('^') || method == "isa"
}

impl Interpreter {
    /// The receiver a `CallMethod` call is made on, from the raw `target`:
    /// a `.VAR` view describes `Scalar` or reads through to its cell, an
    /// element cell or deferred hash-entry token reads as its value, and an
    /// itemized receiver drops its `Scalar` except for the methods that see
    /// it. `.VAR` itself and a lazy `Match` (whose `view()` would materialise
    /// it, #12917) are left as they are.
    // Cost: O(1), plus the hash-entry write of a push onto a missing entry.
    pub(super) fn classify_call_receiver(
        &mut self,
        method: &str,
        target: Value,
        args: &[Value],
    ) -> Value {
        if reflects_container(method) || target.is_lazy_match_value() {
            return target;
        }
        match target.view() {
            // A `.VAR` view answers container metadata as Scalar. Other
            // methods retain ordinary value semantics by reading through the
            // same cell, exactly as a bare ContainerRef does.
            ValueView::ContainerView(_) if describes_reflected_container(method, args) => target,
            // The metamethods of a `.VAR` view describe the `Scalar`
            // container (`$obj.attr.VAR.^mro`, `.VAR.^isa(Scalar)`), as
            // `.WHAT` does above, not the value it holds.
            ValueView::ContainerView(_) if asks_reflected_container_type(method) => {
                Value::package(crate::sym!("Scalar"))
            }
            ValueView::ContainerView(_) => target.deref_container(),
            ValueView::ContainerRef(_) => target.deref_container(),
            // A deferred hash-entry token straight off an lvalue return
            // (`sub g() is rw { %h<absent> }; g().defined`) reads as the
            // entry's current value — `Any` while the key does not exist —
            // exactly like the `:=`-bound spelling does through `GetLocal`.
            //
            // The push family is the exception for a MISSING entry: Raku's
            // `Any:U` autovivification stores a fresh Array into the entry
            // (`sub f($k) is rw { %h{$k} }; f('x').push: 5` leaves
            // `%h = x => [5]`), so the token is written through first.
            ValueView::HashEntryRef { .. } => {
                crate::vm::vm_call_method_ops::hash_entry_invocant(method, &target)
            }
            // ADR-0040 slice 1: a reference-pushed element
            // (`@a.push(@b)`; `@a[0]` is `$`-itemized around a shared
            // `ContainerRef` alias, i.e. `Scalar(ContainerRef(cell))`)
            // is transparent to MOST method dispatch the same way a bare
            // `ContainerRef` is — `@a[0].elems` must see `@b`'s live
            // element count, not treat the wrapper as one item. But
            // unlike the bare-`ContainerRef` case above, the itemization
            // itself lives ONLY in this outer `Scalar` — stripping it
            // before a renderer runs would lose the very `$` the wrapper
            // exists to produce, so the renderers keep the Scalar wrapper
            // intact (mirrors the `VAR` exception above).
            ValueView::Scalar(inner)
                if inner.is_container_ref() && !renders_itemization(method) =>
            {
                inner.deref_container()
            }
            // Scalar itemization must not hide a Range's methods.  Keep it
            // visible to renderers, which deliberately show itemization.
            ValueView::Scalar(inner)
                if reads_range_through_itemization(method) && inner.is_range() =>
            {
                inner.clone()
            }
            // An itemized lazy sequence (`$seq.item`) answers through the
            // lazy step like the bare one.
            ValueView::Scalar(_)
                if let Some(inner) =
                    crate::builtins::method_table::lazy_pull::itemized_lazy_receiver(
                        &target, method,
                    ) =>
            {
                inner
            }
            _ => target,
        }
    }
}

/// A direct `.AT-KEY(k)` on a missing hash entry extends its deferred
/// path before ordinary method resolution reads the receiver as a value.
// Cost: O(d), d = depth of the deferred hash-entry path.
pub(super) fn classify_deferred_key_call(
    target: &Value,
    method: Symbol,
    args: &[Value],
) -> Option<Value> {
    let [key] = args else { return None };
    let is_positional = method == crate::sym!("AT-POS");
    if !is_positional && method != crate::sym!("AT-KEY") {
        return None;
    }
    crate::runtime::Interpreter::deferred_token_below(target, key, is_positional)
}

/// The receiver a `CallMethodMut` call is made on: a `.VAR` view keeps
/// its cell, so a mutating method reached through `.VAR` writes through
/// the established container writeback paths, except for the calls that
/// describe the `Scalar` itself; an itemized `Range` reads as the `Range`
/// for its own methods, while the renderers keep the wrapper.
// Cost: O(1).
pub(super) fn classify_mut_call_receiver(method: &str, target: Value) -> Value {
    let target = if !reflects_container(method)
        && !describes_reflected_container(method, &[])
        && let ValueView::ContainerView(cell) = target.view()
    {
        // The metamethods of a `.VAR` view describe the `Scalar`.
        if asks_reflected_container_type(method) {
            Value::package(crate::sym!("Scalar"))
        } else {
            Value::container_ref(cell.clone())
        }
    } else {
        target
    };
    // A lexical receiver uses CallMethodMut even for a read-only method.
    if reads_range_through_itemization(method) && target.descalarize().is_range() {
        target.descalarize().clone()
    } else {
        target
    }
}

/// Positional-subclass storage delegation: an `is Array` / `is List`
/// instance answers most methods through its backing
/// `__mutsu_array_storage`, which is also a choice of the value the call is
/// made on. The methods that keep the instance (type identity, construction)
/// and the methods that read its own `iterator` override are named here.
impl Interpreter {
    /// A method that reports the RECEIVER'S OWN TYPE IDENTITY, and so must never
    /// be delegated to a builtin subclass's backing storage.
    ///
    /// The `is Array`/`is List` delegation hands every non-user method to the
    /// instance's `__mutsu_array_storage`, which is a plain `Array`. That is
    /// right for the Positional protocol and for rendering (raku: `R.new(1,2).raku`
    /// really is `[1, 2]`, and `.Str` really is `1 2`), but wrong for anything
    /// that answers *what the receiver is*: `R.new.^name` must be `R`, not
    /// `Array`, and `.WHAT`/`.WHICH`/`.isa(R)`/`.does(R)`/`.^parents` all
    /// followed it into the storage. The Associative twin never had the problem
    /// because it delegates through a curated allowlist
    /// (`is_hash_storage_method`), which simply omits these; this is the same
    /// rule stated as an exclusion, since the Array side deliberately delegates
    /// by default.
    ///
    /// Every `^`-prefixed name is a `HOW` meta-method (`^name`, `^mro`,
    /// `^parents`, `^methods`, `^attributes`, ...) and therefore describes the
    /// type by construction.
    pub(crate) fn is_type_identity_method(method: &str) -> bool {
        method.starts_with('^')
            || matches!(
                method,
                // Type identity.
                "WHAT" | "WHICH" | "isa" | "does"
                // `Mu.self` answers the invocant itself; delegating it handed an
                // `is Array` instance's backing storage out instead, so
                // `$a.self[1] = 1` stored into a detached copy (#9168).
                | "self"
                // Object construction: `self.new(...)` inside a subclass method
                // (and the `bless`/`BUILD` protocol it redispatches through)
                // builds an instance of the CLASS. Delegating it to the backing
                // `Array` built one of those instead -- `t/array-subclass-vector.t`
                // died with "bless can only be called on a class or instance".
                // `clone` belongs here for the same reason: raku's
                // `R.new(1,2).clone.^name` is `R`, not `Array`.
                    | "new"
                    | "bless"
                    | "clone"
                    | "CREATE"
                    | "BUILD"
                    | "BUILDALL"
                    | "TWEAK"
                // `Array` declares no key protocol: an `is Array` instance's
                // `.AT-KEY` / `.EXISTS-KEY` is `Any`'s, which names the
                // receiver's own type (`Type MyA does not support associative
                // indexing.`), not the storage's (#19942).
                    | "AT-KEY"
                    | "EXISTS-KEY"
            )
    }

    /// Whether `method` on `target` must be answered by an `is Array`/`is List`
    /// subclass instance's backing `__mutsu_array_storage` rather than by the
    /// instance itself.
    ///
    /// The three dispatch entries that can receive such a receiver — the
    /// `CallMethod` opcode, `CallMethodDynamic` (a runtime method name), and the
    /// interpreter's own `call_method_with_values` — each used to decide this
    /// for themselves, or not at all, so the same call answered differently
    /// depending on how its name was spelled.
    pub(crate) fn delegates_to_array_storage(&mut self, target: &Value, method: &str) -> bool {
        if Self::is_type_identity_method(method) {
            return false;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return false;
        };
        if !attributes.contains_key(crate::symbol::wk::array_storage()) {
            return false;
        }
        let cn = class_name.as_str();
        // `.say` of a class with its own `print` calls that `print`.
        if self.writes_via_class_print(cn, method) {
            return false;
        }
        // A call none of the user's `multi` candidates accepts runs the
        // built-in one (`run_core_type_builtin`), on the storage too.
        let user_answers = self.has_user_method(cn, method)
            && !self
                .dispatch
                .native_base_bypass_hit(target, crate::symbol::Symbol::intern(method));
        !user_answers
            && self
                .types
                .mro_readonly(cn)
                .iter()
                .any(|n| Self::is_positional_base(n))
    }

    /// The value an `is Array`/`is List` subclass instance presents to
    /// [`crate::vm::vm_receiver_classify::consumes_receiver_iterator`] methods: the elements its own
    /// `iterator` override yields, or `None` when it has no override (then the
    /// plain backing-storage delegation is right).
    pub(crate) fn positional_subclass_iteration_source(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !consumes_receiver_iterator(method) {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !self.has_user_method(class_name.as_str(), "iterator") {
            return None;
        }
        Some(
            self.drive_user_iterator_items(target)
                .map(Value::real_array),
        )
    }
}

/// True for the methods raku defines in terms of `.iterator`, so an
/// `is Array`/`is List` subclass's `iterator` OVERRIDE decides their answer
/// rather than the backing storage.
///
/// Measured against rakudo with `class SortedArray is Array { method
/// iterator() { self.sort.iterator } }` over `3,2,1,4`: `map`, `grep`,
/// `list`, `Seq`, `eager`, `flat`, `raku` and `gist` all come back sorted,
/// while the index-and-length methods answer from the reified storage and
/// are deliberately NOT listed here -- `.List`, `.Array`, `.join`,
/// `.reverse`, `.head`, `.sum`, `.elems` and `[0]` all stay unsorted.
pub(crate) fn consumes_receiver_iterator(method: &str) -> bool {
    matches!(
        method,
        "map" | "grep" | "list" | "Seq" | "eager" | "flat" | "raku" | "gist"
    )
}

/// Calls whose receiver is not the value a method table row expects: a
/// bareword that named no type, and the native `Pair` type object whose
/// `.new` aliases its value argument.
impl Interpreter {
    /// The error of `.new` on a bareword that resolved to a `Str` because it
    /// names no type, class or built-in (`Foo.new` with no `Foo`): the
    /// program tried to instantiate a nonexistent class.
    // Cost: O(1) unless it fires (then the type-name suggestions).
    pub(crate) fn undeclared_type_new_error(
        &mut self,
        method: &str,
        target: &Value,
        target_name: &str,
    ) -> Option<RuntimeError> {
        if method != "new" {
            return None;
        }
        let ValueView::Str(s) = target.view() else {
            return None;
        };
        if **s != target_name
            || !target_name
                .chars()
                .next()
                .is_some_and(|c| c.is_ascii_uppercase())
            || self.has_type(target_name)
            || Self::is_builtin_type(target_name)
            || self.types.has_class(target_name)
        {
            return None;
        }
        let suggestions = self.types.suggest_type_names(target_name);
        Some(RuntimeError::undeclared_type_symbols(
            target_name,
            format!("Undeclared name:\n    {} used at line 1", target_name),
            suggestions,
        ))
    }

    /// Whether the call is the native `Pair.new` (no user `Pair.new`
    /// shadows it), whose value argument compiled as a `VarRef` is boxed into
    /// a shared cell so the built Pair's value aliases the variable.
    /// `List.new` holds its variable arguments' containers in the same way, and
    /// `Map.new` asks whether it was given one.
    // Cost: O(1).
    pub(crate) fn constructs_native_container_holder(
        &mut self,
        method: &str,
        target: &Value,
    ) -> bool {
        method == "new"
            && ((matches!(target.view(), ValueView::Package(cn) if cn == crate::sym!("Pair"))
                && !self.has_user_method("Pair", "new"))
                || (matches!(target.view(), ValueView::Package(cn) if cn == crate::sym!("List"))
                    && !self.has_user_method("List", "new"))
                || (matches!(target.view(), ValueView::Package(cn) if cn == crate::sym!("Map"))
                    && !self.has_user_method("Map", "new")))
    }
}
