//! Container-identity (`=:=`) comparison ops.
use super::*;

/// Whether the cell `held` is that of a name `:=`-bound to a value, which has
/// no Scalar of its own.
// Cost: O(c), c = the bounded binding-cell chain.
fn binds_a_value(held: &Value) -> bool {
    use crate::ast::ReadonlyKind;
    matches!(
        Interpreter::binding_chain_readonly_kind(held),
        Some(Some(
            ReadonlyKind::Immutable | ReadonlyKind::ImmutableValue | ReadonlyKind::TypeObject
        ))
    )
}

impl Interpreter {
    /// Container identity (`=:=`).
    ///
    /// `flags` encodes whether operands are provably fresh containers:
    ///   bit 0 = left operand is a fresh container (e.g. array index),
    ///   bit 1 = right operand is a fresh container.
    ///
    /// When at least one operand is a fresh container and both values
    /// are non-reference types (no `Arc` identity), the two stack
    /// values can never be the same container, so we return `False`.
    /// Reference types (Array, Hash, Sub, Instance, …) have `Arc`
    /// pointer identity, which `values_same_object` (the `nqp::eqaddr`
    /// identity) already checks.
    // Cost: O(p + n), p = deferred index path steps, n = compared Str length.
    pub(super) fn exec_container_eq_op(&mut self, flags: u8) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        if flags & 8 != 0 {
            let (element, other) = if flags & 1 != 0 {
                (&left, &right)
            } else {
                (&right, &left)
            };
            self.stack
                .push(Value::truth(element_matches_value(element, other)));
            return;
        }
        // Bit 4: an operand is a call that may hand back a container (a Block
        // returns its tail's cell) and the other a variable's captured cell:
        // two cells are identical only if they are the same cell, a cell and
        // a plain scalar value never are.
        if flags & 4 != 0
            && (matches!(left.view(), ValueView::ContainerRef(_))
                || matches!(right.view(), ValueView::ContainerRef(_)))
        {
            // A callee that hands its sigilless parameter back answers the
            // object read out of the variable's cell, so there the object
            // decides.
            let one_cell = left.is_container_ref() != right.is_container_ref();
            let (held, other) = (left.deref_container(), right.deref_container());
            let result = containers_same_slot(&left, &right)
                || containers_same_slot(&right, &left)
                || (one_cell
                    && !is_value_non_reference(&held, &other)
                    && crate::runtime::utils::values_same_object(&held, &other));
            self.stack.push(Value::truth(result));
            return;
        }
        let flags = flags & 3;
        let any_fresh = flags != 0;
        let result = if any_fresh && is_value_non_reference(&left, &right) {
            // A fresh container (e.g. from `[$x][0]`) holding a non-reference
            // value can never be the same container as any other expression.
            false
        } else {
            crate::runtime::utils::values_same_object(&left, &right)
        };
        self.stack.push(Value::truth(result));
    }

    /// Container identity (`=:=`) when both operands are named variables.
    /// Resolves alias chains to find the binding root of each name, then:
    /// - If both roots are the same name, they share a container → True.
    /// - For reference types (Array, Hash, Sub, Instance), use Arc pointer identity.
    /// - Otherwise → False (distinct scalar containers).
    pub(super) fn exec_container_eq_named_op(
        &mut self,
        code: &CompiledCode,
        (left_name_idx, left_slot): (u32, u32),
        (right_name_idx, right_slot): (u32, u32),
    ) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let left_name = crate::vm::vm_value_helpers::const_str(code, left_name_idx);
        let right_name = crate::vm::vm_value_helpers::const_str(code, right_name_idx);

        // A package's variable (`our $a`) is the cell of its store, and a
        // variable the running sub closes over its captured cell. No other
        // cell stands for it, so there a difference decides too (#24514).
        let mut package_cell = |name_idx: u32, slot: u32| {
            if slot != crate::opcode::NO_LOCAL_SLOT {
                return None;
            }
            let sym = code.const_sym(name_idx);
            let cell = if crate::qualified::is_qualified(sym) {
                self.get_our_var(&self.package_container_key(sym.as_str()))
            } else {
                self.outer_store_lexical_cell(code, sym)
                    .or_else(|| self.lexsub_frame_cell_of(code, sym).cloned())
                    .or_else(|| self.unit_lexical_slot(sym.as_str(), Some(sym)))
            };
            cell.filter(Value::is_container_ref)
        };
        let (left_package, right_package) = (
            package_cell(left_name_idx, left_slot),
            package_cell(right_name_idx, right_slot),
        );
        // Both names hold the SAME shared cell in their own local slots (two
        // light-bound `is rw` or sigilless parameters given one variable):
        // one container, though the light binders record no by-name alias for
        // the root comparison below to find. A binding cell (a variable a
        // closure can rebind) stands for the container it is bound to.
        // Distinct cells may still be one container, so only the positive
        // answer is decided here.
        // A free variable (no local slot) is its captured cell in the env: an
        // `is rw` parameter bound to the caller's own cell is that container.
        let slot_cell = |name: &str, slot: u32| {
            let local = (slot != crate::opcode::NO_LOCAL_SLOT)
                .then_some(slot as usize)
                .or_else(|| self.find_local_slot(code, name));
            match local {
                Some(slot) => self.locals.get(slot),
                None => self.env().get(name),
            }
            .filter(|v| matches!(v.view(), ValueView::ContainerRef(_)))
            .cloned()
            .or_else(|| self.self_attr_cell_value(name))
        };
        let is_package = left_package.is_some() || right_package.is_some();
        // A scalar slot bound to the package's variable holds its cell, so a
        // slot without one is another variable.
        let plain_slot = |name: &str, slot: u32| {
            slot != crate::opcode::NO_LOCAL_SLOT
                && !name.starts_with(['@', '%', '&'])
                && self
                    .locals
                    .get(slot as usize)
                    .is_some_and(|v| !v.is_container_ref())
                && self.self_attr_cell_value(name).is_none()
        };
        if (left_package.is_some() && plain_slot(right_name, right_slot))
            || (right_package.is_some() && plain_slot(left_name, left_slot))
        {
            self.stack.push(Value::FALSE);
            return;
        }
        if let (Some(a), Some(b)) = (
            left_package.or_else(|| slot_cell(left_name, left_slot)),
            right_package.or_else(|| slot_cell(right_name, right_slot)),
        ) && let (ValueView::ContainerRef(x), ValueView::ContainerRef(y)) = (a.view(), b.view())
        {
            let same = crate::gc::Gc::ptr_eq(&Self::value_cell_of(&x), &Self::value_cell_of(&y));
            if same || is_package {
                // Two names bound to a value have no container: each captured
                // cell is its name's alone, and the value decides.
                let same = same
                    || binds_a_value(&a)
                        && binds_a_value(&b)
                        && crate::runtime::utils::values_same_object(
                            &a.deref_container(),
                            &b.deref_container(),
                        );
                self.stack.push(Value::truth(same));
                return;
            }
        }

        // Resolve alias chains to find the binding root of each variable.
        // =:= tests container identity — two named variables are identical
        // only when they share the same binding root (via `:=`).
        let left_root = self.resolve_alias_root(left_name);
        let right_root = self.resolve_alias_root(right_name);

        let result = if left_root == right_root {
            // Same binding root → same container -- unless the root is only
            // the same NAME: a shadowing inner `my $a` is spelled like the
            // outer `$a` an alias `$b := $a` names, yet is another container
            // (#18807). The `:=` bind pairs are slot-keyed, so when either
            // operand is bound through one they tell the two apart.
            left_name == right_name || !self.bound_slots_differ(left_slot, right_slot)
        } else {
            // Different binding roots: two names that own a Scalar are two
            // containers, whatever the Scalars hold (#24002). A type object or
            // a routine is its own container, so names bound to it with `:=`
            // are identical.
            let owns_scalar = self.operand_denotes_scalar_container(code, left_name)
                || self.operand_denotes_scalar_container(code, right_name);
            match (left.view(), right.view()) {
                (ValueView::Package(a), ValueView::Package(b)) => !owns_scalar && a == b,
                (ValueView::Sub(a), ValueView::Sub(b)) => {
                    !owns_scalar && crate::gc::Gc::ptr_eq(&a, &b)
                }
                (ValueView::WeakSub(a), ValueView::WeakSub(b)) => {
                    !owns_scalar && crate::gc::WeakGc::ptr_eq(&a, &b)
                }
                // A `Metamodel::Primitives.create_type` type object is a
                // singleton like a Package.
                (ValueView::CustomType(a), ValueView::CustomType(b)) => {
                    !owns_scalar && a.id == b.id
                }
                // A `:=` binding of a name to a call's result (`my $h :=
                // f(@a)`) leaves no Scalar behind: the name *is* the Array,
                // Hash or object the call handed back, so it is identical to
                // the variable that routine returned. A name that owns a
                // Scalar (`my $h = @a`) stays a distinct container.
                (ValueView::Array(..) | ValueView::Hash(..) | ValueView::Instance { .. }, _) => {
                    !owns_scalar && crate::runtime::utils::values_same_object(&left, &right)
                }
                // A RakuAST node is an immutable reference object, like a
                // Package or Sub: the same node reached through two names (or
                // handed back by an `is raw` routine, CompUnit::Util's
                // `scope =:= $*CU`) is `=:=`, whatever cell carried it.
                _ => match (
                    left.deref_container().view(),
                    right.deref_container().view(),
                ) {
                    (ValueView::RakuAst(a), ValueView::RakuAst(b)) => {
                        std::ptr::eq(a, b) || *a == *b
                    }
                    // Any other object (a Promise, a Lock, a Str) bound by
                    // both names with no Scalar of their own is the object
                    // itself: `my $p := Promise.new; my $q := $p` or a
                    // `$!attr := $v` bound in another method (#18024).
                    _ => {
                        !owns_scalar
                            && crate::runtime::utils::values_same_object(
                                &left.deref_container(),
                                &right.deref_container(),
                            )
                    }
                },
            }
        };
        self.stack.push(Value::truth(result));
    }

    /// Whether the recorded `:=` bind pairs (`local_bind_pairs`, source slot →
    /// target slot) prove two local slots to be different containers: at least
    /// one of them is bound through a pair, and following the pairs back to
    /// their sources ends at different slots. `false` (no proof) when a slot is
    /// unknown or neither is bound, so the caller's by-name answer stands.
    // Cost: O(p²), p = recorded bind pairs (a handful at most).
    fn bound_slots_differ(&self, left_slot: u32, right_slot: u32) -> bool {
        if left_slot == crate::opcode::NO_LOCAL_SLOT
            || right_slot == crate::opcode::NO_LOCAL_SLOT
            || self.local_bind_pairs.is_empty()
        {
            return false;
        }
        let pairs = &self.local_bind_pairs;
        let source_root = |mut slot: usize| {
            for _ in 0..=pairs.len() {
                match pairs.iter().find(|&&(_, target)| target == slot) {
                    Some(&(source, _)) if source != slot => slot = source,
                    _ => break,
                }
            }
            slot
        };
        let (left, right) = (left_slot as usize, right_slot as usize);
        let (left_root, right_root) = (source_root(left), source_root(right));
        (left_root != left || right_root != right) && left_root != right_root
    }

    /// [`Self::name_denotes_scalar_container`] for a `$` variable, or
    /// [`Self::sigilless_denotes_scalar_container`] for a sigilless name (a
    /// term key).
    // Cost: O(1) env probes.
    fn operand_denotes_scalar_container(&self, code: &CompiledCode, name: &str) -> bool {
        if crate::runtime::term_names::term_spelling(name).is_some() {
            self.sigilless_denotes_scalar_container(code, name)
        } else if name.starts_with('&') {
            // `my &d = &c`; but `my &d := { 1 }` has none.
            !self.scalar_name_has_no_container(&self.resolve_alias_root(name))
        } else {
            self.name_denotes_scalar_container(name)
        }
    }

    /// Container identity (`=:=`) when one operand is `EXPR.self` and the
    /// other is a named variable.
    ///
    /// `.self` decontainerizes: it hands back the invocant's value, so its
    /// result never *is* a Scalar container. The named side therefore matches
    /// only when it has no container of its own — a `:=` binding
    /// (`my $i := 42; $i.self =:= $i` is True) — whereas an assigned
    /// `my $a = 42` denotes a Scalar the value can never be identical to
    /// (`$a.self =:= $a` is False, even though both sides read as `42`).
    ///
    /// `@`/`%` names never reach here: `@a` denotes the Array itself, which is
    /// exactly what `.self` hands back, so `@a.self =:= @a` stays True via the
    /// generic value compare.
    pub(super) fn exec_container_eq_deconted_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // Two different objects need no look at the name.
        let result = crate::runtime::utils::values_same_object(&left, &right) && {
            let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
            let denotes_container = if crate::runtime::term_names::term_spelling(name).is_some() {
                self.sigilless_denotes_scalar_container(code, name)
            } else {
                self.name_denotes_scalar_container(name)
            };
            !denotes_container
        };
        self.stack.push(Value::truth(result));
    }

    /// A sigilless name (`\val`) owns no Scalar of its own: it is the value
    /// it was bound to, or the caller's container when a raw parameter
    /// aliased a `$` variable (the binder records that variable's name, and
    /// the name holds the shared cell) -- the same facts `.VAR` reflects.
    /// `name` is the binding's term key (`\x`, ADR-12441).
    // Cost: O(l), l = local slots of the chunk (the by-name slot probe).
    pub(super) fn sigilless_denotes_scalar_container(
        &self,
        code: &CompiledCode,
        name: &str,
    ) -> bool {
        // A deferred element vivification token (`my \x = %h<missing>`) denotes
        // the element's container just as a promoted cell does: rakudo binds
        // the auto-vivifying container, so `x =:= Any` is False (#17656).
        // An element bound straight to a value (`@d[0] := @a; my \c := @d[0]`)
        // is that value.
        let is_cell = |v: &Value| {
            (matches!(v.view(), ValueView::ContainerRef(_))
                && Self::bound_value_of_element(v).is_none())
                || v.hash_entry_ref_denotes_container()
        };
        // A value its frame boxed for a nested routine is a value too.
        let slot = self.find_local_slot(code, name);
        if self.boxed_term_holds_value(
            slot.map_or(u32::MAX, |slot| slot as u32),
            crate::symbol::Symbol::intern(name),
        ) {
            return false;
        }
        let source = self
            .env()
            .get_sym(crate::runtime::sigilless_alias_key(name))
            .and_then(|src| src.as_str().map(str::to_string));
        // An aggregate its frame boxed for a closure is no Scalar.
        if source
            .as_ref()
            .is_some_and(|source| source.starts_with(['@', '%', '&']))
        {
            return false;
        }
        let own_cell = match slot {
            Some(slot) => self.locals.get(slot).is_some_and(is_cell),
            None => self.env().get(name).is_some_and(is_cell),
        };
        // A raw parameter aliasing a caller's `$` variable: that variable's
        // cell is the container.
        own_cell
            || source
                .and_then(|src| self.env().get(&src).cloned())
                .is_some_and(|v| is_cell(&v))
    }

    /// Whether the variable `name` denotes a **Scalar container** — the thing
    /// `=:=` compares — rather than a direct binding to a value.
    ///
    /// An ordinary `my $x = ...` owns a Scalar. A `:=` binding does not: the
    /// name *is* the bound thing, which is why `my $i := 42; $i.VAR.^name` is
    /// `Int` and not `Scalar`. mutsu records the three binding spellings
    /// separately — a literal RHS as [`ReadonlyKind::Immutable`](crate::ast::ReadonlyKind::Immutable), another
    /// variable in the `__mutsu_sigilless_alias::` chain — so all of them are
    /// consulted here. A readonly *alias* that does own a container (a
    /// non-`is rw` parameter, a `for @a -> $v` alias) is deliberately NOT
    /// excluded: rakudo reports `Scalar` for those.
    ///
    /// `@`/`%`/`&` names answer `false`: an aggregate is its own container, so
    /// `@a.self =:= @a` is True.
    pub(crate) fn name_denotes_scalar_container(&self, name: &str) -> bool {
        if name.starts_with(['@', '%', '&']) {
            return false;
        }
        // `$!attr` (a method's attribute local is spelled `!attr`) owns a
        // Scalar unless a `:=` seated a plain value in it. That decision
        // lives on the instance, not in the method's lexicals, so a bind in
        // one method is seen by a test in another
        // (`$!next := IterationEnd` ... `nqp::eqaddr($!next, IterationEnd)`).
        // (`$!` itself, the error variable, is spelled `!` and is not one.)
        if name.len() > 1 && name.starts_with('!') {
            return !self.private_attr_is_bound(Some(name));
        }
        // `my $b := @x` / `:= %h` aliases the aggregate, which is its own
        // container — no Scalar. `my $b := $a` aliases `$a`'s Scalar, so the
        // question becomes "does the ROOT own one", answered by recursing.
        let root = self.resolve_alias_root(name);
        if root != name {
            return self.name_denotes_scalar_container(&root);
        }
        // `my $i := 42` (recorded readonly-immutable by the parser) and
        // `my $o := C.new` (recorded by the store) both bind straight to a
        // value. A readonly *alias* with a container behind it — a non-`is rw`
        // parameter, a `for @a -> $v` alias — is deliberately not excluded:
        // rakudo reports `Scalar` for those.
        if self.scalar_name_has_no_container(name) {
            return false;
        }
        // A topic bound to an `@`/`%` variable is that aggregate: `$_ = @a`
        // would hold it as one item.
        if name == "_"
            && self
                .env()
                .get_sym(crate::symbol::wk::topic())
                .is_some_and(|topic| match topic.view() {
                    ValueView::Array(_, kind) => kind.is_real_array() && !kind.is_itemized(),
                    ValueView::Hash(_) => true,
                    _ => false,
                })
        {
            return false;
        }
        // A Proxy is an assignable container of its own, rather than a
        // Scalar. A scalar assignment has already FETCHed a Proxy, so this
        // shape belongs to a direct Proxy binding or its aliases.
        !self
            .env()
            .get(name.trim_start_matches('$'))
            .is_some_and(|value| value.deref_container().is_proxy_value())
    }

    /// Walk the `__mutsu_sigilless_alias::` chain to find the ultimate
    /// binding root for a variable name.
    // Cost: O(1) when `name` is not an alias (no allocation); O(c) for a chain
    // of c aliases.
    pub(crate) fn resolve_alias_root<'a>(&self, name: &'a str) -> std::borrow::Cow<'a, str> {
        // The topic (a block returning `$_`, a smartmatch binding it) reuses the
        // memoized key instead of interning `_` per call.
        let key = if name == "_" {
            crate::meta_ns::MetaNs::SigillessAlias.key(crate::symbol::wk::topic())
        } else {
            crate::runtime::sigilless_alias_key(name)
        };
        if !matches!(
            self.env().get_sym(key).map(Value::view),
            Some(ValueView::Str(_))
        ) {
            return std::borrow::Cow::Borrowed(name);
        }
        std::borrow::Cow::Owned(self.resolve_alias_chain(name))
    }

    // Cost: O(c) for a chain of c aliases.
    fn resolve_alias_chain(&self, name: &str) -> String {
        let mut current = name.to_string();
        let mut seen = std::collections::HashSet::new();
        while seen.insert(current.clone()) {
            let key = crate::runtime::sigilless_alias_key(&current);
            if let Some(ValueView::Str(next)) = self.env().get_sym(key).map(Value::view) {
                current = next.to_string();
            } else {
                break;
            }
        }
        current
    }

    /// Container identity (`=:=`) using raw container values.
    /// Compares HashEntryRef values to check if they
    /// reference the same hash slot.
    pub(super) fn exec_container_eq_raw_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = containers_same_slot(&left, &right) || containers_same_slot(&right, &left);
        self.stack.push(Value::truth(result));
    }

    /// `=:=` between an `@`/`%` variable's raw slot and another raw container:
    /// only a shared cell or slot makes them the same container, see
    /// [`OpCode::ContainerEqRawAggregate`].
    pub(super) fn exec_container_eq_raw_aggregate_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // An element bound straight to an aggregate (`@d[0] := @c`) has no
        // container of its own: it IS that Array/Hash, so it is `=:=` to the
        // variable holding the same object (#18566).
        // The element read may have handed on that object itself; an itemized
        // one is the content of a Scalar.
        let is_aggregate = |held: &Value| Self::is_sigilless_assignable_aggregate(held);
        let both_bare =
            is_aggregate(&left.deref_container()) && is_aggregate(&right.deref_container());
        let bound_to = |element: &Value| {
            Self::bound_value_of_element(element)
                .or_else(|| (both_bare && is_aggregate(element)).then(|| element.clone()))
        };
        if let Some(bound) = bound_to(&left).or_else(|| bound_to(&right)) {
            let other = if bound_to(&left).is_some() {
                &right
            } else {
                &left
            };
            let other = other.deref_container();
            let result = matches!(
                (bound.view(), other.descalarize().view()),
                (ValueView::Array(a, _), ValueView::Array(b, _)) if crate::gc::Gc::ptr_eq(&a, &b)
            ) || matches!(
                (bound.view(), other.descalarize().view()),
                (ValueView::Hash(a), ValueView::Hash(b)) if crate::gc::Gc::ptr_eq(&a, &b)
            );
            self.stack.push(Value::truth(result));
            return;
        }
        let shares_container = |a: &Value, b: &Value| {
            matches!(a.view(), ValueView::ContainerRef(_))
                || matches!(b.view(), ValueView::ContainerRef(_))
                || (a.hash_entry_locate().is_some() && b.hash_entry_locate().is_some())
        };
        let result = shares_container(&left, &right)
            && (containers_same_slot(&left, &right) || containers_same_slot(&right, &left));
        self.stack.push(Value::truth(result));
    }
}

/// Compare an indexed operand with an already evaluated value. A deferred
/// path or a live Scalar has identity of its own. A cell standing for a
/// bound value contributes that value's identity instead.
// Cost: O(p) to follow a deferred path of p steps, plus value identity.
fn element_matches_value(element: &Value, other: &Value) -> bool {
    let deferred = matches!(element.view(), ValueView::HashEntryRef { .. });
    let bound = if deferred {
        element
            .hash_entry_locate()
            .and_then(|slot| slot.peek())
            .and_then(|value| crate::runtime::Interpreter::bound_value_of_element(&value))
    } else {
        crate::runtime::Interpreter::bound_value_of_element(element)
    };
    let other_has_container = matches!(
        other.view(),
        ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. } | ValueView::Scalar(_)
    );
    if let Some(value) = bound {
        return !other_has_container && crate::runtime::utils::values_same_object(&value, other);
    }
    if deferred && !other_has_container {
        return false;
    }
    if deferred || element.is_container_ref() || other_has_container {
        return containers_same_slot(element, other);
    }
    crate::runtime::utils::values_same_object(element, other)
}

/// Returns `true` when **both** values are simple, non-reference
/// types where stack copies can never carry container identity
/// (Int, Str, Bool, Nil, Rat, …).
///
/// Note: `Package` is NOT included because type objects are singletons —
/// two variables holding the same Package should be considered `=:=`.
/// The sole exception is the `Any` type object: it is the seed of every
/// uninitialized untyped scalar (PLAN 8.5 step 3), so a fresh container
/// holding it must not compare identical to another Any-holding read —
/// exactly how the old Nil seed behaved on this path.
/// `Nil` IS included: two *variable/element reads* both yielding Nil are
/// distinct containers (uninitialized scalars store Nil pre-PLAN-8.5-step-3),
/// so they must not compare identical. The `X =:= Nil` literal form is
/// compiled with `flags == 0` instead (see `compile_binary`'s `=:=` arm),
/// which routes to object identity, where Nil is Nil.
fn is_value_non_reference(left: &Value, right: &Value) -> bool {
    fn is_non_ref(v: &Value) -> bool {
        if v.is_any_type_object() {
            return true;
        }
        matches!(
            v.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Nil
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
                | ValueView::Whatever
                | ValueView::HyperWhatever
                | ValueView::Enum { .. }
                | ValueView::Version { .. }
        )
    }
    is_non_ref(left) && is_non_ref(right)
}

/// Check if two raw container values (HashEntryRef)
/// point to the same hash slot.
fn containers_same_slot(a: &Value, b: &Value) -> bool {
    // Phase 2 element container: a `ContainerRef` cell has container identity
    // by its `Arc<Mutex>`. Two cells are the same container only if the same
    // Arc; a cell is never the same container as a non-cell value. (Must be
    // checked here, not in `values_identical`, which `===` uses to compare
    // *values* and therefore must read through a cell.)
    match (a.view(), b.view()) {
        (ValueView::ContainerRef(x), ValueView::ContainerRef(y)) => {
            // Elements bound straight to a value (`@o[0] := @i; @o[1] := @i`)
            // are that value, not containers around it.
            let bound = crate::runtime::Interpreter::bound_value_of_element;
            return match (bound(a), bound(b)) {
                (Some(x), Some(y)) => crate::runtime::utils::values_same_object(&x, &y),
                (None, None) => crate::runtime::Interpreter::operands_are_one_container(a, b),
                _ => crate::gc::Gc::ptr_eq(&x, &y),
            };
        }
        (ValueView::ContainerRef(cell), _) | (_, ValueView::ContainerRef(cell)) => {
            // A `:=`-bound hash element is promoted to a `ContainerRef` cell
            // (Phase 2 Stage 1). The OTHER side may still be a HashEntryRef
            // deferred token pointing at that *same* element (e.g. a
            // deferred bind `my $b := %h<a><b>` whose element was later
            // promoted when re-evaluated). They are the same container iff
            // the element currently stored at that slot IS this cell.
            let other = if matches!(a.view(), ValueView::ContainerRef(_)) {
                b
            } else {
                a
            };
            if let Some(elem) = other.hash_entry_locate().and_then(|t| t.peek())
                && let ValueView::ContainerRef(elem_cell) = elem.view()
            {
                return crate::gc::Gc::ptr_eq(&cell, &elem_cell);
            }
            // A name or an element bound straight to a value is that value.
            let held = if matches!(a.view(), ValueView::ContainerRef(_)) {
                a
            } else {
                b
            };
            return !matches!(other.view(), ValueView::HashEntryRef { .. })
                && crate::runtime::Interpreter::bound_value_of_element(held)
                    .is_some_and(|value| crate::runtime::utils::values_same_object(&value, other));
        }
        _ => {}
    }
    // Locate the terminal slot each side denotes and compare slot identity.
    let a_ref = a.hash_entry_locate();
    let b_ref = b.hash_entry_locate();
    if let (Some(a_slot), Some(b_slot)) = (a_ref, b_ref) {
        // An element that does not exist yet has no container: each read of it
        // makes another promise of one.
        a_slot.same_slot(&b_slot) && a_slot.peek().is_some()
    } else if [a, b]
        .iter()
        .any(|v| matches!(v.view(), ValueView::HashEntryRef { .. }))
    {
        // An element whose own container is missing too.
        false
    } else if a.is_any_type_object() && b.is_any_type_object() {
        // Two raw container reads that both hold the Any type object (the
        // uninitialized-scalar seed, PLAN 8.5 step 3) are distinct
        // containers — `[$foo][0] =:= $foo` with an uninit `$foo` is
        // False (S02-types/array_ref.t 45), matching the old Nil seed.
        false
    } else {
        // Both are the same value identity (for non-hash-ref cases)
        crate::runtime::utils::values_same_object(a, b)
    }
}
