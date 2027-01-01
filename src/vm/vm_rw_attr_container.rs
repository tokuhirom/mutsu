//! ADR-0067: an `is rw` method whose tail is a bare private attribute hands
//! back the attribute's *container*.
//!
//! ADR-0059 fixed the rule — "an `is rw` routine returns a container" — and
//! ADR-0067's slices 1-5 made every tail shape but one obey it:
//!
//! ```text
//! method m(\x)   is rw { x }        -> WrapVarRef + CaptureVarCell   (slice 1)
//! method at($i)  is rw { @!l[$i] }  -> container-mode subscript compile
//! method acc     is rw { $!v }      -> GetLocal(<seeded slot>)       <- a VALUE
//! ```
//!
//! The `$!v` tail is different because a method frame does not read the
//! attribute out of the instance: dispatch *seeds a local slot* named `!v` with
//! a copy. Boxing that slot (what `CaptureVarCell` would do) mints a cell that
//! is disconnected from the instance, so writes through it would evaporate.
//! [`crate::opcode::OpCode::AttrContainerRef`] therefore reaches past the slot
//! to `self`'s own attribute cell and promotes *that*, which is the identical
//! `promote_attr_to_container` call `try_fast_accessor_read`'s `want_ref`
//! branch makes for a public accessor. Sharing the promotion (rather than
//! minting a second cell) is what makes `my $x := $c.v` and
//! `my $x := $c.acc` name the same container when `acc` exposes `v`.

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

/// Whether an attribute slot holds an aggregate that is itself the container
/// (`has @.a`, or `$!v := @a`). What a `$` attribute was assigned is itemized
/// and sits in the attribute's Scalar, so it is not: `$o.v = [1, 2]` followed by
/// `my $t := $o.v; $t = 5` replaces the Array (#23584).
// Cost: O(1); O(d) for a mixin, d = the mixins around the value.
pub(super) fn is_its_own_container(held: &Value) -> bool {
    match held.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::Hash(_) => !held.hash_is_itemized(),
        // `$!id = "q" but R` is a value in the Scalar like any other; an
        // `@.a` with a role mixed in is still the Array.
        ValueView::Mixin(inner, _) => is_its_own_container(inner),
        _ => false,
    }
}

/// Whether an attribute of any object was ever bound to a value, so that a
/// store through an accessor has to ask. Never cleared.
static ANY_ATTR_BOUND_TO_VALUE: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Record that some object's `$` attribute is being bound to a value.
// Cost: O(1).
pub(crate) fn note_attr_bound_to_value() {
    ANY_ATTR_BOUND_TO_VALUE.store(true, std::sync::atomic::Ordering::Relaxed);
}

/// Whether some object's `$` attribute was ever bound to a value.
// Cost: O(1).
#[inline]
pub(crate) fn attr_bound_to_value_possible() -> bool {
    ANY_ATTR_BOUND_TO_VALUE.load(std::sync::atomic::Ordering::Relaxed)
}

/// The value that the `$` attribute `name` was bound to (`$!n := 7`): such an
/// attribute has no container, so its `is rw` accessor hands out the value
/// (#25441). `None` for an attribute with a container.
// Cost: O(1), a flag read while no attribute was bound to a value.
pub(crate) fn attr_bound_value(map: &crate::value::AttrMap, name: &str) -> Option<Value> {
    if !ANY_ATTR_BOUND_TO_VALUE.load(std::sync::atomic::Ordering::Relaxed)
        || !map.contains_key(crate::meta_ns::MetaNs::BoundAttr.key_for_str(name))
    {
        return None;
    }
    let held = map
        .get(name)
        .or_else(|| map.get(format!("{name}!").as_str()))?;
    match held.view() {
        ValueView::Proxy { .. } => None,
        _ => Some(held.deref_container()),
    }
}

impl Interpreter {
    /// The instance an `AttrContainerRef` is relative to: this frame's `self`.
    ///
    /// Prefer the frame's own local slot — a method frame always has one — and
    /// fall back to env only for the shapes that run a method body without a
    /// `self` local (an inlined block, a `.wrap`ped body). Returning `None`
    /// leaves the plain value on the stack, which is the pre-ADR behaviour.
    fn frame_self_value(&self, code: &CompiledCode) -> Option<Value> {
        if let Some(slot) = code.locals.iter().position(|n| n == "self") {
            let v = self.locals[slot].clone();
            if !matches!(v.view(), ValueView::Nil) {
                return Some(v);
            }
        }
        self.frame_invocant()
    }

    /// Replace the top-of-stack plain attribute read with the attribute's own
    /// shared `ContainerRef` cell.
    ///
    /// Declines (leaving the value in place) when there is no instance
    /// invocant, when the attribute is absent, or when the slot holds an
    /// aggregate. The aggregate exclusion mirrors `try_fast_accessor_read`'s:
    /// an `@`/`%`-shaped value is already a shared container whose identity the
    /// accessor path carries type metadata for, and wrapping it in a scalar
    /// cell would disagree with that storage.
    pub(super) fn exec_attr_container_ref_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let Some(cell_val) = self.try_promote_attr_container(code, name_idx) else {
            return;
        };
        self.stack.pop();
        self.stack.push(cell_val);
    }

    /// [`crate::opcode::OpCode::PublicRwAttrContainerRef`]'s handler.
    // Cost: O(a + m), a = the class's attributes, m = its MRO length.
    pub(super) fn exec_public_rw_attr_container_ref_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), crate::value::RuntimeError> {
        // A user accessor that returns a `Proxy` hands back its own container:
        // the bind FETCHes it and aliases no attribute.
        if self.stack.last().is_some_and(Value::is_proxy_value) {
            let proxy = self.stack.pop().unwrap_or(Value::NIL);
            let fetched = self.fetch_proxy_operand(proxy)?;
            self.stack.push(fetched);
            return Ok(());
        }
        // The item of a value that can be iterated is an object of its own.
        if self
            .stack
            .last()
            .is_some_and(super::vm_item_arg_container::is_iterable_item)
        {
            return Ok(());
        }
        let attr = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let Some(base) = self.frame_self_value(code) else {
            return Ok(());
        };
        let ValueView::Instance { class_name, .. } = base.view() else {
            return Ok(());
        };
        let cn = class_name.resolve();
        // A method the class declares under that name is what `$.w` calls.
        if !self.has_user_method(&cn, &attr)
            && let Some(cell_val) = self.rw_accessor_container(&base, &cn, &attr)
        {
            self.stack.pop();
            self.stack.push(cell_val);
        }
        Ok(())
    }

    /// [`crate::opcode::OpCode::ForAccessorItem`]'s handler.
    // Cost: O(a + m), a = the class's attributes, m = its MRO length.
    pub(super) fn exec_for_accessor_item_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), crate::value::RuntimeError> {
        let iterable = self
            .stack
            .last()
            .is_some_and(super::vm_item_arg_container::is_iterable_item);
        if !iterable {
            self.exec_public_rw_attr_container_ref_op(code, name_idx)?;
        }
        let item = self.stack.pop().unwrap_or(Value::NIL);
        let item = if iterable || item.is_container_ref() || item.is_proxy_value() {
            item
        } else {
            let held = crate::value::ContainerCell::new(item.into_descalarized());
            Value::container_ref(crate::gc::Gc::new(held))
        };
        self.stack.push(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(vec![item])),
            crate::value::ArrayKind::List,
        ));
        Ok(())
    }

    /// `$!attr`, declared by `class` and held under `key`, took the value of
    /// the assignment that is running, whose container is wanted.
    // Cost: O(1) when none is wanted; else O(m), m = the class's MRO length.
    pub(crate) fn note_assigned_attribute(
        &mut self,
        attributes: &crate::value::InstanceAttrs,
        key: &str,
        class: &str,
        attr: &str,
    ) {
        if self.topic_state.assigned_container.is_none() {
            return;
        }
        let made = !attributes
            .as_map()
            .get(key)
            .is_some_and(|held| held.is_container_ref() && !held.container_ref_is_itemized());
        let container = attributes.promote_attr_to_container(key);
        if made && let ValueView::ContainerRef(cell) = container.view() {
            let constraint = self.attr_container_type_constraint(class, attr);
            self.register_attr_cell_constraint(&cell, class, attr, constraint.as_deref());
            self.register_attr_cell_default(&cell, class, attr);
        }
        self.note_assigned_container(&container);
    }

    /// The container of the attribute that the plain accessor `method` of
    /// `invocant` reads. `None` for any other method, and for an attribute
    /// without one (an `@` or `%` attribute, a native one).
    // Cost: O(a + m), a = the class's attributes, m = its MRO length.
    pub(crate) fn plain_accessor_container(
        &mut self,
        invocant: &Value,
        method: &str,
    ) -> Option<Value> {
        let ValueView::Instance { class_name, .. } = invocant.view() else {
            return None;
        };
        let method_sym = crate::symbol::Symbol::intern(method);
        self.accessor_read_is_plain(class_name, method_sym)
            .then(|| self.rw_accessor_container(invocant, class_name.as_str(), method))?
    }

    /// [`crate::opcode::OpCode::ResolveAttrRwCandidate`]'s handler: follows the
    /// plain `GetLocal` read of a `$!attr`/`$.attr` positional call argument,
    /// honoring a pending `ACCESSOR_REF` mark bit (see
    /// [`Self::exec_attr_container_ref_op`] /
    /// [`crate::opcode::OpCode::MarkAccessorRefContext`]) instead of always
    /// leaving the plain value in place.
    ///
    /// The flag is consumed (and unconditionally cleared) here, exactly like
    /// `CallMethod`/`CallMethodMut` consume it for an accessor-shaped argument
    /// — this op is the Var-argument twin of that producer/consumer pair, for
    /// the one rw-tail shape `AttrContainerRef` itself cannot reach from a
    /// plain read (#8904): an `is rw`/`is raw` parameter bound to a caller's
    /// `$!attr` argument. When the flag is unset, or the promotion declines
    /// (no instance invocant, absent attribute, aggregate-shaped slot), the
    /// plain value `GetLocal` pushed is left untouched.
    pub(super) fn exec_resolve_attr_rw_candidate_op(&mut self, code: &CompiledCode, name_idx: u32) {
        if self.accessor_ref().take()
            && let Some(cell_val) = self.try_promote_attr_container(code, name_idx)
        {
            self.stack.pop();
            self.stack.push(cell_val);
        }
    }

    /// The shared promotion core behind [`Self::exec_attr_container_ref_op`]
    /// and [`Self::exec_resolve_attr_rw_candidate_op`]: promote `self`'s `attr`
    /// (by the constant-pool index of its *bare* name) to its shared
    /// `ContainerRef` cell, or decline (`None`) under the same conditions
    /// `exec_attr_container_ref_op`'s doc comment lists.
    fn try_promote_attr_container(&mut self, code: &CompiledCode, name_idx: u32) -> Option<Value> {
        let attr = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        self.try_promote_attr_container_named(code, &attr)
    }

    /// [`Self::try_promote_attr_container`] by the attribute's bare name.
    // Cost: O(1) attribute map probes, plus an MRO walk for a typed attribute.
    pub(super) fn try_promote_attr_container_named(
        &mut self,
        code: &CompiledCode,
        attr: &str,
    ) -> Option<Value> {
        let base = self.frame_self_value(code)?;
        // A `Proxy` subclass instance keeps its `$!attr` storage in the same
        // shared cell an ordinary instance carries.
        let (attributes, class_name) = match base.view() {
            ValueView::Instance {
                attributes,
                class_name,
                ..
            } => (attributes.clone(), class_name),
            ValueView::Proxy {
                subclass: Some((class_name, attributes)),
                ..
            } => (attributes.clone(), *class_name),
            // A role mixed into a value that is no instance (`&foo does R`,
            // NativeCall's `role Native` on a routine) keeps the role's
            // attributes in the mixin's own cell (#20926).
            ValueView::Mixin(..) => return self.promote_mixin_attr_container(&base, attr),
            _ => return None,
        };
        // A private attribute a parent and a child both declare is stored per
        // declaring class (`Owner\0x`): the access's owner -- the method's, or
        // for a closure the method it was made in -- names its copy (#17936).
        let owner = self.attr_access_owner(Some((code, 0)));
        self.promote_instance_attr(&base, (attributes, class_name), owner, attr)
    }

    /// The shared container of the attribute `attr` of the object `base`, of
    /// class `class_name` with the storage `attributes`, reached from code of
    /// `owner` (and whether that is a role). `attr` is the bare name, behind a
    /// `&` for the code attribute `&!attr`.
    // Cost: O(1) attribute map probes, plus an MRO walk for a typed attribute.
    pub(super) fn promote_instance_attr(
        &mut self,
        base: &Value,
        (attributes, class_name): (
            crate::gc::Gc<crate::value::InstanceAttrs>,
            crate::symbol::Symbol,
        ),
        (owner, owner_is_role): (Option<crate::symbol::Symbol>, bool),
        attr: &str,
    ) -> Option<Value> {
        let (sigil, attr) = match attr.strip_prefix('&') {
            Some(code) => ('&', code),
            None => ('$', attr),
        };
        // Public `has $.v` stores under `v`; private-only `has $!v` under `v!`.
        // A scalar whose name another sigil's attribute also carries is stored
        // under the sigil-qualified key (`attribute_storage_key`), and the bare
        // key then belongs to the other attribute (#17272). One buffer serves
        // both spelled keys: this runs for every `$!attr` an expression boxes
        // (`method args { $!left, $!right }`), so it allocates once, not three
        // times.
        let mut key = String::with_capacity(attr.len() + 1);
        key.push(sigil);
        key.push_str(attr);
        let current = {
            let map = attributes.as_map();
            let bare = crate::symbol::Symbol::intern(attr);
            let owner = self.private_attr_owner_in(base, owner, owner_is_role, bare, sigil, &map);
            let owner_key = owner.and_then(|_| {
                Self::attr_key_in_map(owner, bare, true, sigil, &map)
                    .filter(|k| k.as_str().contains('\0'))
            });
            if let Some(owner_key) = owner_key
                && let Some(v) = map.get(owner_key.as_str())
            {
                key.clear();
                key.push_str(owner_key.as_str());
                v.clone()
            } else if let Some(v) = map.get(key.as_str()) {
                v.clone()
            } else if let Some(v) = map.get(attr) {
                key.clear();
                key.push_str(attr);
                v.clone()
            } else {
                key.clear();
                key.push_str(attr);
                key.push('!');
                map.get(key.as_str())?.clone()
            }
        };
        if is_its_own_container(&current) {
            return None;
        }
        // An attribute `:=`-bound to something that is not a Scalar has no
        // Scalar to hand back: rakudo's raw read of `$!val` after `$!val :=
        // @a` is the Array itself (`.VAR.^name` is `Array`), and after
        // `$!val := 42` the Int. mutsu stores such a binding as a cell — a
        // readonly binding cell for a value, or the aggregate's own share
        // cell — so returning that cell made the caller see a `Scalar`
        // (AttrX::Mooish's `unbind-proxy` binds the built Array this way,
        // and its "attribute is de-mooified" check failed).
        if let ValueView::ContainerRef(cell) = current.view()
            && !current.container_ref_is_itemized()
            && Self::cell_binds_a_non_scalar(&cell)
        {
            return None;
        }
        if attr_bound_value(&attributes.as_map(), attr).is_some() {
            return None;
        }
        // An attribute already promoted holds its cell, with the constraint
        // registered when it was promoted (or the one a `:=` bind brought).
        let already_cell = current.is_container_ref() && !current.container_ref_is_itemized();
        let cell_val = attributes.promote_attr_to_rw_result(key.as_str());
        // A typed attribute's constraint travels with the cell, so a write
        // through the returned container type-checks exactly like `$obj.v = x`.
        // So does its `is default`: a `Nil` stored through the container resets
        // to it (#18755). Both are those of the class the code is written in
        // when a parent and a child declare the attribute.
        if !already_cell && let ValueView::ContainerRef(cell) = cell_val.view() {
            let owner = if owner_is_role {
                self.lexical_attr_owner(Some(class_name))
            } else {
                owner
            };
            let declaring = self.attr_declaring_class_for(class_name, owner, attr);
            self.describe_attr_cell(&cell, declaring.as_str(), attr);
            // A `&` attribute holds nothing but code.
            if sigil == '&' {
                let of = crate::value::lookup_container_constraint(&cell);
                let of = match of.as_deref() {
                    Some(of) if of.starts_with("Callable") => of.to_string(),
                    Some(of) => format!("Callable[{of}]"),
                    None => "Callable".to_string(),
                };
                crate::value::register_container_constraint_named(
                    &cell,
                    &of,
                    &format!("&!{attr}"),
                );
            }
        }
        Some(cell_val)
    }

    /// Give the cell promoted from `$!attr` of `class` what the attribute
    /// declares: its type, `where` clause and `is default`.
    // Cost: O(m), m = classes in the MRO of `class`.
    pub(crate) fn describe_attr_cell(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        class: &str,
        attr: &str,
    ) {
        let ty = self.attr_container_type_constraint(class, attr);
        self.register_attr_cell_constraint(cell, class, attr, ty.as_deref());
        self.register_attr_cell_default(cell, class, attr);
    }

    /// Give the cell promoted from `$!attr` of `class` the attribute's type
    /// and `where` clause, and its name for the message of a refused store.
    // Cost: O(m), m = classes in the MRO of `class`.
    fn register_attr_cell_constraint(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        class: &str,
        attr: &str,
        type_constraint: Option<&str>,
    ) {
        // The registry keeps the `:D` / `:U` of the declaration apart.
        let ty = type_constraint.map(|tc| self.attribute_reported_constraint(class, attr, tc));
        let ty = ty.as_deref().filter(|tc| !matches!(*tc, "Mu" | "Any"));
        let name = || format!("$!{attr}");
        if let Some((pred, scope)) = self.class_attr_where_constraint(class, attr, '$') {
            let check = crate::value::CellWhere {
                pred,
                package: scope.package,
                unit: scope.unit,
            };
            crate::value::register_container_where(cell, ty.unwrap_or("Any"), Some(&name()), check);
        } else if let Some(ty) = ty {
            crate::value::register_container_constraint_named(cell, ty, &name());
        }
    }

    /// [`Self::try_promote_attr_container_named`] for a `self` that is a
    /// mixin over a non-instance value: the role attribute `attr`'s cell in
    /// the mixin's role storage, found as a read or write of `$!attr` finds
    /// it ([`Self::with_self_attr`]), promoted to its shared `ContainerRef`.
    /// An rw argument or a `:=` bind then holds the attribute's container,
    /// as it does for an instance's attribute (#20926).
    // Cost: O(1) attribute map probes, plus the mixin layer walk
    // `with_self_attr` makes when no method names the owner.
    fn promote_mixin_attr_container(&mut self, base: &Value, attr: &str) -> Option<Value> {
        let bare = crate::symbol::Symbol::intern(attr);
        let (attributes, current, key) =
            self.with_self_attr(base, None, bare, true, '$', |attributes, map, key| {
                (attributes.clone(), map.get(key).cloned(), key)
            })?;
        let owner = self
            .attr_access_owner(None)
            .0
            .map(|owner| owner.resolve().to_string());
        let ty = owner.as_deref().and_then(|owner| {
            let ty = self.get_attr_type_constraint(owner, attr)?;
            Some(self.types.with_role_attr_smiley(owner, attr, &ty))
        });
        self.promote_role_attr_cell((attributes, key), current?, (owner, ty), attr)
    }

    /// The container of the public `is rw` attribute `method` that a role mixed
    /// into `target` declares (`my $o = 5 but R; my $z := $o.a`, #24496).
    // Cost: O(r * a), r = mixed-in roles, a = their attributes.
    pub(super) fn mixin_accessor_container(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Value> {
        let ValueView::Mixin(_, mixins) = target.view() else {
            return None;
        };
        // A type object's accessor is refused where it is called.
        if super::vm_type_object_attributes::is_mixed_in_type_object(target) {
            return None;
        }
        let (role, attr) = self.types.mixin_public_attr(mixins, method)?;
        if !attr.is_rw || matches!(attr.sigil, '@' | '%') {
            return None;
        }
        // A method the role writes itself answers in the accessor's place.
        if self.types.role_or_parent_has_method(&role, method) {
            return None;
        }
        let ty = crate::runtime::types::mixed_in_constraint(&attr, Some(mixins))
            .map(|ty| self.types.with_role_attr_smiley(&role, method, &ty));
        let bare = crate::symbol::Symbol::intern(method);
        let (attributes, key) = self.mixin_role_attr_by_name(target, bare)?;
        let current = attributes.as_map().get(key).cloned()?;
        if current.is_proxy_value() {
            return Some(current);
        }
        self.promote_role_attr_cell((attributes, key), current, (Some(role), ty), method)
    }

    /// Promote the slot `key` of a mixin's role storage, which holds
    /// `current`, to the container of the attribute `attr`. `owner` and `ty`
    /// are the role that declares it and the declared type.
    // Cost: O(1), plus evaluating the role's default expression once.
    fn promote_role_attr_cell(
        &mut self,
        (attributes, key): (
            crate::gc::Gc<crate::value::InstanceAttrs>,
            crate::symbol::Symbol,
        ),
        current: Value,
        (owner, ty): (Option<String>, Option<String>),
        attr: &str,
    ) -> Option<Value> {
        if is_its_own_container(&current) {
            return None;
        }
        if let ValueView::ContainerRef(cell) = current.view()
            && !current.container_ref_is_itemized()
            && Self::cell_binds_a_non_scalar(&cell)
        {
            return None;
        }
        let already_cell = current.is_container_ref() && !current.container_ref_is_itemized();
        let cell_val = attributes.promote_attr_to_rw_result(key);
        // The declaring role's type and `is default` travel with a fresh
        // cell, as for an instance's attribute.
        if !already_cell
            && let ValueView::ContainerRef(cell) = cell_val.view()
            && let Some(owner) = owner
        {
            if let Some(tc) = ty
                && !matches!(tc.as_str(), "Mu" | "Any")
            {
                crate::value::register_container_constraint_named(&cell, &tc, &format!("$!{attr}"));
            }
            // A role is no class, so its declaration is read directly
            // rather than up an MRO (`register_attr_cell_default`).
            if cell.default_value().is_none()
                && let Some(def) = self.role_attr_cell_default(&owner, attr)
            {
                cell.set_default(def);
            }
        }
        Some(cell_val)
    }

    /// The `is default(...)` of attribute `attr` that `owner` declares: a
    /// class's evaluated default, or a role's deferred expression (a role
    /// mixed into a routine has no consuming class to copy it onto,
    /// `registration_class_compose.rs`), evaluated now.
    // Cost: O(1) registry probes, plus evaluating a role's default expression.
    pub(crate) fn role_attr_cell_default(&mut self, owner: &str, attr: &str) -> Option<Value> {
        if let Some(def) = self.class_attribute_default_with_role_fallback(owner, attr) {
            return Some(def);
        }
        let arg = self
            .types
            .registry()
            .role_attribute_default_exprs
            .get(&(owner.to_string(), attr.to_string()))
            .cloned()?;
        self.eval_decl_trait_arg(&arg).ok()
    }

    /// Whether the attribute cell `cell` holds a `:=` binding to something
    /// that is not a Scalar container: a value bound straight in (a readonly
    /// binding cell, `$!v := 42` / `$!v := Int`), or a non-itemized Array or
    /// Hash, which is its own container (`$!v := @a`). An assignment stores an
    /// itemized aggregate instead, and a bind to another scalar variable
    /// shares that variable's writable cell; both keep their Scalar.
    // Cost: O(1), one cell lock.
    pub(crate) fn cell_binds_a_non_scalar(
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
    ) -> bool {
        if matches!(
            cell.readonly_kind(),
            Some(crate::ast::ReadonlyKind::Immutable | crate::ast::ReadonlyKind::TypeObject)
        ) {
            return true;
        }
        let inner = cell
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        match inner.view() {
            ValueView::Array(..) | ValueView::Hash(_) => is_its_own_container(&inner),
            _ => false,
        }
    }

    /// Give an attribute's promoted cell the attribute's `is default(...)`,
    /// searched up `class_name`'s MRO, so a `Nil` stored through the cell
    /// resets to it (`cell_nil_reset_value`). A cell that already has one keeps
    /// it.
    // Cost: O(m), m = the class's MRO length.
    fn register_attr_cell_default(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        class_name: &str,
        attr: &str,
    ) {
        if cell.default_value().is_some() {
            return;
        }
        for cn in self.types.class_mro(class_name).iter() {
            if let Some(def) = self.class_attribute_default_with_role_fallback(cn.as_str(), attr) {
                cell.set_default(def);
                return;
            }
            if self.class_declares_attr(cn.as_str(), attr, '$') {
                return;
            }
        }
    }

    /// Whether `class` itself, not a parent, declares the attribute `attr`.
    // Cost: O(a), a = attributes `class` declares.
    fn class_declares_attr(&self, class: &str, attr: &str, sigil: char) -> bool {
        self.types.registry().classes.get(class).is_some_and(|def| {
            def.attributes
                .iter()
                .any(|a| a.name == attr && a.sigil == sigil)
        })
    }

    /// The declared type of attribute `attr` on `class_name`, searched up the
    /// MRO. Unlike `rw_accessor_type_constraint` this does not require a public
    /// `is rw` accessor: an `is rw` *method* may expose a private-only
    /// attribute, and its constraint must still travel with the container.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn attr_container_type_constraint(
        &mut self,
        class_name: &str,
        attr: &str,
    ) -> Option<String> {
        for cn in self.types.class_mro(class_name).iter() {
            if let Some(tc) = self.get_attr_type_constraint(cn.as_str(), attr) {
                return Some(tc);
            }
            // An untyped `$!v` is not checked against a parent's `Int $!v`.
            if self.class_declares_attr(cn.as_str(), attr, '$') {
                return None;
            }
        }
        None
    }

    /// Whether the scalar attribute `$!attr` of `class` declares nothing its
    /// cell would carry: no type, no `where` clause and no `is default`.
    // Cost: O(m), m = classes in the MRO of `class`.
    pub(super) fn attr_cell_carries_nothing(&mut self, class: &str, attr: &str) -> bool {
        let ty = self.attr_container_type_constraint(class, attr);
        ty.is_none_or(|ty| matches!(ty.as_str(), "Mu" | "Any"))
            && self.class_attr_where_constraint(class, attr, '$').is_none()
            && !self.types.class_mro(class).iter().any(|cn| {
                self.types
                    .class_attribute_default(cn.as_str(), attr)
                    .is_some()
                    || self
                        .types
                        .registry()
                        .class_attribute_default_exprs
                        .get(cn.as_str(), attr)
                        .is_some()
            })
    }

    /// The container a public auto-accessor hands back when its caller asked
    /// for one (`MarkAccessorRefContext`: a `:=` bind RHS, a `.VAR` chain, an
    /// `is rw` routine's tail, or a wrapped accessor's terminal reached from
    /// such a context): `method`'s attribute slot on the instance `target`,
    /// promoted to its shared `ContainerRef` cell.
    ///
    /// This is the one want-ref consumer for an auto-accessor, shared by the
    /// VM fast path (`try_fast_accessor_read`) and the wrap-chain terminal
    /// (`DeferralEntry::Accessor`), so every route to the attribute names the
    /// same cell.
    ///
    /// Declines (`None`) unless `method` is a public `is rw` accessor of a
    /// present slot that is not an aggregate of its own: raku returns the decontainerized value of a
    /// read-only accessor, and an `@`/`%` value is already a shared container
    /// whose type metadata the aggregate accessor path carries.
    // Cost: O(a + m), a = the class's attributes, m = its MRO length (the
    // rw/type-constraint lookup); the slot probe and promotion are O(1).
    pub(crate) fn rw_accessor_container(
        &mut self,
        target: &Value,
        class_name: &str,
        method: &str,
    ) -> Option<Value> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        let priv_key = format!("{}!", method);
        let (key, current) = {
            let map = attributes.as_map();
            match map.get(method) {
                Some(v) => (method.to_string(), v.clone()),
                None => (priv_key.clone(), map.get(&priv_key)?.clone()),
            }
        };
        // An attribute bound to a `Proxy` has the Proxy as its container. A cell
        // around it would take the later stores, and `STORE` would not run.
        if current.is_proxy_value() {
            return Some(current);
        }
        if is_its_own_container(&current) {
            return None;
        }
        let type_constraint = self.rw_accessor_type_constraint(class_name, method)?;
        // No container: a cell that says so, for a value that reads the same
        // in one.
        let bound = attr_bound_value(&attributes.as_map(), method);
        if let Some(value) = bound {
            let kind = Self::rebound_value_kind(&value)?;
            let sealed = Self::readonly_value_binding(value, kind);
            return sealed.is_container_ref().then_some(sealed);
        }
        // A container that is there already has its rules: those given to it
        // here when it was made, or its own when a `:=` bound it.
        let already_cell = current.is_container_ref() && !current.container_ref_is_itemized();
        let cell_val = attributes.promote_attr_to_container(key.as_str());
        // A typed rw attribute's constraint travels with the cell, so a later
        // write through the container (`$ref = v`, `f() = v`) type-checks
        // exactly like `$obj.x = v` does.
        if !already_cell && let ValueView::ContainerRef(cell) = cell_val.view() {
            self.register_attr_cell_constraint(
                &cell,
                class_name,
                method,
                type_constraint.as_deref(),
            );
            self.register_attr_cell_default(&cell, class_name, method);
        }
        if let Some(msg) = self.types.deprecated_accessor_message(class_name, method) {
            self.check_deprecation_for_method(method, class_name, &msg);
        }
        Some(cell_val)
    }
}
