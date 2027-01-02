use super::vm_type_object_attributes::is_mixed_in_type_object;
use super::*;
use crate::meta_ns::MetaNs;
use std::cell::RefCell;

/// The qualified private-attribute keys of one `(owner, bare, sigil)`:
/// `Owner\0<sigil>bare` (only present for a sigil-colliding attribute) and
/// `Owner\0bare` (a private attribute declared in both a parent and a child).
#[derive(Clone, Copy)]
pub(super) struct QualifiedAttrKeys {
    pub(super) with_sigil: crate::symbol::Symbol,
    pub(super) plain: crate::symbol::Symbol,
}

/// The containers a `$!attr := VALUE` lets go of ahead of the store.
pub(super) struct LeftAttrCell {
    /// The one the local slot held.
    slot: Option<Value>,
    /// The one the attribute held, with its place.
    attribute: Option<(
        crate::gc::Gc<crate::value::InstanceAttrs>,
        crate::symbol::Symbol,
        Value,
    )>,
}

thread_local! {
    /// Memo of [`QualifiedAttrKeys`] per `(owner, bare, sigil)`. The keys are a
    /// pure function of three interned names, but building them meant
    /// assembling a string and interning it (a string hash plus a table probe)
    /// twice on every private `$!x` access (ADR-0121 D1).
    static QUALIFIED_ATTR_KEYS: RefCell<
        rustc_hash::FxHashMap<(crate::symbol::Symbol, crate::symbol::Symbol, char), QualifiedAttrKeys>,
    > = RefCell::new(rustc_hash::FxHashMap::default());
    /// Memo of the sigil-prefixed storage key (`%bare`) per `(bare, sigil)`,
    /// for the same reason: it used to be a `format!` plus an intern per miss.
    static SIGIL_ATTR_KEYS: RefCell<
        rustc_hash::FxHashMap<(crate::symbol::Symbol, char), crate::symbol::Symbol>,
    > = RefCell::new(rustc_hash::FxHashMap::default());
}

impl Interpreter {
    /// Assign a single value into a stack-computed Hash/Array `target` at `key`
    /// via interior mutation, writing through an existing `:=`-bound
    /// `ContainerRef` cell. Used by junction/slice autothreading in the generic
    /// index-assign op, where the target is a resolved inner container reached
    /// through a nested subscript (`%h<x>{...}`).
    pub(crate) fn assign_into_computed_target(
        &self,
        target: &Value,
        key: &Value,
        val: Value,
    ) -> Result<(), RuntimeError> {
        match target.view() {
            ValueView::Hash(arc) => {
                let (k, key_object) = Self::hash_store_key(&arc, key);
                // SAFETY: aliased in-place mutation of a shared hash; see
                // `gc_contents_mut`. No live borrow into the map.
                let hd = unsafe { crate::value::gc_contents_mut(&arc) };
                crate::vm::vm_object_hash_path::record_key_object(hd, &k, key_object);
                Value::hash_insert_through(&mut hd.map, k, val);
            }
            ValueView::Array(arc, _) => {
                if let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(key) {
                    // SAFETY: aliased in-place mutation of a shared array; see
                    // `gc_contents_mut`.
                    let data = unsafe { crate::value::gc_contents_mut(&arc) };
                    let old_len = data.items().len();
                    // ADR-0049 slice 5: fill skipped slots with the standard
                    // `Package("Any")` gap marker (matching every other
                    // autoviv-resize call site) instead of a raw `Value::NIL`
                    // -- `Nil` is no longer a hole sentinel, only
                    // `ArrayData::initialized` is.
                    Self::autoviv_grow(data, i + 1, Self::native_fill_for_constraint(None))?;
                    data.assign_elem_through_raw(i, val);
                    // Materialize the "all present" range (`None` means every
                    // in-range index exists) before recording `i` as present,
                    // so a skipped intermediate slot from the resize above is
                    // correctly left OUT and reads as a gap via `hole_at`.
                    data.initialized
                        .get_or_insert_with(|| (0..old_len).collect())
                        .insert(i);
                }
            }
            _ => {}
        }
        Ok(())
    }

    /// Phase 2 phantom-entry: materialize a missing-key `:=` bind on the first
    /// write through the bound variable. A local holding a `HashEntryRef` deferred
    /// token (single missing key `$e := %m<solo>`, or a multi-key path
    /// `$d := %k<p><q>`) is converted into a shared `ContainerRef` cell: the path
    /// is walk-created (`hash_entry_terminal`) and the cell is installed at the
    /// terminal hash entry, and the local is replaced with the same cell. After
    /// this the bound var and the hash entry alias bidirectionally — the old
    /// plain-value materialization lost the alias so a later cross-write was not
    /// observed (the case-C bug). Returns `true` when it handled `idx`; the
    /// deferred token is unchanged until first write, so `:exists` and pre-write
    /// reads keep their lazy semantics.
    pub(super) fn materialize_bound_slot_to_cell(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        val: Value,
    ) -> Result<bool, RuntimeError> {
        let cell = if matches!(self.locals[idx].view(), ValueView::HashEntryRef { .. }) {
            let token = self.locals[idx].clone();
            // Walk-create the deferred path (single key for `$e := %m<solo>`,
            // multi-key for `$d := %k<p><q>`) and install the shared cell at
            // the terminal entry so the bound var and the hash entry alias
            // bidirectionally afterwards.
            let Some(terminal) = self.entry_terminal(&token)? else {
                return Ok(false);
            };
            self.materialize_entry_cell(&terminal, val)?
        } else {
            return Ok(false);
        };
        self.rebind_slot_to_cell(code, idx, Value::container_ref(cell));
        Ok(true)
    }

    /// Make local `idx`, bound to an element, stand for that element's
    /// container `cell_val`.
    // Cost: O(1), one env store; plus O(c) for a chain of c aliases.
    pub(super) fn rebind_slot_to_cell(&mut self, code: &CompiledCode, idx: usize, cell_val: Value) {
        self.locals[idx] = cell_val.clone();
        self.flush_local_to_env(code, idx);
        // A `:=` bind also registers a sigilless alias (`__mutsu_sigilless_alias::$x`
        // -> `__mutsu_bind_index_ref_N`), and the env-centric element-assign
        // handlers redirect through it before they look at anything else. That
        // alias target still held the pre-materialization value, so a SECOND
        // write through the bound variable (`$x = ['a']; $x[1] = 'b'`) found no
        // container there, autovivified a fresh one, and silently detached from
        // the hash entry. Point the alias at the cell too.
        if let Some(name) = code.locals.get(idx).cloned() {
            let root = self.resolve_alias_root(&name);
            if root != name {
                self.set_env_with_main_alias(&root, cell_val);
            }
        }
    }

    // --- Phase 3 Stage 2: scalar instance attributes as cell-direct (slice 1) ---
    //
    // For scalar attribute-twigil locals (`$!x` -> `!x`, `$.x` -> `.x`) the
    // instance's shared attribute cell is the single source of truth. Reads come
    // straight from the cell (so a mutation made in a nested method frame is
    // visible to the caller — the cross-frame bug), and every write mirrors the
    // local back into the cell. This lets the scalar writeback be dropped
    // (`writeback_attributes*` skip scalar attrs). Array/hash attributes still
    // use the materialize+writeback path for now (later slices).

    /// If `name` is an attribute-twigil local — scalar (`!x`/`.x`), array
    /// (`@!x`/`@.x`) or hash (`%!x`/`%.x`) — return `(bare attribute name,
    /// is_private)`. Excludes special vars (`!`, `.`) and internal names. The
    /// cell stores attributes under the bare name, so all six twigil forms of an
    /// attribute resolve to the same cell slot.
    pub(crate) fn attr_twigil_base(name: &str) -> Option<(&str, bool)> {
        crate::value::attr_twigil_base(name)
    }

    /// Pick the cell key actually present in `map` for the attribute `(bare,
    /// is_private)`, preferring the method owner class's qualified private key
    /// when present (Parent/Child same-named `$!priv` disambiguation), matching
    /// the order used when method frames materialize attributes. `None` when the
    /// attribute does not exist in the cell. `owner` is the running method's
    /// owner (the top of the method-class stack).
    // Cost: O(1): at most four hash probes of the attribute map.
    pub(crate) fn attr_key_in_map(
        owner: Option<crate::symbol::Symbol>,
        bare: crate::symbol::Symbol,
        is_private: bool,
        sigil: char,
        map: &crate::value::AttrMap,
    ) -> Option<crate::symbol::Symbol> {
        if is_private && let Some(owner) = owner {
            let keys = qualified_attr_keys(owner, bare, sigil);
            if map.contains_key(keys.with_sigil) {
                return Some(keys.with_sigil);
            }
            if map.contains_key(keys.plain) {
                return Some(keys.plain);
            }
        }
        // A sigil-colliding declaration (`has %!d; has $.d`) stores every
        // declaration but the public one under `<sigil>bare`, so that key
        // must be tried before the bare key (the public declaration's).
        let sigil_key = sigil_attr_key(bare, sigil);
        if map.contains_key(sigil_key) {
            Some(sigil_key)
        } else {
            map.contains_key(bare).then_some(bare)
        }
    }

    /// `self` for an attribute access made by `code`'s frame. A method body's
    /// invocant is its first local slot (`self`), so reading it from there
    /// skips the by-name env resolution (`get_env_self`), which walks the
    /// unit-scope, package and module-lexical redirects before the env probe on
    /// every access. Any other frame -- a closure or a nested block inside the
    /// method, a sub, the mainline -- and a slot that does not hold an
    /// object, resolves it by name as before.
    // Cost: O(1) for a method body; get_env_self's cost otherwise.
    pub(super) fn attr_access_self(&self, code: &CompiledCode) -> Option<Value> {
        if is_method_body(code)
            && let Some(v) = self.locals.first()
            && (v.is_instance_view_value()
                || v.is_mixin_value()
                || v.is_container_ref()
                || v.is_proxy_value())
        {
            return Some(v.clone());
        }
        self.get_env_self()
    }

    /// The inner instance's shared attribute cell for a `self` value, unwrapping a
    /// `Mixin` (runtime `$obj does Role`) to the wrapped instance. The
    /// Mixin's inner value is held in a shared `Arc`, and the instance's own cell is
    /// an `Arc<RwLock>` — so a write through this reference persists back to the
    /// caller's Mixin (it shares the same inner instance). A `ContainerRef` is read
    /// through: `$outer := self` rewrites the frame's `self` into the bind's shared
    /// cell, and attribute writes after that bind must still reach the instance
    /// (t/bind-self-attr-write.t). A `Proxy` subclass instance answers its
    /// attribute cell. Returns `None` for a type object / non-instance.
    ///
    /// The unwrap is iterative and bounded, and each `ContainerRef` level is
    /// cloned out via `deref_container` so NO cell lock is held while looking at
    /// the next level — a recursive deref inside `with_deref` would hold the
    /// Mutex across levels, turning a pathological cell cycle into a same-thread
    /// re-lock (deadlock) or unbounded stack growth. A chain deeper than the cap
    /// yields `None`, exactly like a non-instance.
    pub(crate) fn self_instance_attrs(
        val: &Value,
    ) -> Option<crate::gc::Gc<crate::value::InstanceAttrs>> {
        let mut cur: Option<Value> = None;
        for _ in 0..8 {
            let v = cur.as_ref().unwrap_or(val);
            // The common receiver, answered without the general view.
            if let Some(instance) = v.as_instance() {
                return Some(instance.attributes.clone());
            }
            let next = match v.view() {
                ValueView::Instance { attributes, .. } => return Some(attributes.clone()),
                // A `Proxy` subclass instance carries its attributes in the
                // same kind of cell (#14259).
                ValueView::Proxy {
                    subclass: Some((_, attributes)),
                    ..
                } => return Some(attributes.clone()),
                ValueView::Mixin(inner, _) => Value::clone(inner),
                ValueView::ContainerRef(_) => v.deref_container(),
                _ => return None,
            };
            cur = Some(next);
        }
        None
    }

    /// The key under which the role `owner`, mixed into `val`, keeps its
    /// attribute `bare` in [`Self::method_attr_cell`].
    // Cost: O(m), m = mixin layers of `val`.
    pub(crate) fn role_attr_key(
        val: &Value,
        owner: &str,
        bare: crate::symbol::Symbol,
    ) -> Option<crate::symbol::Symbol> {
        role_attr_key_in_mixin(val, owner, bare)
    }

    /// Return the attribute stores visible to a method, in lookup order. A
    /// role method on a Mixin owns the Mixin's role cell; attributes not found
    /// there fall through to the wrapped instance cell. Methods owned by the
    /// wrapped class see the ordinary instance cell only.
    pub(crate) fn method_attr_cells(
        &self,
        val: &Value,
        owner: &str,
    ) -> (
        Option<crate::gc::Gc<crate::value::InstanceAttrs>>,
        Option<crate::gc::Gc<crate::value::InstanceAttrs>>,
    ) {
        method_attr_cells_for(val, owner, self.types.is_role(owner))
    }

    /// Select the primary live attribute cell for a resolved method owner.
    /// Per-key reads and writes additionally fall through from a role cell to
    /// the wrapped instance cell.
    pub(crate) fn method_attr_cell(
        &self,
        val: &Value,
        owner: &str,
    ) -> Option<crate::gc::Gc<crate::value::InstanceAttrs>> {
        let (role, inner) = self.method_attr_cells(val, owner);
        role.or(inner)
    }

    /// Read a scalar attribute straight from `self`'s shared cell. `Some` only
    /// when `name` is a scalar attr-twigil, `self` is a concrete instance (or a
    /// Mixin wrapping one), and the attribute exists in the cell.
    pub(crate) fn read_self_attr_cell(&self, name: &str) -> Option<Value> {
        let (bare, is_private) = Self::attr_twigil_base(name)?;
        let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
        self.read_attr_cell_by_key(
            self.get_env_self(),
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            sigil,
        )
    }

    /// Slot form of [`Self::read_self_attr_cell`]: the attribute `Symbol` comes
    /// pre-resolved from the chunk's local-slot table, so the hot `$!x` / `$.x`
    /// read parses no twigil, interns no string and allocates nothing. `None` for
    /// a slot that is no attribute's.
    pub(super) fn read_self_attr_cell_slot(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> Option<Value> {
        match code.local_attr_key(idx) {
            Some((bare, is_private, sigil)) => {
                let self_val = self.attr_access_self(code);
                if let Some(sv) = &self_val
                    && let Some(v) = self.read_attr_site_cached(code, idx, sv)
                {
                    return Some(v);
                }
                self.read_attr_cell_by_key(self_val, Some((code, idx)), bare, is_private, sigil)
            }
            None => None,
        }
    }

    /// The `of`-type constraint of the container the scalar attribute `name`
    /// of the current `self` is bound to (`$!val := $container`, or a clone of
    /// an attribute's `auto_viv_container`): a store through the attribute
    /// writes that container, so it enforces the container's own type, not the
    /// attribute's declared one (`has Mu $!val`).
    // Cost: O(m) as `with_self_attr`, plus one attribute probe.
    pub(crate) fn self_attr_bound_cell_constraint(&self, name: &str) -> Option<String> {
        if name.starts_with(['@', '%']) {
            return None;
        }
        let (bare, is_private) = Self::attr_twigil_base(name)?;
        let self_val = self.get_env_self()?;
        self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            '$',
            |_, map, key| match map.get(key.as_str()).map(Value::view) {
                Some(ValueView::ContainerRef(cell)) => {
                    crate::value::lookup_container_constraint(&cell)
                }
                _ => None,
            },
        )
        .flatten()
    }

    /// Resolve the attribute `(bare, is_private, sigil)` against `self_val`'s
    /// live cells for the running method -- a role method on a Mixin looks in
    /// the Mixin's role cell first, then everything falls through to the
    /// wrapped instance cell -- and hand `f` the cell, its map (under the read
    /// guard) and the key the attribute is stored under. `None` when neither
    /// cell holds it. The one resolution the read, write and in-place append
    /// paths share.
    // Cost: O(m), m = mixin layers of `self_val` (bounded by 8); O(1) for a
    // plain instance: a few attribute-map probes, no registry access.
    pub(crate) fn with_self_attr<R>(
        &self,
        self_val: &Value,
        site: Option<(&CompiledCode, usize)>,
        bare: crate::symbol::Symbol,
        is_private: bool,
        sigil: char,
        f: impl FnOnce(
            &crate::gc::Gc<crate::value::InstanceAttrs>,
            &crate::value::AttrMap,
            crate::symbol::Symbol,
        ) -> R,
    ) -> Option<R> {
        // The attributes of a role mixed into a type object are declarations.
        if self_val.is_mixin_value() && is_mixed_in_type_object(self_val) {
            return None;
        }
        let (owner, owner_is_role) = self.attr_access_owner(site);
        let owner_str = owner.map_or("", |o| o.as_str());
        let (role_cell, inner_cell) = method_attr_cells_for(self_val, owner_str, owner_is_role);
        if let Some(attributes) = role_cell {
            let map = attributes.as_map();
            let key = role_attr_key_in_mixin(self_val, owner_str, bare)
                .filter(|key| map.contains_key(*key))
                .or_else(|| Self::attr_key_in_map(owner, bare, is_private, sigil, &map));
            if let Some(key) = key {
                return Some(f(&attributes, &map, key));
            }
        }
        // With no method on the dispatch stack to name the owner (a closure a
        // role method made, run after it returned), the role cell is the store
        // of record for the role's attribute: the wrapped instance's entry of
        // the same name, if any, is only the construction seed (`R.new` puns
        // the role into a class instance whose cell kept the seed).
        if owner_str.is_empty()
            && let Some((attributes, key)) = self.mixin_role_attr_by_name(self_val, bare)
        {
            let map = attributes.as_map();
            return Some(f(&attributes, &map, key));
        }
        if let Some(attributes) = inner_cell {
            let map = attributes.as_map();
            // A role-owned access on an instance reblessed into a mixin type
            // reads the copy of the level that composed the role.
            let owner = if is_private {
                self.private_attr_owner_in(self_val, owner, owner_is_role, bare, sigil, &map)
            } else {
                owner
            };
            if let Some(key) = Self::attr_key_in_map(owner, bare, is_private, sigil, &map) {
                if let Some((code, idx)) = site {
                    crate::vm::vm_attr_site::fill_attr_site(code, idx, &map, key, bare, is_private);
                }
                return Some(f(&attributes, &map, key));
            }
        }
        // A closure a role method made, run after that method returned, has no
        // role method on the dispatch stack to name the owner, yet its `$!x`
        // is still the role's attribute (`method mk { -> { $!x } }` on a
        // routine or value the role was mixed into; upstream NativeCall's
        // replacement body reads `$!arity` this way, #11203). Find the
        // attribute in whichever mixed-in role layer stores it.
        if let Some((attributes, key)) = self.mixin_role_attr_by_name(self_val, bare) {
            let map = attributes.as_map();
            return Some(f(&attributes, &map, key));
        }
        None
    }

    /// The role cell and key that store the role attribute `bare` in one of
    /// `val`'s mixin layers, searched outermost first; `None` when no layer
    /// has it.
    ///
    /// A layer composing several roles seeds each role attribute under every
    /// one of its roles (`MixinOverrides::seed_missing_attributes` cannot tell
    /// which role declared it), while a role method writes only its own
    /// role's key. So the key of the role that *declares* `bare` is the store
    /// of record; the other spellings are stale seeds, and picking one of them
    /// by hash order made the read nondeterministic.
    // Cost: O(m * (r log r + a)), m = mixin layers (bounded by 8), r = roles
    // composed in a layer, a = attributes stored in a layer's role cell.
    // Taken only when the dispatch stack names no owner that holds the
    // attribute.
    pub(super) fn mixin_role_attr_by_name(
        &self,
        val: &Value,
        bare: crate::symbol::Symbol,
    ) -> Option<(
        crate::gc::Gc<crate::value::InstanceAttrs>,
        crate::symbol::Symbol,
    )> {
        let suffix = format!("\0{}", bare.as_str());
        let package = self.current_package();
        let mut current = val.clone();
        for _ in 0..8 {
            match current.view() {
                ValueView::Mixin(inner_value, mixins) => {
                    let cell = mixins.attributes().clone();
                    let mut declaring: Vec<&str> = mixins
                        .keys()
                        .filter_map(|key| key.strip_prefix(MetaNs::Role.prefix()))
                        .filter(|role| {
                            self.types
                                .mixin_role_declares_attr(mixins, role, bare.as_str())
                        })
                        .filter(|role| {
                            cell.as_map()
                                .contains_key(mixins.role_attribute_key(role, bare.as_str()))
                        })
                        .collect();
                    // Two roles may each declare an attribute of that name;
                    // the code running is the closure's own role's, so its
                    // package decides, then the name order (never hash
                    // order).
                    declaring.sort_unstable();
                    let declared = declaring
                        .iter()
                        .find(|role| **role == package)
                        .or(declaring.first())
                        .map(|role| mixins.role_attribute_key(role, bare.as_str()));
                    let key = declared.or_else(|| {
                        let map = cell.as_map();
                        let mut found: Vec<_> = map
                            .keys()
                            .copied()
                            .filter(|k| {
                                let k = k.as_str();
                                k.starts_with("__mutsu_role_attr__\0")
                                    && k.ends_with(suffix.as_str())
                            })
                            .collect();
                        // No declaring role is known: still answer the same way
                        // on every run.
                        found.sort_by(|a, b| a.as_str().cmp(b.as_str()));
                        found.first().copied()
                    });
                    // Pre-cell storage keeps a role attribute under its bare name.
                    let key = key.or_else(|| cell.as_map().contains_key(bare).then_some(bare));
                    if let Some(key) = key {
                        return Some((cell, key));
                    }
                    current = inner_value.as_ref().clone();
                }
                ValueView::ContainerRef(_) => current = current.deref_container(),
                _ => return None,
            }
        }
        None
    }

    /// The shared tail of both read paths: resolve `(bare, is_private)` against
    /// `self`'s live cell under a single read guard and clone the value out.
    pub(super) fn read_attr_cell_by_key(
        &self,
        self_val: Option<Value>,
        site: Option<(&CompiledCode, usize)>,
        bare: crate::symbol::Symbol,
        is_private: bool,
        sigil: char,
    ) -> Option<Value> {
        if let Some(self_val) = self_val
            && let Some(found) =
                self.with_self_attr(&self_val, site, bare, is_private, sigil, |_, map, key| {
                    map.get_vivify(key).map(|v| v.deref_container())
                })
        {
            return found;
        }
        self.types.read_class_level_attr_cell(bare, is_private)
    }

    /// The raw word `self`'s scalar attribute at local slot `idx` holds -- the
    /// bound container itself, not its contents -- or `None` when the slot is
    /// not an instance attribute of the current `self`.
    // Cost: O(m), m = mixin layers of `self` (one keyed slot probe each).
    pub(super) fn read_self_attr_raw_slot(&self, code: &CompiledCode, idx: usize) -> Option<Value> {
        let (bare, is_private, sigil) = code.local_attr_key(idx)?;
        let self_val = self.attr_access_self(code)?;
        self.with_self_attr(
            &self_val,
            Some((code, idx)),
            bare,
            is_private,
            sigil,
            |_, map, key| map.get_vivify(key).cloned(),
        )
        .flatten()
    }

    /// Rakudo parity (weird-errors.t test 29): reading a private attribute
    /// (`$!x`) on a concrete invocant whose class neither carries the attribute
    /// in its cell nor declares it anywhere in its MRO throws the P6opaque
    /// no-such-attribute error instead of yielding Nil — e.g. an
    /// `our method foo(Parent:)` reading a Child-only `$!x`, called with a
    /// Parent instance. `None` when the read may legally fall through: no
    /// `self` in scope, a type-object invocant, the attribute present in the
    /// cell, or declared on the instance's class (a seeding gap must not turn
    /// into a spurious throw).
    pub(super) fn missing_private_attr_read_error(&mut self, name: &str) -> Option<RuntimeError> {
        let (bare, is_private) = Self::attr_twigil_base(name)?;
        let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
        if !is_private {
            return None;
        }
        let self_val = self.get_env_self()?;
        let (class_sym, attributes) = instance_class_and_attrs(&self_val)?;
        {
            let map = attributes.as_map();
            if Self::attr_key_in_map(
                self.types.method_class_stack_top_sym(),
                crate::symbol::Symbol::intern(bare),
                true,
                sigil,
                &map,
            )
            .is_some()
            {
                return None;
            }
        }
        let class_name = class_sym.as_str();
        if self.types.class_declares_attribute(class_name, bare) {
            return None;
        }
        let owner = self
            .types
            .method_class_stack_top_str()
            .unwrap_or(class_name)
            .to_string();
        Some(RuntimeError::new(format!(
            "P6opaque: no such attribute '$!{bare}' on type {owner} in a {class_name} when trying to get a value"
        )))
    }

    /// Skip mirroring slot values that keep their legacy handling (`:=` bindings,
    /// Proxy accessors, hash/array slot refs, deferred hash access).
    pub(crate) fn is_non_mirrorable_attr_value(val: &Value) -> bool {
        matches!(
            val.view(),
            ValueView::ContainerRef(_) | ValueView::Proxy { .. } | ValueView::HashEntryRef { .. }
        )
    }

    /// Write `val` into `self`'s shared cell for the scalar attribute named
    /// `name` (`!x`/`.x`), resolving the qualified private key when present.
    /// No-op when `name` is not a scalar attr-twigil, `self` is not a concrete
    /// instance, or the attribute does not exist on `self`.
    pub(crate) fn write_self_attr_cell(&self, name: &str, val: Value) {
        let Some((bare, is_private)) = Self::attr_twigil_base(name) else {
            return;
        };
        let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
        self.write_attr_cell_by_key(
            self.get_env_self(),
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            sigil,
            val,
        );
    }

    /// `$!attr := VALUE` seats VALUE itself as the attribute: unless it is a
    /// container (a cell or a Proxy), the attribute stops being a writable
    /// container, which `nqp::isrwcont($!attr)` reports. The state lives on
    /// the instance, so a later method call sees it.
    // Cost: O(1) (one attribute lookup and one map write).
    pub(super) fn note_bound_private_attr(&self, name: &str, val: &Value) {
        self.mark_private_attr_binding(name, !val.is_container_ref() && !val.is_proxy_value());
    }

    /// `$!attr := $param`: a read-only variable hands over its value, whether
    /// or not a closure moved the variable into a cell.
    // Cost: O(1) (one attribute lookup and one map write).
    pub(super) fn note_bound_private_attr_source(&self, name: &str, source: Option<&str>) {
        match source {
            Some(source) if self.name_is_readonly_binding(source) => {
                self.mark_private_attr_binding(name, true);
            }
            Some(_) => self.note_bound_private_attr_container(name),
            None => {}
        }
    }

    /// The verdict of `self`'s attribute `name` (`!y`) bound to a value, for a
    /// place whose slot holds only that value: a closure, or a method after
    /// `$!y .= ...` read it. `None` for an attribute with a container.
    // Cost: O(1), a flag read while no attribute was bound to a value.
    pub(crate) fn attr_bound_decision(
        &self,
        name: &str,
    ) -> Option<crate::vm::vm_check_read_only_binding::FreeVarBinding> {
        if !name.starts_with('!')
            || !crate::vm::vm_rw_attr_container::attr_bound_to_value_possible()
        {
            return None;
        }
        let (bare, true) = Self::attr_twigil_base(name)? else {
            return None;
        };
        let held = self.with_self_attr(
            &self.get_env_self()?,
            None,
            crate::symbol::Symbol::intern(bare),
            true,
            '$',
            // The map of the read guard `with_self_attr` holds: a second read
            // lock deadlocks behind a writer of another thread (#25560).
            |_, map, key| map.get(key).cloned(),
        )??;
        let ValueView::ContainerRef(cell) = held.view() else {
            return None;
        };
        Some(
            crate::vm::vm_check_read_only_binding::FreeVarBinding::Readonly(
                cell.readonly_kind()?,
                cell.load(),
            ),
        )
    }

    /// The readonly kind the source on the stack top gives an attribute that
    /// is bound to its value, and whether the source is known to stand for a
    /// value: a parameter `$v`, or a `\v` that names a whole Array or Hash.
    // Cost: O(1).
    pub(super) fn attr_bind_source_kind(&self) -> (crate::ast::ReadonlyKind, bool) {
        let immutable = crate::ast::ReadonlyKind::Immutable;
        let Some(ValueView::VarRef { name, value, .. }) = self.stack.last().map(Value::view) else {
            return (immutable, false);
        };
        if self.name_is_readonly_binding_for(name.as_str(), Some(name)) {
            let kind = self.lexicals.readonly_kind_sym(name).unwrap_or(immutable);
            return (kind, true);
        }
        let aggregate = name.as_str().starts_with(['\\', '@', '%'])
            && value.with_deref(Self::is_sigilless_assignable_aggregate);
        (immutable, aggregate)
    }

    /// Ahead of `$!attr := VALUE` at local slot `idx`: the slot and the
    /// attribute let go of the container they hold. Others may hold it too (a
    /// Pair made of `$!attr`), and it keeps its value. The answer is what
    /// [`Self::return_to_bound_attr_cell`] needs when the bind is refused.
    // Cost: as one scalar attribute read; O(1) more when it holds a container.
    pub(super) fn leave_bound_attr_cell(
        &mut self,
        code: &CompiledCode,
        idx: usize,
    ) -> LeftAttrCell {
        let release = |slot: &mut Value| {
            let held = match slot.view() {
                ValueView::ContainerRef(cell) => cell.load(),
                _ => return None,
            };
            Some(std::mem::replace(slot, held))
        };
        let mut left = LeftAttrCell {
            slot: self.locals.get_mut(idx).and_then(release),
            attribute: None,
        };
        let Some((bare, true, sigil)) = code.local_attr_key(idx) else {
            return left;
        };
        let Some(self_val) = self.attr_access_self(code) else {
            return left;
        };
        let holder = self.with_self_attr(
            &self_val,
            Some((code, idx)),
            bare,
            true,
            sigil,
            |attributes, map, key| {
                map.get(key)
                    .is_some_and(Value::is_container_ref)
                    .then(|| (attributes.clone(), key))
            },
        );
        if let Some(Some((attributes, key))) = holder {
            left.attribute = attributes
                .with_attr_mut(key, release)
                .flatten()
                .map(|cell| (attributes, key, cell));
        }
        left
    }

    /// After a refused `$!attr := VALUE` at local slot `idx`: the slot and the
    /// attribute hold the container they held before it.
    // Cost: O(1).
    #[cold]
    pub(super) fn return_to_bound_attr_cell(&mut self, idx: usize, left: LeftAttrCell) {
        if let Some(cell) = left.slot
            && let Some(slot) = self.locals.get_mut(idx)
        {
            *slot = cell;
        }
        if let Some((attributes, key, cell)) = left.attribute {
            attributes.with_attr_mut(key, |slot| *slot = cell);
        }
    }

    /// `$!attr := VALUE` through the attribute `name`, already stored: an
    /// attribute without a container keeps its value in a read-only cell, so
    /// an assignment in another method is refused as one in this method is.
    // Cost: O(1) (one attribute lookup and one map write).
    pub(super) fn seat_attr_bound_to_value(
        &self,
        name: &str,
        (kind, by_value): (crate::ast::ReadonlyKind, bool),
    ) {
        let Some((bare, true)) = Self::attr_twigil_base(name) else {
            return;
        };
        if crate::value::attr_twigil_sigil(name).unwrap_or('$') != '$' {
            return;
        }
        let Some(self_val) = self.get_env_self() else {
            return;
        };
        let Some((attributes, key)) = self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            true,
            '$',
            |attributes, _, key| (attributes.clone(), key),
        ) else {
            return;
        };
        if by_value {
            self.mark_private_attr_binding(name, true);
        } else if crate::vm::vm_rw_attr_container::attr_bound_value(&attributes.as_map(), bare)
            .is_none()
        {
            return;
        }
        attributes.with_attr_mut(key, |slot| {
            let held = match slot.view() {
                ValueView::ContainerRef(cell) if by_value => cell.load().into_descalarized(),
                ValueView::ContainerRef(_) => return,
                _ => slot.clone(),
            };
            if matches!(
                held.view(),
                ValueView::Proxy { .. } | ValueView::HashEntryRef { .. }
            ) {
                return;
            }
            *slot = Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly_binding(held, kind),
            ));
        });
    }

    /// Record whether the private `$` attribute `name` is bound to a value.
    // Cost: O(1) (one attribute lookup and one map write).
    fn mark_private_attr_binding(&self, name: &str, bound_value: bool) {
        let Some((bare, true)) = Self::attr_twigil_base(name) else {
            return;
        };
        if crate::value::attr_twigil_sigil(name).unwrap_or('$') != '$' {
            return;
        }
        let Some(self_val) = self.get_env_self() else {
            return;
        };
        let marker = crate::meta_ns::MetaNs::BoundAttr.key_for_str(bare);
        if let Some(attributes) = self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            true,
            '$',
            |attributes, _, _| attributes.clone(),
        ) {
            if bound_value {
                super::vm_rw_attr_container::note_attr_bound_to_value();
                attributes.insert(marker, Value::TRUE);
            } else {
                super::vm_attr_bound_cell::note_attr_bound_to_container();
                attributes.with_map_mut(|map| map.remove(marker));
            }
        }
    }

    /// `$!attr := $var`: the attribute now holds the variable's container, so
    /// the bound-value marker [`Self::note_bound_private_attr`] set for the
    /// stack's bare value is withdrawn.
    // Cost: O(1) (one attribute lookup and one map write).
    pub(super) fn note_bound_private_attr_container(&self, name: &str) {
        let Some((bare, true)) = Self::attr_twigil_base(name) else {
            return;
        };
        let Some(self_val) = self.get_env_self() else {
            return;
        };
        super::vm_attr_bound_cell::note_attr_bound_to_container();
        let marker = crate::meta_ns::MetaNs::BoundAttr.key_for_str(bare);
        if let Some(attributes) = self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            true,
            '$',
            |attributes, _, _| attributes.clone(),
        ) {
            attributes.with_map_mut(|map| map.remove(marker));
        }
    }

    /// The shared tail of both write paths. Unwraps a `Mixin` self to the inner
    /// instance's shared cell so a runtime-`does` mixin method's `$.attr`/`$!attr`
    /// write persists (the cell is an `Arc<RwLock>` shared with the caller's
    /// Mixin). No-op when `self` is not a concrete instance or the attribute does
    /// not exist on it.
    pub(super) fn write_attr_cell_by_key(
        &self,
        self_val: Option<Value>,
        site: Option<(&CompiledCode, usize)>,
        bare: crate::symbol::Symbol,
        is_private: bool,
        sigil: char,
        val: Value,
    ) {
        // The key is resolved under the read guard, which is released before
        // the store takes the write lock.
        let struct_self = self_val.clone();
        if let Some(self_val) = self_val
            && let Some((attributes, key, owns_body)) = self.with_self_attr(
                &self_val,
                site,
                bare,
                is_private,
                sigil,
                |attributes, map, key| {
                    (
                        attributes.clone(),
                        key,
                        crate::runtime::cstruct_body::map_owns_body(map),
                    )
                },
            )
        {
            self.types.record_build_attr_write(&attributes, key);
            if owns_body {
                // An `is repr('CStruct')` object that owns a native body keeps
                // the field in C memory too (ADR-11209).
                attributes.store_through_container(key, val.clone());
                self.cstruct_store_through(&attributes, key, &val);
            } else {
                attributes.store_through_container(key, val);
            }
            return;
        }
        // A struct handle the method entry did not seed: the field lives in C
        // memory (ADR-11209).
        if let Some(struct_self) = struct_self
            && let ValueView::Instance { attributes, .. } = struct_self.view()
            && crate::runtime::cstruct_body::store_unseeded_field(&attributes, bare, &val)
        {
            return;
        }
        // Class-level attribute fallback: see `read_class_level_attr_cell`'s
        // doc comment for why this is the canonical (not a mirrored) store.
        if is_private {
            return;
        }
        let Some(owner) = self.types.method_class_stack_top_str() else {
            return;
        };
        self.types.set_class_level_attr(owner, bare.as_str(), val);
    }

    /// `$!x ~= <Str>` appended in place: `lhs` is the value moved out of the
    /// attribute's local slot, and `self`'s cell for the attribute must hold
    /// the very same string. Under the attribute map's write lock the cell's
    /// reference is dropped, so `lhs` is the buffer's only holder and the
    /// append grows it (amortized O(m)) instead of copying it (#9209); the
    /// result is stored back into the cell and returned for the slot. An
    /// undefined `lhs` (the attribute has no value yet) appends to `''`, when
    /// the cell is undefined as well. Gives
    /// `lhs` back untouched when the cell holds anything else (a promoted
    /// `ContainerRef`, a different value) -- the caller then takes the general
    /// path. Resolves the attribute exactly as [`Self::write_attr_cell_by_key`]
    /// does.
    // Cost: amortized O(m), m = chars of the suffix; O(n + m) when the string
    // is still shared elsewhere (the append copies), n = chars accumulated.
    pub(super) fn append_attr_cell_str_in_place(
        &self,
        bare: crate::symbol::Symbol,
        is_private: bool,
        sigil: char,
        lhs: Value,
        plan: &crate::value::StrAppendPlan<'_>,
    ) -> Result<Value, Value> {
        let Some(self_val) = self.get_env_self() else {
            return Err(lhs);
        };
        let Some((attributes, key)) = self.with_self_attr(
            &self_val,
            None,
            bare,
            is_private,
            sigil,
            |attributes, _, key| (attributes.clone(), key),
        ) else {
            return Err(lhs);
        };
        let mut held = Some(lhs);
        let appended = attributes
            .with_attr_mut(key, |slot| {
                let lhs = held.take()?;
                let undefined =
                    |v: &Value| matches!(v.view(), ValueView::Package(_) | ValueView::Nil);
                let lhs = if matches!(slot.view(), ValueView::Str(_)) && slot.same_binding(&lhs) {
                    lhs
                } else if undefined(slot) && undefined(&lhs) {
                    Value::str(String::new())
                } else {
                    held = Some(lhs);
                    return None;
                };
                *slot = Value::NIL;
                let new_val = lhs.str_appended_nfc(plan);
                *slot = new_val.clone();
                Some(new_val)
            })
            .flatten();
        match appended {
            Some(new_val) => {
                self.types.record_build_attr_write(&attributes, key);
                Ok(new_val)
            }
            None => Err(held.unwrap_or(Value::NIL)),
        }
    }

    /// Mirror the current local slot value into `self`'s shared cell for a scalar
    /// attribute, after the normal write logic has finalized the slot. The
    /// attribute `Symbol` is pre-resolved per chunk, so a non-attribute slot (the
    /// common case) costs one table load and an attribute slot allocates nothing.
    pub(super) fn mirror_attr_local_to_cell(&self, code: &CompiledCode, idx: usize) {
        let Some((bare, is_private, sigil)) = code.local_attr_key(idx) else {
            return;
        };
        // `$!x := $y` leaves `$y`'s container in the slot: the attribute is now
        // that container, so seat the same cell in `self` (not a copy of what
        // it holds) -- otherwise `self.x` inside this method still reads the
        // old container until the method returns.
        // A `Proxy` is a container too (`$!x := Proxy.new(...)`): it is seated
        // as the attribute, so reads FETCH and writes STORE, instead of being
        // dropped as non-mirrorable.
        if matches!(
            self.locals[idx].view(),
            ValueView::ContainerRef(_) | ValueView::Proxy { .. }
        ) && sigil == '$'
            && let Some(self_val) = self.attr_access_self(code)
            && self.seat_attr_binding(
                &self_val,
                Some((code, idx)),
                bare,
                is_private,
                self.locals[idx].clone(),
            )
        {
            return;
        }
        if Self::is_non_mirrorable_attr_value(&self.locals[idx]) {
            return;
        }
        let self_val = self.attr_access_self(code);
        let val = match &self_val {
            Some(sv) => {
                match self.write_attr_site_cached(code, idx, sv, self.locals[idx].clone()) {
                    Ok(()) => return,
                    Err(val) => val,
                }
            }
            None => self.locals[idx].clone(),
        };
        self.write_attr_cell_by_key(self_val, Some((code, idx)), bare, is_private, sigil, val);
    }

    /// Seat `cell` (a `ContainerRef` or a `Proxy`) as the scalar attribute
    /// `bare` of `self_val`: the attribute becomes that container, not a copy
    /// of what it holds. `false` when `self_val` has no such attribute.
    // Cost: O(m) as `with_self_attr`, plus one map write.
    fn seat_attr_binding(
        &self,
        self_val: &Value,
        site: Option<(&CompiledCode, usize)>,
        bare: crate::symbol::Symbol,
        is_private: bool,
        cell: Value,
    ) -> bool {
        let Some((attributes, key)) = self.with_self_attr(
            self_val,
            site,
            bare,
            is_private,
            '$',
            |attributes, _, key| (attributes.clone(), key),
        ) else {
            return false;
        };
        // A CStruct that owns a native body keeps what the field is bound
        // to in C memory too (ADR-11209): `$!name := $n` in a method.
        self.cstruct_store_through(&attributes, key, &cell);
        attributes.with_attr_mut(key, |slot| {
            if !slot.same_binding(&cell) {
                *slot = cell;
            }
        });
        true
    }

    /// A `:=` through a name that aliases an attribute: seat the bound container
    /// in `self`'s attribute at bind time, exactly as `$!x := $var` does, so
    /// the instance holds the binding past the method's exit. `twigil` is the
    /// alias's attribute spelling (`!x`). A bound plain value is seated
    /// readonly, as `$!x := VALUE` leaves it.
    // Cost: O(m) as `with_self_attr`, plus one map write.
    /// Returns the readonly cell seated for a bound plain value, which the
    /// caller also stores under the method's own names of the attribute.
    pub(super) fn bind_self_attr_through_alias(&self, twigil: &str, bound: Value) -> Option<Value> {
        let is_container = matches!(
            bound.view(),
            ValueView::ContainerRef(_) | ValueView::Proxy { .. }
        );
        // A bound plain value (`$x := 42`) leaves the attribute without a
        // container, as `$!x := 42` does: seat it in a readonly binding cell
        // and mark the attribute bound, so a later `$x = 5` dies (#18365).
        let seated = if is_container {
            bound.clone()
        } else {
            let kind = crate::runtime::Interpreter::rebound_value_kind(&bound)
                .unwrap_or(crate::ast::ReadonlyKind::Immutable);
            Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly_binding(bound.clone(), kind),
            ))
        };
        let seated_for_names = seated.clone();
        if let Some((bare, is_private)) = Self::attr_twigil_base(twigil)
            && crate::value::attr_twigil_sigil(twigil).unwrap_or('$') == '$'
            && let Some(self_val) = self.get_env_self()
            && self.seat_attr_binding(
                &self_val,
                None,
                crate::symbol::Symbol::intern(bare),
                is_private,
                seated,
            )
        {
            if is_container {
                self.note_bound_private_attr_container(twigil);
                return None;
            }
            self.note_bound_private_attr(twigil, &bound);
            return Some(seated_for_names);
        }
        self.write_self_attr_cell(twigil, bound);
        None
    }

    /// Mirror the finalized value of the variable named `name` into `self`'s
    /// shared cell, for write ops that dispatch by name (e.g. the name-based
    /// `AssignExpr`). Reads the value back from the local slot or env after the
    /// op completed.
    pub(super) fn mirror_attr_value_to_cell_by_name(&self, code: &CompiledCode, name: &str) {
        if Self::attr_twigil_base(name).is_none() {
            return;
        }
        let val = self
            .find_local_slot(code, name)
            .map(|slot| self.locals[slot].clone())
            .or_else(|| self.get_env_with_main_alias(name));
        let Some(val) = val else {
            return;
        };
        // A closure's name is the cell it took the method's copy of the
        // attribute in, which is not the attribute's own container.
        let val = match val.view() {
            ValueView::ContainerRef(cell) if !self.self_attr_holds_cell(name) => cell.load(),
            _ => val,
        };
        if Self::is_non_mirrorable_attr_value(&val) {
            return;
        }
        self.write_self_attr_cell(name, val);
    }

    /// Whether the attribute `name` of `self` holds a cell: a `:=` bound it to
    /// a container.
    // Cost: O(1).
    fn self_attr_holds_cell(&self, name: &str) -> bool {
        let Some(((bare, is_private), self_val)) =
            Self::attr_twigil_base(name).zip(self.get_env_self())
        else {
            return false;
        };
        self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            crate::value::attr_twigil_sigil(name).unwrap_or('$'),
            |_, map, key| {
                map.get(key.as_str())
                    .is_some_and(|v| matches!(v.view(), ValueView::ContainerRef(_)))
            },
        )
        .unwrap_or(false)
    }

    /// Snapshot the env/shared value of an array/hash attribute variable before a
    /// mutating op, so [`Self::mirror_attr_env_to_cell`] can tell a genuine
    /// mutation (env value changed) from a non-mutating method call (`@!a.join`)
    /// on a stale env copy — mirroring the stale copy would clobber a cross-frame
    /// cell mutation. Returns `None` for non-attribute targets (cheap fast path).
    ///
    /// Also refreshes the env/local copy from `self`'s live cell before the op
    /// runs: a closure-captured env copy is a stale snapshot from closure
    /// creation, so letting the op mutate it (and mirroring the result) would
    /// clobber keys written by earlier calls — `%!h{$k} = $v` inside a returned
    /// closure kept only the last write. After the refresh the op starts from
    /// the live cell value and the mirror's pre-snapshot is that same value.
    pub(super) fn attr_env_snapshot(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        self.attr_env_snapshot_matching(code, name_idx, is_array_hash_attr_twigil)
    }

    /// [`Self::attr_env_snapshot`] for the subscript ops, which also cover a
    /// scalar attribute holding a container. Such a slot is populated lazily by a
    /// cell-direct *read*, so an element assignment with no preceding read
    /// (`$!h<k> = 1` as the first touch in a method) would otherwise find no
    /// env/slot entry and autovivify a fresh container that never reaches the cell.
    pub(super) fn attr_elem_env_snapshot(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        // A package-qualified container is not an attribute; its element
        // writes persist through `our_vars` instead (#10901, #11000).
        let sym = code.const_sym(name_idx);
        if crate::qualified::is_package_hash(sym) || crate::qualified::is_package_array(sym) {
            return self.package_container_elem_prologue(sym);
        }
        // Every element store asks: answered per symbol, not by re-parsing
        // the name (`is_subscriptable_attr_twigil` is the same test).
        if !crate::value::is_attr_twigil_sym(sym) {
            return None;
        }
        self.attr_env_snapshot_matching(code, name_idx, is_subscriptable_attr_twigil)
    }

    fn attr_env_snapshot_matching(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        applies: fn(&str) -> bool,
    ) -> Option<Value> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !applies(name) {
            return None;
        }
        let name = name.to_string();
        let env_val = self
            .get_env_with_main_alias(&name)
            .or_else(|| self.threads.get_shared_var(&name));
        // `:=` bindings / slot refs keep their legacy env handling.
        if env_val
            .as_ref()
            .is_some_and(Self::is_non_mirrorable_attr_value)
        {
            return env_val;
        }
        if let Some(cell_val) = self.read_self_attr_cell(&name) {
            // Env copies share the cell value's Arc until a copy-on-write fork;
            // pointer inequality means the copy is stale (or absent) — adopt the
            // live cell value so the op mutates current state.
            if !env_val
                .as_ref()
                .is_some_and(|v| same_container_arc(v, &cell_val))
            {
                self.env_mut().insert(name.clone(), cell_val.clone());
                if let Some(slot) = self.find_local_slot(code, &name) {
                    self.locals[slot] = cell_val.clone();
                }
            }
            return Some(cell_val);
        }
        env_val
    }

    /// Mirror an array/hash attribute variable's post-mutation value into `self`'s
    /// shared cell (Phase 3 Stage 2b). Used after the mutating array/hash ops
    /// (`@!a.push`, `@!a[i]=`, `%!h<k>=`, …), which write the new container into
    /// env/shared keyed by `name`. Only fires for `@!`/`@.`/`%!`/`%.` twigils and
    /// only when the env value actually changed from `pre` (so a non-mutating
    /// method like `@!a.join` on a stale env copy does not clobber the cell).
    pub(super) fn mirror_attr_env_to_cell(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        pre: Option<Value>,
    ) {
        self.mirror_attr_env_to_cell_matching(code, name_idx, pre, is_array_hash_attr_twigil);
    }

    /// [`Self::mirror_attr_env_to_cell`] for the subscript ops, which also cover
    /// a scalar attribute holding a container (`$!h<k> = v`).
    pub(super) fn mirror_attr_elem_env_to_cell(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        pre: Option<Value>,
    ) {
        let sym = code.const_sym(name_idx);
        if crate::qualified::is_package_hash(sym) || crate::qualified::is_package_array(sym) {
            self.package_container_elem_epilogue(sym, pre);
            return;
        }
        if !crate::value::is_attr_twigil_sym(sym) {
            return;
        }
        self.mirror_attr_env_to_cell_matching(code, name_idx, pre, is_subscriptable_attr_twigil);
    }

    fn mirror_attr_env_to_cell_matching(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        pre: Option<Value>,
        applies: fn(&str) -> bool,
    ) {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !applies(name) {
            return;
        }
        let name = name.to_string();
        // The mutating ops write the new container into env (or shared_vars).
        let val = self
            .get_env_with_main_alias(&name)
            .or_else(|| self.threads.get_shared_var(&name));
        let Some(val) = val else {
            return;
        };
        // No env change -> either a non-mutating method or a no-op; do not write
        // a possibly-stale env copy over a cross-frame cell mutation.
        if pre.as_ref() == Some(&val) {
            return;
        }
        if Self::is_non_mirrorable_attr_value(&val) {
            return;
        }
        self.write_self_attr_cell(&name, val);
    }

    /// Refresh the local slot from `self`'s cell before a read-modify-write on a
    /// scalar attribute (increment/decrement), so the operation sees a mutation
    /// made in a nested frame rather than the materialized snapshot.
    pub(crate) fn sync_attr_local_from_cell(&mut self, code: &CompiledCode, idx: usize) {
        if self.locals[idx].is_container_ref() {
            return;
        }
        let Some(name) = code.locals.get(idx).cloned() else {
            return;
        };
        if let Some(cell_val) = self.read_self_attr_cell(&name) {
            self.locals[idx] = cell_val;
        }
    }

    /// Name-based wrapper: refresh the slot named `name` from `self`'s cell before
    /// a read-modify-write (used by the increment/decrement ops, which dispatch
    /// by name rather than slot index).
    pub(super) fn sync_attr_local_from_cell_by_name(&mut self, code: &CompiledCode, name: &str) {
        if Self::attr_twigil_base(name).is_none() {
            return;
        }
        if let Some(slot) = self.find_local_slot(code, name) {
            self.sync_attr_local_from_cell(code, slot);
        }
    }

    /// Name-based wrapper: mirror the slot named `name` into `self`'s cell after a
    /// read-modify-write.
    pub(super) fn mirror_attr_local_to_cell_by_name(&self, code: &CompiledCode, name: &str) {
        if Self::attr_twigil_base(name).is_none() {
            return;
        }
        if let Some(slot) = self.find_local_slot(code, name) {
            self.mirror_attr_local_to_cell(code, slot);
        }
    }
}

/// The qualified private-attribute keys of `bare` as declared by `owner`,
/// memoized (see [`QualifiedAttrKeys`]).
// Cost: O(1) amortized: one hash probe of three interned ids; the first
// ask per (owner, bare, sigil) interns two strings of O(len) each.
pub(super) fn qualified_attr_keys(
    owner: crate::symbol::Symbol,
    bare: crate::symbol::Symbol,
    sigil: char,
) -> QualifiedAttrKeys {
    QUALIFIED_ATTR_KEYS.with(|memo| {
        *memo
            .borrow_mut()
            .entry((owner, bare, sigil))
            .or_insert_with(|| {
                let (owner, bare) = (owner.as_str(), bare.as_str());
                QualifiedAttrKeys {
                    with_sigil: crate::symbol::Symbol::intern(&format!("{owner}\0{sigil}{bare}")),
                    plain: crate::symbol::Symbol::intern(&format!("{owner}\0{bare}")),
                }
            })
    })
}

/// The sigil-prefixed storage key of `bare` (`%bare`), memoized.
// Cost: O(1) amortized, as `qualified_attr_keys`.
fn sigil_attr_key(bare: crate::symbol::Symbol, sigil: char) -> crate::symbol::Symbol {
    SIGIL_ATTR_KEYS.with(|memo| {
        *memo
            .borrow_mut()
            .entry((bare, sigil))
            .or_insert_with(|| crate::symbol::Symbol::intern(&format!("{sigil}{}", bare.as_str())))
    })
}

/// Whether `code` is a method body: its invocant is its first local slot.
// Cost: O(1).
pub(super) fn is_method_body(code: &CompiledCode) -> bool {
    code.locals_sym.first() == Some(&crate::symbol::wk::self_())
}

/// [`crate::runtime::Interpreter::method_attr_cells`] for a caller that already knows whether
/// `owner` is a role (the running method's frame memoizes it).
pub(crate) fn method_attr_cells_for(
    val: &Value,
    owner: &str,
    owner_is_role: bool,
) -> (
    Option<crate::gc::Gc<crate::value::InstanceAttrs>>,
    Option<crate::gc::Gc<crate::value::InstanceAttrs>>,
) {
    let inner = crate::runtime::Interpreter::self_instance_attrs(val);
    if !owner_is_role {
        return (None, inner);
    }
    let mut current = val.clone();
    for _ in 0..8 {
        match current.view() {
            ValueView::Mixin(inner_value, mixins) => {
                // The memoized marker, probed as a `&str`: no `String`
                // is built per attribute read.
                if mixins.contains_key(MetaNs::Role.str_key_for_str(owner)) {
                    return (Some(mixins.attributes().clone()), inner);
                }
                current = inner_value.as_ref().clone();
            }
            ValueView::ContainerRef(_) => {
                current = current.deref_container();
            }
            _ => break,
        }
    }
    (None, inner)
}

/// The role-cell key of `bare` for the role `owner`, found by walking
/// `val`'s mixin layers; `None` when no layer composes `owner`.
fn role_attr_key_in_mixin(
    val: &Value,
    owner: &str,
    bare: crate::symbol::Symbol,
) -> Option<crate::symbol::Symbol> {
    let mut current = val.clone();
    for _ in 0..8 {
        match current.view() {
            ValueView::Mixin(inner_value, mixins) => {
                // The memoized marker, probed as a `&str`: no `String`
                // is built per attribute read.
                if mixins.contains_key(MetaNs::Role.str_key_for_str(owner)) {
                    return Some(mixins.role_attribute_key(owner, bare.as_str()));
                }
                current = inner_value.as_ref().clone();
            }
            ValueView::ContainerRef(_) => current = current.deref_container(),
            _ => return None,
        }
    }
    None
}

/// The instance class `Symbol` and shared attribute cell for a `self` value,
/// unwrapping a `Mixin` like [`crate::runtime::Interpreter::self_instance_attrs`]. `None` for a
/// type object / non-instance.
fn instance_class_and_attrs(
    val: &Value,
) -> Option<(
    crate::symbol::Symbol,
    crate::gc::Gc<crate::value::InstanceAttrs>,
)> {
    match val.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => Some((class_name, attributes.clone())),
        ValueView::Mixin(inner, _) => instance_class_and_attrs(inner),
        _ => None,
    }
}

/// True if `name` is an array/hash attribute twigil (`@!`/`@.`/`%!`/`%.`) —
/// an attribute whose whole container value lives in env, so a mutating op
/// keyed by the name operates on the env copy.
pub(crate) fn is_array_hash_attr_twigil(name: &str) -> bool {
    (name.starts_with("@!")
        || name.starts_with("@.")
        || name.starts_with("%!")
        || name.starts_with("%."))
        && crate::runtime::Interpreter::attr_twigil_base(name).is_some()
}

/// True for the twigils a *subscript* op may target: the array/hash forms
/// above plus the sigilless scalar forms (`!x`/`.x`), because a scalar
/// attribute can itself hold a Hash/Array that `$!h<k> = v` mutates.
///
/// Deliberately NOT used by the whole-value ops (`SetGlobal`, `CallMethodMut`,
/// `ArrayPush`). A scalar attribute is cell-direct: those ops already reach
/// the cell through the scalar read/write path — `$!a.push(1)` mutates the
/// container the cell holds in place — so routing them through this env↔cell
/// sync would buy nothing and would put a stale env copy in the path of a
/// concurrent cell write from another thread.
pub(crate) fn is_subscriptable_attr_twigil(name: &str) -> bool {
    crate::runtime::Interpreter::attr_twigil_base(name).is_some()
}

/// Cheap container identity check: true when both values are the same
/// Array/Hash Arc (a clone that has not been copy-on-write forked).
pub(crate) fn same_container_arc(a: &Value, b: &Value) -> bool {
    a.shares_elements_with(b)
}

impl crate::runtime::type_state::TypeState {
    /// Fall back to a class-level attribute (`my $.x` / `our $.x`) when the
    /// instance-cell lookup above found nothing — either because `self` is a
    /// type object (`Foo.imm`, no instance at all) or because the bare name is
    /// simply not one of `self`'s per-instance attributes. A class-level
    /// attribute is never stored in any instance's cell; it lives in exactly
    /// one place, `ClassDef::class_level_attrs` on the declaring class, which
    /// `get_class_level_attr` reads directly through the shared registry (no
    /// per-call env mirror — see ADR-0013/ADR-0039's "one canonical cell"
    /// discipline). Only public (`.`-twigil) attributes ever reach
    /// `class_level_attrs` — a `!`-twigil is a parse error on `my`/`our` — so a
    /// private lookup can never legitimately land here.
    fn read_class_level_attr_cell(
        &self,
        bare: crate::symbol::Symbol,
        is_private: bool,
    ) -> Option<Value> {
        if is_private {
            return None;
        }
        let owner = self.method_class_stack_top_str()?;
        self.get_class_level_attr(owner, bare.as_str())
    }

    /// Note that `key` was assigned on `attributes` while that instance's BUILD
    /// phase is running, so the post-BUILD default pass knows to leave it alone
    /// (raku applies a `has $.x = <default>` only to attributes BUILD did not
    /// set — an explicit `$!x = Any` counts as set). Costs one `RefCell` borrow
    /// of an empty `Vec` outside construction.
    pub(crate) fn record_build_attr_write(
        &self,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        key: crate::symbol::Symbol,
    ) {
        let mut frames = self.build_attr_writes.borrow_mut();
        if frames.is_empty() {
            return;
        }
        let addr = crate::gc::Gc::as_ptr(attributes) as usize;
        if let Some(frame) = frames.iter_mut().rev().find(|f| f.cell_addr == addr) {
            frame.written.insert(key);
        }
    }
}
