//! `nqp::create` and `.CREATE`: allocate an instance with no constructor run
//! (ADR-0121 D1/D3).
//!
//! Which allocation a type gets -- an empty codepoint store, a bare VM
//! storage class's array or hash, `new` for the built-in containers, or an
//! instance with every declared slot seeded -- is a pure function of the
//! type's name and the registry. So is the seeded slot template and whether
//! the class also needs an associative backing store. `nqp::create` re-derived
//! all of it on every call: a short-name derivation, two string-keyed
//! registry set probes, an MRO walk resolving each ancestor's name, and a
//! constructor-plan lookup, ~2,000 instructions of each call where MoarVM's
//! `create` is a REPR allocation. [`CreateMemo`] remembers both answers per
//! class for one registry write generation, which every registry mutation
//! bumps (`Interpreter::registry_mut` is the only write path), so no answer
//! can outlive a declaration.

use super::*;

/// How `nqp::create` allocates an instance of one type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CreateKind {
    /// `Uni` or a normal form: an empty codepoint store of that form, which
    /// nqp code fills with `nqp::push_i` / `nqp::strtocodes`. `CREATE` would
    /// hand back a bare type object, since a Uni's content is not a Raku
    /// attribute.
    Uni,
    /// A bare `is repr('VMHash')` class: mutsu's own hash, which IS the store.
    VmHash,
    /// A bare `is repr('VMArray')` class: mutsu's own array.
    VmArray,
    /// `IterationBuffer` itself: a view of a fresh, empty storage node
    /// (ADR-12700 §3.1). A subclass is an instance (`Create`).
    IterationBuffer,
    /// An `is repr('CArray')` class: an instance with native element storage
    /// of the type's `.^array_type` (#11209).
    CArray,
    /// A native array, a Buf/Blob, a Map/Hash/List/Array, or a Capture
    /// (filled through `p6bindattrinvres` of `@!list`/`%!hash`): `.new` with no
    /// arguments. In mutsu these are indistinguishable from their own
    /// storage, and nqp code creates one to fill it with `nqp::bindkey` /
    /// `nqp::push` or to install a separately built store into it, which an
    /// attribute-less `Mu.CREATE` instance would not allow.
    New,
    /// The setting's own `Hash`, `Array`, `List` or `Map`: [`Self::New`]'s
    /// answer, built directly.
    CoreCollection,
    /// An `is repr('ConcBlockingQueue')` / `is repr('AsyncTask')` class: an
    /// instance carrying its queue or task storage (#11502).
    AsyncRepr(&'static str),
    /// Everything else: the REPR-level `CREATE` (never a user `CREATE`
    /// method -- rakudo runs none).
    Create,
    /// A `BOOT*` type object: an empty raw collection or a zero scalar box
    /// (`Interpreter::create_boot_collection`). Only the per-type memo
    /// answers it (`create_kind_memo`), so a type object's whole decision is
    /// one memo probe.
    Boot,
}

impl CreateKind {
    /// The kind for a type named `name`, whose last `::` part is `short`.
    /// `vm_hash` / `vm_array` answer whether a bare VM storage class is
    /// registered under `short` (the sets are keyed by short name, see
    /// `register_vm_storage_class`).
    // Cost: O(n), n = chars of the name.
    fn of(name: &str, vm_hash: bool, vm_array: bool) -> Self {
        if matches!(name, "Uni" | "NFC" | "NFD" | "NFKC" | "NFKD") {
            Self::Uni
        } else if vm_hash || name == "Rakudo::Internals::IterationSet" {
            // The setting's own `is repr('VMHash')` class (`IterationSet`,
            // what core modules such as `Telemetry` build lookup tables from).
            Self::VmHash
        } else if vm_array {
            Self::VmArray
        } else if name.starts_with("array[")
            || name == "array"
            || matches!(name, "Map" | "Hash" | "List" | "Array" | "Capture")
            || crate::runtime::utils::is_buf_or_blob_class(name)
        {
            Self::New
        } else {
            Self::Create
        }
    }
}

/// What a `CREATE` of one registered class starts from.
#[derive(Clone)]
pub(crate) struct CreateShape {
    /// Every declared attribute seeded with its type-default empty value
    /// (`NativeCtorPlan::create_slots`).
    template: Arc<AttrMap>,
    /// An `is Hash` / `is Map` subclass, which also needs a reserved backing
    /// store even when it is allocated without `new`.
    associative: bool,
    /// An `is Array` / `is List` subclass, whose elements live in a reserved
    /// backing array even when it is allocated without `new` (#15138).
    positional: bool,
    /// An `is IterationBuffer` subclass: nqp code pushes onto `self`, so the
    /// element storage is allocated up front.
    iteration_buffer: bool,
    /// The template's real `@` / `%` attributes, which each instance gets a
    /// fresh container for (computed once per shape, not per create).
    containers: Arc<[Symbol]>,
    /// Whether one of those containers has an `is default(…)` for its
    /// elements, which every fresh copy gets.
    element_defaults: bool,
}

impl CreateShape {
    /// Whether an instance is the template's clone and nothing else: no
    /// `@`/`%` slot to give its own container, no reserved backing storage.
    // Cost: O(1).
    #[inline]
    fn is_plain(&self) -> bool {
        self.containers.is_empty() && !self.associative && !self.positional && !self.iteration_buffer
    }
}

/// Per-type `nqp::create` answers, valid for one registry write generation.
#[derive(Default)]
pub(crate) struct CreateMemo {
    generation: u64,
    kinds: rustc_hash::FxHashMap<Symbol, CreateKind>,
    shapes: rustc_hash::FxHashMap<Symbol, CreateShape>,
    /// The last type object whose `nqp::create` was found to be its slot
    /// template and nothing else (kind `Create`, instantiable, a plain shape,
    /// no native struct body), with that template: one comparison answers
    /// the next create of it (#22816).
    last_plain: Option<(Symbol, Arc<AttrMap>)>,
}

impl CreateMemo {
    /// Drop every answer recorded under an older generation.
    // Cost: O(1) when current; O(e) on a generation change, e = entries dropped.
    fn sync(&mut self, generation: u64) {
        if self.generation != generation {
            self.generation = generation;
            self.kinds.clear();
            self.shapes.clear();
            self.last_plain = None;
        }
    }

    /// The template of `class` when [`Self::last_plain`] holds it for the
    /// current `generation`.
    // Cost: O(1).
    #[inline]
    fn plain_template(&self, class: Symbol, generation: u64) -> Option<&AttrMap> {
        match &self.last_plain {
            Some((sym, template)) if *sym == class && self.generation == generation => Some(template),
            _ => None,
        }
    }
}

impl Interpreter {
    /// `nqp::create($type)`: allocate an instance of `$type` with no
    /// constructor run -- attributes stay unset and `BUILD` is never called,
    /// which is Raku's `.CREATE`. nqp code uses it both for a native array
    /// (`nqp::create(array[uint32])`) and to hand-build an iterator
    /// (`nqp::create(self)` followed by `bindattr`), so it must not go
    /// anywhere near `new` except for the types [`CreateKind::New`] names.
    // Cost: O(a), a = attributes of the class (the cached slot template is copied); a
    // `New` type costs its `.new`.
    pub(crate) fn nqp_create(&mut self, ty: Value) -> Result<Value, RuntimeError> {
        // A type object, the common operand (`nqp::create(NFD)`): its kind,
        // the BOOT test included, is one memo probe. The checks below exist
        // for the other operand shapes (a raw collection, a mixin, an
        // instance) and would answer the same for a type object, in the same
        // order: uninstantiable first, then BOOT, then the kind.
        if let ValueView::Package(sym) = ty.view() {
            let generation = self.types.registry_write_generation();
            if let Some(template) = self.caches.create_memo.plain_template(sym, generation) {
                return Ok(Value::make_instance_from_template(sym, template));
            }
            if let Some(err) = self.types.uninstantiable_error_sym(sym) {
                return Err(err);
            }
            let kind = self.create_kind_memo(sym);
            return self.create_of_kind(sym.as_str(), kind, ty);
        }
        // A `BOOT*` collection type (or a raw collection): an empty raw one.
        if let Some(raw) = crate::runtime::boot_collection::create_boot_collection(&ty) {
            return Ok(raw);
        }
        // A mixin type object keeps its roles (#11209).
        if let Some(result) = self.nqp_create_mixin(&ty) {
            return result;
        }
        // An instance operand creates its class, as MoarVM's `create` takes
        // the operand's type.
        let ty = match ty.view() {
            ValueView::Instance { class_name, .. } => Value::package(class_name),
            _ => ty,
        };
        let (name, kind): (&'static str, CreateKind) = match ty.view() {
            ValueView::Package(sym) => (sym.as_str(), self.create_kind_memo(sym)),
            _ => {
                let name = crate::runtime::utils::value_type_name(&ty);
                (
                    name,
                    self.types.create_kind(
                        name,
                        crate::qualified::last_segment(crate::qualified::known_symbol(name))
                            .as_str(),
                    ),
                )
            }
        };
        self.create_of_kind(name, kind, ty)
    }

    /// Allocate an instance of the type named `name`, of kind `kind`; `ty` is
    /// the type operand.
    // Cost: as `nqp_create`.
    fn create_of_kind(
        &mut self,
        name: &'static str,
        kind: CreateKind,
        ty: Value,
    ) -> Result<Value, RuntimeError> {
        match kind {
            CreateKind::Boot => crate::runtime::boot_collection::create_boot_collection(&ty)
                .ok_or_else(|| RuntimeError::new(format!("nqp::create: {name} is not a BOOT type"))),
            CreateKind::Uni => {
                // `name` is interned, so a named form is borrowed: no `String`.
                let form: &'static str = if name == "Uni" { "" } else { name };
                Ok(Value::uni_from_codepoints(form, std::iter::empty()))
            }
            CreateKind::VmHash => Ok(Value::vm_hash(ValueMap::default())),
            // List-kind: a VMArray, not a high-level Array (see `nqp_backing`).
            CreateKind::VmArray => Ok(Value::vm_array(Vec::new())),
            CreateKind::IterationBuffer => {
                // A buffer holds what is pushed into it, with no Scalar of its
                // own around each element (#20121).
                let data = crate::value::ArrayData::new(Vec::new());
                data.bare_slots
                    .store(true, std::sync::atomic::Ordering::Relaxed);
                Ok(Value::iteration_buffer_view(crate::gc::Gc::new(data)))
            }
            CreateKind::CArray => self.create_carray_instance(Symbol::intern(name), &ty),
            CreateKind::AsyncRepr(repr) => {
                Ok(self.create_async_repr_instance(Symbol::intern(name), repr))
            }
            CreateKind::New => self.call_method_with_values(ty, "new", vec![]),
            // The setting's own collections start as what their `new` with no
            // arguments builds, with no method to look for.
            CreateKind::CoreCollection => {
                let class = Symbol::intern(name);
                match self.try_native_aggregate_construct_for_package(class, &[]) {
                    Some(made) => made,
                    None => self.call_method_with_values(ty, "new", vec![]),
                }
            }
            // Allocate directly rather than through `call_method_with_values`,
            // whose resolution walk before its own `CREATE` arm cost ~20K
            // instructions a call (#9122).
            CreateKind::Create => {
                if let ValueView::Package(class) = ty.view() {
                    return Ok(self.create_plain_instance(class));
                }
                let instance = match self.dispatch_create(&ty) {
                    Some(result) => result?,
                    None => self.call_method_with_values(ty, "CREATE", vec![])?,
                };
                // A bare REPR allocation: an `is repr('CStruct')` object gets
                // its zeroed native body (ADR-11209).
                self.install_cstruct_storage(&instance);
                Ok(instance)
            }
        }
    }

    /// Whether `nqp::create` of the type object `sym` is the REPR-level
    /// `CREATE` (a plain instance, no `.new` and no special storage): what a
    /// loop kernel may scalar-replace (ADR-9291 K3).
    // Cost: O(1), one memo probe.
    #[cfg(feature = "jit")]
    pub(crate) fn nqp_creates_plain_instance(&mut self, sym: Symbol) -> bool {
        self.create_kind_memo(sym) == CreateKind::Create
    }

    /// [`crate::runtime::type_state::TypeState::create_kind`] of type object `sym`, memoized per type.
    // Cost: O(1) on a hit; a miss is O(n), n = chars of the name.
    fn create_kind_memo(&mut self, sym: Symbol) -> CreateKind {
        let generation = self.types.registry_write_generation();
        self.caches.create_memo.sync(generation);
        if let Some(kind) = self.caches.create_memo.kinds.get(&sym) {
            return *kind;
        }
        let kind = if crate::runtime::boot_collection::is_boot_type_name(sym.as_str()) {
            CreateKind::Boot
        } else if sym == crate::symbol::wk::iteration_buffer_class() {
            CreateKind::IterationBuffer
        } else {
            let short = crate::qualified::unqualified_part(sym);
            self.types.create_kind(sym.as_str(), short.as_str())
        };
        // Reading the registry writes nothing, but keep the rule every memo
        // here follows: an answer computed across a write is not recorded.
        if self.types.registry_write_generation() == generation {
            self.caches.create_memo.kinds.insert(sym, kind);
        }
        kind
    }

    /// `nqp::create` of type object `class` whose kind is
    /// [`CreateKind::Create`]: the bare instance plus, for an
    /// `is repr('CStruct')` class, its zeroed native body (ADR-11209). A loop
    /// kernel that checked the kind at entry calls it directly (ADR-9291 K7).
    // Cost: as `create_instance`.
    pub(crate) fn create_plain_instance(&mut self, class: Symbol) -> Value {
        let generation = self.types.registry_write_generation();
        if let Some(template) = self.caches.create_memo.plain_template(class, generation) {
            return Value::make_instance_from_template(class, template);
        }
        let instance = self.create_instance(class);
        self.install_cstruct_storage(&instance);
        self.note_plain_create(class, generation);
        instance
    }

    /// Record `class` as [`CreateMemo::last_plain`] when its create is the
    /// template alone: instantiable, a plain shape, and no native struct
    /// body to install. Nothing is recorded across a registry write.
    // Cost: O(1) plus two set probes, O(n), n = chars of the name.
    fn note_plain_create(&mut self, class: Symbol, generation: u64) {
        if self.types.registry_write_generation() != generation
            || self.types.uninstantiable_error_sym(class).is_some()
        {
            return;
        }
        {
            let reg = self.types.registry();
            if reg.cstruct_classes.contains(class.as_str()) || reg.cunion_classes.contains(class.as_str()) {
                return;
            }
        }
        let memo = &mut self.caches.create_memo;
        if let Some(shape) = memo.shapes.get(&class)
            && shape.is_plain()
        {
            memo.last_plain = Some((class, shape.template.clone()));
        }
    }

    /// The `CREATE` of registered-or-not class `class`: a bare instance with
    /// every declared attribute slot present, in its type-default empty
    /// state. It does NOT run default-value expressions or BUILD/TWEAK --
    /// those belong to `bless` / `BUILDALL`. Allocating the slots is what
    /// makes a later `$!attr = ...` (in a `self.CREATE!SET-SELF: ...` private
    /// builder, as MIME::Types uses) persist: the attribute write-back only
    /// updates keys that already exist on the instance.
    // Cost: O(a), a = attributes of the class (the template is copied); a first call per
    // class and registry generation adds the constructor plan and an O(d) MRO walk, d =
    // MRO depth.
    pub(crate) fn create_instance(&mut self, class: Symbol) -> Value {
        let generation = self.types.registry_write_generation();
        self.caches.create_memo.sync(generation);
        // A class with no `@`/`%` slot and no reserved storage is its template
        // as it stands: the clone goes straight into the instance, read in
        // place from the memo (#22816).
        if let Some(shape) = self.caches.create_memo.shapes.get(&class)
            && shape.is_plain()
        {
            return Value::make_instance_from_template(class, &shape.template);
        }
        let shape = match self.caches.create_memo.shapes.get(&class) {
            Some(shape) => shape.clone(),
            None => {
                let template = self.native_ctor_plan(class).create_slots.clone();
                let associative = self
                    .types.class_mro(class.as_str())
                    .iter()
                    .any(|name| Self::is_associative_base(name.as_str()));
                let positional = self
                    .types.class_mro(class.as_str())
                    .iter()
                    .any(|name| Self::is_positional_base(name.as_str()));
                // Only a `VMArray` class has element storage: a plain
                // `is IterationBuffer` subclass is `P6opaque` (#17627).
                let iteration_buffer = class == crate::sym!("IterationBuffer")
                    || (self
                        .types.class_mro(class.as_str())
                        .iter()
                        .any(|name| *name == crate::symbol::wk::iteration_buffer_class())
                        && !self.is_opaque_iteration_buffer_class(class.as_str()));
                let containers: Arc<[Symbol]> = template
                    .iter()
                    .filter(|(_, v)| match v.view() {
                        ValueView::Array(_, kind) => kind.is_real_array(),
                        ValueView::Hash(_) => true,
                        _ => false,
                    })
                    .map(|(k, _)| *k)
                    .collect();
                let shape = CreateShape {
                    containers,
                    template,
                    associative,
                    positional,
                    iteration_buffer,
                    element_defaults: self.native_ctor_plan(class).has_container_defaults,
                };
                // Building the plan or the MRO may cache into the registry;
                // an answer computed across that write is not recorded.
                if self.types.registry_write_generation() == generation {
                    self.caches.create_memo.shapes.insert(class, shape.clone());
                }
                shape
            }
        };
        if shape.is_plain() {
            return Value::make_instance_from_template(class, &shape.template);
        }
        let mut attributes = (*shape.template).clone();
        // The template's `@`/`%` slots hold shared empty containers; every
        // instance needs its own.
        for &key in shape.containers.iter() {
            let Some(template) = attributes.get(key).cloned() else {
                continue;
            };
            // The template's declared element type (and, for `has %!h{Mu}`, an
            // object hash's key type, #22441) goes with each fresh copy.
            let fresh = if matches!(template.view(), ValueView::Hash(_)) {
                Value::hash(ValueMap::default())
            } else {
                Value::real_array(Vec::new())
            };
            let fresh = match self.types.container_type_metadata(&template) {
                Some(info) => self.tag_container_metadata(fresh, info),
                None => fresh,
            };
            // A fresh copy of the seed is still the seed.
            attributes.rewrite(key, fresh);
        }
        if shape.element_defaults {
            self.apply_container_attribute_defaults(class, &mut attributes);
        }
        if shape.associative {
            // An `is Hash`/`is Map` subclass stores its entries in a reserved
            // backing value even when it is allocated by `nqp::create` (which
            // deliberately skips `new`). Without this slot, nqp code that
            // binds `'$!storage'` while blessing the object has nowhere to
            // install the store.
            attributes.insert(
                "__mutsu_hash_storage",
                match self.typed_container_behind(&Value::package(class)) {
                    Some(typed) => typed,
                    None => self.associative_base_storage(class.as_str(), Vec::new()),
                },
            );
        }
        if shape.positional && !attributes.contains_key(crate::symbol::wk::array_storage()) {
            attributes.insert(
                "__mutsu_array_storage",
                match self.typed_container_behind(&Value::package(class)) {
                    Some(typed) => typed,
                    None => self
                        .types
                        .positional_base_storage(class.as_str(), Vec::new()),
                },
            );
        }
        if shape.iteration_buffer {
            attributes.insert(
                super::nqp_ops_list::iteration_buffer_items_key(),
                Value::real_array(Vec::new()),
            );
        }
        Value::make_instance(class, attributes)
    }
}


impl crate::runtime::type_state::TypeState {
    /// The error constructing an instance of `class_name` raises when it was
    /// declared `is repr('Uninstantiable')` (upstream NativeCall's `void`).
    // Cost: O(n), n = chars of the name (one hash probe, skipped while no
    // such class exists).
    /// [`Self::uninstantiable_error`] for an interned name, which reads the
    /// name's text only when some class is uninstantiable at all: every
    /// `nqp::create` asks this.
    // Cost: O(1) when no class is uninstantiable; otherwise one set probe,
    // O(n), n = chars of the name.
    pub(crate) fn uninstantiable_error_sym(&self, class_name: Symbol) -> Option<RuntimeError> {
        if self.registry().uninstantiable_classes.is_empty() {
            return None;
        }
        self.uninstantiable_error(class_name.as_str())
    }

    pub(crate) fn uninstantiable_error(&self, class_name: &str) -> Option<RuntimeError> {
        let reg = self.registry();
        // A `package` or a `module` that is no class too. `module DateTime::Math`
        // records a package `DateTime`, but the name still means the core type
        // (#24795).
        let is_plain_package = matches!(
            reg.package_kinds.get(class_name),
            Some(crate::ast::PackageKind::Package | crate::ast::PackageKind::Module)
        ) && !reg.classes.contains_key(class_name)
            && !reg.roles.contains_key(class_name)
            && !crate::core_type_names::contains(class_name);
        (is_plain_package
            || !reg.uninstantiable_classes.is_empty()
                && reg.uninstantiable_classes.contains(class_name))
            .then(|| RuntimeError::constrained_type_instantiation(class_name))
    }

    /// [`CreateKind`] for the type named `name` (short name `short`).
    // Cost: O(n), n = chars of the name (two hash probes of the short name); a VM storage
    // class adds an O(m) scan, m = registered method entries, memoized per generation.
    fn create_kind(&self, name: &str, short: &str) -> CreateKind {
        let reg = self.registry();
        // A VM storage class that declares methods is not a bare store: its
        // instance must dispatch them (`nqp::create(self)!SET-SELF: ...`,
        // ValueList/Tuple), so it is allocated as a real instance.
        let owner = Symbol::intern(name);
        let is_storage = reg.vmhash_classes.contains(short) || reg.vmarray_classes.contains(short);
        let bare = !is_storage
            || !reg
                .method_entries
                .iter()
                .any(|(key, entry)| key.owner == owner && !entry.user_candidates.is_empty());
        let kind = CreateKind::of(
            name,
            bare && reg.vmhash_classes.contains(short),
            bare && reg.vmarray_classes.contains(short),
        );
        let async_repr = (reg.named_repr_classes.get(name).copied())
            .filter(|repr| matches!(*repr, "ConcBlockingQueue" | "AsyncTask"));
        drop(reg);
        if let Some(repr) = async_repr {
            return CreateKind::AsyncRepr(repr);
        }
        if kind == CreateKind::Create && self.is_carray_repr_class(name) {
            return CreateKind::CArray;
        }
        if kind == CreateKind::New
            && matches!(name, "Hash" | "Array" | "List" | "Map")
            && !self.user_declared_classes.contains(name)
        {
            return CreateKind::CoreCollection;
        }
        kind
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn create_kind_follows_the_type_name() {
        assert_eq!(CreateKind::of("NFD", false, false), CreateKind::Uni);
        assert_eq!(CreateKind::of("IB", true, false), CreateKind::VmHash);
        assert_eq!(CreateKind::of("IB", false, true), CreateKind::VmArray);
        assert_eq!(
            CreateKind::of("array[uint32]", false, false),
            CreateKind::New
        );
        assert_eq!(CreateKind::of("Hash", false, false), CreateKind::New);
        assert_eq!(CreateKind::of("IB", false, false), CreateKind::Create);
    }
}
