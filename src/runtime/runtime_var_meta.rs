use super::*;
use crate::meta_ns::MetaNs;

/// Process-global, monotonic: set the first time any atomic variable / atomic
/// storage is registered on ANY interpreter. It cannot be per-interpreter: a
/// worker thread's `cas` would mark only the WORKER's copy. It is the cheap
/// first half of `Interpreter::atomic_name_possible`
/// (`runtime::atomic_names`), which refines it per name.
static ATOMIC_VAR_SEEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Process-global, monotonic: set the first time any variable type constraint
/// is registered on ANY interpreter (see
/// [`Interpreter::env_type_constraint_seen`]). It gates a `format!` + `env.get`
/// that would otherwise run on every variable write-back, and the overwhelming
/// majority of programs declare no typed lexical at all.
///
/// Process-global rather than per-interpreter for the same reason
/// [`Interpreter::atomic_var_seen_anywhere`] is: an interpreter that *adopts*
/// another one's env (the `throws-like` nested EVAL, the regex-scratch
/// interpreters, `spawn_clone`) inherits its `__mutsu_type::*` keys but is
/// constructed fresh, so a per-interpreter flag starts `false` and silently
/// disables enforcement for constraints that are demonstrably right there in
/// the env it was handed (`roast/S02-types/type.t` 5-11). Enumerating every
/// such adoption site is exactly the completeness-dependent design AGENTS.md
/// calls the higher-risk route, and getting it wrong turns a loud refusal into
/// a silent wrong answer. An over-set is conservative: it only makes the
/// (correct) env lookup run.
static ENV_TYPE_CONSTRAINT_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// How many `u64` words [`ENV_TYPE_CONSTRAINT_NAMES`] spreads name symbols
/// over. A power of two so the index is a mask, not a division.
const ENV_TYPE_CONSTRAINT_NAME_WORDS: usize = 16;

/// Process-global, monotonic: which *names* have ever carried a type
/// constraint, as a 1024-bit set of `Symbol::raw() % 1024`.
///
/// [`ENV_TYPE_CONSTRAINT_SEEN`] answers "does this PROGRAM have any typed
/// lexical", which is the wrong question for a per-store gate: one `my int $i`
/// anywhere latches it for good, and every store in the program then pays the
/// typed-lexical cascade — an unrelated `my int` in an already-returned
/// routine measured 2.5x on an otherwise untyped loop. This set answers "could
/// THIS name carry one", which is what the store actually needs.
///
/// Collisions are by construction one-directional: a name whose bit is set by
/// another name merely takes the same path it takes today, so the set can only
/// ever move a store from the slow path to the fast one, never the reverse.
/// It is never cleared, so dropping a constraint (the `None` arm of
/// [`Interpreter::bind_param_type_constraint`], a scope exit) leaves the bit
/// set — again conservative.
static ENV_TYPE_CONSTRAINT_NAMES: [std::sync::atomic::AtomicU64; ENV_TYPE_CONSTRAINT_NAME_WORDS] =
    [const { std::sync::atomic::AtomicU64::new(0) }; ENV_TYPE_CONSTRAINT_NAME_WORDS];

/// The `(word, bit)` [`ENV_TYPE_CONSTRAINT_NAMES`] holds `name_sym` at.
#[inline(always)]
fn env_type_constraint_name_slot(name_sym: Symbol) -> (usize, u64) {
    let raw = name_sym.raw() as usize;
    (
        (raw >> 6) & (ENV_TYPE_CONSTRAINT_NAME_WORDS - 1),
        1u64 << (raw & 63),
    )
}

impl Interpreter {
    pub(crate) fn env(&self) -> &Env {
        &self.env
    }

    /// Clone the env for capture across a call/block/thread boundary. For a flat
    /// env this is the O(1) `Arc::clone`; for a *scoped* env (a converted call
    /// frame's transient overlay-over-parent) it flattens parent+overlay into a
    /// flat env so the captured copy exposes the full lexical view to consumers
    /// that iterate it overlay-only (nested call merges, `spawn_clone`). See
    /// docs/vm-dual-store.md (Slice 6).
    pub(crate) fn clone_env(&self) -> Env {
        self.env.flattened()
    }

    /// Replace the entire env.
    pub(crate) fn set_env(&mut self, env: Env) {
        self.env = env;
    }

    /// Take the env out, replacing it with an empty Env.
    pub(crate) fn take_env(&mut self) -> Env {
        std::mem::take(&mut self.env)
    }

    /// The env key for a name's type-constraint metadata,
    /// `__mutsu_type::<name>`, as a pre-interned `Symbol`.
    ///
    /// Every typed-lexical probe (`var_type_constraint`, the bind/set writers)
    /// used to `format!` the key and intern the fresh `String`; once any
    /// program declares one typed lexical, that ran on every `SetLocal`,
    /// `SetGlobal` and parameter bind in it. The `name -> key` mapping never
    /// changes (symbols are append-only), so it is memoized per thread, keyed
    /// by the name's own symbol.
    ///
    /// Takes the name as a `Symbol`: every caller either holds one already (a
    /// compiled `SetLocal` slot, a `SetGlobal` constant, a bound parameter) or
    /// needs it for something else in the same operation, so no string is
    /// hashed here at all — only the `Symbol -> Symbol` memo.
    pub(crate) fn type_meta_key_for_sym(name_sym: Symbol) -> Symbol {
        MetaNs::Type.key(name_sym)
    }

    /// The env key for `name`'s object-hash key-type metadata,
    /// `__mutsu_hash_key_type::<name>`, memoized per name symbol exactly like
    /// [`Self::type_meta_key_for_sym`]. Every `my` declaration clears this
    /// key (`set_var_type_constraint_impl`), so once one typed lexical exists
    /// it was a `format!` + intern per declaration.
    pub(crate) fn hash_key_meta_key_for_sym(name_sym: Symbol) -> Symbol {
        MetaNs::HashKeyType.key(name_sym)
    }

    /// The env key a routine's registration clone id is stored under,
    /// `__mutsu_callable_id::<package>::<name>`, memoized per
    /// `(package, name)` symbol pair exactly like
    /// [`Self::type_meta_key_for_sym`].
    ///
    /// Every named compiled call probes this key on entry
    /// (`call_compiled_function_named_inner`), and building it cost a `format!`
    /// of a ~40-byte string — a heap allocation, the formatting machinery, and
    /// then a hash of those 40 bytes to intern it — per call, for a mapping
    /// that is fixed for the life of the routine (#7573).
    pub(crate) fn callable_id_key_for_syms(package_sym: Symbol, name_sym: Symbol) -> Symbol {
        MetaNs::CallableId.key_pair(package_sym, name_sym)
    }

    /// The `__mutsu_sigilless_readonly::<name>` env key as a pre-interned
    /// `Symbol`, memoized per name symbol like [`Self::type_meta_key_for_sym`].
    ///
    /// The closure exit-path writeback probes this key (and its two siblings
    /// below) for EVERY free variable of the closure, once any sigilless/alias
    /// or `state` metadata exists in the program — which a single `-> [$a, $b]`
    /// destructuring parameter is enough to arm. At three `format!`s per free
    /// variable per call that was the largest remaining `format!` site in the
    /// RIPEMD profile (~3.2% of the run, plus its malloc/free pair) (#7571).
    pub(crate) fn sigilless_readonly_key_for_sym(name_sym: Symbol) -> Symbol {
        MetaNs::SigillessReadonly.key(name_sym)
    }

    /// The `__mutsu_sigilless_alias::<name>` env key, memoized exactly like
    /// [`Self::sigilless_readonly_key_for_sym`].
    pub(crate) fn sigilless_alias_key_for_sym(name_sym: Symbol) -> Symbol {
        MetaNs::SigillessAlias.key(name_sym)
    }

    /// The `__mutsu_state_key::<name>` metadata key, memoized exactly like
    /// [`Self::sigilless_readonly_key_for_sym`].
    pub(crate) fn state_meta_key_for_sym(name_sym: Symbol) -> Symbol {
        MetaNs::State.key(name_sym)
    }

    /// The env key for `name`'s placeholder-parameter twin, `^<name>`, as a
    /// pre-interned `Symbol`, memoized per name symbol exactly like
    /// [`Self::type_meta_key_for_sym`] (the mapping never changes).
    pub(crate) fn placeholder_key_sym(name_sym: Symbol) -> Symbol {
        thread_local! {
            static PLACEHOLDER_KEYS: std::cell::RefCell<rustc_hash::FxHashMap<Symbol, Symbol>> =
                std::cell::RefCell::new(rustc_hash::FxHashMap::default());
        }
        if let Some(sym) = PLACEHOLDER_KEYS.with(|c| c.borrow().get(&name_sym).copied()) {
            return sym;
        }
        let sym = name_sym.with_str(|name| Symbol::intern(&format!("^{name}")));
        PLACEHOLDER_KEYS.with(|c| {
            c.borrow_mut().insert(name_sym, sym);
        });
        sym
    }

    pub(crate) fn normalize_var_meta_name(name: &str) -> &str {
        name.trim_start_matches(['$', '@', '%', '&'])
    }

    fn var_meta_value_key(name: &str) -> String {
        MetaNs::VarMeta.owned_key_for_str(name)
    }

    pub(crate) fn set_var_dynamic(&mut self, name: &str, dynamic: bool) {
        // `is_var_dynamic` reads this map as `.get(bare).copied().unwrap_or(false)`,
        // so an absent entry already means "not dynamic". The common case — a plain
        // non-dynamic `my $x` — therefore needs no owned-String key allocation +
        // insert; only remove a stale `true` left by a same-named dynamic shadow
        // (and only when the map is non-empty, avoiding the sigil-strip alloc).
        let key = Self::normalize_var_meta_name(name);
        if dynamic {
            self.lexicals
                .var_dynamic_flags
                .insert(key.to_string(), true);
        } else if !self.lexicals.var_dynamic_flags.is_empty() {
            self.lexicals.var_dynamic_flags.remove(key);
        }
    }

    pub(crate) fn set_var_meta_value(&mut self, name: &str, value: Value) {
        self.env.insert(Self::var_meta_value_key(name), value);
    }

    pub(crate) fn var_meta_value(&self, name: &str) -> Option<Value> {
        self.env.get(&Self::var_meta_value_key(name)).cloned()
    }

    pub(crate) fn set_var_type_constraint(&mut self, name: &str, constraint: Option<String>) {
        self.set_var_type_constraint_impl(name, None, constraint.as_deref(), true);
    }

    /// [`Self::set_var_type_constraint`] for a caller that already holds the
    /// name's `Symbol` — the compiled declaration path, which clears the
    /// inherited constraint on EVERY `my` and re-hashed the name to do it
    /// (#7736). `None` falls back to interning, for hand-built chunks with no
    /// pre-interned slot symbol.
    #[inline]
    pub(crate) fn set_var_type_constraint_for(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        constraint: Option<String>,
    ) {
        // Every plain `my $x` clears a constraint that was never set; with no
        // typed lexical anywhere in the program there is nothing to clear,
        // so that case returns here, inline, without the call.
        if constraint.is_none() && !Self::env_type_constraint_seen() {
            return;
        }
        self.set_var_type_constraint_impl(name, name_sym, constraint.as_deref(), true);
    }

    /// [`Self::set_var_type_constraint`] for DECLARATION position (`my Int
    /// @a`): registers the name-keyed constraint but does NOT tag whatever
    /// same-named value currently sits in `env` with container type metadata.
    /// At declaration time the initializer has not run yet, so the env value —
    /// when one exists at all — belongs to an OUTER scope or a previous loop
    /// iteration (env frames are inherited): a module method's `my CSV::Field
    /// @f` tagged the CALLER script's `@f` Arc, making its `.raku` render
    /// `Array[CSV::Field].new(...)` (Text::CSV 46_eol_si). The declared
    /// variable's own value is tagged by the assignment/default paths, which
    /// consult the name-keyed constraint registered here.
    ///
    /// `name_sym` is `name` interned (the declaring op's constant-pool symbol).
    pub(crate) fn set_var_type_constraint_decl(
        &mut self,
        name: &str,
        name_sym: Symbol,
        constraint: &str,
    ) {
        self.set_var_type_constraint_impl(name, Some(name_sym), Some(constraint), false);
    }

    /// [`Self::set_var_type_constraint_decl`] for a scalar `my`/`state`
    /// declared LEXICALLY INSIDE a routine (`OpCode::SetVarTypeScoped`):
    /// registers the constraint ONLY in the env-scoped `__mutsu_type::`
    /// metadata, exactly like a typed parameter
    /// ([`Self::bind_param_type_constraint`]), and never in the global
    /// name-keyed metadata. The env entry is dropped with the routine frame
    /// and travels with a captured closure env, so the constraint cannot leak
    /// onto a same-named variable in another frame — the Text::CSV
    /// `t/66_formula.t` shape, where a module method's `my Str $e = ...`
    /// poisoned the caller script's untyped `$e` (see
    /// `news/2026-09/type-constraint-global-side-table-retired.md`).
    ///
    /// Since ADR-0042 slice 3 this differs from
    /// [`Self::set_var_type_constraint_decl`] only in NOT tagging a same-named
    /// env value with container metadata; both write the same single
    /// env-scoped lane.
    ///
    /// `plain_meta`, when given, says `constraint` is a plain type name (no
    /// `{key}` part, no surrounding whitespace — see
    /// `type_decl_constraint_is_plain_builtin`) and is the metadata value to
    /// store for it: the declaring op's own constant-pool string, so a
    /// re-registration stores the very allocation already there and the env
    /// write is skipped (`Env::insert_sym_unless_same`).
    ///
    /// `type_key` is `name_sym`'s `__mutsu_type::` key
    /// ([`Self::type_meta_key_for_sym`]), which the caller already derived.
    pub(crate) fn set_var_type_constraint_routine_scoped(
        &mut self,
        name: &str,
        name_sym: Symbol,
        type_key: Symbol,
        constraint: &str,
        plain_meta: Option<Value>,
    ) {
        debug_assert_eq!(type_key, Self::type_meta_key_for_sym(name_sym));
        let (value_type, key_type, meta) = match plain_meta {
            Some(meta) => (constraint, None, meta),
            None => {
                let info = Self::container_constraint_parts(name, constraint);
                let meta =
                    crate::runtime::constraint_meta::constraint_meta_value_str(info.value_type);
                (info.value_type, info.key_type, meta)
            }
        };
        // A spelling shorter than the type's own name cannot contain it, and
        // that settles every plain constraint without building a searcher.
        if value_type == "atomicint"
            || constraint.len() >= "atomicint".len() && constraint.contains("atomicint")
        {
            self.mark_atomic_var_seen(name);
        }
        // `__mutsu_type::<name>` arms no `note_env_key` latch, so the bare
        // variant is the same write without the prefix chain.
        self.env.insert_sym_unless_same(type_key, meta);
        // ADR-0042 slice 1: an object-hash's key type (`my %h{Int}`) must be
        // scoped the same way its value type is. `var_hash_key_constraint`
        // checks this env-scoped key first, so registering it here is what
        // lets the container-tagging step right after `SetVarTypeScoped`
        // (`exec_set_var_type`) embed the key type onto the freshly-declared
        // hash. Without it a key-only object hash declared inside a routine
        // (now scoped since step 3 stopped excluding `%` from the scoped
        // opcode) silently lost key-type enforcement.
        if let Some(key_type) = key_type {
            self.env.insert_sym(
                Self::hash_key_meta_key_for_sym(name_sym),
                crate::runtime::constraint_meta::constraint_meta_value_str(key_type),
            );
        } else if Self::may_carry_hash_key_meta(name) {
            self.env
                .remove_record_in_frame(Self::hash_key_meta_key_for_sym(name_sym));
        }
        Self::mark_env_type_constraint_seen_for(name_sym);
    }

    /// Whether `name` can have a `__mutsu_hash_key_type::` entry at all. Only a
    /// `%` variable's constraint has a key part (`container_constraint_parts`
    /// yields `key_type` for nothing else), so for every other name the entry
    /// is never written and clearing it is a guaranteed-miss env walk — one
    /// per typed declaration (#11467).
    #[inline]
    pub(crate) fn may_carry_hash_key_meta(name: &str) -> bool {
        name.starts_with('%')
    }

    fn set_var_type_constraint_impl(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        constraint: Option<&str>,
        tag_env_value: bool,
    ) {
        // `lookup`, not `intern` -- see `baked_param_name_sym` (#7766).
        debug_assert!(name_sym.is_none_or(|sym| Symbol::lookup(name) == Some(sym)));
        if let Some(constraint) = constraint {
            let name_sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
            let meta_key = Self::type_meta_key_for_sym(name_sym);
            let info = Self::container_constraint_parts(name, constraint);
            if info.value_type == "atomicint" || constraint.contains("atomicint") {
                self.mark_atomic_var_seen(name);
            }
            self.env.insert_sym(
                meta_key,
                crate::runtime::constraint_meta::constraint_meta_value_str(info.value_type),
            );
            Self::mark_env_type_constraint_seen_for(name_sym);
            if let Some(key_type) = info.key_type {
                self.env.insert_sym(
                    Self::hash_key_meta_key_for_sym(name_sym),
                    crate::runtime::constraint_meta::constraint_meta_value_str(key_type),
                );
            } else if Self::may_carry_hash_key_meta(name) {
                self.env
                    .remove_record_in_frame(Self::hash_key_meta_key_for_sym(name_sym));
            }
            // Only register container type metadata for container-sigil variables
            // (`@a`, `%h`). For scalar parameters (e.g. `Mu $a`) the bound value
            // may share an `Arc` with a caller's container, and tagging that Arc
            // would corrupt the caller's container type metadata via Arc pointer
            // keying (and Arc pointer reuse after drop).
            if tag_env_value && (name.starts_with('@') || name.starts_with('%')) {
                // Only the container sigils need the owned form — the value
                // tagging stores it on the container. The scalar path above
                // never materialises one, which is the whole point.
                let info = info.into_owned();
                self.register_var_container_type_metadata(name, &info);
            }
        } else {
            // Fast path for the overwhelmingly common case: a plain `my $x`
            // declaration clearing a constraint that was never set. Every such
            // declaration reaches here (via `SetVarDynamic`), so skip the two
            // removes unless there is actually something to clear.
            // `env_type_constraint_seen` latches true only once a
            // `__mutsu_type::*` entry has ever been inserted, so when it is
            // false no such env entry can exist to remove. Once it is set
            // (any program with one typed lexical) the two keys are the
            // per-name memoized symbols, not a `format!` + intern each.
            // The whole-program latch first, so a program with no typed lexical
            // at all still returns without interning the name; then the
            // per-name bit, which clears the common case in a program that has
            // one somewhere else.
            if !Self::env_type_constraint_seen() {
                return;
            }
            let name_sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
            if !Self::env_type_constraint_seen_for(name_sym) {
                return;
            }
            self.env
                .remove_record_in_frame(Self::type_meta_key_for_sym(name_sym));
            self.env
                .remove_record_in_frame(Self::hash_key_meta_key_for_sym(name_sym));
        }
    }

    /// Re-attach the key type of an object hash that is being bound to a `%`
    /// parameter whose own declaration says nothing about keys.
    ///
    /// Object-hash-ness lives in two places: `HashData::key_type` on the value,
    /// and the env-scoped `__mutsu_hash_key_type::` metadata every subscript
    /// path consults by name. Binding `my %o{Mu}` to a plain
    /// `sub f(%h)` parameter registered `%h` with the implicit value type `Any`
    /// and NO key type — which both hid the object-hash keying from `%h`'s
    /// subscripts (they stringified the key object, warning
    /// "Use of uninitialized value of type S in string context") and, because the
    /// registration re-tags the value, stripped `key_type` off the *caller's*
    /// hash. The entries stay physically `.WHICH`-keyed either way, so dropping
    /// the flag does not un-key them; it just makes them unreadable.
    ///
    /// A parameter imposes no key type of its own, so fold the argument's key
    /// type into the constraint (`Any` -> `Any{Mu}`) and let the normal
    /// registration path carry it. An explicitly key-typed parameter
    /// (`%h{Str}`) already carries one and is left alone.
    fn keep_object_hash_key_type(&self, name: &str, constraint: Option<String>) -> Option<String> {
        if !name.starts_with('%') {
            return constraint;
        }
        let Some(value_type) = constraint.as_deref() else {
            return constraint;
        };
        if value_type.contains('{') {
            return constraint;
        }
        let key_type = self.env.get(name).and_then(|v| match v.view() {
            ValueView::Hash(map) => map.key_type.clone().filter(|kt| !kt.is_empty()),
            _ => None,
        });
        match key_type {
            Some(kt) => Some(format!("{value_type}{{{kt}}}")),
            None => constraint,
        }
    }

    /// A sigilless parameter `\x` bound as an alias of the caller's variable
    /// `source` is that variable, so the declared type of the variable applies
    /// to it: record `declared` (the type the argument's `WrapVarRef` site
    /// resolved in the caller's own frame, `VarRef::declared`) under the
    /// parameter's own name and under the variable's, which is the name a store
    /// through the alias resolves to. The record walk does not enter the
    /// caller's frames for either any more (ADR-13757 step 4).
    // Cost: O(1) expected.
    pub(crate) fn alias_param_declared_type(
        &mut self,
        param: &str,
        source: &str,
        declared: &Value,
    ) {
        if !matches!(declared.view(), ValueView::Str(_)) {
            return;
        }
        // An `@`/`%` variable's declared type is its *element* type: the
        // parameter holds the Array/Hash itself, so recording it under the
        // parameter's name made `v = 3, 4` (for `my Int @a` bound to `\v`)
        // type-check the whole Array against `Int` (#20802). Its element
        // stores are checked against the aggregate's own metadata instead
        // (`exec_sigilless_aggregate_store_op`).
        let names: &[&str] = if source.starts_with(['@', '%']) {
            &[source]
        } else {
            &[param, source]
        };
        for &name in names {
            let sym = Symbol::intern(name);
            self.env
                .insert_sym(Self::type_meta_key_for_sym(sym), declared.clone());
            Self::mark_env_type_constraint_seen_for(sym);
        }
    }

    /// Register the type constraint of a *bound routine parameter*. For scalar
    /// parameters the constraint is written to the `env`-keyed
    /// `__mutsu_type::name` metadata, which is scoped — dropped when the
    /// callee's env is restored. That is what stops a typed parameter
    /// (`Str:D $x`) from leaking its constraint onto a same-named lexical in
    /// the *caller* (`my $x = f(...)`, where `f`'s parameter is also `$x`).
    /// Since ADR-0042 slice 3 retired the process-global side table this is
    /// simply how EVERY name-keyed constraint is registered; what still
    /// distinguishes a parameter is the `None` arm below, which must actively
    /// clear an inherited entry because an untyped parameter shadows a
    /// same-named outer lexical. Container parameters (`@a`/`%h`) go through
    /// the full `set_var_type_constraint`, which also tags the bound value so
    /// element checks can read the constraint off the container.
    pub(crate) fn bind_param_type_constraint(&mut self, name: &str, constraint: Option<&str>) {
        self.bind_param_type_constraint_sym(name, Symbol::intern(name), constraint);
    }

    /// [`Self::bind_param_type_constraint`] for a caller that already holds the
    /// parameter name's `Symbol` — see [`Interpreter::bind_param_value_sym`]
    /// for why the binder threads one symbol through the whole per-parameter
    /// path (#7736).
    pub(crate) fn bind_param_type_constraint_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
        constraint: Option<&str>,
    ) {
        // `lookup`, not `intern` -- see `baked_param_name_sym` (#7766).
        debug_assert_eq!(Symbol::lookup(name), Some(name_sym));
        if name.starts_with('@') || name.starts_with('%') {
            // The `@`/`%` path may *rewrite* the constraint (folding in an
            // argument's key type), so it keeps the owned form.
            let constraint = self.keep_object_hash_key_type(name, constraint.map(str::to_string));
            self.set_var_type_constraint(name, constraint);
            return;
        }
        let meta_key = Self::type_meta_key_for_sym(name_sym);
        // A SIGILLESS parameter passes `None` here — see
        // [`crate::ast::ParamDef::assignment_type_constraint`] — and so lands in
        // the `None` arm below, which is also what keeps the shadowing behaviour
        // that arm documents.
        match constraint {
            Some(c) => {
                let info = Self::container_constraint_parts(name, c);
                if info.value_type == "atomicint" || c.contains("atomicint") {
                    self.mark_atomic_var_seen(name);
                }
                self.env.insert_sym(
                    meta_key,
                    crate::runtime::constraint_meta::constraint_meta_value_str(info.value_type),
                );
                Self::mark_env_type_constraint_seen_for(name_sym);
            }
            None => {
                // The parameter has no type record of its own. A record in
                // the caller belongs to a different binding and must not
                // create a tombstone in this frame.
                self.env.remove_record_in_frame(meta_key);
            }
        }
    }

    /// The name-keyed type constraint currently in effect for `name`, or `None`.
    ///
    /// ADR-0042 slice 3: there is exactly ONE name-keyed lane left, the
    /// env-scoped `__mutsu_type::<name>` entry. It is dropped with the frame /
    /// block that declared it, so a typed declaration can no longer be observed
    /// from a scope it does not enclose. Everything else about a constraint —
    /// enforcement on assignment, on element stores, and through a
    /// differently-named bound alias — is read off the container that carries
    /// it (`ContainerCell`'s scalar `of`, `ArrayData`/`HashData`'s
    /// `value_type`/`key_type`), which is why deleting the global side table
    /// this method used to fall back to changed no observable behaviour.
    pub(crate) fn var_type_constraint(&self, name: &str) -> Option<String> {
        // Most programs declare no typed lexical at all; when the monotonic
        // flag is clear no `__mutsu_type::*` entry can exist, so skip the
        // intern + env probe entirely.
        // The program-wide latch first (no intern when the program declares no
        // typed lexical at all); `var_type_constraint_sym` then asks the same
        // question per name.
        if !Self::env_type_constraint_seen() {
            return None;
        }
        self.var_type_constraint_sym(Symbol::intern(name))
    }

    /// [`Self::var_type_constraint`] for a caller that holds the name as a
    /// symbol: the hot store paths (`SetLocal` has its slot's symbol,
    /// `SetGlobal` interns its constant once) probe this several times per
    /// store, and each `&str` probe re-hashed the name to find its symbol.
    pub(crate) fn var_type_constraint_sym(&self, name_sym: Symbol) -> Option<String> {
        let stored = self.var_type_constraint_value_sym(name_sym)?;
        match stored.view() {
            // `to_string` on the `Arc<String>` guard went through `Display`;
            // this is a plain copy of the bytes.
            ValueView::Str(tc) => Some(tc.as_str().to_owned()),
            _ => None,
        }
    }

    /// [`Self::var_type_constraint_sym`] without the copy: the env's own `Str`
    /// value, whose clone is a refcount bump rather than a fresh `String`.
    ///
    /// The constraint is only ever read, compared and passed on as a `&str`,
    /// so copying its bytes out of the env was one malloc **and** one free per
    /// typed store — `my int $i = nqp::add_i($i, 1)` paid both on every
    /// iteration. A caller that needs the `&str` holds this value and borrows
    /// through it (`exec_set_local_op_inner`); the owned-`String` wrapper
    /// above stays for the callers that keep the constraint past the borrow.
    pub(crate) fn var_type_constraint_value_sym(&self, name_sym: Symbol) -> Option<Value> {
        // Per NAME, not per program: in a program that declares any typed
        // lexical at all the whole-program latch is permanently on, so every
        // store of every *untyped* variable in it paid this env probe.
        if !Self::env_type_constraint_seen_for(name_sym) {
            return None;
        }
        let meta_key = self.type_meta_key_cached(name_sym);
        // A unit's own `@`/`%` lexical keeps its lane in the unit's record
        // once its load ended (#13086).
        Self::type_record_constraint(&self.declared_meta_lane(meta_key)?)
    }

    /// [`Self::var_type_constraint_value_sym`] for a variable the running code
    /// declares itself (`BindingDesc::declared_here`): its record is in the
    /// running frame, so the lookup ends at the frame root (ADR-13757 step 4).
    // Cost: O(1) for a name no typed declaration has used; else O(d), d = the
    // running frame's tiers.
    pub(crate) fn own_var_type_constraint_value_sym(&self, name_sym: Symbol) -> Option<Value> {
        if !Self::env_type_constraint_seen_for(name_sym) {
            return None;
        }
        let meta_key = self.type_meta_key_cached(name_sym);
        Self::type_record_constraint(self.env().get_record_in_frame(meta_key)?)
    }

    /// The constraint a `__mutsu_type::*` record holds.
    // Cost: O(1).
    fn type_record_constraint(stored: &Value) -> Option<Value> {
        match stored.view() {
            ValueView::Str(_) => Some(stored.clone()),
            // A `:=` rebind override (`runtime_var_bind_meta`): the value half
            // is the bound container's element type in effect right now.
            ValueView::Pair(_, current) if matches!(current.view(), ValueView::Str(_)) => {
                Some(current.clone())
            }
            _ => None,
        }
    }

    /// [`Self::type_meta_key_for_sym`] through a one-entry memo.
    ///
    /// The mapping from a name symbol to its `__mutsu_type::<name>` key is a
    /// pure function, fixed for the life of the process, so caching it is
    /// always sound. [`MetaNs::key`] already memoizes it — but in a
    /// thread-local `HashMap`, so every typed store paid a TLS access and a
    /// hash to re-learn a constant. A hot loop stores to the same variable
    /// every iteration, so one entry is all it takes to miss only once.
    ///
    /// [`MetaNs::key`]: crate::meta_ns::MetaNs::key
    fn type_meta_key_cached(&self, name_sym: Symbol) -> Symbol {
        match self.caches.type_meta_key_cache.get() {
            Some((cached_name, key)) if cached_name == name_sym => key,
            _ => {
                let key = Self::type_meta_key_for_sym(name_sym);
                self.caches.type_meta_key_cache.set(Some((name_sym, key)));
                key
            }
        }
    }

    /// [`Self::var_type_constraint`] taking the symbol when the caller has
    /// one (`code.locals_sym` is populated per slot but is an `Option`).
    #[inline]
    pub(crate) fn var_type_constraint_for(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<String> {
        match name_sym {
            Some(sym) => self.var_type_constraint_sym(sym),
            None => self.var_type_constraint(name),
        }
    }

    /// [`Self::var_type_constraint_for`] answering with the env's own `Str`
    /// value instead of a copy — see [`Self::var_type_constraint_value_sym`].
    #[inline]
    pub(crate) fn var_type_constraint_value_for(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<Value> {
        let sym = match name_sym {
            Some(sym) => sym,
            // The whole-program latch first, so a program with no typed
            // lexical at all does not intern the name just to miss.
            None if Self::env_type_constraint_seen() => Symbol::intern(name),
            None => return None,
        };
        self.var_type_constraint_value_sym(sym)
    }

    /// Whether any `atomicint`/atomic-storage variable has ever been registered
    /// *on this interpreter, or was inherited from the parent it was cloned
    /// from* (monotonic). One half of every READ gate, with
    /// [`Self::atomic_name_possible`] as the other: a thread cloned before an
    /// atomic was registered keeps reading its own same-spelled variables
    /// directly. The lane is keyed by bare name, so it cannot tell an unrelated
    /// `my $x` in such a worker from the atomic `$x` it shares a spelling with
    /// (ADR-0062), and `t/concurrency/thread-lock/atomic-lane-retired-mid-cas.t`
    /// pins that the worker's own `$x` is not answered from the lane. Deliberately
    /// a plain field, not the atomic below: this is read on the hottest op in the
    /// VM, and an opaque atomic load there is not free.
    #[inline(always)]
    pub(crate) fn atomic_var_seen(&self) -> bool {
        self.lexicals.atomic_var_seen
    }

    /// Whether any atomic variable has ever been registered *anywhere in the
    /// process* (monotonic). The cheap first half of
    /// [`Self::atomic_name_possible`], which is what the read and reset paths
    /// ask: it is process-global because `cas $x` inside a `start` block runs on
    /// the WORKER's interpreter, so a per-interpreter flag stays false in the
    /// parent, and a later `my $x` redeclaration there skipped the reset that
    /// detaches the new variable from the worker's shared atomic cell
    /// (`t/cross-thread-shared-var-writeback-coherence.t` 4/6 — a later block's
    /// `$seen` inherited an earlier block's contents). An over-set is
    /// conservative: it only makes the (correct) reset run.
    #[inline(always)]
    pub(crate) fn atomic_var_seen_anywhere() -> bool {
        ATOMIC_VAR_SEEN.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Latch [`Self::atomic_var_seen_anywhere`]. Reached only through
    /// [`Self::mark_atomic_var_seen`], which also records the name.
    pub(super) fn note_atomic_var_seen_anywhere() {
        ATOMIC_VAR_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        crate::spec_gate::note_change();
    }

    /// Whether any variable type constraint has ever been registered in this
    /// process (monotonic). See [`ENV_TYPE_CONSTRAINT_SEEN`] for why this is
    /// process-global rather than a per-interpreter field.
    #[inline(always)]
    pub(crate) fn env_type_constraint_seen() -> bool {
        ENV_TYPE_CONSTRAINT_SEEN.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Latch [`Self::env_type_constraint_seen`] and record `name_sym` in
    /// [`ENV_TYPE_CONSTRAINT_NAMES`]. Called at every `__mutsu_type::*` /
    /// `__mutsu_hash_key_type::*` env-insert site, which is why a gate may
    /// trust a clear bit: no insert can have happened without passing here.
    #[inline(always)]
    pub(crate) fn mark_env_type_constraint_seen_for(name_sym: Symbol) {
        ENV_TYPE_CONSTRAINT_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let (word, bit) = env_type_constraint_name_slot(name_sym);
        ENV_TYPE_CONSTRAINT_NAMES[word].fetch_or(bit, std::sync::atomic::Ordering::Relaxed);
    }

    /// Whether a type constraint could ever have been registered *for this
    /// name*. False means no `__mutsu_type::<name>` entry can exist, so a
    /// store to it needs none of the typed-lexical machinery; true means
    /// "maybe", and the caller does what it does today.
    ///
    /// This is the per-name replacement for [`Self::env_type_constraint_seen`]
    /// on the hot store paths — see [`ENV_TYPE_CONSTRAINT_NAMES`] for why the
    /// whole-program latch is the wrong question there.
    #[inline(always)]
    pub(crate) fn env_type_constraint_seen_for(name_sym: Symbol) -> bool {
        if !Self::env_type_constraint_seen() {
            return false;
        }
        let (word, bit) = env_type_constraint_name_slot(name_sym);
        ENV_TYPE_CONSTRAINT_NAMES[word].load(std::sync::atomic::Ordering::Relaxed) & bit != 0
    }

    /// Whether any sigilless-parameter alias (`__mutsu_sigilless_alias::name` env
    /// key) has ever been registered (monotonic). When false, the write-back path
    /// can skip the entire `propagate_sigilless_alias_chain` walk (which otherwise
    /// costs a `format!` + env lookup on every inc-dec / compound-assign).
    #[inline(always)]
    pub(crate) fn sigilless_alias_seen(&self) -> bool {
        self.lexicals.sigilless_alias_seen
    }

    /// Mark that a sigilless-parameter alias env key has been registered. Called at
    /// every `__mutsu_sigilless_alias::*` insert site (see `sigilless_alias_key`).
    pub(crate) fn mark_sigilless_alias_seen(&mut self) {
        self.lexicals.sigilless_alias_seen = true;
    }

    /// Get the evaluated `is default(...)` value for a class attribute.
    pub(crate) fn class_attribute_default(
        &self,
        class_name: &str,
        attr_name: &str,
    ) -> Option<Value> {
        self.registry()
            .class_attribute_defaults
            .get(class_name, attr_name)
            .cloned()
    }

    /// [`Self::class_attribute_default`], falling back to evaluating a
    /// role-composed attribute's deferred `is default(...)` expression.
    ///
    /// A *directly declared* class attribute's `is default(...)` is
    /// evaluated once at registration and cached in `class_attribute_defaults`
    /// (a `Value` table). A *role-composed* attribute's `is default(...)` may
    /// reference the role's type parameters (`is default(T)`), so it cannot
    /// be evaluated until composition — it is copied onto the consuming class
    /// as a raw expression in `class_attribute_default_exprs` instead (see
    /// `registration_class_compose.rs`). Reading only the `Value` table (as
    /// `class_attribute_default` does) silently treats a role-composed
    /// attribute as if it declared no default at all — this is the fallback
    /// that `apply_container_attribute_defaults` already applies for
    /// `@`/`%` element defaults; scalar restore-on-Nil callers need the same.
    pub(crate) fn class_attribute_default_with_role_fallback(
        &mut self,
        class_name: &str,
        attr_name: &str,
    ) -> Option<Value> {
        self.class_attribute_default(class_name, attr_name)
            .or_else(|| {
                let arg = self
                    .registry()
                    .class_attribute_default_exprs
                    .get(class_name, attr_name)
                    .cloned()?;
                self.eval_decl_trait_arg(&arg).ok()
            })
    }

    /// Get the `is DEPRECATED` message for a class attribute accessor.
    pub(crate) fn class_attribute_deprecated(
        &self,
        class_name: &str,
        attr_name: &str,
    ) -> Option<String> {
        let deprecated = &self.registry().class_attribute_deprecated;
        // The map is keyed by owned strings; do not build a key just to miss
        // in the (usual) empty map -- this runs on every accessor read.
        if deprecated.is_empty() {
            return None;
        }
        deprecated
            .get(&(class_name.to_string(), attr_name.to_string()))
            .cloned()
    }

    /// Attach an `is default(...)` element default to a container, returning
    /// the (possibly rebuilt) value. For both arrays and hashes the default is
    /// embedded in the backing `ArrayData`/`HashData` so it travels with the
    /// container through copy-on-write; callers MUST store the returned value
    /// back into the slot it came from.
    pub(crate) fn tag_container_default(&mut self, mut value: Value, default: Value) -> Value {
        if matches!(value.view(), ValueView::Array(..)) {
            let (mut arc, kind) = value.into_array().unwrap();
            if arc.default.as_deref() != Some(&default) {
                crate::gc::Gc::make_mut(&mut arc).default = Some(Box::new(default));
            }
            return Value::array_with_kind(arc, kind);
        }
        value.with_hash_mut(|map| {
            if map.default.as_deref() != Some(&default) {
                crate::gc::Gc::make_mut(map).default = Some(Box::new(default));
            }
        });
        value
    }

    /// Embed each `@`/`%` attribute's `is default(...)` element default (from
    /// `class_attribute_defaults`) into the freshly-constructed instance's
    /// containers, so a missing-element read returns the declared default and
    /// the value survives copy-on-write. Scalar attributes are skipped (their
    /// default is carried via `attr_var_defaults` and the unassigned-scalar read).
    pub(crate) fn apply_container_attribute_defaults(
        &mut self,
        class_sym: crate::symbol::Symbol,
        attributes: &mut crate::value::AttrMap,
    ) {
        let class_name = class_sym.as_str();
        // Fast gate: a class with no `is default(...)` element default makes every
        // per-attribute registry probe below return `None`, so the whole scan (the
        // keys `Vec` plus a `(String, String)` registry-key allocation per container
        // attribute) is pure waste. The per-class flag lives on the cached
        // `NativeCtorPlan`; `dispatch_bless` fetches (and caches) the plan before
        // calling here, so the cache hit covers every construction including the
        // first. A cache miss (unregistered / not-yet-planned class) falls through
        // to the full scan, which is safe.
        let skip = self
            .caches
            .native_ctor_plan_cache
            .get(&class_sym)
            .is_some_and(|p| !p.has_container_defaults);
        if skip {
            return;
        }
        let class_attrs = self.collect_class_attributes(class_name);
        for attr in &class_attrs {
            if !matches!(attr.sigil, '@' | '%') {
                continue;
            }
            let attr_name = &attr.name;
            let key = super::attribute_storage_key(&class_attrs, attr_name, attr.sigil);
            if !matches!(
                attributes.get(key).map(Value::view),
                Some(ValueView::Array(..)) | Some(ValueView::Hash(_))
            ) {
                continue;
            }
            // Prefer the already-evaluated default (non-generic classes); fall back
            // to a deferred expression carried from a parametric role, evaluated now
            // (the caller has bound the role's type params in `self.env`).
            let def = self
                .class_attribute_default(class_name, attr_name.as_str())
                .or_else(|| {
                    let arg = self
                        .registry()
                        .class_attribute_default_exprs
                        .get(class_name, attr_name)
                        .cloned()?;
                    self.eval_decl_trait_arg(&arg).ok()
                });
            if let Some(def) = def
                && let Some(val) = attributes.get(key).cloned()
            {
                // Tagging re-shapes the attribute's own container: a seeded
                // one stays seeded (`nqp::attrinited`).
                let tagged = self.tag_container_default(val, def);
                attributes.rewrite(key, tagged);
            }
        }
    }

    /// Get the element default for a container (Array/Hash).
    pub(crate) fn container_default(&self, value: &Value) -> Option<Value> {
        match value.view() {
            ValueView::Array(items, ..) => items.default.as_deref().cloned(),
            ValueView::Hash(map) => map.default.as_deref().cloned(),
            _ => None,
        }
    }

    /// The object-hash key type in effect for `name` (`my %h{Int}`), or `None`.
    ///
    /// The twin of [`Self::var_type_constraint`], and retired the same way by
    /// ADR-0042 slice 3: the env-scoped `__mutsu_hash_key_type::<name>` entry
    /// is the only name-keyed lane, with `HashData::key_type` on the value
    /// carrying it everywhere a name is not available. The attribute fallback
    /// stays — an attribute's declared type lives in the class registry and is
    /// not a lexical at all.
    pub(crate) fn var_hash_key_constraint(&self, name: &str) -> Option<String> {
        self.var_hash_key_constraint_sym(name, Symbol::intern(name))
    }

    /// [`Self::var_hash_key_constraint`] for a caller that already holds the
    /// name as a symbol, mirroring [`Self::var_type_constraint_sym`].
    ///
    /// The `&str` is still needed for the attribute fallback, which splits the
    /// twigil off the spelling; only the meta-key derivation takes the symbol.
    /// That is what the intern bought: `%h{$k}++` probes this once per
    /// increment, and re-hashing the name to rediscover a symbol the opcode's
    /// constant pool already holds was 1.35% of `benchmarks/word-count.raku`.
    pub(crate) fn var_hash_key_constraint_sym(
        &self,
        name: &str,
        name_sym: Symbol,
    ) -> Option<String> {
        let meta_key = Self::hash_key_meta_key_for_sym(name_sym);
        if let Some(lane) = self.declared_meta_lane(meta_key)
            && let ValueView::Str(tc) = lane.view()
        {
            return Some(tc.as_str().to_owned());
        }
        self.attr_hash_key_constraint(name)
    }

    /// [`Self::var_hash_key_constraint_sym`] for an attribute `%!x` whose
    /// declared type constraint `attr_tc` the caller already holds.
    // Cost: O(1) expected.
    pub(crate) fn var_hash_key_constraint_with_attr(
        &self,
        name_sym: Symbol,
        attr_tc: Option<&str>,
    ) -> Option<String> {
        let meta_key = Self::hash_key_meta_key_for_sym(name_sym);
        if let Some(lane) = self.declared_meta_lane(meta_key)
            && let ValueView::Str(tc) = lane.view()
        {
            return Some(tc.as_str().to_owned());
        }
        let (_, key_type) = crate::runtime::types::split_object_hash_constraint(attr_tc?);
        key_type.map(str::to_string)
    }

    /// [`Self::var_hash_key_constraint_sym`] for a variable the running code
    /// declares: its record was written in the running frame (or is the
    /// unit's own lane), so the lookup does not continue into the frames that
    /// called it and find a caller's same-named hash.
    // Cost: O(1) expected.
    pub(crate) fn own_var_hash_key_constraint_sym(&self, name_sym: Symbol) -> Option<String> {
        let meta_key = Self::hash_key_meta_key_for_sym(name_sym);
        let stored = self
            .env()
            .get_record_in_frame(meta_key)
            .cloned()
            .or_else(|| self.unit_lexical_meta_lane(meta_key))?;
        match stored.view() {
            ValueView::Str(tc) => Some(tc.as_str().to_owned()),
            _ => None,
        }
    }

    /// The key type of an object-hash *attribute* (`has Callable %!Conv{Mu:U}`)
    /// referenced as `%!Conv` / `%.Conv` inside a method. The lexical
    /// `__mutsu_hash_key_type::` lane cannot carry this — an attribute is not
    /// a lexical and its declared type lives in the class registry — so
    /// resolve it against the current `self`'s class, exactly as
    /// `scalar_attr_type_constraint` does for typed scalar attributes. The
    /// declared type is stored as `ValueType{KeyType}` (see
    /// `parser::stmt::decl::has_decl`), so the key part is split back out here.
    fn attr_hash_key_constraint(&self, name: &str) -> Option<String> {
        if !name.starts_with('%') {
            return None;
        }
        let tc = self.self_attr_type_constraint(name)?;
        let (_, key_type) = crate::runtime::types::split_object_hash_constraint(&tc);
        key_type.map(str::to_string)
    }
}

impl Interpreter {
    /// The methods a `.VAR` container descriptor answers ITSELF (ADR-0064).
    ///
    /// Everything NOT listed here is a question about the value the container
    /// holds, and Raku answers it from that value: `.VAR` hands back the real
    /// `Scalar`/`Array`/`Hash` container, and a container is transparent for
    /// ordinary method dispatch. Only the container's own properties -- its
    /// name, its dynamism, its declared default and element type, and its
    /// identity/type reflection -- stop at the descriptor.
    ///
    /// `defined` is deliberately owned: a container object is always concrete,
    /// so `my @a; @a[0].VAR.defined` is `True` in Raku even though the element
    /// is `Any`.
    /// The value a `.VAR` reflection descriptor's container currently holds,
    /// or `None` when `target` is not such a descriptor.
    ///
    /// An ELEMENT descriptor (`@a[0].VAR`, built by `builtin_index_var_meta`)
    /// carries the element it was built from: nothing else can find it again,
    /// because `__mutsu_var_target` names the *container* the element lives in,
    /// not the element.
    ///
    /// A VARIABLE descriptor (`$x.VAR`) carries either the variable's shared
    /// `ContainerRef` cell -- dereferenced here, so reads through the
    /// descriptor stay live -- or, when the variable is not boxed, the value
    /// the VM handed `.VAR`, refreshed on every `.VAR` call (see
    /// `var_meta_contained_snapshot`).
    pub(crate) fn var_meta_contained_value(&self, target: &Value) -> Option<Value> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        let map = attributes.as_map();
        let name = match map.get("__mutsu_var_target").map(Value::view) {
            Some(ValueView::Str(name)) => name.to_string(),
            _ => return None,
        };
        if let Some(v) = map.get("__mutsu_var_value") {
            return Some(v.with_deref(|inner| inner.clone()));
        }
        self.env
            .get(&name)
            .map(|v| v.with_deref(|inner| inner.clone()))
    }

    /// What a variable's `.VAR` descriptor should record as the value its
    /// container holds (ADR-0064).
    ///
    /// A variable that is currently boxed in a shared `ContainerRef` cell
    /// records the CELL: every read through the descriptor then dereferences
    /// it, so the descriptor tracks later assignments exactly as Raku's real
    /// container does. An unboxed variable has nothing shareable to point at,
    /// so it records `target` -- the value the VM handed this `.VAR` call,
    /// which is authoritative even when the env half of the dual store has not
    /// been synced from `locals` yet (a plain `my $x` inside a mainline block
    /// is frequently absent from `env` entirely).
    pub(crate) fn var_meta_contained_snapshot(&self, name: &str, target: &Value) -> Value {
        match self.env.get(name) {
            Some(v) if matches!(v.view(), ValueView::ContainerRef(_)) => v.clone(),
            _ => target.clone(),
        }
    }

    /// ADR-0064: dispatch a method on a `.VAR` container descriptor to the
    /// value the container holds.
    ///
    /// The stored/looked-up value is already in its ITEMIZED form -- that is
    /// how a real `Array`/`Hash` element and a `$`-variable's value are both
    /// represented (ADR-0040) -- which is what makes the two Raku spellings
    /// fall straight out:
    ///
    /// - `.gist` shows the container, so it renders the itemized value's
    ///   `.raku` (`@a[1].VAR.gist` is `$[3, 4]`, not `[3 4]`);
    /// - `.raku` shows the contained value, so it decontainerizes first
    ///   (`@a[1].VAR.raku` is `[3, 4]`).
    ///
    /// Both are `Scalar`-only: an `@`/`%` descriptor IS the container, so
    /// `@a.VAR.gist`/`.raku` are just the Array's own (`[1 [3, 4]]` /
    /// `[1, [3, 4]]`).
    pub(crate) fn try_var_meta_delegate(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if var_meta_owns_method(method) {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        // A native array's element descriptor (`IntPosRef` & co.) is the same
        // kind of thing as a `Scalar`: a per-element container whose content
        // the descriptor stands in for.
        let is_scalar_container = class_name == crate::sym!("Scalar") || class_name.as_str().ends_with("PosRef");
        let value = self.var_meta_contained_value(target)?;
        // A `Scalar` container is NOT `Positional`, so subscripting it follows
        // the one-item rule every non-positional value obeys (`42[0]` is `42`,
        // `42[1]` is an X::OutOfRange over `0..0`) -- with the container itself
        // as that one item. Delegating instead would subscript the CONTENT
        // (`@a[1].VAR[0]` would be `3`), which is a level too deep: raku
        // answers `$[3, 4]`.
        if is_scalar_container
            && method == "AT-POS"
            && let [index] = args
            && let Some(i) = index.as_int()
        {
            return Some(if i == 0 {
                Ok(value)
            } else {
                Ok(RuntimeError::out_of_range_failure(
                    "Index",
                    Value::int(i),
                    "0..0",
                ))
            });
        }
        if is_scalar_container && args.is_empty() {
            match method {
                "gist" => return Some(self.call_method_with_values(value, "raku", vec![])),
                "raku" => {
                    return Some(self.call_method_with_values(
                        value.deitemize_element(),
                        "raku",
                        vec![],
                    ));
                }
                _ => {}
            }
        }
        Some(self.call_method_with_values(value, method, args.to_vec()))
    }
}

/// The methods a `.VAR` container descriptor answers ITSELF (ADR-0064).
///
/// Everything NOT listed here is a question about the value the container
/// holds, and Raku answers it from that value: `.VAR` hands back the real
/// `Scalar`/`Array`/`Hash` container, and a container is transparent for
/// ordinary method dispatch. Only the container's own properties -- its name,
/// its dynamism, its declared default and element type, and its identity/type
/// reflection -- stop at the descriptor.
///
/// `defined` is deliberately owned: a container object is always concrete, so
/// `my @a; @a[0].VAR.defined` is `True` in Raku even though the element is
/// `Any`.
pub(crate) fn var_meta_owns_method(method: &str) -> bool {
    // Metamethods (`.^name`, `.^mro`, ...) and private calls describe the
    // descriptor's own type; they never reach the contained value.
    method.starts_with('^')
        || method.starts_with('!')
        || matches!(
            method,
            "VAR"
                | "var"
                | "block"
                | "name"
                | "dynamic"
                | "default"
                | "of"
                | "WHICH"
                | "WHAT"
                | "HOW"
                | "WHO"
                | "WHY"
                | "WHERE"
                | "REPR"
                | "DEFINITE"
                | "defined"
                | "isa"
                | "does"
                | "self"
        )
}

/// Is `target` a `.VAR` container descriptor that must NOT answer `method`
/// natively? (ADR-0064.)
///
/// The native method tables see an attribute-only `Instance` and would answer
/// `.elems`/`.gist`/`.raku`/... out of an empty attribute map. Only the
/// interpreter can resolve the value the container holds -- for a variable
/// descriptor that means reading the variable's live env entry -- so the
/// native fast paths defer, and `Interpreter::try_var_meta_delegate` takes it.
pub(crate) fn var_meta_descriptor_defers(target: &Value, method: &str) -> bool {
    !var_meta_owns_method(method)
        && matches!(
            target.view(),
            ValueView::Instance { attributes, .. }
                if matches!(
                    attributes.as_map().get("__mutsu_var_target").map(Value::view),
                    Some(ValueView::Str(_))
                )
        )
}
