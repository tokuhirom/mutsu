//! Class/role introspection helpers: native-method tables, user-method and
//! accessor presence checks, class-level attribute lookup/mutation, and
//! attribute collection across the MRO and composed roles. Lifecycle/MRO lives
//! in `class`; instance-method dispatch in `class_dispatch`.

use super::user_method_probe_memo::probe_key;
use super::*;

/// Winner of the per-MRO-level race among user methods and attribute
/// accessors (see `resolve_user_method_or_accessor`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum UserMethodOrAccessor {
    Method,
    Accessor,
    ClassScopedAccessor(crate::symbol::Symbol),
}

/// What a read of a public attribute accessor needs to know about its
/// declaration (see `Interpreter::find_public_class_attribute`).
#[derive(Clone, Copy)]
pub(crate) struct PublicAttributeShape {
    pub(crate) sigil: char,
    pub(crate) is_public: bool,
    pub(crate) is_rw: bool,
}

impl Interpreter {


    /// Check whether the class (or its MRO ancestors) has a `new` method
    /// variant with a non-named positional parameter whose type matches the
    /// given value.  This is used by the coercion fallback: only try `new`
    /// when there is an explicit `new(TargetType:U: ValueType $x)` multi.
    pub(super) fn class_has_new_accepting_positional(
        &mut self,
        class_name: &str,
        value: &Value,
    ) -> bool {
        let mro = self.types.class_mro(class_name);
        for cn in mro.iter() {
            let methods = self.types.registry().user_method_overloads(cn.as_str(), "new");
            if let Some(overloads) = methods {
                for method in &overloads {
                    // Look for a positional (non-named, non-invocant) param
                    // that type-matches the value.
                    let has_matching_positional = method.param_defs.iter().any(|pd| {
                        !pd.named
                            && !pd.is_invocant
                            // An UNTYPED positional is an `Any` parameter, which
                            // accepts the value: `method new($v) { self.bless(:$v) }`
                            // is an explicit positional constructor and rakudo
                            // coerces through it. Only the default constructor
                            // (named-only params) must stay out of coercion.
                            && pd
                                .type_constraint
                                .as_deref()
                                .is_none_or(|tc| self.type_matches_value(tc, value))
                    });
                    if has_matching_positional {
                        return true;
                    }
                }
            }
        }
        false
    }



    // Cost: O(1) amortized (the MRO walk is memoized per `(class, method)` for
    // one registry write generation); a miss is O(d), d = MRO depth.
    pub(crate) fn is_native_method(&mut self, class_name: &str, method_name: &str) -> bool {
        if hardcoded_native_method(class_name, method_name) {
            return true;
        }
        // A `%?RESOURCES` entry shares the `IO::Path` rows without an
        // `IO::Path` in its MRO (#15818): its native methods are the path's.
        // Only the methods that take an argument: the table answers a call with
        // plain arguments itself, and this is the by-owner fallback for the
        // others (an `IO::Path` destination). The no-argument rows (`Str`, and
        // `Mu`'s `Stringy`) stay where they are, so `~$resource` still reaches
        // its `Mu` frame (#16095).
        if class_name == "Distribution::Resource" {
            return crate::builtins::method_table::distribution_resource::resource_answers(
                method_name,
            ) && io_path_method_takes_arguments(method_name)
                && self.is_native_method("IO::Path", method_name);
        }
        match (probe_key(class_name), probe_key(method_name)) {
            (Some(class), Some(method)) => self.is_native_method_memo(class, method),
            _ => self.types.is_native_method_uncached(class_name, method_name),
        }
    }


    /// [`Self::is_native_method`] for a caller that holds both names as
    /// symbols: the memo is keyed by symbol, so neither name is looked up.
    // Cost: O(1) amortized, as `is_native_method`.
    pub(crate) fn is_native_method_sym(
        &mut self,
        class: crate::symbol::Symbol,
        method: crate::symbol::Symbol,
    ) -> bool {
        let (class_name, method_name) = (class.as_str(), method.as_str());
        if hardcoded_native_method(class_name, method_name)
            || class_name == "Distribution::Resource"
        {
            return self.is_native_method(class_name, method_name);
        }
        self.is_native_method_memo(class, method)
    }

    pub(crate) fn has_user_method(&mut self, class_name: &str, method_name: &str) -> bool {
        self.has_user_method_sym(class_name, crate::symbol::Symbol::intern(method_name))
    }

    /// [`Self::has_user_method`] for a caller that already holds the method
    /// name interned — the compiled dispatch entries do, and on a `Match`
    /// receiver the intern alone was a measurable share of the call (#8888).
    // Cost: O(1) amortized (memoized per `(class, method)` for one registry
    // write generation, see `user_method_probe_memo.rs`); a miss is O(d),
    // d = MRO depth.
    pub(crate) fn has_user_method_sym(
        &mut self,
        class_name: &str,
        name_sym: crate::symbol::Symbol,
    ) -> bool {
        match probe_key(class_name) {
            Some(class) => self.has_user_method_memo(class, name_sym),
            None => self.types.has_user_method_uncached(class_name, name_sym),
        }
    }

    /// [`Self::has_user_method_sym`] for a class already held as a symbol: no
    /// re-lookup of its name.
    // Cost: as `has_user_method_sym`.
    pub(crate) fn has_user_method_of(
        &mut self,
        class: crate::symbol::Symbol,
        name_sym: crate::symbol::Symbol,
    ) -> bool {
        self.has_user_method_memo(class, name_sym)
    }



    /// [`Self::has_user_method`] widened to a bare role name. A punned role
    /// (`Role.new`) carries the role as its type name, but the role's methods
    /// live in the role registry, which the class MRO does not reach — so a
    /// classes-only lookup answers `false` for every method a punned role
    /// declares.
    pub(crate) fn has_user_method_including_role(&mut self, name: &str, method_name: &str) -> bool {
        if self.has_user_method(name, method_name) {
            return true;
        }
        self.types.role_declares_public_method(name, method_name)
    }

    /// [`Self::has_user_method_including_role`] for a class and method
    /// already held as symbols: the class probe is the memoized one, with no
    /// re-hash of either name (an element store on an instance asks it on
    /// every store).
    // Cost: O(1) amortized on the class probe (see `has_user_method_of`);
    // the role fallback is one role-table probe.
    pub(crate) fn has_user_method_including_role_of(
        &mut self,
        class: crate::symbol::Symbol,
        method: crate::symbol::Symbol,
    ) -> bool {
        self.has_user_method_of(class, method)
            || self.types.role_declares_public_method(class.as_str(), method.as_str())
    }


    /// Grammar dispatch also has to see public methods declared by an
    /// un-punned role composed onto the grammar. Those methods remain in the
    /// role registry rather than the class method table, but they override
    /// Grammar's native `parse`/`subparse`/`parsefile` entry points.
    ///
    /// This sits on the per-call method-dispatch path of every instance (a
    /// `Match` receiving `.Str`/`.chars`/`.from` included), so the checks run
    /// cheapest first. `class_is_grammar` goes last: for a built-in receiver
    /// such as `Match` it is not in the class table and falls back to a
    /// `::`-tail scan of every registered class, which cost ~115k
    /// instructions per call and 44% of `bench-regex-capture`.
    // Cost: O(1) amortized (memoized per `(class, method)` for one registry
    // write generation); a miss is O(d + r), d = MRO depth, r = registered
    // roles, plus the O(d^2) grammar-ancestry walk when a role on the MRO
    // declares the method.
    pub(crate) fn grammar_has_user_method(&mut self, name: &str, method_name: &str) -> bool {
        match (probe_key(name), probe_key(method_name)) {
            (Some(class), Some(method)) => self.grammar_has_user_method_memo(class, method),
            _ => self.grammar_has_user_method_sym(name, crate::symbol::Symbol::intern(method_name)),
        }
    }

    /// [`Self::grammar_has_user_method`] for a caller that already holds the
    /// method name interned (see [`Self::has_user_method_sym`]).
    pub(crate) fn grammar_has_user_method_sym(
        &mut self,
        name: &str,
        method_sym: crate::symbol::Symbol,
    ) -> bool {
        if self.has_user_method_sym(name, method_sym) {
            return true;
        }
        let method_name = method_sym.as_str();
        let role_declares_it = {
            let registry = self.types.registry();
            !registry.roles.is_empty()
                && registry.roles.values().any(|role_def| {
                    role_def
                        .methods
                        .get(method_name)
                        .is_some_and(|defs| defs.iter().any(|d| !d.is_private))
                })
        };
        role_declares_it
            && self.types.mro_readonly(name).iter().any(|owner| {
                self.types.registry()
                    .roles
                    .get(owner.as_str())
                    .and_then(|role_def| role_def.methods.get(method_name))
                    .is_some_and(|defs| defs.iter().any(|d| !d.is_private))
            })
            && self.class_is_grammar(name)
    }


    /// Choose the method or accessor at each MRO level. A child's accessor
    /// shadows a parent's method (Zef::Distribution's `has $.name` is one
    /// example). Within a level: local method, class-scoped accessor, public
    /// accessor, then role method (6.c S14-roles/attributes.t).
    pub(crate) fn resolve_user_method_or_accessor(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> Option<UserMethodOrAccessor> {
        self.resolve_user_method_or_accessor_sym(
            class_name,
            crate::symbol::Symbol::intern(method_name),
        )
    }

    /// [`Self::resolve_user_method_or_accessor`] for a caller that already
    /// holds the method name interned (see [`Self::has_user_method_sym`]).
    // Cost: O(1) amortized (memoized per `(class, method)` for one registry
    // write generation, see `user_method_probe_memo.rs`); a miss is O(d),
    // d = MRO depth.
    /// [`Self::resolve_user_method_or_accessor_sym`] for a class already held
    /// as a symbol.
    // Cost: as `resolve_user_method_or_accessor_sym`.
    pub(crate) fn resolve_user_method_or_accessor_of(
        &mut self,
        class: crate::symbol::Symbol,
        name_sym: crate::symbol::Symbol,
    ) -> Option<UserMethodOrAccessor> {
        self.resolve_user_method_or_accessor_memo(class, name_sym)
    }

    pub(crate) fn resolve_user_method_or_accessor_sym(
        &mut self,
        class_name: &str,
        name_sym: crate::symbol::Symbol,
    ) -> Option<UserMethodOrAccessor> {
        match probe_key(class_name) {
            Some(class) => self.resolve_user_method_or_accessor_memo(class, name_sym),
            None => self.resolve_user_method_or_accessor_uncached(class_name, name_sym),
        }
    }

    /// The MRO walk behind [`Self::resolve_user_method_or_accessor_sym`],
    /// unmemoized.
    // Cost: O(d), d = MRO depth.
    pub(super) fn resolve_user_method_or_accessor_uncached(
        &mut self,
        class_name: &str,
        name_sym: crate::symbol::Symbol,
    ) -> Option<UserMethodOrAccessor> {
        let method_name = name_sym.as_str();
        let mro = self.types.class_mro(class_name);
        // The method name is interned once for the whole walk (by the caller),
        // and each level's own name is already a `Symbol` -- the `&str` probes
        // below re-interned both on every MRO level of every dispatch.
        for cn in mro.iter() {
            let is_ancestor = cn.as_str() != class_name;
            let (has_local_method, has_role_method, has_attr, has_class_attr, has_native) = {
                let registry = self.types.registry();
                if let Some(class_def) = registry.classes.get(cn.as_str()) {
                    let (local, role) =
                        registry.user_method_local_role_presence_sym(*cn, name_sym, is_ancestor);
                    let attr = registry.accessor_is_public_sym(*cn, name_sym) == Some(true);
                    let class_attr = class_def.class_level_attrs.contains_key(method_name);
                    // A built-in class (e.g. Proc) may register a public attribute
                    // for `.raku`/introspection while a native method of the same
                    // name is the real getter (its computed fallbacks differ from
                    // the raw seeded default). The native method wins over the
                    // auto-generated accessor at this level.
                    let native = class_def.native_methods.contains(method_name);
                    (local, role, attr, class_attr, native)
                } else if let Some(role_def) = registry.roles.get(cn.as_str()) {
                    // A punned role used as a parent class: its own methods
                    // and attribute accessors sit at this MRO level. A stub
                    // (`method m {...}`) only requires the method: a class
                    // composing the role satisfies it with an inherited one,
                    // a built-in parent's included (`Attribute+{R}`), so it
                    // never answers the call itself.
                    let local = role_def.methods.get(method_name).is_some_and(|defs| {
                        defs.iter()
                            .any(|d| !d.is_private && !crate::runtime::registration::is_stub_routine_body(&d.body))
                    });
                    let attr = role_def
                        .attributes
                        .iter()
                        .any(|a| a.is_public && a.name == method_name);
                    (local, false, attr, false, false)
                } else {
                    (false, false, false, false, false)
                }
            };
            if has_local_method {
                return Some(UserMethodOrAccessor::Method);
            }
            if has_class_attr {
                return Some(UserMethodOrAccessor::ClassScopedAccessor(*cn));
            }
            if has_attr {
                // A native getter for the same name (built-in classes only)
                // supersedes the auto-generated accessor.
                if has_native {
                    return Some(UserMethodOrAccessor::Method);
                }
                // "Class entities beat role entities" only applies when the
                // attribute really IS a class entity. When BOTH the accessor
                // and the method were contributed by composed roles
                // (`role R { has Str $.n; method n { ... } }`), the role's
                // explicit method wins — raku answers from `method n`, not from
                // the accessor. Without this, the role method became
                // unreachable as soon as the composing class had any body at
                // all (an empty body never syncs the accessor column, which is
                // why `class J does R { }` accidentally behaved correctly).
                if has_role_method && self.types.attribute_is_role_contributed(cn.as_str(), method_name) {
                    return Some(UserMethodOrAccessor::Method);
                }
                return Some(UserMethodOrAccessor::Accessor);
            }
            if has_role_method {
                return Some(UserMethodOrAccessor::Method);
            }
        }
        None
    }

    /// Return the declaring class of the public accessor that wins method
    /// resolution for `method_name`, or `None` when an explicit method wins or
    /// no public accessor exists. The owner is needed to find a wrap chain
    /// installed through the accessor's Method meta-object.
    // Cost: O(1) amortized (two memoized probes); a miss is O(d), d = MRO depth.
    pub(crate) fn attribute_accessor_owner(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> Option<crate::symbol::Symbol> {
        let name = probe_key(method_name)?;
        if !matches!(
            self.resolve_user_method_or_accessor_sym(class_name, name),
            Some(UserMethodOrAccessor::Accessor)
        ) {
            return None;
        }
        self.first_public_accessor_owner(class_name, name)
    }


    /// Accessor-slot promotion gate: when `method_name` is a public `is rw`
    /// attribute accessor, return `Some(declared type constraint)` (`Some(None)`
    /// for an untyped rw attribute). `None` means the accessor is not rw — a
    /// want-ref read must NOT promote the slot (raku returns the decont'd value
    /// there, so `my $r := $obj.ro-attr; $r = v` stays an immutable-value error).
    // Cost: O(1) amortized: memoized per `(class, accessor)` for one method
    // generation; a miss is O(a + d), a = attributes over the MRO, d = MRO depth.
    pub(crate) fn rw_accessor_type_constraint(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> Option<Option<String>> {
        // Read on every container-wanting accessor call (`my $v := $o.x`,
        // `$o."$name"()` bound): collecting the class's attributes clones
        // every attribute definition along the MRO (#17811).
        self.refresh_method_caches_for_generation();
        let key = (Symbol::intern(class_name), Symbol::intern(method_name));
        if let Some(answer) = self.caches.rw_accessor_constraint.get(&key) {
            return answer.clone();
        }
        let answer = self.rw_accessor_type_constraint_uncached(class_name, method_name);
        self.caches.rw_accessor_constraint.insert(key, answer.clone());
        answer
    }

    fn rw_accessor_type_constraint_uncached(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> Option<Option<String>> {
        let attrs = self.types.collect_class_attributes(class_name);
        let is_rw = attrs
            .iter()
            .any(|attr| attr.is_public && attr.is_rw && attr.name == method_name);
        if !is_rw {
            return None;
        }
        let mro = self.types.class_mro(class_name);
        for cn in mro.iter() {
            if let Some(tc) = self.get_attr_type_constraint(cn.as_str(), method_name) {
                return Some(Some(tc));
            }
        }
        Some(None)
    }








    /// The positional state every Raku `Cursor` (and hence every grammar
    /// cursor) exposes. mutsu mints a cursor as an instance of the grammar
    /// carrying these in its attribute map; the grammar itself declares none of
    /// them, so the generic accessor path consults this list before applying the
    /// "user-declared class has only its declared accessors" rule.
    pub(crate) fn is_cursor_state_attribute(name: &str) -> bool {
        matches!(name, "pos" | "orig" | "target" | "from" | "to")
    }

    /// Read the built-in position of a cursor after ordinary method lookup
    /// declines. An attribute declared on the grammar takes precedence.
    // Cost: O(a + m), a = declared attributes, m = classes in the MRO,
    // plus building the cached attribute list if it is absent.
    pub(crate) fn cursor_state_accessor(
        &mut self,
        target: &Value,
        name: &str,
        declared: Option<&[ClassAttributeDef]>,
    ) -> Option<Value> {
        if !Self::is_cursor_state_attribute(name) {
            return None;
        }
        let ValueView::Instance { class_name, attributes, .. } = target.view() else {
            return None;
        };
        let value = {
            let map = attributes.as_map();
            // A cursor stores the subject under `orig`; `target` exposes it too.
            map.get(name)
                .or_else(|| (name == "target").then(|| map.get("orig")).flatten())
                .cloned()?
        };
        let cached;
        let declared = if let Some(attrs) = declared {
            attrs
        } else {
            cached = self.class_attributes_shared(class_name.as_str());
            cached.as_slice()
        };
        if declared.iter().any(|attr| attr.name == name)
            || !self.types.mro_readonly(class_name.as_str()).iter().any(|class| class == "Grammar")
        {
            return None;
        }
        Some(value)
    }

    /// [`crate::runtime::type_state::TypeState::collect_class_attributes`] without the per-call clone of every
    /// attribute definition: the merged list is built once per class and
    /// registry `type_stamp`, and handed out shared. For a caller that only
    /// reads the list.
    // Cost: O(1) amortized; O(m * a) on a miss, m = classes in the MRO, a =
    // attributes per class.
    pub(crate) fn class_attributes_shared(
        &mut self,
        class_name: &str,
    ) -> std::sync::Arc<Vec<ClassAttributeDef>> {
        let key = Symbol::intern(class_name);
        if self.caches.class_attributes_stamp == self.types.registry().type_stamp()
            && let Some(attrs) = self.caches.class_attributes_shared.get(&key)
        {
            return std::sync::Arc::clone(attrs);
        }
        let attrs = std::sync::Arc::new(self.types.collect_class_attributes(class_name));
        // Building the list may itself have touched the registry (an MRO
        // memo): file the entry under the stamp it is valid for now.
        let stamp = self.types.registry().type_stamp();
        if self.caches.class_attributes_stamp != stamp {
            self.caches.class_attributes_shared.clear();
            self.caches.class_attributes_stamp = stamp;
        }
        self.caches
            .class_attributes_shared
            .insert(key, std::sync::Arc::clone(&attrs));
        attrs
    }





}

/// Hardcoded native-method names for the handful of built-in classes
/// whose getters/setters are implemented by dedicated `native_io_*`/
/// native dispatch helpers rather than through `ClassDef::native_methods`
/// (the `is native(&sym)` trait registry). Exact class-name match only —
/// does not apply to subclasses. Shared with `resolve_sequence`'s
/// `ResolvedCandidate::NativeCallBinding` detection (ADR-0019 E4b step 3,
/// `todo/deep/adr0019-e4b-should-bypass-native-fastpath-decomposition.md`)
/// so the two stay in lockstep by construction rather than by discipline.
pub(super) fn hardcoded_native_method(class_name: &str, method_name: &str) -> bool {
    // IO::Pipe has native methods handled by native_io_pipe
    if class_name == "IO::Pipe"
        && matches!(
            method_name,
            "slurp"
                | "slurp-rest"
                | "Str"
                | "gist"
                | "encoding"
                | "close"
                | "split"
                | "print"
                | "say"
                | "put"
                | "flush"
                | "write"
                | "get"
                | "lines"
                | "words"
                | "getc"
                | "readchars"
                | "read"
                | "comb"
                | "Supply"
                | "opened"
                | "eof"
                | "proc"
                | "IO"
                | "path"
                | "printf"
                | "print-nl"
                | "spurt"
                | "WRITE"
                | "t"
                | "out-buffer"
                | "nl-in"
                | "nl-out"
        )
    {
        return true;
    }
    // IO::Special has native methods handled by native_io_special: every
    // declared one is a row of the method table (ADR-11276 §9.22); `new` is
    // the constructor, `Bool`/`defined` are `Mu`'s.
    if class_name == "IO::Special"
        && (matches!(method_name, "new" | "Bool" | "defined")
            || owner_declares_row(&["IO::Special", "Mu"], method_name))
    {
        return true;
    }
    // IO::Handle has native methods handled by native_io_handle: every one is
    // a row of the method table (ADR-11276 §9.20), `perl` being `raku`.
    if class_name == "IO::Handle" && owner_declares_row(&["IO::Handle", "Mu"], method_name) {
        return true;
    }
    // IO::Path's comb reads file content and combs the result.
    if class_name == "IO::Path" && method_name == "comb" {
        return true;
    }
    // Thread native methods: rows of the method table (ADR-11276 §9.22).
    // `run` answers the invocant itself, which the native path's copy
    // rebuilt from the attributes is not: its late row is reached by the
    // receiver's MRO (§9.139).
    if class_name == "Thread"
        && (method_name == "WHAT"
            || (method_name != "run" && owner_declares_row(&["Thread"], method_name)))
    {
        return true;
    }
    // Raku::SysConfig -- the object `nqp::gethllsym("default",
    // "SysConfig")` hands back (see `Interpreter::bootstrap_hll_syms`
    // and `native_sys_config`).
    if class_name == "Raku::SysConfig" && method_name == "rakudo-build-config" {
        return true;
    }
    // VM native methods
    if class_name == "VM"
        && matches!(
            method_name,
            "name"
                | "auth"
                | "version"
                | "osname"
                | "precomp-ext"
                | "precomp-target"
                | "prefix"
                | "desc"
                | "signature"
                | "config"
                | "properties"
                | "raku"
                | "platform-library-name"
                | "request-garbage-collection"
                | "gist"
                | "Str"
        )
    {
        return true;
    }
    false
}

/// Whether `IO::Path` declares a row for `method` that takes an argument.
// Cost: two hash lookups.
pub(super) fn io_path_method_takes_arguments(method: &str) -> bool {
    let method = Symbol::intern(method);
    let owner = crate::sym!("IO::Path");
    (1..=2).any(|arity| crate::builtins::method_table::owner_row(owner, method, arity).is_some())
}

/// Whether one of `owners` has a row for `method` at any arity a native call
/// carries (`perl` is `Mu.raku`'s spelling).
// Cost: O(o), o = owners, three hash lookups each.
fn owner_declares_row(owners: &[&str], method: &str) -> bool {
    let method = Symbol::intern(if method == "perl" { "raku" } else { method });
    owners.iter().any(|owner| {
        let owner = Symbol::intern(owner);
        (0..=2).any(|arity| crate::builtins::method_table::owner_row(owner, method, arity).is_some())
    })
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn class_has_method(&mut self, class_name: &str, method_name: &str) -> bool {
        // Read guard first: this is a pure question, and `registry_mut()`'s
        // first mutable deref deep-clones the WHOLE registry whenever a thread
        // clone shares the `Arc` (`RegistryWriteGuard::deref_mut`). A `supply`
        // block registering one `whenever` is enough to make that share
        // permanent, so asking through the write side cost one full registry
        // copy per dispatch that reached here — 8.7% of the per-frame work in
        // Cro's HTTP/2 request parser (#7667).
        if let Some(answer) = self
            .registry()
            .class_has_method_readonly(class_name, method_name)
        {
            return answer;
        }
        self.registry_mut()
            .class_has_method(class_name, method_name)
    }

    pub(crate) fn class_has_user_method(&mut self, class_name: &str, method_name: &str) -> bool {
        // See `class_has_method` above for why the read guard comes first.
        if let Some(answer) = self
            .registry()
            .class_has_user_method_readonly(class_name, method_name)
        {
            return answer;
        }
        self.registry_mut()
            .class_has_user_method(class_name, method_name)
    }

    /// Whether any class in `class_name`'s MRO declares a user-written `new`.
    /// `false` means every `new` reachable on it is the native/default
    /// constructor, whose signature is not in the method registry — so
    /// [`crate::runtime::Interpreter::class_has_new_accepting_positional`], which only inspects user
    /// overloads, cannot answer for it.
    pub(super) fn class_declares_user_new(&mut self, class_name: &str) -> bool {
        self.class_mro(class_name).iter().any(|cn| {
            self.registry()
                .user_method_overloads(cn.as_str(), "new")
                .is_some()
        })
    }

    /// The MRO walk behind [`crate::runtime::Interpreter::is_native_method`], unmemoized.
    // Cost: O(d), d = MRO depth.
    pub(super) fn is_native_method_uncached(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> bool {
        let mro = self.class_mro(class_name);
        for cn in mro.iter() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str())
                && class_def.native_methods.contains(method_name)
            {
                return true;
            }
        }
        false
    }

    /// The MRO walk behind [`crate::runtime::Interpreter::has_user_method_sym`], unmemoized.
    // Cost: O(d), d = MRO depth.
    pub(super) fn has_user_method_uncached(
        &mut self,
        class_name: &str,
        name_sym: crate::symbol::Symbol,
    ) -> bool {
        let mro = self.class_mro(class_name);
        // Symbol-keyed: the MRO is already `Symbol`s, so the per-level probe
        // interns nothing (the `&str` API re-interned owner AND name at every
        // level) and clones no candidate list (see
        // `Registry::user_method_public_presence`).
        let registry = self.registry();
        for cn in mro.iter() {
            if let Some(any_public) = registry.user_method_public_presence(*cn, name_sym) {
                return any_public;
            }
        }
        false
    }

    /// Whether `class_name` is a class the program declared whose MRO has no
    /// `Any` (`class C is Mu`): Rakudo's `Any`-level methods do not exist on
    /// it. A builtin class (not registered with an MRO) is not one.
    // Cost: O(d), d = MRO depth.
    pub(crate) fn is_user_class_without_any(&self, class_name: &str) -> bool {
        // The registered MRO of a class inheriting a builtin ends at that
        // builtin (`X::AdHoc` -> `Exception`) without spelling out the
        // builtin's own `Any`, so a catalog type among the ancestors counts as
        // an `Any` root; only a chain of declared classes ending at `Mu` has none.
        self.registry().classes.get(class_name).is_some_and(|def| {
            !def.mro.is_empty()
                && def.mro.iter().all(|n| {
                    let n = n.resolve();
                    n != "Any" && (n == "Mu" || crate::builtin_types::catalog::builtin_type_mro_syms(&n).is_none())
                })
        })
    }

    /// Whether the role named `name` declares a public method `method_name`.
    /// What a core role only requires (`Iterator`'s `pull-one`) does not count:
    /// a built-in iterator is of the type `Iterator` too, and implements it
    /// natively.
    // Cost: O(c), c = the role's candidates of the name.
    pub(crate) fn role_declares_public_method(&self, name: &str, method_name: &str) -> bool {
        self.registry()
            .roles
            .get(name)
            .and_then(|r| r.methods.get(method_name))
            .is_some_and(|defs| {
                defs.iter().any(|d| {
                    !d.is_private
                        && !(crate::runtime::registration::is_stub_method_def(d)
                            && crate::runtime::types::is_builtin_role_name(name))
                })
            })
    }

    /// Check if a class has a public attribute accessor for the given name.
    ///
    /// The most-derived declaration of an attribute name decides its
    /// visibility (mirroring `collect_class_attributes`' override-by-name
    /// merge), so walk the MRO derived-first and stop at the first class
    /// declaring the name — a `MethodEntry` table probe per level (ADR-0019
    /// D2d) instead of a linear scan of that class's attribute vector, since
    /// this sits on the per-call method-dispatch path.
    pub(crate) fn has_public_accessor(&mut self, class_name: &str, method_name: &str) -> bool {
        let mro = self.class_mro(class_name);
        // Symbol-keyed per level: the MRO entries already ARE symbols, and the
        // method name is interned once for the whole walk.
        let name_sym = crate::symbol::Symbol::intern(method_name);
        let registry = self.registry();
        for cn in mro.iter() {
            if let Some(is_public) = registry.accessor_is_public_sym(*cn, name_sym) {
                return is_public;
            }
        }
        false
    }

    /// Whether `class_name`'s public attribute `attr_name` was contributed by a
    /// composed role rather than declared in the class body. Used to break the
    /// accessor-vs-role-method tie in
    /// [`crate::runtime::Interpreter::resolve_user_method_or_accessor`]: a class-declared attribute
    /// outranks a role method ("Class prioritization", 6.c
    /// `S14-roles/attributes.t`), but a role-contributed one does not.
    // Cost: O(r * a), r = composed roles, a = attributes of a role or the class.
    fn attribute_is_role_contributed(&self, class_name: &str, attr_name: &str) -> bool {
        let registry = self.registry();
        let Some(roles) = registry.class_composed_roles.get(class_name) else {
            return false;
        };
        roles.iter().any(|composed| {
            let base = composed
                .split_once('[')
                .map_or(composed.as_str(), |(base, _)| base);
            registry
                .roles
                .get(base)
                .is_some_and(|role| role.attributes.iter().any(|a| a.name == attr_name))
                // `roles` holds one role of a name; the others (`role R['a']`
                // beside `role R`) are told by the package that declared the
                // attribute.
                || registry
                    .role_candidates
                    .get(base)
                    .is_some_and(|candidates| candidates.len() > 1)
                    && registry.classes.get(class_name).is_some_and(|class| {
                        class.attributes.iter().any(|a| {
                            a.name == attr_name
                                && a.declaring_package.is_some_and(|package| package.as_str() == base)
                        })
                    })
        })
    }

    /// Whether the class `declarer` itself makes its attribute `attr_name` one
    /// that `.new` sets, by `is built`.
    // Cost: O(1).
    pub(crate) fn declares_built_attribute(&self, declarer: &str, attr_name: &str) -> bool {
        match self.registry().classes.get(declarer) {
            Some(def) => match def.attribute_built.get(attr_name) {
                Some(built) => built.is_built(),
                None => def.attributes.builtin_is_built(attr_name),
            },
            // A punned role whose class is gone.
            None => self.is_attribute_buildable(declarer, attr_name),
        }
    }

    /// Check if an attribute is buildable (can be set via .new).
    pub(crate) fn is_attribute_buildable(&self, class_name: &str, attr_name: &str) -> bool {
        let registry = self.registry();
        let mro = registry
            .classes
            .get(class_name)
            .map(|cd| cd.mro.clone())
            .unwrap_or_else(|| [].into());
        // The class itself first, then its MRO. The first layer that declares
        // the name decides, except that a private declaration does not
        // shadow a public one of the same bare name in a later layer (a
        // sigil-colliding `has @!v` in a child over a parent's `has $.v`).
        let layers = std::iter::once(class_name).chain(
            mro.iter()
                .map(|p| p.as_str())
                .filter(|p| *p != class_name),
        );
        let mut declared_private = false;
        for layer in layers {
            let Some(def) = registry.classes.get(layer) else {
                continue;
            };
            if let Some(&built) = def.attribute_built.get(attr_name) {
                return built.is_built();
            }
            if def.attributes.builtin_is_built(attr_name) {
                return true;
            }
            let mut declared = false;
            for attr in def.attributes.iter().filter(|a| a.name == attr_name) {
                declared = true;
                if attr.is_public {
                    return true;
                }
            }
            declared_private |= declared;
        }
        !declared_private
    }

    /// Look up a class-level attribute (declared with `our $.x` or `my $.x`).
    /// Searches the class and its MRO.
    // Cost: O(1) when no class has declared a class-level attribute named
    // `attr_name`; otherwise O(m), m = the class's MRO length.
    pub(crate) fn get_class_level_attr(&self, class_name: &str, attr_name: &str) -> Option<Value> {
        self.class_level_attr_container(class_name, attr_name)
            .map(Value::into_deref)
    }

    /// [`Self::get_class_level_attr`] with the container of a `$` attribute
    /// kept.
    // Cost: as `get_class_level_attr`.
    pub(crate) fn class_level_attr_container(
        &self,
        class_name: &str,
        attr_name: &str,
    ) -> Option<Value> {
        // No class declares a class-level attribute of this name: nothing to
        // find, and no MRO to walk (`Registry::class_level_attr_names`).
        if !self.registry().class_level_attr_names.contains(attr_name) {
            return None;
        }
        // Check own class first
        if let Some(class_def) = self.registry().classes.get(class_name)
            && let Some(val) = class_def.class_level_attrs.get(attr_name)
        {
            return Some(val.clone());
        }
        // Walk MRO for inherited class-level attributes
        let mro = self.class_mro(class_name);
        for parent in mro.iter().map(|s| s.as_str()) {
            if parent == class_name {
                continue;
            }
            if let Some(parent_def) = self.registry().classes.get(parent)
                && let Some(val) = parent_def.class_level_attrs.get(attr_name)
            {
                return Some(val.clone());
            }
        }
        None
    }

    /// Check if a class (or its MRO) has a class-level attribute.
    pub(crate) fn has_class_level_attr(&self, class_name: &str, attr_name: &str) -> bool {
        self.get_class_level_attr(class_name, attr_name).is_some()
    }

    /// Set a class-level attribute value. Searches the class and its MRO to find
    /// where the attribute is defined, then updates it.
    pub(crate) fn set_class_level_attr(
        &self,
        class_name: &str,
        attr_name: &str,
        value: Value,
    ) -> bool {
        if let Some(held) = self.class_level_attr_container(class_name, attr_name)
            && let ValueView::ContainerRef(cell) = held.view()
        {
            cell.store(value);
            return true;
        }
        // Check own class first
        if let Some(class_def) = self.registry_mut().classes.get_mut(class_name)
            && class_def.class_level_attrs.contains_key(attr_name)
        {
            class_def
                .class_level_attrs
                .insert(attr_name.to_string(), value);
            return true;
        }
        // Walk MRO
        let mro = self.class_mro(class_name);
        for parent in mro.iter().map(|s| s.as_str()) {
            if parent == class_name {
                continue;
            }
            if let Some(parent_def) = self.registry_mut().classes.get_mut(parent)
                && parent_def.class_level_attrs.contains_key(attr_name)
            {
                parent_def
                    .class_level_attrs
                    .insert(attr_name.to_string(), value);
                return true;
            }
        }
        false
    }

    /// Collect wildcard-handles attribute var names from the class and its MRO.
    pub(super) fn collect_wildcard_handles(&mut self, class_name: &str) -> Vec<String> {
        let mro = self.class_mro(class_name);
        let mut result = Vec::new();
        for cn in mro.iter() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str()) {
                result.extend(class_def.wildcard_handles.iter().cloned());
            }
        }
        result
    }

    /// Whether `class_name` (or any class in its MRO) declares an attribute
    /// with the bare name `bare` (`"x"` for `$!x`/`$.x`). Used by the VM's
    /// private-attribute read check: a read of an attribute that the invocant's
    /// class neither carries nor declares throws (P6opaque no-such-attribute).
    pub(crate) fn class_declares_attribute(&mut self, class_name: &str, bare: &str) -> bool {
        self.class_mro(class_name).iter().any(|cn| {
            self.registry()
                .classes
                .get(cn.as_str())
                .is_some_and(|cd| cd.attributes.iter().any(|a| a.name == bare))
        })
    }

    pub(crate) fn collect_class_attributes(&mut self, class_name: &str) -> Vec<ClassAttributeDef> {
        let mro = self.class_mro(class_name);
        let mut attrs: Vec<ClassAttributeDef> = Vec::new();
        // The class each entry of `attrs` was declared in.
        let mut owners: Vec<Symbol> = Vec::new();
        for cn in mro.iter().rev() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str()) {
                for attr in &class_def.attributes {
                    // A redeclaration replaces the base class's slot of the same
                    // name and sigil. A PUBLIC attribute of a derived class also
                    // replaces a public base attribute of another sigil (`$.v`
                    // in the base, `@.v` in the derived class): both answer the
                    // one accessor, which the derived class owns. Attributes of
                    // one class never replace each other (`has @.x; has %!x`).
                    if let Some(pos) = attrs.iter().zip(&owners).position(|(a, owner)| {
                        a.name == attr.name
                            && (a.sigil == attr.sigil
                                || (owner != cn && a.is_public && attr.is_public))
                    }) {
                        attrs.remove(pos);
                        owners.remove(pos);
                    }
                    attrs.push(attr.clone());
                    owners.push(*cn);
                }
            }
        }
        attrs
    }

    /// The shape of the public attribute `name` of `class_name`, exactly as
    /// `collect_class_attributes(class_name).into_iter().find(|a| a.is_public
    /// && a.name == name)` would answer, without cloning any attribute
    /// definition.
    // Cost: O(m * a), m = classes in the MRO, a = attributes per class.
    pub(crate) fn find_public_class_attribute(
        &mut self,
        class_name: &str,
        name: &str,
    ) -> Option<PublicAttributeShape> {
        let mro = self.class_mro(class_name);
        let mut found: Vec<(Symbol, PublicAttributeShape)> = Vec::new();
        for cn in mro.iter().rev() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str()) {
                for attr in class_def.attributes.iter().filter(|a| a.name == name) {
                    // Same override rule as `collect_class_attributes`: a
                    // redeclaration of the same name and sigil replaces the
                    // base-class slot, public or not, and a public attribute
                    // of a derived class replaces a public one of another
                    // sigil.
                    if let Some(pos) = found.iter().position(|(owner, a)| {
                        a.sigil == attr.sigil || (owner != cn && a.is_public && attr.is_public)
                    }) {
                        found.remove(pos);
                    }
                    found.push((
                        *cn,
                        PublicAttributeShape {
                            sigil: attr.sigil,
                            is_public: attr.is_public,
                            is_rw: attr.is_rw,
                        },
                    ));
                }
            }
        }
        found.into_iter().map(|(_, a)| a).find(|a| a.is_public)
    }

    /// Collect a class's attributes in *introspection* order — the order
    /// `.^attributes`, `.raku` and the default `.gist` enumerate them in.
    ///
    /// This is deliberately NOT `collect_class_attributes`' order. Rakudo has
    /// two distinct attribute orders and mutsu needs both:
    ///
    /// * construction / `BUILDALL` order is base-class first (least-derived
    ///   attributes initialised before the ones that may depend on them) —
    ///   that is `collect_class_attributes`;
    /// * introspection order walks the MRO *forwards*, most-derived first,
    ///   each class's own attributes in declaration order — this function.
    ///
    /// So `class Taurus is Bull is Automobile {}` renders as
    /// `Taurus.new(castrated => Bool::False, direction => Any)`, matching
    /// `Taurus.^attributes`.
    ///
    /// A name declared by more than one class in the MRO keeps its
    /// most-derived position (rakudo lists both copies; mutsu's instance
    /// attribute map is keyed by bare name, so only one slot exists).
    pub(crate) fn collect_class_attributes_display_order(
        &mut self,
        class_name: &str,
    ) -> Vec<ClassAttributeDef> {
        let mro = self.class_mro(class_name);
        let mut attrs: Vec<ClassAttributeDef> = Vec::new();
        let mut seen: HashSet<(String, char)> = HashSet::new();
        for cn in mro.iter() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str()) {
                for attr in &class_def.attributes {
                    if seen.insert((attr.name.clone(), attr.sigil)) {
                        attrs.push(attr.clone());
                    }
                }
            }
        }
        attrs
    }

    /// Every attribute declared along the MRO with its declaring class, each
    /// class before its parents and in declaration order: how `.raku` and
    /// `.gist` list them. A name two classes declare is listed for both; the
    /// catalogue's Pod classes repeat what they inherit to give the order.
    // Cost: O(a), a = attributes declared along the MRO (O(a * a) for Pod).
    pub(crate) fn class_attribute_declarations(
        &mut self,
        class_name: &str,
    ) -> Vec<(String, ClassAttributeDef)> {
        let mro = self.class_mro(class_name);
        let registry = self.registry();
        let mut declared: Vec<(String, ClassAttributeDef)> = Vec::new();
        for class in mro.iter() {
            let Some(def) = registry.classes.get(class.as_str()) else {
                continue;
            };
            let repeats = class.as_str().starts_with("Pod::");
            for attr in &def.attributes {
                if !repeats || !declared.iter().any(|(_, seen)| seen.name == attr.name) {
                    declared.push((class.to_string(), attr.clone()));
                }
            }
        }
        declared
    }

    /// Collect per-class attributes for all classes in the MRO.
    /// Returns `(declaring_class, ClassAttributeDef)` pairs.
    /// Unlike `collect_class_attributes`, this does NOT deduplicate by name —
    /// if Parent and Child both declare an attribute with the same name,
    /// both entries are returned. Used to initialize class-qualified attribute
    /// storage so that each class has its own private copy.
    pub(crate) fn collect_per_class_attrs(
        &mut self,
        class_name: &str,
    ) -> Vec<(String, ClassAttributeDef)> {
        let mro = self.class_mro(class_name);
        let mut result: Vec<(String, ClassAttributeDef)> = Vec::new();
        // Track which attribute names appear in multiple classes (need qualified storage)
        let mut attr_counts: HashMap<(String, char), usize> = HashMap::new();
        // The classes that declare a PUBLIC attribute of a bare name, whatever
        // its sigil: they share the one accessor, so each needs its own slot.
        let mut public_declarers: HashMap<String, usize> = HashMap::new();
        for cn in mro.iter() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str()) {
                for attr in &class_def.attributes {
                    *attr_counts
                        .entry((attr.name.clone(), attr.sigil))
                        .or_insert(0) += 1;
                    if attr.is_public {
                        *public_declarers.entry(attr.name.clone()).or_insert(0) += 1;
                    }
                }
            }
        }
        // Only include attrs that appear in multiple classes (duplicated across hierarchy)
        for cn in mro.iter() {
            if let Some(class_def) = self.registry().classes.get(cn.as_str()) {
                for attr in &class_def.attributes {
                    if attr_counts
                        .get(&(attr.name.clone(), attr.sigil))
                        .copied()
                        .unwrap_or(0)
                        > 1
                        || (attr.is_public
                            && public_declarers.get(&attr.name).copied().unwrap_or(0) > 1)
                    {
                        result.push((cn.resolve(), attr.clone()));
                    }
                }
            }
        }
        result
    }

    /// Collect attributes from a role and all its composed parent roles.
    /// Used when the role has been punned (instantiated via mixin) and we need
    /// to check attribute metadata (e.g. `is rw`).
    pub(crate) fn collect_role_attributes_for_class(
        &self,
        role_name: &str,
    ) -> Vec<ClassAttributeDef> {
        let mut attrs: Vec<ClassAttributeDef> = Vec::new();
        if let Some(role) = self.registry().roles.get(role_name) {
            attrs.extend(role.attributes.clone());
        }
        if let Some(parent_names) = self.registry().role_parents.get(role_name) {
            let mut role_stack: Vec<String> = parent_names.clone();
            let mut visited = vec![role_name.to_string()];
            while let Some(parent_role_name) = role_stack.pop() {
                if !visited.contains(&parent_role_name) {
                    visited.push(parent_role_name.clone());
                    if let Some(parent_role) = self.registry().roles.get(&parent_role_name) {
                        for attr in &parent_role.attributes {
                            if !attrs
                                .iter()
                                .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                            {
                                attrs.push(attr.clone());
                            }
                        }
                    }
                    if let Some(grandparents) = self.registry().role_parents.get(&parent_role_name)
                    {
                        for gp in grandparents {
                            if !visited.contains(gp) {
                                role_stack.push(gp.clone());
                            }
                        }
                    }
                }
            }
        }
        attrs
    }
}
