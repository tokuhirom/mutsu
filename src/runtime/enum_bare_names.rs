//! The bare-name namespace for enum keys.
//!
//! In Raku an enum's keys live in the *package symbol* namespace: `enum U «:s<time>»`
//! declares a term `s`, not a `$`-sigiled scalar. The two are distinct symbols, so
//! `my $s` and the enum key `s` coexist and neither can see or clobber the other.
//!
//! mutsu's `env`, however, stores a scalar `$s` under the sigil-less key `"s"`, so
//! installing an enum key under its own bare name put both symbols in ONE namespace
//! ([#7914](https://github.com/tokuhirom/mutsu/issues/7914)). That collision went
//! both ways:
//!
//! - a loaded module's `our Str enum U «… :s<time> …»` made the caller's `my $s`
//!   read as `Any` (importing the key recorded `s` as an env write owing a
//!   caller-slot writeback, so the next frame reconcile pulled `env["s"]` — by then
//!   that lexical's own decl-seed placeholder — over the slot holding its value), and
//! - a bare `s` term read back whatever the same-named *scalar* last held, instead
//!   of the enum value.
//!
//! The fix is a namespace, not a per-site patch: an enum key is stored under a
//! reserved key prefix that no user symbol can spell, and ONLY term/bareword
//! resolution ([`Interpreter::enum_bare_value`]) consults it. Variable lookup —
//! which reaches `env` under the sigil-less name — can no longer see it, and an
//! assignment to `$s` can no longer overwrite it.
//!
//! The storage is `env` for every enum the running program declares itself.
//! Enum-key visibility is *lexical*, and `env` is what implements that: block
//! scopes, package-block rollback (a bare key introduced inside `package Foo { … }`
//! is dropped on exit, only `::`-qualified keys survive — the prefix deliberately
//! contains no `::` so an enum key keeps exactly that behaviour), thread clones and
//! the `our` store all key off it.
//!
//! ## A module's top-level enums (ADR-0084, #7817)
//!
//! The exception is an enum a loaded module's mainline declares directly (the
//! depth rule of ADR-0084 §7.2, [`Interpreter::at_module_toplevel`]). A module
//! body runs in the IMPORTER's env, so its keys stayed behind in every frame env
//! of the program that loaded it — 44 of them after
//! `use Cro::HTTP2::RequestParser`, the largest group of non-lexical entries each
//! copy-on-write deep copy of a frame env still had to copy. They go to
//! [`ModuleToplevel::enum_keys`](super::toplevel_callable_ids::ModuleToplevel::enum_keys)
//! instead, keyed by the declaring package, which frames neither clone nor
//! capture. That also gives them rakudo's visibility, which the env could not:
//!
//! - a **package-less** module file declares its enum in `GLOBAL`, so its keys
//!   are visible everywhere, the importer included (`enum Settings <…>` in
//!   `Cro::HTTP2::Frame`);
//! - an enum declared inside a **package** — a `unit module`, a `module M { … }`
//!   block or a class body, including a `my enum` there — is visible to that
//!   package's own code (found through the running package's chain,
//!   [`Interpreter::lookup_in_running_package`]) and not to the importer. In the
//!   env, a class body's `my enum` keys used to leak into the loading scope
//!   (the class-body exit leaves them, for the sake of a `my enum` inside a
//!   method).
//!
//! [`Interpreter::enum_bare_value`] consults the env first, so a lexical key —
//! an import, the program's own enum — shadows a table entry. A closure created
//! in a package's code needs nothing captured: it runs with its declaring
//! package as its lexical package, so the running package's chain still finds
//! the key when the closure is called (or a `supply` block tapped) from outside.

use crate::env::Env;
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

/// Key prefix under which an enum key's value is stored in `env`.
///
/// `__mutsu_`-prefixed keys are already reserved for interpreter-internal env
/// entries (they are excluded from `package_lexicals` snapshots and from the
/// "plain user variable" predicates), so an enum key parked here cannot be reached
/// by any spelling of a user variable.
pub(crate) const ENUM_BARE_PREFIX: &str = crate::meta_ns::ENUM_BARE_PREFIX;

/// The owner key of a package-less module's top-level enum keys.
const GLOBAL_OWNER: &str = "GLOBAL";

/// The owner key of the `my enum` keys of the program's top level. No package
/// is named so.
const UNIT_OWNER: &str = "\u{0}UNIT";

/// The owner key of the keys a `my enum` of the class or role `package` holds,
/// which are no symbols of the package. No package is named so.
// Cost: O(|package|).
fn type_body_owner(package: &str) -> String {
    format!("\u{0}my {package}")
}

/// The `env` key an enum key `name` is stored under.
pub(crate) fn enum_bare_key(name: &str) -> String {
    format!("{ENUM_BARE_PREFIX}{name}")
}

/// [`enum_bare_key`] as a symbol.
// Cost: O(1), O(|name|) once per name.
fn enum_bare_key_sym(name: crate::symbol::Symbol) -> crate::symbol::Symbol {
    static KEYS: crate::symbol::SymbolSymMemo = crate::symbol::SymbolSymMemo::new();
    KEYS.get(name, |name| crate::symbol::Symbol::intern(&enum_bare_key(name)))
}

/// Whether `bound`, the binding of an enum key's bare name, is what `key does R`
/// made of the key `value`.
// Cost: O(m), m = roles mixed in.
fn is_mixed_in_key(bound: &Value, value: &Value) -> bool {
    matches!(bound.view(), ValueView::Mixin(..)) && *crate::value::peel_mixins(bound).0 == *value
}

/// Whether `env` binds the bare name of the enum key `value` to that key with a
/// role mixed in.
// Cost: O(1), one env probe.
pub(crate) fn binds_mixed_enum_key(env: &Env, value: &Value) -> bool {
    let ValueView::Enum { key, .. } = value.view() else {
        return false;
    };
    env.get_sym(enum_bare_key_sym(key))
        .is_some_and(|bound| is_mixed_in_key(bound, value))
}

/// Whether `key` is an `env` key [`enum_bare_key`] made.
// Cost: O(1), the prefix is of fixed length.
pub(crate) fn is_enum_bare_key(key: &str) -> bool {
    key.starts_with(ENUM_BARE_PREFIX)
}

/// Latched once any enum key has been installed, so the probe on the bareword hot
/// path costs an atomic load instead of a `format!` for every program that declares
/// no enum at all. Monotonic and set strictly before any read that could observe the
/// key, exactly like `env`'s own `*_KEY_SEEN` gates; an over-set only makes the
/// (correct) probe run.
static ENUM_BARE_KEY_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// [`enum_bare_key`] for a caller that is about to INSERT under the returned key
/// without going through [`Interpreter::insert_enum_bare_value`] — the import path
/// shares one `env.insert` between the enum-key and the ordinary case. Latches the
/// probe gate, which that insert would otherwise leave unset.
pub(crate) fn enum_bare_key_for_insert(name: &str) -> String {
    ENUM_BARE_KEY_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    enum_bare_key(name)
}

/// True once any enum key has been installed in this process.
pub(crate) fn enum_bare_keys_in_use() -> bool {
    ENUM_BARE_KEY_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

impl Interpreter {
    /// Install an enum key's value in the bare-name namespace.
    // Cost: O(|name|) to build the key, plus one amortized O(1) insert (a
    // copy-on-write table clone, O(t), only while a spawned thread still
    // shares the table, t = recorded keys).
    pub(crate) fn insert_enum_bare_value(&mut self, name: &str, value: Value) {
        ENUM_BARE_KEY_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let key = enum_bare_key(name);
        // An env binding of the same key (an earlier lexical declaration still
        // in scope) would shadow the table; overwrite it in place instead.
        // A key declared in a `do { ... }` is the block's, whose exit takes the
        // env binding away.
        if self.at_module_toplevel()
            && self.module.module_toplevel.value_blocks == 0
            && !self.env.contains_key(&key)
        {
            let owner = if self.current_package_is_global() {
                GLOBAL_OWNER
            } else {
                self.current_package_str()
            };
            let owner = owner.to_string();
            self.module.module_toplevel.enum_keys.write(|table| {
                table
                    .entry(owner)
                    .or_default()
                    .insert(name.to_string(), value);
            });
            return;
        }
        self.env.insert(key, value);
    }

    /// Record an `our` enum key the running code declared below its unit's top
    /// level (in a block or routine body) as a symbol of the declaring package
    /// too, as rakudo installs it there. The env binding stays the lexical one
    /// and wins while it is in scope; after the block, a bare use of the key
    /// finds the package's (#14019), unless a lexical of the name shadows it
    /// (#11412's outer `Normal`).
    // Cost: O(|name|), plus one amortized O(1) insert (a copy-on-write table
    // clone, O(t), only while a spawned thread still shares the table).
    pub(crate) fn record_package_enum_key(&mut self, name: &str, value: Value) {
        let owner = if self.current_package_is_global() {
            GLOBAL_OWNER.to_string()
        } else {
            self.current_package_str().to_string()
        };
        self.record_enum_key_of(owner, name, value);
    }

    /// Record a `my enum` key of the program's top level. A block's enum may
    /// take the env binding over while the block runs; a top-level routine it
    /// calls, whose frame hides the block's keys
    /// (`CompiledCode::unit_hidden_lexicals`), finds this one.
    // Cost: as `record_package_enum_key`.
    pub(crate) fn record_unit_enum_key(&mut self, name: &str, value: Value) {
        self.record_enum_key_of(UNIT_OWNER.to_string(), name, value);
    }

    /// Record a key of a `my enum` that the class or role body being run
    /// declares, for the code of that body alone. No-op elsewhere.
    // Cost: O(|name| + |package|), plus one amortized O(1) insert.
    pub(crate) fn record_type_body_enum_key(&mut self, name: &str, value: Value) {
        let owner = self.current_package();
        if !(self.types.has_class(&owner) || self.types.is_role(&owner))
            || !self.routine_stack().is_empty()
        {
            return;
        }
        self.module.module_toplevel.enum_keys.write(|table| {
            table
                .entry(type_body_owner(&owner))
                .or_default()
                .insert(name.to_string(), value);
        });
    }

    // Cost: O(|name|), plus one amortized O(1) insert.
    fn record_enum_key_of(&mut self, owner: String, name: &str, value: Value) {
        // A key the package already holds keeps its value: a module's
        // top-level key the program imported is a lexical of the program's
        // top level in rakudo, which a block's same-named enum shadows only
        // inside the block.
        let enum_keys = &self.module.module_toplevel.enum_keys;
        // Already there: not a write (a re-entered declaration must not move
        // every thread's world generation).
        if enum_keys
            .read()
            .get(owner.as_str())
            .is_some_and(|keys| keys.contains_key(name))
        {
            return;
        }
        enum_keys.write(|table| {
            let keys = table.entry(owner).or_default();
            if !keys.contains_key(name) {
                keys.insert(name.to_string(), value);
            }
        });
    }

    /// Bind the enum keys that the body of the class `package` declares, for
    /// the rest of that body: its declaration took them away when it ended.
    /// [`Self::unbind_type_body_enum_keys`] is the other half.
    // Cost: O(k), k = the keys; O(1) in a program without enums.
    pub(crate) fn bind_type_body_enum_keys(&mut self, package: &str) {
        for (name, value) in self.type_body_enum_keys(package) {
            self.env.insert(enum_bare_key(&name), value);
        }
    }

    /// Put back what `saved` holds under each key that
    /// [`Self::bind_type_body_enum_keys`] bound.
    // Cost: O(k), k = the keys; O(1) in a program without enums.
    pub(crate) fn unbind_type_body_enum_keys(&mut self, package: &str, saved: &crate::env::Env) {
        for (name, _) in self.type_body_enum_keys(package) {
            let key = enum_bare_key(&name);
            match saved.get(&key).cloned() {
                Some(previous) => {
                    self.env.insert(key, previous);
                }
                None => {
                    self.env.remove(&key);
                }
            }
        }
    }

    /// The keys of the enums, `our` and `my`, in the body of the class
    /// `package`.
    // Cost: O(k), k = the keys; O(1) in a program without enums.
    fn type_body_enum_keys(&self, package: &str) -> Vec<(String, Value)> {
        if !enum_bare_keys_in_use() {
            return Vec::new();
        }
        let mut keys = self.package_enum_keys(package);
        keys.extend(self.package_enum_keys(&type_body_owner(package)));
        keys
    }

    /// The enum key `key` of `package`'s stash.
    // Cost: O(1).
    pub(crate) fn package_enum_key(&self, package: &str, key: &str) -> Option<Value> {
        let table = self.module.module_toplevel.enum_keys.read();
        table.get(package).and_then(|keys| keys.get(key)).cloned()
    }

    /// The enum keys `package` holds as symbols, by name.
    // Cost: O(k), k = the package's enum keys.
    pub(crate) fn package_enum_keys(&self, package: &str) -> Vec<(String, Value)> {
        let table = self.module.module_toplevel.enum_keys.read();
        table
            .get(package)
            .into_iter()
            .flat_map(|keys| keys.iter())
            .map(|(name, value)| (name.to_string(), value.clone()))
            .collect()
    }

    /// What `OUR::key`, `GLOBAL::key`, `UNIT::key` or `LEXICAL::key` names
    /// when it is an enum key: the package's own for the first two, the one
    /// the running code sees for the others. `MY::key` reads the pad
    /// (`exec_get_lexical_stash_op`).
    // Cost: O(1) in a program without enums and for another name; else a
    // table probe, or as `enum_bare_value`.
    pub(crate) fn pseudo_package_enum_key(&self, name: &str) -> Option<Value> {
        if !enum_bare_keys_in_use() {
            return None;
        }
        let (scope, key) = ["OUR::", "GLOBAL::", "UNIT::", "LEXICAL::"]
            .into_iter()
            .find_map(|scope| Some((scope, name.strip_prefix(scope)?)))?;
        if matches!(scope, "OUR::" | "GLOBAL::") {
            // An enum's own key (`OUR::E::a`), or that of a package body's
            // enum, is bound under its full name.
            let full = if scope == "GLOBAL::" || self.current_package_is_global() {
                key.to_string()
            } else {
                format!("{}::{key}", self.current_package_str())
            };
            if crate::qualified::is_qualified_str(&full)
                && let Some(value) = self.env.get(&full)
                && matches!(value.view(), crate::value::ValueView::Enum { .. })
            {
                return Some(value.clone());
            }
        }
        if crate::qualified::is_qualified_str(key) {
            return None;
        }
        let owner = match scope {
            "GLOBAL::" => GLOBAL_OWNER,
            "OUR::" if self.current_package_is_global() => GLOBAL_OWNER,
            "OUR::" => self.current_package_str(),
            "UNIT::" | "LEXICAL::" => return self.enum_bare_value(key),
            _ => return None,
        };
        self.package_enum_key(owner, key).or_else(|| {
            (scope == "OUR::")
                .then(|| self.own_package_enum_member(key))
                .flatten()
        })
    }

    /// Whether the word `sym` is the `self` of a method: the invocant, whatever
    /// an enum outside calls its keys. At the mainline `self` is such a key.
    // Cost: O(1) unless the word is `self`, then the probe of the running frame's
    // record and one of the env.
    pub(crate) fn is_invocant_word(&self, sym: crate::symbol::Symbol) -> bool {
        sym == crate::symbol::wk::self_()
            && (self.env.get_sym(sym).is_some() || self.frame_invocant().is_some())
    }

    /// The value of the enum key `name` when `code` lexically sees a `my enum`
    /// (or an enum's bare variant) of that spelling: declared in `code` itself
    /// or in a scope `code` was written in. `None` when it sees none, or no
    /// binding of the key is live.
    // Cost: O(1) when `code` sees no enum name; else as `enum_bare_value`.
    pub(crate) fn lexical_enum_key_value(
        &self,
        code: &crate::opcode::CompiledCode,
        sym: crate::symbol::Symbol,
        name: &str,
    ) -> Result<Option<Value>, crate::value::RuntimeError> {
        if !code.my_declared_enum_sym.contains(&sym) && !code.enclosing_enum_key_syms.contains(&sym)
        {
            return Ok(None);
        }
        if self.is_invocant_word(sym) {
            return Ok(None);
        }
        let Some(value) = self.enum_bare_value(name) else {
            return Ok(None);
        };
        self.types.poisoned_enum_alias_check(name)?;
        Ok(Some(value))
    }

    /// Look an enum key up in the bare-name namespace.
    ///
    /// This is the ONLY way the value is reachable by its bare spelling — a plain
    /// `env` probe under `name` deliberately misses it.
    // Cost: O(|name|) for the key, one env probe, and on a miss the
    // `toplevel_enum_key` probe.
    pub(crate) fn enum_bare_value(&self, name: &str) -> Option<Value> {
        // Two misses that are free to rule out before paying for the key:
        // the program has declared no enum at all (`ENUM_BARE_KEY_SEEN`), and a
        // QUALIFIED name (`U::s`), which the registration loop stores under its own
        // `env` key and which is not part of this namespace. Both would otherwise
        // cost a `format!` on every bareword resolution.
        if !ENUM_BARE_KEY_SEEN.load(std::sync::atomic::Ordering::Relaxed)
            || name.is_empty()
            || crate::qualified::is_qualified_str(name)
        {
            return None;
        }
        self.env
            .get(&enum_bare_key(name))
            .cloned()
            .or_else(|| self.toplevel_enum_key(name))
    }

    /// The enum keys that the running scope binds in its env.
    // Cost: O(1) when no enum was declared, else O(E), E = visible env entries.
    pub(crate) fn visible_enum_keys(&self) -> std::collections::HashSet<String> {
        if !enum_bare_keys_in_use() {
            return Default::default();
        }
        self.env
            .visible_user_keys_where(is_enum_bare_key)
            .into_iter()
            .filter_map(|key| key.strip_prefix(ENUM_BARE_PREFIX).map(str::to_string))
            .collect()
    }

    /// What `key does R` made of the enum key `value`, held by the binding of
    /// its bare name here.
    // Cost: one env probe, and on a miss the `toplevel_enum_key` probe.
    pub(crate) fn mixed_in_enum_key(&self, value: &Value) -> Option<Value> {
        let ValueView::Enum { key, .. } = value.view() else {
            return None;
        };
        if !enum_bare_keys_in_use() {
            return None;
        }
        match self.env.get_sym(enum_bare_key_sym(key)) {
            Some(bound) => is_mixed_in_key(bound, value).then(|| bound.clone()),
            None => self
                .toplevel_enum_key(key.as_str())
                .filter(|bound| is_mixed_in_key(bound, value)),
        }
    }

    /// An enum key a loaded module's mainline declared at its top level and
    /// that the running code can see: one of the running package's chain, else
    /// a package-less module's (`GLOBAL`) key.
    // Cost: O(1) when no package holds `name`; else O(c * d), c = running
    // package candidates (at most 4), d = package nesting depth.
    fn toplevel_enum_key(&self, name: &str) -> Option<Value> {
        let table = self.module.module_toplevel.enum_keys.read();
        if table.is_empty() || !table.contains_name(name) {
            return None;
        }
        let unit_key = || {
            let own = table.get(UNIT_OWNER)?.get(name)?;
            self.env
                .frame_hides_unit_name(crate::symbol::Symbol::intern(&enum_bare_key(name)))
                .then_some(own)
        };
        unit_key()
            .or_else(|| self.lookup_enum_key_in_running_package(&table, name))
            .or_else(|| table.get(GLOBAL_OWNER).and_then(|keys| keys.get(name)))
            .cloned()
    }

    /// [`Self::lookup_in_running_package`] for an enum key, which a package
    /// reaches up its `::` chain only inside the compunit that declared the
    /// owner: `PDF::Grammar::COS::Actions` (its own file) does not see the
    /// `array` of `unit module PDF::Grammar`'s `enum AST-Types`, whose
    /// file-scope names are lexical to that file.
    // Cost: O(c * d), c = running package candidates (4), d = package nesting depth.
    fn lookup_enum_key_in_running_package<'a>(
        &'a self,
        table: &'a crate::runtime::PackageKeyed<Value>,
        name: &str,
    ) -> Option<&'a Value> {
        let running_unit = {
            // The code that is running is the innermost frame's: a closure of
            // the main script called from a module routine is the main unit's.
            // An attribute default is evaluated inside the declaring unit
            // (`eval_attr_default_expr` sets `current_unit`), though the
            // innermost routine frame is the caller of `.new` -- possibly a
            // method of another file.
            let def_file = if self.types.constructing_class.is_some() {
                None
            } else {
                self.routine_stack.last().and_then(|frame| frame.def_file)
            };
            def_file
                .map(|file| self.io.unit_of_source_sym(Some(file)))
                .unwrap_or(self.current_unit)
        };
        for candidate in self.running_package_candidates().into_iter().flatten() {
            let mut pkg = candidate;
            loop {
                if let Some(found) = table
                    .get(&type_body_owner(pkg))
                    .and_then(|entries| entries.get(name))
                {
                    return Some(found);
                }
                if let Some(found) = table.get(pkg).and_then(|entries| entries.get(name)) {
                    let owner_unit = self
                        .module
                        .world.unit_module_packages.read()
                        .iter()
                        .chain(self.module.world.module_source_packages.read().iter())
                        .find(|(_, package)| package.as_str() == pkg)
                        .map(|(unit, _)| *unit);
                    if owner_unit.is_none_or(|unit| unit == running_unit) {
                        return Some(found);
                    }
                }
                match crate::runtime::utils::rsplit_once_double_colon(pkg) {
                    Some((parent, _)) => pkg = parent,
                    None => break,
                }
            }
        }
        None
    }

}

impl crate::runtime::type_state::TypeState {
    /// Reject a bare enum-key read whose name was declared by more than one enum.
    ///
    /// Raku "poisons" such an alias: only the package-qualified spelling
    /// (`Pkg::name`) may be used. Shared by the enum-key namespace probe and the
    /// legacy `env`-hit branch of bareword resolution, which must report the same
    /// `X::PoisonedAlias`.
    pub(crate) fn poisoned_enum_alias_check(
        &self,
        name: &str,
    ) -> Result<(), crate::value::RuntimeError> {
        if crate::qualified::is_qualified_str(name) {
            return Ok(());
        }
        let Some(pkg_name) = self.is_poisoned_enum_alias(name) else {
            return Ok(());
        };
        Err(crate::value::RuntimeError::poisoned_enum_alias(name, pkg_name))
    }
}

impl crate::runtime::Interpreter {
    /// The enum value the type-only parameter `pd` names where its signature
    /// is written, if the compiler recorded one.
    // Cost: O(v), v = the enum's keys, plus hashed probes.
    pub(crate) fn written_param_enum_value(&self, pd: &crate::ast::ParamDef) -> Option<Value> {
        use crate::param_code::ParamCode;
        let own = pd.is_type_only().then(|| pd.code.written_type()).flatten()?;
        self.written_enum_key_value(own)
    }

    /// The enum value a type-only parameter names (`sub f(a)`, `sub f(E::a)`).
    // Cost: O(|name|) for the key, then O(1) env and registry probes.
    pub(crate) fn enum_param_value(&self, name: &str) -> Option<Value> {
        if !crate::qualified::is_qualified_str(name) {
            if let Some(value) = self.enum_bare_value(name) {
                return Some(value);
            }
            // A core value (`Less`) is in the global base under its own name.
            if !crate::env::global_base_contains(name) {
                return None;
            }
        }
        self.env
            .get(name)
            .filter(|value| matches!(value.view(), crate::value::ValueView::Enum { .. }))
            .cloned()
    }

    /// The error of binding `value` to `pd`, a type-only parameter that names
    /// an enum value, when `value` is not that value. A value of another type
    /// is refused by the enum's type first, as in rakudo.
    // Cost: O(1) when the value matches; else one `.raku` of each side.
    pub(crate) fn enum_param_mismatch(
        &mut self,
        pd: &crate::ast::ParamDef,
        value: &Value,
    ) -> Option<crate::value::RuntimeError> {
        if !pd.is_type_only() {
            return None;
        }
        let constraint = pd.type_constraint.as_deref()?;
        let expected = self
            .written_param_enum_value(pd)
            .or_else(|| self.enum_param_value(constraint))?;
        // The name is a type here too when a class of it is declared.
        if self.has_type_direct(constraint) {
            return None;
        }
        let held = value.deref_container();
        let held = crate::value::peel_mixins(held.descalarize()).0;
        if *held == expected {
            return None;
        }
        let crate::value::ValueView::Enum { enum_type, .. } = expected.view() else {
            return None;
        };
        let err = if self.type_matches_value(enum_type.as_str(), &held) {
            crate::runtime::utils::typecheck_binding_parameter_literal(&expected, &held)
        } else {
            let shown = crate::value::user_facing_type_name(enum_type.as_str()).into_owned();
            self.typecheck_binding_parameter_failure("<anon>", &shown, value)
        };
        Some(err.with_parameter_object(pd, Some(&*self)))
    }
}
