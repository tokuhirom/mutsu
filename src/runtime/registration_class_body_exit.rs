//! Named phases of `register_class_decl` (ADR-0019 D0): leaving the class
//! body — LEAVE phasers, class-body static persistence, nested-type
//! short-name restoration — plus the final registration (MRO, validation,
//! rollback on failure) and custom-HOW installation. Pure mechanical
//! extraction from `registration_class_decl.rs` — no behavior change.

use super::registration_class_body::{ClassBodyCx, ClassBodyLeavePhaser};
use super::registration_class_validate::ClassRegSnapshot;
use super::*;

/// Whether `name` is the key an `OUTER::` access finds a variable's cell by
/// (`OpCode::BoxOuterRef`).
// Cost: O(1).
fn is_outer_cell_key(name: &str) -> bool {
    name.strip_prefix(['@', '%'])
        .unwrap_or(name)
        .starts_with(crate::meta_ns::MetaNs::Outer.prefix())
}

impl Interpreter {
    /// Fire class-body LEAVE phasers in LIFO order now that the body scope
    /// is being left. They run while the class package/env are still active
    /// so their bodies can see body-scoped variables; writes to outer
    /// variables persist because the class-body env is not rolled back on
    /// the success path.
    pub(super) fn run_class_body_leave_phasers(
        &mut self,
        cx: &ClassBodyCx<'_>,
        class_leave_phasers: &[ClassBodyLeavePhaser],
    ) -> Result<(), RuntimeError> {
        for phaser in class_leave_phasers.iter().rev() {
            self.run_class_body_chunk_or_raw(phaser.chunk.as_ref(), &phaser.body)?;
            for outer_name in cx.saved_env.keys() {
                let class_scoped_name = crate::qualified::qualified_text(cx.name, outer_name)
                    .as_str()
                    .to_string();
                if let Some(updated) = self.env.get(&class_scoped_name).cloned() {
                    self.env.insert_sym(*outer_name, updated);
                }
            }
        }
        Ok(())
    }

    /// Persist the class body's own `my` lexicals (`class C { my $x = ...;
    /// method m { $x } }`) into `package_lexicals[C]` so a method that reads
    /// them still resolves after the class-body env is gone. On the success
    /// path the body env is normally left intact, so a top-level `class`/`use`
    /// keeps the values in the mainline env and this store is merely a mirror.
    /// But when the class is loaded via `require` *inside a sub*, the loading
    /// frame's env (holding the body statics) is discarded on return, and a
    /// later method read would otherwise miss the value entirely (e.g. an
    /// initialized `my Lock $lock = Lock.new` reads back as `Any`). Mirrors
    /// the package-block store in `exec_package_scope_op`. `current_package`
    /// is still `name` here, which is exactly when a method of this class
    /// reads these names, so the store is correctly scoped.
    pub(super) fn persist_class_body_statics(
        &mut self,
        cx: &ClassBodyCx<'_>,
        declared_static_names: &[crate::symbol::Symbol],
        nested_decl_names: &[crate::symbol::Symbol],
    ) {
        // Names this class body actually `my`/`state`-declared at top level
        // (ADR-0019 D6-1: precomputed by the compiler at plan lowering
        // instead of re-walked here). A class-body static is normally
        // recognized by being NEW in `env` (absent from `saved_env`). But a
        // same-named lexical leaked into the persistent mainline env by an
        // EARLIER module's class body (the success path leaves body statics
        // in `env`) makes `saved_env` already carry the name, so this
        // class's own `my $x` would be wrongly skipped and never registered
        // as a static — its methods then fall back to the leaked bare-name
        // global (e.g. `HTTP::Message`/`HTTP::Request` both `my $CRLF`). A
        // name explicitly declared here IS a static regardless of any
        // pre-existing outer/leaked binding, so recognize it directly from
        // the precomputed declaration list.
        let name = cx.name;
        let saved_env = &cx.saved_env;
        let declared_statics: std::collections::HashSet<String> = declared_static_names
            .iter()
            .map(|sym| sym.resolve())
            .collect();
        let nested_decls: std::collections::HashSet<String> =
            nested_decl_names.iter().map(|sym| sym.resolve()).collect();
        let nested_cells = self
            .lexicals
            .nested_capture_cell_names
            .remove(&crate::symbol::Symbol::intern(name))
            .unwrap_or_default();
        // The class body is a nested block's whole scope: its stale copy must
        // not stay bound for the next body/loader that syncs the env (#17022).
        let stale_nested: Vec<crate::symbol::Symbol> = self
            .env
            .iter()
            .filter(|(k, _)| {
                let bare = k.resolve();
                nested_decls.contains(bare.as_str())
                    && !declared_statics.contains(bare.as_str())
                    && !saved_env.contains_key_sym(**k)
            })
            .map(|(k, _)| *k)
            .collect();
        for sym in stale_nested {
            self.env.remove(sym.as_str());
        }
        let mut body_lexicals: Vec<(String, Value)> = self
            .env
            .iter()
            .filter_map(|(k, v)| {
                let bare = k.resolve();
                // The cell of a body variable that a method reaches past a
                // variable of its own, through `OUTER::`. The scopes around
                // the body left the cells of theirs.
                if is_outer_cell_key(&bare) {
                    let around = saved_env.get_sym(*k);
                    return (!around.is_some_and(|cell| cell.same_binding(v)))
                        .then(|| (bare, v.clone()));
                }
                if saved_env.contains_key_sym(*k) && !declared_statics.contains(bare.as_str()) {
                    return None;
                }
                // A `my` of a block nested in the body (a file-scope `for` of
                // a `unit class`) is that block's own: its stale last-iteration
                // copy in the env is not a static, and publishing it rebinds a
                // same-named lexical of any method that runs in this package
                // (#17022).
                if nested_decls.contains(bare.as_str()) && !declared_statics.contains(bare.as_str())
                {
                    return None;
                }
                // A nested block's scalar its methods share as a cell (#13044):
                // what is left in the env is the block's stale plain copy.
                if nested_cells.contains(k) && !declared_statics.contains(bare.as_str()) {
                    return None;
                }
                if crate::qualified::is_qualified_str(&bare)
                    || bare.starts_with("__")
                    || bare.starts_with('?')
                    || bare.starts_with('!')
                    || bare == "self"
                    || bare == "_"
                    || is_match_state_name(&bare)
                {
                    return None;
                }
                let qualified = crate::qualified::qualified_text(name, &bare)
                    .as_str()
                    .to_string();
                if !declared_statics.contains(bare.as_str()) {
                    // Skip `our` package vars: their authoritative value lives
                    // in the qualified `our` store and can be set from outside
                    // the package; a bare declaration-time snapshot here would
                    // stale-shadow it.
                    if self.bare_name_is_our_var(&qualified) || self.env.contains_key(&qualified) {
                        return None;
                    }
                }
                // Skip the short-name binding a *nested* package declaration left
                // in this body's env. `class O { class I { class C {} } }` binds a
                // bare `C` (so `C` resolves inside `I`'s body), and because a class
                // body deliberately does not restore `env` on success, that binding
                // is still present when `O`'s body finishes — making `O` look like
                // it declared a class-body `my C`. That in turn makes every method
                // of `O` switch `current_package` to `O`, so a method-body `sub`
                // registers under `O::` while a lazily-forced `gather` body resolves
                // it under `GLOBAL::` and cannot find it. A package type object is
                // never a class-body static unless the body really did `my $C = ...`,
                // which `declared_statics` records.
                if !declared_statics.contains(bare.as_str())
                    && matches!(v.view(), ValueView::Package(_))
                {
                    return None;
                }
                Some((bare, v.clone()))
            })
            .collect();
        share_aliased_term_cells(&mut body_lexicals, |key| self.env.get_sym(key).cloned());
        if !body_lexicals.is_empty() {
            self.lexicals.class_body_static_names.write(|t| {
    let marks = t.entry(name.to_string()).or_default();
    for (bare, _) in &body_lexicals {
        marks.insert(bare.clone());
    }
});
            // Only the names this body genuinely `my`-declared are unbound below.
            // `body_lexicals` deliberately over-approximates — for a `unit class`
            // it also picks up everything the body's own `use` statements imported
            // (`unit class HTTP::UserAgent; use HTTP::UserAgent::Common;` brings in
            // that module's `%useragents`). Recording those as statics is harmless;
            // *unbinding* them is not, and it broke the exported `get-ua` that
            // reads `%useragents`.
            let marks = self.lexicals.readonly_vars.borrow().clone();
            let read_only = |bare: &str| marks.get(&crate::symbol::Symbol::intern(bare)).copied();
            let static_names = self.lexicals.package_lexicals_write(|table| {
                let store = table.entry(name.to_string()).or_default();
                let mut static_names = Vec::with_capacity(body_lexicals.len());
                for (bare, v) in body_lexicals {
                    if declared_statics.contains(bare.as_str()) || is_outer_cell_key(&bare) {
                        static_names.push(bare.clone());
                    }
                    let v = if declared_statics.contains(bare.as_str()) {
                        share_body_static_scalar(&bare, v, read_only(&bare))
                    } else {
                        v
                    };
                    store.insert(bare, v);
                }
                static_names
            });
            // The class body is these names' whole scope. Leaving the bare
            // binding in the env made every class-body `my` a de facto global:
            // the next class body declaring the same name overwrote it, and the
            // FIRST class's methods then read the SECOND class's value. Cro has
            // four `my constant @defaults`, one per selector class, so every
            // body-parser lookup ran the body *serializer* list. Restore each name
            // to whatever the enclosing scope had — the authoritative copy now
            // lives in `package_lexicals`, which method dispatch injects.
            for bare in static_names {
                self.leave_class_body_static_type(name, &bare, saved_env);
                match saved_env.get(&bare) {
                    Some(previous) => {
                        let previous = previous.clone();
                        self.lexicals
                            .drop_captures_of_outer_name(name, &bare, &previous);
                        self.env.insert(bare, previous);
                    }
                    None => {
                        self.env.remove(&bare);
                    }
                }
            }
        }
    }

    /// A type declared inside this class body (`class Outer { my class Inner
    /// {} }`) binds its SHORT name in the env so the rest of the body can name
    /// it. That binding must not outlive the body: the class body is the name's
    /// scope, and leaving it behind clobbers a same-named file-scope class for
    /// the rest of the program, and out-lives any later inner-scope declaration
    /// of the same name (a `my enum <... Header ...>` in a supply block could
    /// not shadow `Cro::HTTP::Header`'s `my grammar Header`). Methods do not
    /// need the binding — `resolve_suppressed_type` resolves a nested short
    /// name through the owner package chain — so restore each one to whatever
    /// the enclosing scope had.
    pub(super) fn restore_nested_type_short_names(&mut self, cx: &ClassBodyCx<'_>) {
        let name = cx.name;
        let saved_env = &cx.saved_env;
        let nested_short_names: Vec<String> = self
            .env
            .iter()
            .filter_map(|(k, v)| {
                let bare = k.resolve();
                if crate::qualified::is_qualified_str(&bare) {
                    return None;
                }
                let ValueView::Package(p) = v.view() else {
                    return None;
                };
                let target = p.resolve();
                let prefix = crate::qualified::qualified_text(name, &bare)
                    .as_str()
                    .to_string();
                // The storage name is either exactly `Outer::Inner` or the
                // mangled `Outer::Inner\0<decl-id>` form a lexical class gets
                // when it collides with an out-of-scope namesake.
                (target == prefix || target.starts_with(&format!("{prefix}\u{0}")))
                    .then(|| bare.to_string())
            })
            .collect();
        // An enum declared in the body is a nested type too, and so are its
        // keys: their bare spellings (`enum F <array>` in `class C`) belong to
        // the body, not the enclosing scope, where `array` must stay the
        // native array type (PDF::Grammar's `enum AST-Types <array ...>`). The
        // owner's own methods reach a key through the package-qualified probe
        // (`C::array`) the declaration also binds.
        let owned_enum_prefix = format!("{name}::");
        let nested_enum_keys: Vec<String> = self
            .env
            .iter()
            .filter_map(|(k, v)| {
                let key = k.resolve();
                if !key.starts_with(crate::runtime::enum_bare_names::ENUM_BARE_PREFIX) {
                    return None;
                }
                let ValueView::Enum { enum_type, .. } = v.view() else {
                    return None;
                };
                let enum_type = enum_type.resolve();
                let short = enum_type.strip_prefix(&owned_enum_prefix)?;
                // A `my enum` inside a method (`my enum Expecting <Header ...>`
                // in Cro::HTTP::RequestParser's `transformer`) is that
                // routine's lexical; its keys are read where the routine runs,
                // which this body exit does not scope.
                (!self.types.my_scoped_package_items.contains(short)).then(|| key.to_string())
            })
            .collect();
        for key in &nested_enum_keys {
            let short = key
                .strip_prefix(crate::runtime::enum_bare_names::ENUM_BARE_PREFIX)
                .unwrap_or(key);
            if saved_env.get(key).is_none() && saved_env.get(short).is_none() {
                crate::runtime::cow_table_mut(&mut self.types.class_body_enum_keys)
                    .insert(short.to_string());
            }
        }
        // The type-only key (`lexical_type_key`) a `my role`/`my class` in the
        // body also bound belongs to the body as well: left behind it stays in
        // every copy of the loading program's frame (#14331).
        // Found by the key itself: the bare name may be a scalar's (#24180).
        let nested_type_keys: Vec<String> = self
            .env
            .iter()
            .filter_map(|(k, v)| {
                let key = k.as_str();
                let bare = key.strip_prefix(crate::term_names::LEXICAL_TYPE_PREFIX)?;
                let ValueView::Package(ty) = v.view() else {
                    return None;
                };
                let source = ty.as_str().split('\u{0}').next()?;
                (source == crate::qualified::qualified_text(name, bare).as_str())
                    .then(|| key.to_string())
            })
            .collect();
        for bare in nested_short_names
            .into_iter()
            .chain(nested_enum_keys)
            .chain(nested_type_keys)
        {
            match saved_env.get(&bare) {
                Some(previous) => {
                    let previous = previous.clone();
                    self.env.insert(bare, previous);
                }
                None => {
                    self.env.remove(&bare);
                }
            }
        }
    }

    /// Final registration of the composed class: resolve stub requirements,
    /// detect role-method conflicts, publish the class, compute its MRO, and
    /// validate private-method calls — rolling back to the snapshot on any
    /// failure. Also arms the metamodel-HOW dispatch gate.
    pub(super) fn finalize_class_registration(
        &mut self,
        name: &str,
        parents: &[String],
        class_def: ClassDef,
        snapshot: &ClassRegSnapshot,
        is_hoisted_shell: bool,
    ) -> Result<(), RuntimeError> {
        let from_roles = match self.types.class_parents_of_roles(name, parents) {
            Ok(classes) => classes,
            Err(err) => {
                snapshot.restore(self, name);
                return Err(err);
            }
        };
        // Publish the final `ClassDef` BEFORE the composition checks: they
        // walk the registry's MRO for inherited implementations, and the
        // shell published before the body lacks every `also is` parent the
        // body introduced (`class A { use P; also is P; also does R }`, where
        // R's stub is implemented by P — CSS::Module's Actions classes).
        // Rakudo checks role requirements at compose time, after the whole
        // body. A failed check rolls the class back through the snapshot.
        self.types.registry_mut()
            .classes
            .insert(name.to_string(), class_def.into());
        if let Err(err) = self.resolve_class_stub_requirements(name) {
            snapshot.restore(self, name);
            return Err(err);
        }
        if let Err(err) = self.detect_unresolved_role_method_conflicts(name) {
            snapshot.restore(self, name);
            return Err(err);
        }
        if let Err(err) = self.types.place_role_parents(name, parents, &from_roles) {
            snapshot.restore(self, name);
            return Err(err);
        }
        // The per-op walk in `run_class_body` re-derives the accessor column
        // after each body statement so mid-body introspection sees it, but a
        // class whose attributes arrive ONLY from header-level composition
        // (`class Bar is Foo does R {}`, an empty body) never runs that walk
        // at all, so `registry.classes` was published in `publish_class_shell`
        // and re-published just above with `method_entries[].accessor` still
        // reflecting whatever the previous declaration (or nothing) left
        // behind. A role-composed public attribute then lost to a same-named
        // *inherited* method at this class's own MRO level (`resolve_user_
        // method_or_accessor` never saw `has_attr` here and fell through to
        // the ancestor's method) — the accessor is meant to win at this
        // level per `resolve_user_method_or_accessor`'s doc comment. This is
        // the FINAL class_def for this declaration, so re-derive
        // unconditionally rather than depend on the body having had a chance
        // to.
        self.types.registry_mut()
            .sync_accessor_entries(crate::symbol::Symbol::intern(name));
        let mut stack = Vec::new();
        match self.types.compute_class_mro(name, &mut stack) {
            Err(err) => {
                snapshot.restore(self, name);
                return Err(err);
            }
            // Memoize the linearization this validation just computed, so a
            // subclass declared next reads it instead of re-walking the whole
            // ancestor chain -- without it a chain of d classes cost O(d^3) to
            // declare (#9173). A hoisted shell is skipped: the real
            // declaration re-registers it and computes its own.
            Ok(mro) if !is_hoisted_shell => {
                let mro: std::sync::Arc<[crate::symbol::Symbol]> = mro
                    .iter()
                    .map(|s| crate::symbol::Symbol::intern(s))
                    .collect();
                if let Some(class_def) = self.types.registry_mut().classes.get_mut(name)
                    && class_def.mro.is_empty()
                {
                    class_def.mro = mro;
                }
            }
            Ok(_) => {}
        }
        // Validate that all self!method() calls reference existing private
        // methods. Skip this for a hoisted forward-reference shell
        // (`hoist_type_decl_shells`): its registration runs before the
        // class's own body statements (including a `BEGIN { ... }` that
        // dynamically composes a role via `.^add_role`) have executed, so a
        // private method the role would supply is not visible yet even
        // though the real, source-position declaration below will compose
        // it correctly. The shell's registration is discarded and
        // re-validated by that real declaration anyway (see
        // `ClassDeclModifiers::is_hoisted_shell`'s doc comment), so a
        // validation failure here is a false positive, not a genuine error
        // (#8573).
        if !is_hoisted_shell && let Err(err) = self.validate_private_method_existence(name) {
            snapshot.restore(self, name);
            return Err(err);
        }
        // A user class inheriting a builtin metamodel class is a HOW subclass:
        // arm the cheap per-dispatch gate for `is_metamodel_how_class`. Check
        // the raw parent list too — builtin parents that are not registry
        // classes may be absent from the computed MRO.
        if !self.types.registry().has_metamodel_how_classes
            && (parents.iter().any(|c| crate::runtime::accessors_state::is_metamodel_class_name(c))
                || self.types.registry().classes.get(name).is_some_and(|cd| {
                    cd.mro
                        .iter()
                        .any(|c| crate::runtime::accessors_state::is_metamodel_class_name(c.as_str()))
                }))
        {
            self.types.registry_mut().has_metamodel_how_classes = true;
        }
        self.share_filled_role_body_statics(name);
        Ok(())
    }

    /// Install a custom EXPORTHOW metaclass on the freshly-declared class,
    /// when one is mapped for its declarator.
    pub(super) fn install_class_exporthow(
        &mut self,
        name: &str,
        parents: &[String],
    ) -> Result<(), RuntimeError> {
        // A grammar declared while an EXPORTHOW `grammar` metaclass mapping is
        // installed (`EXPORTHOW.WHO.<grammar> = SomeHOW`, typically from a
        // `use`d module) gets an instance of that HOW. The regex engine then
        // routes the grammar's subrule dispatch through the HOW's user
        // `find_method` (Metamodel::GrammarHOW protocol).
        // TODO: EXPORTHOW should be lexically scoped to the `use`ing scope;
        // mutsu approximates it with the (globally visible) EXPORTHOW package
        // stash entry.
        // The stash-assignment path stores the entry under a `$`-prefixed env
        // key (`EXPORTHOW::$grammar`); check the sigil-less form too.
        if parents.iter().any(|p| p == "Grammar")
            && let Some(how_type) = self
                .env
                .get("EXPORTHOW::$grammar")
                .or_else(|| self.env.get("EXPORTHOW::grammar"))
                .cloned()
        {
            self.install_custom_grammar_how(name, how_type)?;
        }
        // A non-grammar `class` declared while an EXPORTHOW `class` metaclass
        // mapping is installed (`EXPORTHOW.WHO.<class> = SomeHOW`, from a `use`d
        // module) gets an instance of that HOW as its meta-object, so
        // `TheClass.HOW.<method>` dispatches to the custom HOW (e.g. the AOP
        // example's `add_aspect`, called by a user `trait_mod:<is>`). Installed
        // BEFORE the caller applies this class's custom `is` traits so those
        // reach the custom HOW; if the HOW defines a user `compose`, the class is
        // queued for a post-trait `compose` call (`advent2011-day14`).
        else if let Some(how_type) = self
            .env
            .get("EXPORTHOW::$class")
            .or_else(|| self.env.get("EXPORTHOW::class"))
            .cloned()
            && self.install_custom_class_how(name, how_type, false)?
        {
            self.types.registry_mut()
                .pending_class_compose
                .push(name.to_string());
        }
        Ok(())
    }
}

/// `$/`, the cursor `$¢` and the positional captures `$0`, `$1`, ...: per-match
/// state the engine installs, never a lexical the class body declared.
/// Persisting one as a static would shadow the live value for every later read
/// under this package (a `where` regex's `<?{ $/ }>` in a class-scoped `subset`).
pub(crate) fn is_match_state_name(name: &str) -> bool {
    name == "/" || name == "\u{a2}" || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()))
}

/// Whether `value`, found under the package-qualified name `qualified`, is
/// the type a package body declares under that name. A variable of the same
/// name in the body is another thing (#24180).
// Cost: O(n), n = length of the names.
pub(crate) fn binds_own_type(qualified: &str, value: &Value) -> bool {
    matches!(value.view(), ValueView::Package(ty) if ty.with_str(|ty| {
        let source = ty.split('\u{0}').next().unwrap_or(ty);
        source == qualified
            || crate::qualified::unqualified_part(Symbol::intern(qualified)).as_str() == source
    }))
}

/// The value a class or role body's static `bare` is stored under in
/// `package_lexicals`: a scalar is boxed in a `ContainerRef` cell (#12825).
/// With `read_only`, the name's mark in the body (a constant's), the cell
/// refuses a store as the mark did.
///
/// `package_lexicals` is one of the program tables `spawn_clone` copies,
/// so a plain value there is per-thread: a method run on a worker incremented
/// its own copy of a body's `my $n`, and the parent never saw it (Rakudo shares
/// the one container). A cell is shared by every copy of the table, and the
/// by-name write-back (`writeback_package_scope_var`) and every read already
/// go through a cell entry. `@`/`%`/`&` statics are their own containers.
// Cost: O(1), one cell allocation for an unboxed scalar.
pub(crate) fn share_body_static_scalar(
    bare: &str,
    value: Value,
    read_only: Option<crate::ast::ReadonlyKind>,
) -> Value {
    // A sigilless `my \x` / `my constant X` (stored under its term key) is a
    // binding, not a container.
    if bare.starts_with(['@', '%', '&'])
        || bare.starts_with(crate::term_names::TERM_PREFIX)
        || bare.starts_with(crate::term_names::LEXICAL_TYPE_PREFIX)
        || value.is_container_ref()
    {
        return value;
    }
    let cell = match read_only {
        Some(kind) => crate::value::ContainerCell::new_readonly_binding(value, kind),
        None => crate::value::ContainerCell::new(value),
    };
    Value::container_ref(crate::gc::Gc::new(cell))
}

/// Give each sigilless term among a body's `lexicals` that is bound to one of
/// the body's own scalars (`my $z = 5; my \s = $z`) that scalar's container:
/// a routine of the body finds the term in the package store, where the alias
/// the body's frame followed is gone, and stores to it reach `$z`.
/// `body_entry` reads the body's env.
// Cost: O(t * (a + l)), t = terms, a = aliases in a chain, l = lexicals.
pub(crate) fn share_aliased_term_cells(
    lexicals: &mut [(String, Value)],
    body_entry: impl Fn(Symbol) -> Option<Value>,
) {
    for term in 0..lexicals.len() {
        let (name, value) = &lexicals[term];
        if !name.starts_with(crate::term_names::TERM_PREFIX) || value.is_container_ref() {
            continue;
        }
        let mut source = None;
        let mut at = name.clone();
        for _ in 0..lexicals.len() {
            let key = crate::runtime::sigilless_alias_key(&at);
            let Some(next) = body_entry(key).and_then(|v| v.as_str().map(str::to_string)) else {
                break;
            };
            at = next;
            source = lexicals.iter().position(|(bare, _)| *bare == at);
        }
        let Some(source) = source.filter(|&source| source != term) else {
            continue;
        };
        let shared = share_body_static_scalar(&lexicals[source].0, lexicals[source].1.clone(), None);
        if shared.is_container_ref() {
            lexicals[source].1 = shared.clone();
            lexicals[term].1 = shared;
        }
    }
}
