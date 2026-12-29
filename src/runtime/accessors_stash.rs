//! Symbolic stash member lookup and package/indirect-type-name resolution.
use super::*;
use crate::value::ValueMap;
use crate::value::ValueView;
use crate::value::types::is_stash_class_name;

/// The slot-only locals a `CALLER::` frame had flushed, and the frame's code
/// address and slot base (see `CallFrameEntry::flushed`).
pub(crate) type FlushedContext = (Vec<(Symbol, Value)>, Option<(usize, usize)>);

impl Interpreter {

    /// Whether `name` is a package that actually holds something — i.e. some
    /// symbol is stored under `name::`. This is what makes an *implicitly*
    /// created package findable: `my $foo::bar = 1` declares no package
    /// anywhere, it just stores the env key `foo::bar`, and `foo` is a package
    /// precisely because that key exists.
    pub(crate) fn package_namespace_exists(&self, name: &str) -> bool {
        if name.is_empty() {
            return false;
        }
        let prefix = format!("{name}::");
        self.env
            .keys()
            .chain(self.module.module_toplevel.package_symbols.keys())
            .any(|k| k.as_str().starts_with(&prefix))
            // `OUR::<Name> := ...` in a module body stores under the package
            // in `our_vars`, which a module read from inside another frame
            // (`my package EXPORT { Mod::Name }`) only sees there.
            || self.lexicals.our_table().keys().any(|k| k.starts_with(&prefix))
            || self
                .types.registry()
                .classes
                .keys()
                .any(|k| k.starts_with(&prefix))
            || self
                .types.routines()
                .functions
                .keys_including_pending()
                .any(|k| k.as_str().starts_with(&prefix))
    }






    /// Attribute a pseudo-stash carries to remember the package of the frame it
    /// was taken from. It is an *attribute*, not a member of the stash's
    /// `symbols` hash, so it stays invisible to `.keys`/`.gist`; only
    /// `EVAL $code, context => $stash` reads it back (`eval_context_package`).
    pub(crate) const STASH_ORIGIN_PACKAGE_ATTR: &str = "__mutsu_origin_package";

    /// Attribute a pseudo-stash carries to remember the *control-flow*
    /// identity (`package::name`) of the routine that dynamically encloses the
    /// frame the stash was taken from — ADR-0037 §2.2. Same invisibility
    /// convention as `STASH_ORIGIN_PACKAGE_ATTR`: an attribute, not a
    /// `symbols` member, so `.keys`/`.gist` never see it. Absent (not
    /// inserted at all) when the captured frame is a mainline, which
    /// `eval_context_routine` treats identically to "key not found".
    pub(crate) const STASH_ORIGIN_ROUTINE_ATTR: &str = "__mutsu_origin_routine";

    /// Attribute a pseudo-stash carries to remember the *compilation unit* of
    /// the frame it was taken from (#7837). Same invisibility convention as
    /// `STASH_ORIGIN_PACKAGE_ATTR`. `EVAL ..., context => $stash` reads it back
    /// (`eval_context_unit`) and parents the EVAL unit on it, so the snippet
    /// inherits the *caller's* `use` grants instead of those of the module that
    /// called `EVAL` — which is what makes the vendored `Test.rakumod`'s string
    /// `throws-like` see the symbols the test file imported.
    pub(crate) const STASH_ORIGIN_UNIT_ATTR: &str = "__mutsu_origin_unit";

    /// Attribute carried by a `CALLER::...::` stash to identify the live caller
    /// frame whose lexical pad it reflects.  The visible `symbols` hash is a
    /// snapshot; mutating operations such as `BIND-KEY` need this depth to reach
    /// the frame's authoritative saved environment instead.
    pub(crate) const STASH_CALLER_DEPTH_ATTR: &str = "__mutsu_caller_depth";

    /// Attribute carrying the `callframe_stack` index of the frame a `CALLER::`
    /// stash was taken from, so an `EVAL ..., context => $ctx` can make that
    /// frame's flushed slot-only locals visible to the snippet (#15048).
    pub(crate) const STASH_CALLER_FRAME_ATTR: &str = "__mutsu_caller_frame";

    /// Stamp the `callframe_stack` index `index` onto a `CALLER::` stash.
    // Cost: O(1).
    pub(crate) fn stamp_stash_caller_frame(stash: &Value, index: usize) {
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert(
                Self::STASH_CALLER_FRAME_ATTR.to_string(),
                Value::int(index as i64),
            );
        }
    }

    /// The slot-only locals the frame behind an `EVAL` context stash had
    /// flushed for by-name readers; empty for any other context value.
    // Cost: O(k), k = the flushed locals.
    pub(crate) fn eval_context_flushed(
        &self,
        ctx: &Value,
    ) -> FlushedContext {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = ctx.view()
        else {
            return (Vec::new(), None);
        };
        if !is_stash_class_name(class_name.as_str()) {
            return (Vec::new(), None);
        }
        let index = attributes
            .as_map()
            .get(Self::STASH_CALLER_FRAME_ATTR)
            .and_then(Value::as_int)
            .and_then(|i| usize::try_from(i).ok());
        index
            .and_then(|i| self.callframe_stack.get(i))
            .map(|entry| (entry.flushed.clone(), entry.flushed_frame))
            .unwrap_or_default()
    }

    /// The live frame named by a CALLER:: context stash.
    // Cost: O(1).
    pub(crate) fn eval_context_frame(&self, ctx: &Value) -> Option<&CallFrameEntry> {
        self.callframe_stack
            .get(self.eval_context_frame_index(ctx)?)
    }

    /// The `callframe_stack` index of [`Self::eval_context_frame`].
    // Cost: O(1).
    pub(crate) fn eval_context_frame_index(&self, ctx: &Value) -> Option<usize> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = ctx.view()
        else {
            return None;
        };
        if !is_stash_class_name(class_name.as_str()) {
            return None;
        }
        attributes
            .as_map()
            .get(Self::STASH_CALLER_FRAME_ATTR)
            .and_then(Value::as_int)
            .and_then(|i| usize::try_from(i).ok())
    }

    /// Store the values an `EVAL` run with `context` left in `flushed`'s env
    /// names back into the slots of the frame they were copied from, and return
    /// the ones that changed (the caller's env entry must say the same).
    // Cost: O(k * l), k = flushed locals, l = the frame's locals.
    pub(crate) fn write_back_context_flushed(
        &mut self,
        flushed: &[(Symbol, Value)],
        frame: Option<(usize, usize)>,
    ) -> Vec<(Symbol, Value)> {
        let mut changed = Vec::new();
        let Some((code_addr, base)) = frame else {
            return changed;
        };
        if code_addr == 0 {
            return changed;
        }
        // SAFETY: `code_addr` is the address of the calling frame's
        // `CompiledCode`, which outlives the call this EVAL runs inside (see
        // `Interpreter::flush_calling_frame_slots`).
        let code = unsafe { &*(code_addr as *const crate::opcode::CompiledCode) };
        for (sym, original) in flushed {
            let Some(current) = self.env.get_sym(*sym).cloned() else {
                continue;
            };
            // The snippet's run may have boxed the variable into a cell that
            // the saved envs share (`box_carrier_free_var_writes`): the slot
            // takes the cell too (ADR-0097 §15 env/slot invariant).
            if &current == original {
                continue;
            }
            if let Some(slot) = code.locals_sym.iter().position(|s| s == sym)
                && base + slot < self.locals.all_slots().len()
            {
                *self.locals.absolute_slot_mut(base + slot) = current.clone();
                changed.push((*sym, current));
            }
        }
        changed
    }

    /// Stamp `origin` onto a pseudo-stash value. `CALLER::` names the frame that
    /// was current *where the stash was taken*, which is not recoverable later:
    /// `Test.rakumod` writes `my $ctx = CALLER::` in `throws-like` and uses it
    /// several frames deeper, inside a `subtest { ... }` block, so reading the
    /// routine stack at EVAL time would pick a different frame.
    pub(crate) fn stamp_stash_origin_package(stash: &Value, origin: &str) {
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert(
                Self::STASH_ORIGIN_PACKAGE_ATTR.to_string(),
                Value::str(origin.to_string()),
            );
        }
    }

    /// Stamp the frame's control-flow identity (see
    /// `caller_frame_enclosing_routine`) onto a pseudo-stash value, beside the
    /// package `stamp_stash_origin_package` already records. `None` (a
    /// mainline frame) stamps nothing, matching how `eval_context_routine`
    /// reads a missing attribute back as "no enclosing routine".
    pub(crate) fn stamp_stash_origin_routine(stash: &Value, origin: Option<&str>) {
        let Some(origin) = origin else {
            return;
        };
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert(
                Self::STASH_ORIGIN_ROUTINE_ATTR.to_string(),
                Value::str(origin.to_string()),
            );
        }
    }

    /// Stamp the compunit of the frame the stash was taken from
    /// (`caller_frame_unit`), beside the package and routine identities above.
    pub(crate) fn stamp_stash_origin_unit(stash: &Value, unit: Symbol) {
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert(
                Self::STASH_ORIGIN_UNIT_ATTR.to_string(),
                Value::str(unit.resolve()),
            );
        }
    }




    // Cost: O(1), plus O(t) when `package` is CORE / SETTING, t = builtin types.
    pub(crate) fn make_stash_instance(package: &str, symbols: ValueMap) -> Value {
        Value::make_instance(
            Symbol::intern(stash_class_for_package(package)),
            Self::stash_attributes(package, symbols),
        )
    }

    /// A fresh view of a named package has the identity of its stash.
    /// Pseudo-stashes depend on the caller's frame and remain independent.
    // Cost: as make_stash_instance plus O(n), n = package name length.
    pub(super) fn package_stash_instance(&self, package: &str, symbols: ValueMap) -> Value {
        if stash_class_for_package(package) != "Stash" {
            return Self::make_stash_instance(package, symbols);
        }
        let name = Symbol::intern(&Self::normalize_stash_package(package));
        let id = *self.module.world.stash_ids.lock()
            .unwrap_or_else(|e| e.into_inner())
            .entry(name)
            .or_insert_with(crate::value::next_instance_id);
        Value::make_instance_with_id(crate::sym!("Stash"), Self::stash_attributes(package, symbols), id)
    }

    fn stash_attributes(package: &str, mut symbols: ValueMap) -> HashMap<String, Value> {
        // `CORE::` / `SETTING::` list the core types as type objects (the
        // routines are in `symbols`).
        if matches!(package.trim_end_matches("::"), "CORE" | "SETTING") {
            for name in ["Mu", "Any"]
                .into_iter()
                .chain(crate::builtin_types::catalog::all_builtin_type_names())
                // `IO::Path` is a member of `IO`, `Buf[uint8]` of nothing.
                .filter(|name| !name.contains([':', '[']))
            {
                if !symbols.contains_key(name) {
                    symbols.insert(
                        name.to_string(),
                        Value::package(Symbol::intern(name)),
                    );
                }
            }
        }
        let mut attrs = HashMap::new();
        attrs.insert("name".to_string(), Value::str(package.to_string()));
        // A stash is a `Map` of symbols, not a `Hash` of element containers:
        // `Pkg::<@a>` is the Array itself (`[1, 2]`, not `$[1, 2]`), #10757.
        attrs.insert("symbols".to_string(), Value::hash_bare_values(symbols));
        attrs
    }


    /// Parse a stash made exclusively from repeated `CALLER` components.
    /// `CALLER::` is depth one and `CALLER::CALLER::` is depth two.
    pub(crate) fn caller_stash_depth(name: &str) -> Option<usize> {
        let trimmed = name.trim_end_matches("::");
        let parts = crate::qualified::segments(Symbol::intern(trimmed));
        (!parts.is_empty() && parts.iter().all(|part| *part == crate::sym!("CALLER")))
            .then_some(parts.len())
    }

    /// Parse `CALLER::...::OUR::`, the package stash of a caller frame's
    /// package, into its `CALLER` depth.
    // Cost: O(n), n = bytes in the pseudo-stash name.
    pub(crate) fn caller_our_stash_depth(name: &str) -> Option<usize> {
        let prefix = name.strip_suffix("OUR::")?;
        Self::caller_stash_depth(prefix)
    }

    /// Parse `CALLER::...::LEXICAL::`, the lexical-pad view of a caller frame.
    // Cost: O(n), n = bytes in the pseudo-stash name.
    pub(crate) fn caller_lexical_stash_depth(name: &str) -> Option<usize> {
        let prefix = name.strip_suffix("LEXICAL::")?;
        Self::caller_stash_depth(prefix)
    }

    /// Parse `CALLER::...::UNIT::`, the outermost lexical scope of a caller
    /// frame's compilation unit, into its `CALLER` depth.
    // Cost: O(n), n = bytes in the pseudo-stash name.
    pub(crate) fn caller_unit_stash_depth(name: &str) -> Option<usize> {
        let prefix = name.strip_suffix("UNIT::")?;
        Self::caller_stash_depth(prefix)
    }

    /// Build a `Stash` view that retains the address of one caller frame for
    /// container operations without exposing the hidden pad through iteration.
    pub(crate) fn caller_stash_value(&self, name: &str, depth: usize) -> Value {
        // CALLER stash enumeration is intentionally empty in mutsu.  Existing
        // EVAL-context behavior depends on that reflection surface; the hidden
        // depth below is enough for addressed container operations.
        let stash = Self::make_stash_instance(name, ValueMap::default());
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert(
                Self::STASH_CALLER_DEPTH_ATTR.to_string(),
                Value::int(depth as i64),
            );
        }
        stash
    }

    /// `Stash.package_at_key($key)`: the package the stash holds under `$key`,
    /// minted (and bound into the stash) as an empty package named after its
    /// stash when it holds none yet.
    // Cost: O(s), s = symbols of the stash (the lookup copies no value).
    pub(crate) fn stash_package_at_key(
        &mut self,
        stash: &Value,
        key: &str,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Instance { attributes, .. } = stash.view() else {
            return Err(RuntimeError::new("package_at_key requires a Stash invocant"));
        };
        let (package, existing) = {
            let attrs = attributes.as_map();
            let package = attrs
                .get("name")
                .map(Value::to_string_value)
                .unwrap_or_default();
            let existing = match attrs.get("symbols").map(Value::view) {
                Some(ValueView::Hash(map)) => map.get(key).cloned(),
                _ => None,
            };
            (package, existing)
        };
        if let Some(existing) = existing {
            return Ok(existing.deref_container());
        }
        let package = Self::normalize_stash_package(&package);
        let name = Self::qualify_stash_name(&package, key);
        let how = Value::package(crate::sym!("Metamodel::PackageHOW"));
        let minted = self.call_method_with_values(
            how,
            "new_type",
            vec![Value::pair("name".to_string(), Value::str(name))],
        )?;
        self.bind_stash_key(None, stash, key, minted.clone(), None)?;
        Ok(minted)
    }

    /// Bind a key in a `Stash` to a new container.  Caller stashes replace the
    /// binding in the addressed lexical pad; package stashes install the symbol
    /// under its fully-qualified environment/`our` name.
    ///
    /// `source_name` is the variable the value was read from (`:=`'s
    /// source), whose container the binding shares; `code` is the frame that
    /// holds it, whose slot is updated too. A call without a frame (the
    /// `Stash.BIND-KEY` row's fallback, ADR-21132 D1) passes neither and binds
    /// the value.
    pub(crate) fn bind_stash_key(
        &mut self,
        code: Option<&CompiledCode>,
        stash: &Value,
        raw_key: &str,
        value: Value,
        source_name: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = stash.view()
        else {
            return Err(RuntimeError::new("BIND-KEY requires a Stash invocant"));
        };
        if !is_stash_class_name(class_name.as_str()) {
            return Err(RuntimeError::new("BIND-KEY requires a Stash invocant"));
        }

        let attrs = attributes.as_map();
        let caller_depth = attrs
            .get(Self::STASH_CALLER_DEPTH_ATTR)
            .and_then(Value::as_int)
            .and_then(|depth| usize::try_from(depth).ok());
        let package = attrs
            .get("name")
            .map(Value::to_string_value)
            .unwrap_or_default();
        // `attributes.insert` below takes the write side of this same cell.
        // Release the metadata snapshot's read guard before any user-visible
        // binding work, both to avoid deferring the symbol-table update and to
        // keep arbitrary Proxy callbacks out of an outstanding attribute read.
        drop(attrs);
        // A variable argument contributes its container identity, not merely
        // its current value.  Proxy is already a container in its own right;
        // ordinary values are promoted to the shared cell used by `:=`.
        let binding = if let Some(source_name) = source_name {
            if matches!(value.view(), ValueView::Proxy { .. }) {
                value.clone()
            } else if let Some(existing) = self.env().get(source_name).cloned()
                && existing.is_container_ref()
            {
                existing
            } else {
                let cell = value.clone().into_container_ref();
                self.set_env_with_main_alias(source_name, cell.clone());
                if let Some(code) = code {
                    self.update_local_if_exists(code, source_name, &cell);
                }
                cell
            }
        } else {
            value.clone()
        };

        if let Some(depth) = caller_depth {
            // The caller envs deliberately omit light/inlined call paths,
            // while repeated CALLER components count semantic routine frames.
            // `routine_stack` retains those frames for backtraces, so validate
            // against it and let the runtime-name carrier below cross whatever
            // physical VM frames happen to exist.
            if depth == 0 || depth > self.routine_stack.len() {
                return Err(RuntimeError::new(
                    "Cannot bind through CALLER stash: frame is gone",
                ));
            }
            let name = raw_key.strip_prefix('$').unwrap_or(raw_key).to_string();
            if !self.caller_frame_sees(depth, &name) {
                return Err(RuntimeError::new(format!(
                    "Lexical with name '{raw_key}' does not exist in this frame"
                )));
            }
            // The key is known only at runtime, so carry both its value and its
            // pending slot refresh across every intervening frame exactly as
            // `$::($name) = value` does. Keeping it in the current env supplies
            // `propagate_pending_caller_writes` at each return boundary.
            self.env_mut().insert(name.clone(), binding.clone());
            self.record_runtime_name_write(&name);
        } else {
            self.bind_package_stash_entry(&package, raw_key, &binding);
        }

        // Keep the already-materialized stash coherent for an immediate read.
        let mut symbols = attributes
            .as_map()
            .get("symbols")
            .and_then(|symbols| match symbols.view() {
                ValueView::Hash(map) => Some((**map).clone()),
                _ => None,
            })
            .unwrap_or_default();
        symbols.insert(raw_key.to_string(), binding);
        attributes.insert("symbols".to_string(), Value::hash_bare_values(symbols));
        Ok(value)
    }



    pub(crate) fn qualify_stash_name(package: &str, symbol: &str) -> String {
        let package = Symbol::intern(package.trim_end_matches("::"));
        if crate::qualified::is_global_package(package) {
            symbol.to_string()
        } else {
            crate::qualified::qualified(package, Symbol::intern(symbol))
                .as_str()
                .to_string()
        }
    }

    pub(crate) fn normalize_stash_package(package: &str) -> String {
        let trimmed = package.trim_end_matches("::");
        if let Some(inner) = trimmed
            .strip_prefix("GLOBAL[")
            .and_then(|s| s.strip_suffix(']'))
        {
            inner.to_string()
        } else {
            trimmed.to_string()
        }
    }

    /// Whether a qualified variable store (`$Foo::x = 1`, `$Foo::x := $y`)
    /// put a variable in `package`'s stash: the package exists then, though no
    /// declaration made it. Only variables count -- a type a `require` loaded
    /// into a lexical scope must stay invisible outside it, routines and all.
    // Cost: O(k), k = interned names under `package` (the package index).
    pub(super) fn has_autovivified_package_vars(&self, package: &str) -> bool {
        crate::qualified_tail_index::names_under_package(package)
            .into_iter()
            .any(|name| self.get_our_var_sym(name).is_some())
    }

    pub(super) fn has_package_members(&self, package: &str) -> bool {
        let prefix = format!("{package}::");
        self.env
            .keys()
            .chain(self.module.module_toplevel.package_symbols.keys())
            .any(|k| k.starts_with(&prefix))
            || self
                .types.routines()
                .functions
                .keys_including_pending()
                .any(|k| k.as_str().starts_with(&prefix))
            || self
                .types.registry()
                .classes
                .keys()
                .any(|k| k.starts_with(&prefix))
            || self
                .types.registry()
                .package_kinds
                .keys()
                .any(|k| k.starts_with(&prefix))
            || self.module.world.exported_subs.read().contains_key(package)
            || self.module.world.exported_vars.read().contains_key(package)
    }

    /// What `stash` binds the term `key` to: not the `$key` it may hold, which
    /// the bare word `key` does not name (#24732).
    // Cost: O(1) expected.
    pub(crate) fn stash_lookup_term(stash: &Value, key: &str) -> Option<Value> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = stash.view()
        else {
            return None;
        };
        if !is_stash_class_name(class_name.as_str()) {
            return None;
        }
        let map = attributes.as_map();
        let ValueView::Hash(symbols) = map.get("symbols")?.view() else {
            return None;
        };
        symbols.get(key).cloned()
    }

    pub(crate) fn stash_lookup_symbol(stash: &Value, key: &str) -> Option<Value> {
        if let Some(value) = Self::stash_lookup_term(stash, key) {
            return Some(value);
        }
        if key.starts_with(['$', '@', '%', '&']) {
            return None;
        }
        Self::stash_lookup_term(stash, &format!("${key}"))
    }

    pub(crate) fn no_such_symbol_failure(name: &str) -> Value {
        let mut ex_attrs = HashMap::new();
        ex_attrs.insert(
            "message".to_string(),
            Value::str(format!("No such symbol '{name}'")),
        );
        // A failed symbolic lookup (`::('NoSuchName')`, `::('')`) is
        // X::NoSuchSymbol in Raku, not a bare X::AdHoc. `symbol` carries the name.
        ex_attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        let exception = Value::make_instance(crate::sym!("X::NoSuchSymbol"), ex_attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), exception);
        failure_attrs.insert("handled".to_string(), Value::FALSE);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// A Failure of `X::Symbol::NotDynamic` for `symbol` (spelled with its
    /// sigil): 6.e's answer to `DYNAMIC::<$x>`, `CALLERS::<$x>` or
    /// `CALLER::<$x>` (`package` says which) naming a symbol that is found but
    /// not dynamic.
    // Cost: O(|symbol|).
    pub(crate) fn symbol_not_dynamic_failure(package: &str, symbol: &str) -> Value {
        let mut ex_attrs = HashMap::new();
        ex_attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "Cannot access '{symbol}' through {package}, because it is not declared as dynamic"
            )),
        );
        ex_attrs.insert("package".to_string(), Value::str(package.to_string()));
        ex_attrs.insert("symbol".to_string(), Value::str(symbol.to_string()));
        let exception = Value::make_instance(crate::sym!("X::Symbol::NotDynamic"), ex_attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), exception);
        failure_attrs.insert("handled".to_string(), Value::FALSE);
        crate::value::failure_class::new_failure(failure_attrs)
    }
}

pub(super) fn stash_symbol_key_from_env_tail(rest: &str) -> String {
    // A sigil-less constant's term-namespace key (#9962) is the term it
    // spells, never a `$`-scalar.
    if let Some(term) = crate::runtime::term_names::term_spelling(rest) {
        return term.to_string();
    }
    if rest.starts_with('$')
        || rest.starts_with('@')
        || rest.starts_with('%')
        || rest.starts_with('&')
    {
        return rest.to_string();
    }
    if rest.chars().next().is_some_and(|c| c.is_ascii_uppercase())
        || crate::qualified::is_qualified(Symbol::intern(rest))
    {
        return rest.to_string();
    }
    format!("${rest}")
}

/// Whether an env-key tail component carries a variable sigil, in which
/// case it names a variable rather than a package component.
pub(super) fn env_tail_has_sigil(component: &str) -> bool {
    component.starts_with('$')
        || component.starts_with('@')
        || component.starts_with('%')
        || component.starts_with('&')
}

/// Whether a single-segment (no `::`), package-qualification-stripped env
/// key names a genuine member of the GLOBAL/root package stash, as
/// opposed to a dynamic variable (`*CWD`), compile-time magical
/// (`?FILE`), POD marker (`=pod`), internal bookkeeping key, or a `my`
/// lexical that merely happens to live in the same flat env store.
/// Sigiled array/hash/sub/scalar keys (`@arr`, `%h`, `&f`, `$x`) and
/// uppercase bare names (types, constants, enum values -- always visible
/// from the enclosing package in Raku) are kept; a lowercase bare name is
/// a `my` lexical (genuine `our` scalars are covered separately, via the
/// dedicated `our_vars` loop in `package_stash_value`).
pub(super) fn is_global_root_symbol(rest: &str) -> bool {
    // A root-scope constant's term key is published by the `our_vars`
    // loop, like any other `our`; the env copy is its lexical alias.
    if rest.starts_with("__mutsu_") || crate::runtime::term_names::term_spelling(rest).is_some()
    {
        return false;
    }
    // A dynamic var / compile-time magical is mirrored into the env
    // store both bare (`*CWD`) and pre-sigiled (`$*CWD`) -- see
    // `io_env.rs`'s `$*ARGFILES` / `*ARGFILES` pair -- so the twigil
    // check must look past a single leading sigil either way.
    let after_sigil = rest.strip_prefix(['$', '@', '%', '&']).unwrap_or(rest);
    if after_sigil.starts_with('*')
        || after_sigil.starts_with('?')
        || after_sigil.starts_with('!')
        || after_sigil.starts_with('=')
    {
        return false;
    }
    if rest.starts_with('@')
        || rest.starts_with('%')
        || rest.starts_with('&')
        || rest.starts_with('$')
    {
        return true;
    }
    // An uppercase bare name is a type, constant, or enum-member --
    // legitimately in the env store directly (not via the classes
    // registry, so `user_declared_classes` below cannot vet it). But a
    // *well-known built-in* type name (e.g. runtime init's internal
    // `env.insert("Any", ...)` sentinel) is not a user symbol just
    // because it happens to be mirrored into env; only a name the
    // interpreter does not already recognize as a core type is a
    // genuine root-package member.
    rest.chars().next().is_some_and(|c| c.is_ascii_uppercase())
        && !crate::runtime::utils::is_known_type_constraint(rest)
}

/// The stash key for a sigil-leading env / `our` spelling of a member of
/// `package` -- `&Foo::bar` (how `Foo::<&bar> := ...`, `BIND-KEY` and
/// `our &Foo::bar = ...` store a routine) is `Foo::`'s `&bar`.
/// [`stash_member_tail`] only matches the package-leading form, so
/// such a member was callable but missing from the stash.
pub(super) fn sigil_leading_stash_member(key: &str, package: &str) -> Option<String> {
    let sigil = key
        .chars()
        .next()
        .filter(|c| matches!(c, '&' | '@' | '%'))?;
    let rest = &key[1..];
    let bare = stash_member_tail(rest, package)?;
    // GLOBAL's "tail" is the whole key (it has no prefix to strip); a root
    // routine is not spelled this way, so only a real strip counts.
    if bare.is_empty()
        || bare.len() == rest.len()
        || crate::qualified::is_qualified(Symbol::intern(bare))
    {
        return None;
    }
    Some(format!("{sigil}{bare}"))
}

/// The first `::` segment of a stash member's tail when the tail is itself
/// qualified (`foo::bar` -> `foo`, the sub-package it names), else `None`.
// Cost: O(1) amortized (memoized per symbol).
pub(super) fn stash_tail_sub_package(rest: &str) -> Option<&'static str> {
    let sym = Symbol::intern(rest);
    if !crate::qualified::is_qualified(sym) {
        return None;
    }
    crate::qualified::segments(sym)
        .first()
        .map(|head| head.as_str())
}

// Cost: O(|key| + |package|) bytes, no allocation. (It used to build two
// `format!` strings and three `StrSearcher`s per call, ~1.6k Ir; a whole-stash
// build calls it once per registered class, role and package.)
pub(super) fn stash_member_tail<'a>(key: &'a str, package: &str) -> Option<&'a str> {
    let mut package = package;
    while package.as_bytes().ends_with(b"::") {
        package = &package[..package.len() - 2];
    }
    if package == crate::symbol::wk::global_package().as_str() {
        return Some(key);
    }
    // `Package::rest`
    if let Some(rest) = key.strip_prefix(package)
        && rest.as_bytes().starts_with(b"::")
    {
        return Some(&rest[2..]);
    }
    // The last `::Package::` anywhere in the key.
    let (kb, pb) = (key.as_bytes(), package.as_bytes());
    let needle_len = pb.len() + 4;
    if kb.len() < needle_len {
        return None;
    }
    (0..=kb.len() - needle_len).rev().find_map(|start| {
        let mid = start + 2;
        let end = mid + pb.len();
        // The first byte rejects almost every offset before any slice compare.
        (kb[start] == b':'
            && pb.first().is_none_or(|b| kb[mid] == *b)
            && kb[start + 1] == b':'
            && &kb[mid..end] == pb
            && &kb[end..end + 2] == b"::")
            .then(|| &key[end + 2..])
    })
}

/// The compilation unit an `EVAL ..., context => $ctx` should compile
/// inside — the one `$ctx` was captured from (#7837) — or `None` when the
/// context value says nothing about one (it is not a stamped pseudo-stash,
/// e.g. `context => SomePackage`, which names a package but no frame and
/// so leaves the ambient unit in place).
pub(crate) fn eval_context_unit(ctx: &Value) -> Option<Symbol> {
    match ctx.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if is_stash_class_name(class_name.as_str()) => attributes
            .as_map()
            .get(crate::runtime::Interpreter::STASH_ORIGIN_UNIT_ATTR)
            .map(|v| Symbol::intern(&v.to_string_value())),
        _ => None,
    }
}

/// The package an `EVAL ..., context => $ctx` should compile in, or `None`
/// when the context value says nothing about a package.
pub(crate) fn eval_context_package(ctx: &Value) -> Option<String> {
    match ctx.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if is_stash_class_name(class_name.as_str()) => {
            let map = attributes.as_map();
            if let Some(origin) = map.get(crate::runtime::Interpreter::STASH_ORIGIN_PACKAGE_ATTR) {
                return Some(origin.to_string_value());
            }
            // A stash for a real package (`Foo::`) compiles in that package.
            let name = map.get("name")?.to_string_value();
            let name = crate::runtime::Interpreter::normalize_stash_package(&name);
            package_of_context(name)
        }
        ValueView::Package(sym) => {
            package_of_context(sym.resolve())
        }
        _ => None,
    }
}

/// The package code compiled in the scope of the package `name` stands in: the
/// setting is outside every package. `None` for another pseudo-package.
// Cost: O(n), n = length of the name.
fn package_of_context(name: String) -> Option<String> {
    if matches!(name.as_str(), "CORE" | "SETTING") {
        return Some("GLOBAL".to_string());
    }
    (!crate::runtime::Interpreter::is_pseudo_package_name(&name)).then_some(name)
}

/// The `package::name` of the routine an `EVAL ..., context => $ctx`'s
/// `return` should be classified against (ADR-0037 §2.3), or `None` when
/// the context says nothing about one — either it is not a stamped
/// pseudo-stash at all, or `CALLER::` was captured from a mainline (no
/// enclosing routine; see `stamp_stash_origin_routine`).
pub(crate) fn eval_context_routine(ctx: &Value) -> Option<String> {
    match ctx.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if is_stash_class_name(class_name.as_str()) => {
            let map = attributes.as_map();
            map.get(crate::runtime::Interpreter::STASH_ORIGIN_ROUTINE_ATTR)
                .map(|v| v.to_string_value())
        }
        _ => None,
    }
}

/// The class a stash for `package` carries: `Stash` for a real package
/// symbol table, `PseudoStash` for a pseudo-package view of a lexical pad.
///
/// Raku keeps the two apart — `PseudoStash.^mro` is
/// `(PseudoStash Map Cool Any Mu)`, so it is a *sibling* of `Stash`, not a
/// subclass — and the distinction is what lets a future `BIND-KEY` bind
/// into a pad rather than into a package. Measured against rakudo:
/// `MY OUTER OUTERS LEXICAL DYNAMIC CALLER CALLERS CORE SETTING UNIT
/// CLIENT` answer `PseudoStash`; `OUR`, `GLOBAL` and `PROCESS` are genuine
/// package symbol tables and stay `Stash`.
///
/// A repeated spelling (`CALLER::CALLER::`) is still a pseudo-stash, which
/// is why every component has to be one; a qualified name whose head only
/// looks pseudo (`CORE::Foo`) is a package.
pub(crate) fn stash_class_for_package(package: &str) -> &'static str {
    let normalized = crate::runtime::Interpreter::normalize_stash_package(package);
    let is_pseudo = !normalized.is_empty()
        && crate::qualified::segments(Symbol::intern(&normalized))
            .iter()
            .map(|part| part.as_str())
            .all(|part| {
                crate::runtime::Interpreter::is_pseudo_package_name(part) && !matches!(part, "OUR" | "GLOBAL")
            });
    if is_pseudo { "PseudoStash" } else { "Stash" }
}

pub(super) fn package_export_tag_parts(package: &str) -> Option<(&str, &str)> {
    let (module, rest) = package.split_once("::EXPORT::")?;
    if module.is_empty()
        || rest.is_empty()
        || crate::qualified::is_qualified(Symbol::intern(rest))
    {
        return None;
    }
    Some((module, rest))
}

pub(super) fn package_export_module(package: &str) -> Option<&str> {
    package.strip_suffix("::EXPORT")
}
