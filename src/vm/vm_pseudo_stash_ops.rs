//! Pseudo-stash reads: `Pkg::`, `OUTER::`, `MY::`, `DYNAMIC::`, `CALLER::`, and the
//! fused one-key read `Pkg::<$x>` (`GetPseudoStashKeyed`).
use super::*;
use crate::opcode::{LEXICAL_STASH_ROUTINE_SLOT, LexicalStashRoutines};
use crate::value::ValueMap;

#[path = "vm_pseudo_stash_lexical.rs"]
mod lexical;

/// The pseudo-packages the root stash `::` names.
const PSEUDO_PACKAGES: &[&str] = &[
    "MY", "OUR", "CORE", "GLOBAL", "PROCESS", "DYNAMIC", "CALLER", "CALLERS", "OUTER", "OUTERS",
    "LEXICAL", "UNIT", "SETTING", "CLIENT",
];

impl Interpreter {
    // Cost: O(v), v = entries of the whole env (plus `our_vars` for GLOBAL, locals for MY::),
    // for a pseudo-package stash: it materializes a fresh map by scanning them all. A named
    // package's stash is O(k + t), k = interned names under it, t = registered types, plus
    // each routine member's code value (see `package_stash_value`). Rakudo: O(1) -- see #9171.
    pub(super) fn exec_get_pseudo_stash_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if let Some(depth) = Self::caller_stash_depth(name) {
            let origin = self.caller_frame_package_at(depth);
            let origin_routine = self.caller_frame_enclosing_routine();
            let stash = self.caller_stash_value(name, depth);
            Self::stamp_stash_origin_package(&stash, &origin);
            Self::stamp_stash_origin_routine(&stash, origin_routine.as_deref());
            Self::stamp_stash_origin_unit(&stash, self.caller_frame_unit());
            if let Some(index) = self.callframe_stack_len().checked_sub(depth) {
                Self::stamp_stash_caller_frame(&stash, index);
            }
            self.stack.push(stash);
            return Ok(());
        }
        if let Some(depth) = Self::caller_lexical_stash_depth(name) {
            // The stash lists every routine of the caller's scope (ADR-21203).
            self.materialize_all_pending();
            let entries = self.caller_lexical_stash_entries(depth);
            let stash = self.pseudo_stash_hash(entries);
            self.stack.push(stash);
            return Ok(());
        }
        if let Some(depth) = Self::caller_unit_stash_depth(name) {
            self.materialize_all_pending();
            let entries = self.caller_unit_stash_entries(depth);
            let stash = self.pseudo_stash_hash(entries);
            self.stack.push(stash);
            return Ok(());
        }
        if name == "OUTER::" {
            // OUTER:: is lexical, not package-based. Expose captured lexical vars
            // from the current interpreter environment as stash entries.
            let mut entries: ValueMap = ValueMap::default();
            for (key, val) in self.env().iter() {
                let key_str = key.resolve();
                if self.module.should_hide_from_my_global_stash(&key_str) {
                    continue;
                }
                let display_key = Self::add_sigil_prefix(&key_str);
                entries.insert(display_key, val.clone());
            }
            let stash = self.pseudo_stash_hash(entries);
            self.stack.push(stash);
            return Ok(());
        }
        if name == "OUR::" {
            let stash = self.our_pseudo_stash();
            self.stack.push(stash);
            return Ok(());
        }
        if name == "DYNAMIC::" {
            let mut entries = self.dynamic_pseudo_stash_entries();
            // 6.e: a `$*x` falls back to `GLOBAL::<$x>` as well as PROCESS.
            if crate::parser::current_language_version_starts_with("6.e") {
                for (key, value) in self.global_scalar_dynamics() {
                    entries.entry(key).or_insert(value);
                }
            }
            let stash = self.pseudo_stash_hash_without_topic(entries);
            self.stack.push(stash);
            return Ok(());
        }
        if name == "CALLERS::" {
            let kind = "CALLERS";
            // `CALLER::` is only useful as an `EVAL` context here, and that use
            // needs the package of the frame it was taken from — which is gone
            // by the time EVAL runs. Record it on the value itself.
            let origin = self.caller_frame_package();
            let origin_routine = self.caller_frame_enclosing_routine();
            let stash = loan_env!(self, package_stash_value(kind));
            Self::stamp_stash_origin_package(&stash, &origin);
            Self::stamp_stash_origin_routine(&stash, origin_routine.as_deref());
            Self::stamp_stash_origin_unit(&stash, self.caller_frame_unit());
            self.stack.push(stash);
            return Ok(());
        }
        if let Some(target) = self.named_pseudo_stash_target(name) {
            let stash = loan_env!(self, package_stash_value(&target));
            self.stack.push(stash);
            return Ok(());
        }

        // MY:: pseudo-stash: collect all variable names from current scope.
        let mut entries: ValueMap = ValueMap::default();
        for (i, var_name) in code.locals.iter().enumerate() {
            let val = self.locals[i].clone();
            entries.insert(slot_display_name(var_name), val);
        }
        for (key, val) in self.env().iter() {
            let key_str = key.resolve();
            if self.module.should_hide_from_my_global_stash(&key_str)
                || self.module_name_hidden_here(&key_str)
            {
                continue;
            }
            if is_capitalized(&key_str) && entries.contains_key(&slot_display_name(&key_str)) {
                continue;
            }
            let display_key = Self::add_sigil_prefix(&key_str);
            entries.entry(display_key).or_insert_with(|| val.clone());
        }
        self.add_visible_routines_to_pseudo_stash(&mut entries);
        self.module
            .add_merged_module_packages(self.modules_merged_in_view(), &mut entries);
        if name == "::" {
            self.add_package_variables_in_scope(&mut entries);
            self.add_all_imports_to_pseudo_stash(&mut entries);
            // The root stash answers each pseudo-package by name
            // (`::<OUTERS>:exists`, `::.<MY>.WHO.<$l>`).
            // TODO: rakudo's root PseudoStash answers these in AT-KEY /
            // EXISTS-KEY without listing them in `.keys`; this snapshot
            // hash has no separate key view, so it lists them too.
            for pseudo in PSEUDO_PACKAGES {
                entries
                    .entry((*pseudo).to_string())
                    .or_insert_with(|| Value::package(Symbol::intern(pseudo)));
            }
        }
        if name == "UNIT::" {
            for (display, value) in self.unit_lexical_types() {
                entries.entry(display).or_insert(value);
            }
            // The unit's own names live at the chain's tail, below every frame
            // the read runs in: a module's `sub EXPORT` runs over the module
            // scope, and a closure inside it over that frame. Iterating the
            // running env sees its overlay only, so a `my constant &name` of
            // the unit was missing (#13272).
            let env = self.env();
            // A module loaded by a block-scoped `use` runs over the block's
            // scoped env: its own lexicals sit in a tier above the chain's
            // tail, which is the importer's program scope (#14115). A
            // module's `UNIT::` reads every tier of its chain instead.
            // Tree EVAL retains its caller's routine-resolution unit, but its
            // UNIT:: reads the tree's own lexical tiers after an import.
            let module_unit = self.current_unit != crate::runtime::main_unit()
                || crate::unit_source_file::tree_eval_active();
            let module_view = module_unit.then(|| env.flattened());
            if env.is_scoped() {
                let tail = module_view.as_ref().unwrap_or_else(|| env.chain_tail());
                for (key, val) in tail.iter() {
                    let key_str = key.resolve();
                    if self.module.should_hide_from_my_global_stash(&key_str) {
                        continue;
                    }
                    entries
                        .entry(Self::add_sigil_prefix(&key_str))
                        .or_insert_with(|| val.clone());
                }
            }
        }
        let stash = self.pseudo_stash_hash(entries);
        self.stack.push(stash);
        Ok(())
    }

    /// The package a `Name::` pseudo-stash read names, when it is an ordinary
    /// package stash (not `CALLER::`, `OUTER::`, `OUR::`, `DYNAMIC::`,
    /// `CALLERS::`, `MY::`, `LEXICAL::` or `UNIT::`, which have their own
    /// builders in [`Self::exec_get_pseudo_stash_op`]).
    // Cost: O(m), m = bytes of the name, plus one env probe.
    pub(super) fn named_pseudo_stash_target(&self, name: &str) -> Option<String> {
        if Self::caller_stash_depth(name).is_some()
            || Self::caller_lexical_stash_depth(name).is_some()
            || Self::caller_unit_stash_depth(name).is_some()
        {
            return None;
        }
        // `CALLER::OUR::` is the package stash of the caller frame's package
        // (P5reset's `reset` walks `CALLER::OUR::.kv` to clear the caller's
        // `our` variables), not a package literally named `CALLER::OUR`.
        if let Some(depth) = Self::caller_our_stash_depth(name) {
            return Some(self.caller_frame_package_at(depth));
        }
        // `OUR::A::B::` is the stash of `A::B` under the running package,
        // as `::('OUR::A::B')` is (`_`'s `sub EXPORT` reads
        // `OUR::EXPORT::ALL::.pairs`).
        if let Some((package, tail)) = crate::qualified::split_qualified(Symbol::intern(name))
            && tail.as_str().is_empty()
            && let Some(package) = package.as_str().strip_prefix("OUR::")
            && !package.is_empty()
        {
            return Some(Self::qualify_stash_name(&self.current_package(), package));
        }
        // `Name::` is the stash spelling: the qualifier with an empty last
        // segment.
        if let Some((package, _)) = crate::qualified::split_qualified(Symbol::intern(name))
            .filter(|(_, tail)| tail.as_str().is_empty())
            && let package = package.as_str()
            && !matches!(package, "OUTER" | "OUR" | "DYNAMIC" | "CALLERS")
            && package != "MY"
            && package != "LEXICAL"
            // `UNIT::` is a LEXICAL pseudo-package — the compilation unit's
            // outermost pad — not a package called "UNIT". Reading it as one
            // handed back an empty stash, so `UNIT::.grep: { .key.starts-with('&') }`
            // (the shape a module's `sub EXPORT` uses to export everything it
            // declared: String::Utils, Array::Sorted::Util, ...) iterated the
            // stash object itself and died on `.key`.
            //
            // TODO: this shares the `MY::` pad below, which inside a routine
            // over-reports — it adds that routine's own locals, where rakudo's
            // `UNIT::` shows only the unit's. Answering it exactly needs the
            // compiler to keep a per-unit symbol table rather than deriving the
            // pad from the running frame.
            && package != "UNIT"
            && !package.is_empty()
        {
            // A lexical bound to a *type object* names that package:
            // `my \NCexports = ::('NativeCall::EXPORT::ALL'); NCexports::{$_}`
            // must read the bound package's stash, not a package literally
            // called "NCexports". Only a `Package` value redirects — any other
            // binding leaves the literal-name reading intact.
            // A sigilless binding lives under its term key (ADR-12441).
            let target = self
                .term_binding(package)
                .or_else(|| self.get_env_with_main_alias(package))
                // A binding a reflective closure shares is held in a cell
                // (ADR-12529 phase 3); the package is what the cell holds.
                .and_then(|v| match v.deref_container().view() {
                    ValueView::Package(sym) => Some(
                        self.resolve_type_in_current_package(sym.as_str())
                            .unwrap_or_else(|| sym.resolve()),
                    ),
                    _ => None,
                })
                // `tmp::Foo::` where `tmp` is a lexical package bound to its
                // storage name (`tmp\0<id>`, #17477).
                .or_else(|| self.resolve_package_alias_prefix(package))
                .or_else(|| self.own_export_package(package))
                // A statement of a class body reads the body's `my enum E` by
                // its binding; the compiler names it for the methods.
                .or_else(|| {
                    crate::runtime::enum_bare_names::enum_bare_keys_in_use()
                        .then(|| self.resolve_enum_type_key(package))
                        .flatten()
                })
                .unwrap_or_else(|| package.to_string());
            return Some(target);
        }
        None
    }

    /// `EXPORT::<tag>` written inside a package names that package's own
    /// export stash (`EXPORT::ALL::.kv` in `unit module M` is
    /// `M::EXPORT::ALL::`), which lists every export, a `my constant … is
    /// export` too (#20846).
    // Cost: O(|package|).
    fn own_export_package(&self, package: &str) -> Option<String> {
        if package != "EXPORT" && !package.starts_with("EXPORT::") {
            return None;
        }
        let current = Symbol::intern(&self.current_package());
        if crate::qualified::is_global_package(current) {
            return None;
        }
        Some(
            crate::qualified::qualified(current, Symbol::intern(package))
                .as_str()
                .to_string(),
        )
    }

    /// `Name::<key>` / `Name::{$key}`: the pseudo-stash read fused with its
    /// one-key subscript. An ordinary package answers the key alone
    /// (`package_stash_keyed_value`) instead of materializing its whole stash;
    /// anything else builds the stash exactly as `GetPseudoStash` does. Either
    /// way the ordinary `Index` performs the read, so the result is the same.
    // Cost: O(k) for a sigiled key of an ordinary package, k = interned qualified
    // names ending in the key's bare name (`qualified_tail_index`); O(1) for a
    // `$`/`@`/`%` key of `GLOBAL::` (`global_stash_variable`); otherwise as
    // `GetPseudoStash` plus `Index`, O(v), v = env entries. Rakudo: O(1) -- see #9171.
    pub(super) fn exec_get_pseudo_stash_keyed_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let key = self.stack.pop().unwrap_or(Value::NIL);
        // A key an ordinary package holds is the read's whole answer: the
        // one-entry `Stash` instance and its `AT-KEY` method dispatch cost
        // ~45K instructions per `Pkg::<$x>` read. A missing key, and every
        // pseudo-package, still builds the stash for `Index`.
        if let Some(value) = self.package_stash_keyed_entry(code, name_idx, &key) {
            self.stack.push(value);
            return Ok(());
        }
        let stash = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if stash.starts_with("CALLER")
            && let ValueView::Str(name) = key.deref_container().view()
            && let Some(entry) = self.caller_stash_entry(stash, &name)
        {
            self.stack.push(entry?);
            return Ok(());
        }
        self.push_pseudo_stash_for_key(code, name_idx, &key)?;
        self.stack.push(key);
        self.exec_index_op_with_positional(false)
    }

    /// The entry `key` names in the ordinary package `Name::`, when it holds
    /// one: what `Index` on the stash `push_pseudo_stash_for_key` builds would
    /// answer for it.
    // Cost: as `package_stash_symbol`, O(k), k = interned qualified names
    // ending in the key's bare name.
    fn package_stash_keyed_entry(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        key: &Value,
    ) -> Option<Value> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if name == "DYNAMIC::" || name == "CALLERS::OUTERS::" || name.starts_with("CLIENT::") {
            return None;
        }
        let key = key.deref_container();
        let ValueView::Str(key_str) = key.view() else {
            return None;
        };
        let target = self.named_pseudo_stash_target(name)?;
        // A `&name` entry reads the routines named like it, which a deferred
        // registration or import (ADR-21203) must have registered first.
        if let Some(routine) = key_str.strip_prefix('&') {
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(routine),
            ));
        }
        loan_env!(self, package_stash_symbol(&target, &key_str)).flatten()
    }

    /// Push the stash `Name::` names, as far as a one-key subscript by `key`
    /// can observe it: an ordinary package's one-entry stash when the key can
    /// be answered alone (`package_stash_keyed_value`), else the whole stash
    /// `GetPseudoStash` builds.
    // Cost: as `GetPseudoStashKeyed`.
    pub(super) fn push_pseudo_stash_for_key(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        key: &Value,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // `DYNAMIC::<key>` walks the dynamic scope for the one key (#13590).
        if name == "DYNAMIC::"
            && let ValueView::Str(key_str) = key.deref_container().view()
        {
            self.push_dynamic_stash_for_key(code, &key_str);
            return Ok(());
        }
        // `CALLERS::OUTERS::<&name>`: a routine in the lexical scope around a
        // calling *routine* (declared in its file or imported by its unit).
        // `CLIENT::LEXICAL::<CORE-SETTING-REV>` / `CLIENT::CORE::<…>` /
        // `CLIENT::LEXICAL::<$?PACKAGE>`: the language revision and package of
        // the code that called into this routine's package (`client_frame`).
        // TODO: any other `CLIENT::` key needs the client frame's whole pad,
        // which the caller-scope walk (`caller_scope(depth)`, #17733) is to give.
        if name.starts_with("CLIENT::")
            && let ValueView::Str(key_str) = key.deref_container().view()
            && matches!(key_str.as_str(), "CORE-SETTING-REV" | "$?PACKAGE")
        {
            let (package, revision) = self
                .client_code(code)
                .unwrap_or_else(|| self.client_frame(code.source_file));
            let value = if key_str.as_str() == "$?PACKAGE" {
                Value::package(package)
            } else {
                Value::str(revision.to_string())
            };
            let mut entries: ValueMap = ValueMap::default();
            entries.insert(key_str.to_string(), value);
            let stash = self.pseudo_stash_hash(entries);
            self.stack.push(stash);
            return Ok(());
        }
        if name == "CALLERS::OUTERS::"
            && let ValueView::Str(key_str) = key.deref_container().view()
            && let Some(routine) = key_str.strip_prefix('&')
        {
            self.materialize_pending_code_name(&key_str);
            let found = self.caller_scope_routine(routine, true);
            let mut entries: ValueMap = ValueMap::default();
            if let Some(value) = found {
                entries.insert(key_str.to_string(), value);
            }
            let stash = self.pseudo_stash_hash(entries);
            self.stack.push(stash);
            return Ok(());
        }
        let keyed = match key.deref_container().view() {
            ValueView::Str(key_str) => self.named_pseudo_stash_target(name).and_then(|target| {
                loan_env!(self, package_stash_keyed_value(&target, &key_str))
                    .map(|(stash, _found)| stash)
            }),
            _ => None,
        };
        match keyed {
            Some(stash) => {
                self.stack.push(stash);
                Ok(())
            }
            None => {
                self.exec_get_pseudo_stash_op(code, name_idx)?;
                self.complete_lexical_stash(name, key);
                Ok(())
            }
        }
    }

    /// `::<Int>:exists`, `::<Int>:kv`: see [`OpCode::CompletePseudoStash`].
    // Cost: as `complete_lexical_stash`.
    pub(super) fn exec_complete_pseudo_stash_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let Some(key) = self.stack.pop() else {
            return;
        };
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        self.complete_lexical_stash(name, &key);
        self.stack.push(key);
    }

    /// Adds to the stash on top of the stack, that of `::` or `LEXICAL::`,
    /// the names `key` asks for that the running frame's pad does not list: a
    /// package of the enclosing scopes (`::<M>` inside a routine), and what
    /// the setting declares (`::<Int>`, `::<&say>`, `::<Str Int>`).
    // Cost: O(k), k = the names asked for; with one to add also O(v), v = the
    // entries of the pad.
    fn complete_lexical_stash(&mut self, name: &str, key: &Value) {
        if !matches!(name, "::" | "LEXICAL::") {
            return;
        }
        let key = key.deref_container();
        let names: Vec<String> = match key.view() {
            ValueView::Str(one) => vec![one.to_string()],
            ValueView::Array(many, ..) => {
                let texts = many.iter().map(|item| match item.view() {
                    ValueView::Str(one) => Some(one.to_string()),
                    _ => None,
                });
                texts.flatten().collect()
            }
            _ => return,
        };
        let Some(top) = self.stack.last().cloned() else {
            return;
        };
        let ValueView::Hash(pad, ..) = top.view() else {
            return;
        };
        // A stash holds `A` alone: `B` is an entry of the stash of `A`. A
        // `sub EXPORT` may hand over a name with `::` in it, though.
        let (compound, names): (Vec<String>, Vec<String>) = names
            .into_iter()
            .filter(|asked| !asked.is_empty())
            .partition(|asked| crate::qualified::is_qualified_str(asked));
        let compound: Vec<String> = compound
            .into_iter()
            .filter(|asked| pad.contains_key(asked))
            .filter(|asked| {
                let imports = self.env_imports_here();
                !imports.iter().any(|(_, display)| display.as_str() == asked)
            })
            .collect();
        let missing: Vec<(String, Value)> = names
            .into_iter()
            .filter(|asked| !pad.contains_key(asked))
            .filter_map(|asked| {
                let is_type = !asked.starts_with(['$', '@', '%', '&']);
                let value = if crate::compile_shared::is_pseudo_package_name(&asked) {
                    if matches!(asked.as_str(), "GLOBAL" | "COMPILING") {
                        return None;
                    }
                    Value::package(Symbol::intern(&asked))
                } else if is_type && self.types.is_known_package(&asked) {
                    Value::package(Symbol::intern(&asked))
                } else {
                    self.core_stash_member("CORE", &asked)
                        .or_else(|| self.package_variable_in_scope(&asked))?
                };
                Some((asked, value))
            })
            .collect();
        if missing.is_empty() && compound.is_empty() {
            return;
        }
        let mut entries: ValueMap = ValueMap::default();
        for (name, value) in pad.iter() {
            entries.insert(name.clone(), value.clone());
        }
        entries.extend(missing);
        entries.retain(|name, _| !compound.contains(name));
        let stash = self.pseudo_stash_hash(entries);
        if let Some(top) = self.stack.last_mut() {
            *top = stash;
        }
    }

    /// The `our` variable `asked` (`$x`) of the running package. From 6.e on,
    /// the lexical pseudo-packages see what `OUR::` holds.
    // Cost: O(|package| + |asked|).
    fn package_variable_in_scope(&self, asked: &str) -> Option<Value> {
        if !asked.starts_with(['$', '@', '%'])
            || !crate::parser::current_language_version_starts_with("6.e")
        {
            return None;
        }
        self.package_stash_symbol(&self.current_package(), asked)
            .flatten()
    }

    /// Add every `our` variable of the running package to `entries`, for a
    /// stash that is listed: [`Self::package_variable_in_scope`] answers one
    /// key of it.
    // Cost: O(1) before 6.e; from there O(p), p = the symbols of the package.
    pub(super) fn add_package_variables_in_scope(&mut self, entries: &mut ValueMap) {
        if !crate::parser::current_language_version_starts_with("6.e") {
            return;
        }
        let stash = self.our_pseudo_stash();
        for (key, value) in Self::stash_entries(&stash) {
            if key.starts_with(['$', '@', '%']) {
                entries.entry(key).or_insert(value);
            }
        }
    }

    /// Wrap a lexical-pad snapshot as a `PseudoStash`.
    ///
    /// Raku reports every pseudo-package view of a pad (`MY::`, `OUTER::`,
    /// `LEXICAL::`, `DYNAMIC::`) as `PseudoStash`, a `Map` descendant that is a
    /// *sibling* of `Stash`, not a subclass. mutsu keeps the snapshot as an
    /// ordinary hash — its `.keys`, `.{...}` and iteration all ride the Hash
    /// paths — so the type travels as the hash's declared type, exactly the way
    /// a `Map` does. Without this the spellings answered a bare `Hash`, with no
    /// symbol-table type at all.
    pub(super) fn pseudo_stash_hash(&mut self, mut entries: ValueMap) -> Value {
        // `$_` is a declared lexical of every scope, `Any` until something
        // topicalizes it, so a lexical stash always answers it.
        if entries.get("$_").is_none_or(Value::is_nil) {
            entries.insert("$_".to_string(), Value::package(crate::sym!("Any")));
        }
        self.pseudo_stash_hash_without_topic(entries)
    }

    /// [`Self::pseudo_stash_hash`] for a stash that is no lexical pad: the
    /// dynamic chain (`DYNAMIC::`) lists only what binds dynamically.
    // Cost: O(n), n = entries.
    pub(super) fn pseudo_stash_hash_without_topic(&mut self, entries: ValueMap) -> Value {
        let mut data = crate::value::HashData::new(entries);
        // The running code's revision picks the stash's class (ADR-17287
        // keeps the parser's revision that of the running routine's unit).
        data.pseudo_stash_6e = crate::parser::current_language_version_starts_with("6.e");
        let hash = Value::hash_with_data(Value::hash_arc(data));
        self.tag_container_metadata(
            hash,
            crate::runtime::ContainerTypeInfo {
                value_type: String::new(),
                key_type: None,
                declared_type: Some("PseudoStash".to_string()),
            },
        )
    }

    /// Build a pseudo-stash hash for a given pseudo-package name.
    /// Used by .WHO dispatch on pseudo-package Package values: `code` is the
    /// calling frame, whose slot locals `MY`/`LEXICAL` list, or `None` for a
    /// call that has no frame (the `Mu.WHO` row's fallback, ADR-21132 D1),
    /// which lists what the environment holds, as `EVAL` sees it.
    pub(crate) fn build_pseudo_stash(&mut self, code: Option<&CompiledCode>, name: &str) -> Value {
        if name == "OUTER" {
            let mut entries: ValueMap = ValueMap::default();
            for (key, val) in self.env().iter() {
                let key_str = key.resolve();
                if self.module.should_hide_from_my_global_stash(&key_str) {
                    continue;
                }
                let display_key = Self::add_sigil_prefix(&key_str);
                entries.insert(display_key, val.clone());
            }
            return self.pseudo_stash_hash(entries);
        }
        if name == "OUR" {
            return self.our_pseudo_stash();
        }
        if name != "MY" && name != "LEXICAL" {
            return loan_env!(self, package_stash_value(name));
        }
        // MY / LEXICAL: collect locals + env
        let mut entries: ValueMap = ValueMap::default();
        for (i, var_name) in code.iter().flat_map(|code| code.locals.iter()).enumerate() {
            let val = self.locals[i].clone();
            entries.insert(slot_display_name(var_name), val);
        }
        for (key, val) in self.env().iter() {
            let key_str = key.resolve();
            if self.module.should_hide_from_my_global_stash(&key_str)
                || self.module_name_hidden_here(&key_str)
            {
                continue;
            }
            let display_key = Self::add_sigil_prefix(&key_str);
            entries.entry(display_key).or_insert_with(|| val.clone());
        }
        self.add_visible_routines_to_pseudo_stash(&mut entries);
        self.module
            .add_merged_module_packages(self.modules_merged_in_view(), &mut entries);
        self.pseudo_stash_hash(entries)
    }

    /// The value of the term `name` the current scope holds: a sigilless
    /// binding, an enum key read by its bare spelling, or a constant in the
    /// environment.
    // Cost: O(1) expected, two lookups.
    pub(crate) fn imported_term(&self, name: &str) -> Option<Value> {
        self.term_binding(name)
            .or_else(|| self.enum_bare_value(name))
            .or_else(|| {
                self.env()
                    .get(name)
                    .cloned()
                    .filter(|v| !matches!(v.view(), ValueView::Package(_) | ValueView::Sub(..)))
            })
    }

    /// Add every import alias the current view holds (`env_imports_here`) to
    /// `entries`: an imported term or type need not sit in env under its
    /// import key (a sigilless constant lives under its term key, an exported
    /// type resolves through the type registry, a `sub EXPORT` hash installs
    /// a qualified key), so each is read the way a bare-word read of the name
    /// does. The bare `::` stash lists these like `MY::` does (#16555).
    // Cost: O(i), i = import aliases of the view.
    fn add_all_imports_to_pseudo_stash(&mut self, entries: &mut ValueMap) {
        for (key, display) in self.env_imports_here() {
            let key = key.resolve();
            let value = self.env().get(&key).cloned().or_else(|| {
                (!key.starts_with(['$', '@', '%', '&']))
                    .then(|| self.imported_term_or_type(&key))
                    .flatten()
            });
            if let Some(value) = value {
                entries
                    .entry(display.resolve().to_string())
                    .or_insert(value);
            }
        }
    }

    /// The value a bare-word read of the imported name `key` (an import
    /// alias key: a type name, or a sigilless term's `\name` key) sees.
    // Cost: O(1) expected, plus the module-scope probe of `term_binding`.
    fn imported_term_or_type(&self, key: &str) -> Option<Value> {
        let bare = key
            .strip_prefix(crate::runtime::term_names::TERM_PREFIX)
            .unwrap_or(key);
        self.term_binding(bare).or_else(|| {
            self.has_type(bare)
                .then(|| Value::package(Symbol::intern(bare)))
        })
    }
}

// Cost: O(1).
fn is_capitalized(name: &str) -> bool {
    name.starts_with(|c: char| c.is_uppercase())
}

/// The key a stash lists the slot `name` under. A slot of a capitalized name
/// is the variable `$Dir`, and no type.
// Cost: O(l), l = the length of the name.
fn slot_display_name(name: &str) -> String {
    if is_capitalized(name) {
        format!("${name}")
    } else {
        Interpreter::add_sigil_prefix(name)
    }
}
