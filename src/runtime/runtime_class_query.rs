use super::*;

/// Built-in parametric container/role-like type names that accept `[T]` (or
/// `of T`) even though some of them (`Buf`, `Blob`, NativeCall's `Pointer`,
/// ...) are registered as plain classes rather than roles. Shared between the
/// runtime `is_non_parametric_type` check and the compile-time signature
/// pre-pass (`registration_sub::validate_param_type_constraints`) so a type
/// parameterizes consistently whether it is checked before or during
/// execution.
pub(crate) fn is_parametric_builtin_type_name(name: &str) -> bool {
    matches!(
        name,
        "Array"
            // Lowercase `array` (the native shaped/typed array declarator
            // used as a term, e.g. `array[int32]`) accepts `[T]` too — but
            // only the compile-time-literal spelling was special-cased
            // (the compiler synthesizes the `array[T]` type name
            // directly); a runtime/dynamic index expression
            // (`array[$cond ?? int8 !! uint8]`, RFC 8746 typed-array
            // decoding in `CBOR::Simple`) fell through to this generic
            // Package-indexing path, which didn't know `array` was
            // parametric, and threw X::NotParametric.
            | "array"
            | "Hash"
            | "Set"
            | "Bag"
            | "Mix"
            | "SetHash"
            | "BagHash"
            | "MixHash"
            | "Buf"
            | "Blob"
            | "buf8"
            | "buf16"
            | "buf32"
            | "buf64"
            | "blob8"
            | "blob16"
            | "blob32"
            | "blob64"
            | "Positional"
            | "Associative"
            | "Iterable"
            | "Callable"
            | "Rational"
            | "Numeric"
            | "Real"
            | "Stringy"
            | "Setty"
            | "Baggy"
            | "Mixy"
            | "QuantHash"
    )
}

/// `Int[0]`: the type takes no parameters.
// Cost: O(n), n = chars of the name.
pub(crate) fn not_parametric_error(name: Symbol) -> RuntimeError {
    RuntimeError::typed(
        "X::NotParametric",
        [
            (
                "message".to_string(),
                Value::str(format!("{} cannot be parameterized", name.resolve())),
            ),
            ("type".to_string(), Value::package(name)),
        ]
        .into_iter()
        .collect(),
    )
}

/// The built-in types that take no type argument: `Int[0]` and `Seq[Int]`
/// are X::NotParametric in rakudo.
// Cost: O(1).
pub(crate) fn is_non_parametric_builtin_type_name(name: &str) -> bool {
    matches!(
        name,
        "Any"
            | "Mu"
            | "Cool"
            | "Int"
            | "int"
            | "num"
            | "str"
            | "UInt"
            | "Num"
            | "Rat"
            | "FatRat"
            | "Complex"
            | "Str"
            | "Bool"
            | "IntStr"
            | "NumStr"
            | "RatStr"
            | "ComplexStr"
            | "Allomorph"
            | "Pair"
            | "Map"
            | "List"
            | "Slip"
            | "Seq"
            | "HyperSeq"
            | "RaceSeq"
            | "Range"
            | "Capture"
            | "Junction"
            | "Order"
            | "Unicode"
            | "Version"
            | "Regex"
            | "Match"
            | "Grammar"
            | "Code"
            | "Block"
            | "WhateverCode"
            | "Routine"
            | "Sub"
            | "Method"
            | "Submethod"
            | "Macro"
            | "Signature"
            | "Parameter"
            | "Attribute"
            | "Variable"
            | "Scalar"
            | "Proxy"
            | "Whatever"
            | "HyperWhatever"
            | "ObjAt"
            | "ValueObjAt"
            | "Label"
            | "Failure"
            | "Exception"
            | "Backtrace"
            | "Date"
            | "DateTime"
            | "Instant"
            | "Duration"
            | "Promise"
            | "Supply"
            | "Supplier"
            | "Channel"
            | "Tap"
            | "Cancellation"
            | "Thread"
            | "Lock"
            | "Lock::Async"
            | "Semaphore"
            | "ThreadPoolScheduler"
            | "Proc"
            | "Proc::Async"
            | "IO::Path"
            | "IO::Handle"
            | "IO::CatHandle"
            | "IO::Special"
            | "IO::Socket::INET"
            | "IO::Notification"
    )
}

impl Interpreter {

    /// The registry key a *bare* type name resolves to, when it is not already
    /// one.
    ///
    /// A `class`/`role` declared under a non-`GLOBAL` package registers
    /// package-qualified (`Mod::C`) — which matches raku — so a bare `C` in
    /// *call* position (`C("x")` is a coercion, `99 but R("x")` initializes a
    /// role's single public attribute) has to walk the same outward package
    /// chain that bare *routine* lookup walks. Type-object position already did;
    /// only the call path stopped at the unqualified name and reported "Unknown
    /// function: C".
    ///
    /// The chain is consulted **before** the unqualified key, innermost first,
    /// because that is the precedence raku gives a lexically inner declaration.
    /// Consulting the bare name first would let a stale global `R` — say from an
    /// earlier `EVAL` in the same process — shadow the `Mod::R` the current unit
    /// just declared.
    ///
    /// Returns `None` when the name already resolves as written (whether bare
    /// or compound) or when nothing along the chain matches; the caller then
    /// keeps the bare name. A COMPOUND name (`Formatted::Named`) that does
    /// NOT already resolve also walks the chain — a `my role Formatted::Named`
    /// nested inside a package registers only under the package-qualified
    /// name, so its own written (relative) compound name has to be resolved
    /// the same way a single-segment short name is.
    pub(crate) fn resolve_bare_type_name(&self, name: &str) -> Option<String> {
        // A lexically-scoped `my class`/`my role` registers under a mangled
        // storage name (ADR-0047 P1: `Name\u{0}<decl-id>`) while `env` still
        // binds the (bare OR already-qualified, e.g. `my class Foo::Bar`)
        // name to it — the same alias `exec_get_bare_word_op` follows for
        // type-object position. Call position needs the same resolution, or
        // a lexical class's coercion call (`B("q")`, `Foo::Bar("q")`) reports
        // "Unknown function: B" / misparses the qualified form as a routine
        // call, because `has_class(name)` misses the mangled registry key.
        // Checked before the "::"-gated package-chain walk below, and before
        // it too — `env` reflects the innermost lexical scope directly, which
        // is at least as precise as walking `current_package`'s chain.
        //
        // `is_magic_sigilless_key` excludes the topic: `$_` is stored under the
        // bare key `_`, seeded with the `Any` type object on routine entry, so
        // without the guard `_` resolves to `Any` here and every bare `_` in
        // call/type position silently becomes an `Any` coercion inside a routine.
        if !crate::env::is_magic_sigilless_key(name)
            && let Some(ValueView::Package(target)) = self.env().get(name).map(Value::view)
        {
            let resolved = target.resolve();
            if resolved != name && (self.types.has_class(&resolved) || self.types.has_role(&resolved)) {
                return Some(resolved);
            }
        }
        // A COMPOUND name (`Formatted::Named`) still walks the same outward
        // chain below — it just needs one more thing ruled out first: a name
        // that is already its own fully-qualified registry key (or an
        // unrelated qualified reference, e.g. `Some::Other::Pkg::Thing`) must
        // not be re-prefixed with an enclosing package on top. Only a name
        // that resolves to NOTHING as written is a candidate for the chain
        // walk — mirrors a `my role Formatted::Named` declared inside `unit
        // module Foo`, which registers only as `Foo::Formatted::Named`
        // (`exec_register_role_op`): a sibling sub's `$obj does
        // Formatted::Named(:x(1))` names the role by its own written compound
        // short name, which is otherwise unresolvable from a call site
        // (issue #8578).
        if crate::qualified::is_qualified_str(name) && (self.types.has_class(name) || self.types.has_role(name))
        {
            return None;
        }
        // A method/sub body runs with the interpreter's current package still
        // GLOBAL when it was called from outside its package; the routine's own
        // package then supplies the chain (`It($x)` in a method of `class
        // Gauge` names the nested `Gauge::It`).
        let mut packages = self.bare_name_packages();
        if let Some(frame_pkg) = self.routine_stack.last().map(|frame| frame.package)
            && frame_pkg != self.current_package_sym()
        {
            for pkg in self.bare_name_packages_for(frame_pkg) {
                if !packages.contains(&pkg) {
                    packages.push(pkg);
                }
            }
        }
        let running = packages.clone();
        packages.into_iter().find_map(|pkg| {
            if crate::qualified::is_global_name(&pkg) {
                return None;
            }
            let key =
                crate::qualified::qualified_text(pkg.split("::&").next().unwrap_or(&pkg), name)
                    .as_str()
                    .to_string();
            // `pkg` re-derived from a compound declared name is not a scope —
            // see `Registry::compound_declared_types`.
            // Only a core name needs the guard: `Foo::List` declared at file
            // scope does not shadow `List` inside `Foo`, but a non-core
            // `Foo::Bar` is found through `Foo`'s stash (`unit class Foo;
            // use Foo::Bar; ... Bar.new`).
            // A class declared with a compound name (`class X::Errno` at file
            // scope) is no lexical binding for its own short name from inside
            // itself, core name or not: `Errno($code)` in its methods names the
            // imported `Errno`, not the class (#16035). The chain's `X` is only
            // the prefix of the running package.
            if self.types.registry().compound_declared_types.contains_key(&key)
                && (self.unshadowed_builtin_type_name(name) || running.contains(&key))
            {
                return None;
            }
            (self.types.has_class(&key) || self.types.has_role(&key)).then_some(key)
        })
    }

    /// True when `name` was declared via the `package`/`module` declarator (and
    /// is therefore not type-like enough to constrain a variable/parameter).
    /// Used to raise X::Syntax::Variable::BadType / X::Parameter::BadType instead
    /// of a generic "not declared" error. A `class`/`role`/`enum`/`subset` is a
    /// real type and is NOT recorded here (it goes through the class registry).
    pub(crate) fn is_declared_package(&self, name: &str) -> bool {
        // A `my`-scoped package/class whose enclosing block has exited is in
        // `suppressed_names`: out of lexical scope it is no longer a declared
        // package under its bare short name (a later re-declaration un-suppresses
        // it). Without this, `{ my class A {} }; my A $x` would report the
        // in-scope "insufficiently type-like" BadType instead of raku's
        // "Type 'A' is not declared".
        if !crate::qualified::is_qualified_str(name) && self.types.is_name_suppressed(name) {
            return false;
        }
        self.module.chain_declared_packages.contains(name)
            // A qualified package a module's mainline declared is not bound in
            // the frame env (ADR-0084 §7.6); its kind record outlives the load.
            || self.types.is_qualified_package_decl(name)
            || (!crate::env::is_magic_sigilless_key(name)
                && matches!(
                    self.env.get(name).map(Value::view),
                    Some(ValueView::Package(_))
                ))
    }

    /// Check if a class name refers to a user-defined class that inherits from
    /// a container type (Hash, Array, etc.). Used to skip element-level type
    /// checking for container subclasses.
    /// True when `name` is a user-declared class / package / module that is NOT
    /// parametric — i.e. parameterizing it with `[T]` (or `of T`) is an error
    /// (X::NotParametric). Roles, built-in container types (Array/Hash/Buf/Blob/
    /// ...), and subclasses of containers ARE parametric and return false.
    pub(crate) fn is_non_parametric_type(&self, name: &str) -> bool {
        !is_parametric_builtin_type_name(name)
            && !self.types.is_role(name)
            && !self.is_parametric_container_subclass(name)
            && (is_non_parametric_builtin_type_name(name)
                || self.types.has_class(name)
                || self.is_declared_package(name))
    }

    /// The element type a `$`-sigil variable's declared constraint implies for
    /// an element assignment (`$a[0] = v`), or `None` when it implies none.
    ///
    /// A container type on a `$` variable describes the *container*
    /// (`my Hash $h; $h<k> = 1` stores an Int into a Hash, it does not store a
    /// Hash), so a bare container name constrains nothing here. A
    /// *parameterised* one does: Rakudo checks each element of a
    /// `my array[uint8] $a` / `my Array[Int] $x` against the parameter. Any
    /// other constraint (`my Str $s`, a subset) also describes the variable:
    /// the container it holds was checked when it was assigned (#23258).
    ///
    /// A multi-parameter spelling (`Hash[Int,Str]`, where the second parameter
    /// is the KEY type) is left unconstrained rather than checked against the
    /// whole parameter list.
    pub(crate) fn scalar_container_element_constraint(&self, constraint: &str) -> Option<String> {
        const CONTAINER_TYPES: &[&str] = &[
            "Hash", "Array", "Map", "List", "Bag", "Set", "Mix", "BagHash", "SetHash", "MixHash",
            "Seq", "array", "Buf", "Blob",
            // The roles the containers do: a `$p` typed `Associative` / `Positional`
            // holds the whole container, whose elements these constrain nothing.
            "Associative", "Positional", "Iterable", "QuantHash", "Baggy", "Setty", "Mixy",
        ];
        let base = constraint.split('[').next().unwrap_or(constraint);
        // `Associative:D` / `Hash:U` are the same container type.
        let base = crate::type_smiley::strip_type_smiley(base);
        if !CONTAINER_TYPES.contains(&base) && !self.is_container_subclass(base) {
            return None;
        }
        let param = constraint
            .split_once('[')
            .and_then(|(_, rest)| rest.strip_suffix(']'))?;
        if param.contains(',') {
            return None;
        }
        Some(param.to_string())
    }



    pub(crate) fn is_container_subclass(&self, name: &str) -> bool {
        const CONTAINER_TYPES: &[&str] = &[
            "Hash", "Array", "Map", "List", "Bag", "Set", "Mix", "BagHash", "SetHash", "MixHash",
            "Seq",
        ];
        self.is_subclass_of_any(name, CONTAINER_TYPES, &mut Vec::new())
    }

    /// Whether a user-declared class inherits `^parameterize` from a container
    /// that has one. `List`, `Seq` and `Map` have none.
    // Cost: O(c), c = classes in the parent chain.
    fn is_parametric_container_subclass(&self, name: &str) -> bool {
        const PARAMETRIC: &[&str] = &[
            "Hash", "Array", "Bag", "Set", "Mix", "BagHash", "SetHash", "MixHash",
        ];
        self.is_subclass_of_any(name, PARAMETRIC, &mut Vec::new())
            // `class L is Array[Int]`, whose parent is spelled with arguments.
            || PARAMETRIC
                .iter()
                .any(|base| self.type_arguments_of(name, base).is_some())
    }

    /// The arguments text of the parameterized container `base` the type
    /// `name` is or inherits from: `Int` for `Array[Int]`, for a class that
    /// `is Array[Int]` and for `L[Int]` of a `class L is Array`.
    // Cost: O(n + c), n = chars of the name, c = classes in the parent chain.
    pub(crate) fn type_arguments_of(&self, name: &str, base: &str) -> Option<String> {
        let own = |name: &str| {
            name.strip_prefix(base)
                .and_then(|rest| rest.strip_prefix('['))
                .and_then(|rest| rest.strip_suffix(']'))
                .map(str::to_string)
        };
        own(name).or_else(|| {
            let typed = self.types.typed_container_parent(name, base)?;
            Some(typed.arguments)
        })
    }

    // Cost: O(c * b), c = classes in the parent chain, b = `bases`.
    fn is_subclass_of_any(&self, name: &str, bases: &[&str], seen: &mut Vec<String>) -> bool {
        let Some((key, parents)) = self.types.resolved_class_parents(name) else {
            return false;
        };
        if seen.contains(&key) {
            return false;
        }
        seen.push(key);
        parents.iter().any(|parent| {
            bases.contains(&parent.as_str()) || self.is_subclass_of_any(parent, bases, seen)
        })
    }

    /// Whether the user-declared class `name` descends from `Date` or
    /// `DateTime`.
    // Cost: O(c), c = classes in the parent chain.
    pub(crate) fn class_inherits_dateish(&self, name: &str) -> bool {
        self.is_subclass_of_any(name, &["Date", "DateTime"], &mut Vec::new())
    }

    /// Whether a user-declared class `name` is (or inherits from) a `Grammar`.
    /// A `grammar G { ... }` declaration lowers to a class whose parent chain
    /// contains `Grammar`, so a grammar *instance* (`G.new`) can be recognised
    /// and routed to the grammar `.parse`/`.subparse`/`.parsefile` dispatch just
    /// like the type object. Walks the registry parent chain with a shared borrow.
    pub(crate) fn class_is_grammar(&self, name: &str) -> bool {
        self.class_is_grammar_seen(name, &mut Vec::new())
    }

    fn class_is_grammar_seen(&self, name: &str, seen: &mut Vec<String>) -> bool {
        if name == "Grammar" {
            return true;
        }
        let parents = match self.types.resolved_class_parents(name) {
            Some((key, parents)) => {
                if seen.contains(&key) {
                    return false;
                }
                seen.push(key);
                Some(parents)
            }
            None => None,
        };
        if let Some(parents) = parents {
            for parent in &parents {
                if parent == "Grammar" || self.class_is_grammar_seen(parent, seen) {
                    return true;
                }
            }
        }
        false
    }

    /// Check if a class inherits from an immutable Setty type (Set, Bag, Mix).
    pub(crate) fn class_inherits_from_immutable_setty(&self, name: &str) -> bool {
        self.class_inherits_from_immutable_setty_seen(name, &mut Vec::new())
    }

    fn class_inherits_from_immutable_setty_seen(&self, name: &str, seen: &mut Vec<String>) -> bool {
        const IMMUTABLE_SETTY: &[&str] = &["Set", "Bag", "Mix"];
        // A lexical user declaration shadows a builtin with the same name.
        // Resolve a registered declaration through its parents before treating
        // an otherwise-unresolved bare name as an immutable builtin QuantHash.
        let Some((key, parents)) = self.types.resolved_class_parents(name) else {
            return IMMUTABLE_SETTY.contains(&name);
        };
        if seen.contains(&key) {
            return false;
        }
        seen.push(key);
        parents
            .iter()
            .any(|parent| self.class_inherits_from_immutable_setty_seen(parent, seen))
    }

    /// Whether a user-declared class inherits (transitively) from Array or
    /// Hash. Exact-name registry lookups only — this runs on the
    /// missing-element read path, so it must stay cheap for non-container
    /// classes (one map miss).
    pub(crate) fn class_inherits_array_or_hash(&self, name: &str) -> bool {
        if name == "Array" || name == "Hash" {
            return true;
        }
        let parents = {
            let reg = self.types.registry();
            reg.classes.get(name).map(|cd| cd.parents.clone())
        };
        if let Some(parents) = parents {
            for parent in &parents {
                if self.class_inherits_array_or_hash(parent) {
                    return true;
                }
            }
        }
        false
    }

    /// Whether a user-declared class inherits (transitively) from `Array` or
    /// `List`, i.e. its instances are positional containers whose `[ ]`
    /// subscript numifies the index.
    // Cost: O(d), d = depth of the class's parent chain.
    pub(crate) fn class_inherits_array(&self, name: &str) -> bool {
        if name == "Array" || name == "List" {
            return true;
        }
        let parents = {
            let reg = self.types.registry();
            reg.classes.get(name).map(|cd| cd.parents.clone())
        };
        parents.is_some_and(|ps| ps.iter().any(|p| self.class_inherits_array(p)))
    }


    /// Whether the body of `outer`, a package `class`'s name puts it under,
    /// lexically encloses `class`'s declaration. A class named under a
    /// package it is not declared inside (`class M::Q { }` after
    /// `module M { }`) is outside that package's body: the body's lexicals
    /// are not in its scope (#22972).
    // Cost: O(1) when no such class exists; else one map probe and
    // O(d) for the declaring package's depth d.
    pub(crate) fn package_body_encloses(&self, class: Symbol, outer: Symbol) -> bool {
        let registry = self.types.registry();
        if registry.class_decl_packages.is_empty() {
            return true;
        }
        match registry.class_decl_packages.get(class.as_str()) {
            Some(&declared_in) => {
                crate::qualified::package_ancestors(declared_in).any(|p| p == outer)
            }
            None => true,
        }
    }

    /// Inject `class_name`'s recorded class-body `my` statics into the current
    /// (method) env so every read path — the GetGlobal opcode AND the many direct
    /// `get_env_with_main_alias` reads used by metamethod/method-call fast paths —
    /// resolves them, regardless of the call-site env. Values are pulled fresh
    /// from `package_lexicals` on each method entry, so a prior call's assignment
    /// (persisted there by `writeback_package_scope_var`, since dispatch sets
    /// `current_package` to the class) is reflected. This is the load-bearing half
    /// of the fix for a class registered inside a transient frame (`require` in a
    /// sub), whose body env — and thus its statics — is gone by the time a method
    /// runs. Returns without work when the class has no statics (the overwhelmingly
    /// common case).
    ///
    /// Injection is UNCONDITIONAL, and both call sites run it *before* `self` and
    /// the parameters are bound: those overwrite it and so still take precedence,
    /// while a caller lexical that merely shares the name does not. The method body
    /// is inside the statics' lexical scope, so a same-named binding from the
    /// calling frame — visible here only because the env is flattened — must never
    /// shadow them.
    pub(crate) fn inject_class_body_statics(&mut self, class_name: &str) {
        self.inject_class_body_statics_sym(Symbol::intern(class_name));
    }

    /// [`Self::inject_class_body_statics`] for a caller that holds the class
    /// name's symbol (a method call's owner), so the plan lookup does not
    /// intern it again on every call.
    // Cost: O(s), s = the statics injected, or O(1) when a fresh frame
    // adopts the plan's tier.
    pub(crate) fn inject_class_body_statics_sym(&mut self, class: Symbol) {
        // A program with no class-body statics anywhere has nothing to
        // inject; every compiled method call comes here, so skip the
        // ancestor walk and its allocation (#17331).
        if self.lexicals.package_lexicals.read().is_empty() {
            return;
        }
        let plan = self.class_body_statics_plan_sym(class);
        if plan.writes.is_empty() {
            return;
        }
        // A frame that has written nothing yet takes the pre-built overlay
        // (#18274): the same entries, without an insert per static per call.
        if let Some(tier) = &plan.tier
            && self.env.adopt_fresh_overlay(tier)
        {
            return;
        }
        for (k, v) in plan.writes.iter() {
            self.env.insert_sym_noting(*k, v.clone());
        }
    }

    /// Every env write [`Self::inject_class_body_statics`] makes for
    /// `class_name`, in order: a class nested in another sees the enclosing
    /// class bodies' `my` statics too (outermost first, so an inner
    /// declaration shadows), then its own, each package's statics followed by
    /// its typed lanes and its stale lanes (`Nil`).
    // Cost: O(s), s = the statics of `class_name` and its enclosing packages.
    pub(crate) fn collect_class_body_statics(&self, class_name: &str) -> Vec<(Symbol, Value)> {
        let mut out = Vec::new();
        // A role body's scope in a class sees the class's statics, then its own.
        if let Some((class, _)) = class_name.rsplit_once("::&role:") {
            let mut out = self.collect_class_body_statics(class);
            self.collect_own_class_body_statics(class_name, &mut out);
            return out;
        }
        let class = Symbol::intern(class_name);
        let enclosing: Vec<Symbol> = crate::qualified::package_ancestors(class)
            .skip(1)
            .filter(|outer| self.package_body_encloses(class, *outer))
            .collect();
        for outer in enclosing.into_iter().rev() {
            self.collect_own_class_body_statics(outer.as_str(), &mut out);
        }
        self.collect_own_class_body_statics(class_name, &mut out);
        out
    }

    // Cost: O(s), s = statics of `class_name`.
    pub(crate) fn collect_own_class_body_statics(
        &self,
        class_name: &str,
        out: &mut Vec<(Symbol, Value)>,
    ) {
        match self.lexicals.package_lexicals.read().get(class_name) {
            Some(statics) if !statics.is_empty() => {
                out.extend(statics.iter().map(|(k, v)| (Symbol::intern(k), v.clone())));
            }
            _ => return,
        }
        for (k, v) in self.lexicals.class_body_static_meta_lanes(class_name) {
            out.push((Symbol::intern(&k), v));
        }
        for lane in self.class_body_static_stale_lanes(class_name) {
            // Not removed: an enclosing frame's entry would show through.
            out.push((lane, Value::NIL));
        }
    }


    /// The env metadata lanes of `class_name`'s `@`/`%` statics that carry NO
    /// recorded declaration (an untyped `my %seen`, or `{Any}`): a lane of the
    /// same name in the calling frame belongs to another package's variable,
    /// and must not answer for these.
    // Cost: O(s), s = statics of `class_name`.
    fn class_body_static_stale_lanes(&self, class_name: &str) -> Vec<Symbol> {
        let package_lexicals = self.lexicals.package_lexicals.read();
        let Some(statics) = package_lexicals.get(class_name) else {
            return Vec::new();
        };
        let static_types = self.lexicals.class_body_static_types.read();
        let recorded = static_types.get(class_name);
        let mut stale = Vec::new();
        for k in statics.keys() {
            if !k.starts_with(['@', '%']) {
                continue;
            }
            let sym = Symbol::intern(k);
            let lane = crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym);
            if !recorded.is_some_and(|types| types.contains_key(lane.as_str())) {
                stale.push(lane);
            }
        }
        stale
    }

    /// [`Self::inject_class_body_statics`], recording each injected name's
    /// previous binding in `saved` so the caller can restore its env.
    // Cost: O(s), s = class-body statics.
    pub(crate) fn inject_class_body_statics_saving(
        &mut self,
        class_name: &str,
        saved: &mut Vec<(Symbol, Option<Value>)>,
    ) {
        self.inject_class_body_statics_saving_except(class_name, saved, &[]);
    }

    /// [`Self::inject_class_body_statics_saving`] leaving alone the names in
    /// `except`: the callee's free variables that an enclosing routine of the
    /// callee declares (`CompiledCode::routine_scoped_free`). Those are that
    /// routine's own bindings, not the class body's same-named `my` (#16077).
    /// The writes are the class's own statics, then their typed lanes, then
    /// their stale lanes (`Nil`), served from the per-class statics plan
    /// rather than rebuilt per call (#18274). `except` names plain lexicals; a
    /// parameter `@e` in it keeps the static `@e`'s lanes out too.
    // Cost: O(s * e), s = class-body statics, e = |except| (usually 0).
    pub(crate) fn inject_class_body_statics_saving_except(
        &mut self,
        class_name: &str,
        saved: &mut Vec<(Symbol, Option<Value>)>,
        except: &[Symbol],
    ) {
        if self.lexicals.package_lexicals.read().is_empty() {
            return;
        }
        let plan = self.class_body_statics_plan(class_name);
        // The type lanes of an excepted container go with it.
        let container_lanes = |k: &Symbol| {
            let lane = k.as_str();
            lane.starts_with("__mutsu_")
                && except
                    .iter()
                    .map(|name| name.as_str())
                    .any(|name| name.starts_with(['@', '%']) && lane.ends_with(name))
        };
        for (k, v) in plan.own.iter() {
            if except.contains(k) || container_lanes(k) {
                continue;
            }
            saved.push((*k, self.env.get_sym(*k).cloned()));
            self.env.insert_sym_noting(*k, v.clone());
        }
    }

    /// Put back the bindings [`Self::inject_class_body_statics_saving`]
    /// displaced, last write first. `None` for a name that the env had no
    /// binding of its own for: the one of a frame further out, if any, shows
    /// again. Put into the env here, it would hide a variable of the calling
    /// frame that is in its slot alone.
    // Cost: O(s), s = |saved|.
    pub(crate) fn restore_class_body_statics(
        &mut self,
        saved: impl DoubleEndedIterator<Item = (Symbol, Option<Value>)>,
    ) {
        for (name, previous) in saved.rev() {
            match previous {
                Some(v) => self.env_mut().insert_sym(name, v),
                None => self.env_mut().remove_overlay_sym(name),
            };
        }
    }


    // Cost: O(1) once a class name was asked since the last `class_subs` write; the
    // first ask is O(k) over the k classes that declare subs.
    pub(crate) fn has_class_scoped_subs(&self, class_name: &str) -> bool {
        // Single guard for both reads (no user-code re-entry here, so let-binding
        // is safe and avoids a same-thread recursive read lock).
        let registry = self.types.registry();
        let state = registry.class_subs.state_id();
        {
            let memo = self.caches.class_scoped_subs.borrow();
            if memo.0 == state
                && let Some(answer) = memo.1.get(class_name)
            {
                return *answer;
            }
        }
        let answer = scan_class_scoped_subs(&registry, class_name);
        let mut memo = self.caches.class_scoped_subs.borrow_mut();
        if memo.0 != state {
            *memo = (state, Default::default());
        }
        if memo.1.len() >= 4096 {
            memo.1.clear();
        }
        memo.1.insert(class_name.to_string(), answer);
        answer
    }













}

// Cost: O(1) expected for a class that declares subs; otherwise O(k) over the
// k classes that do, with no allocation.
fn scan_class_scoped_subs(
    registry: &crate::runtime::registry::RegistryReadGuard<'_>,
    class_name: &str,
) -> bool {
    // A package-qualified spelling of either side (`Outer::Inner` against
    // `Inner`), tested without building the `::name` strings: this runs on
    // every method call, over every class that declares a sub.
    let qualified_by = |long: &str, short: &str| {
        let mut head = long;
        while let Some((outer, _)) = crate::str_scan::rsplit_once_double_colon(head) {
            // `short` is the run of segments after `outer::`.
            if long[outer.len() + 2..] == *short {
                return true;
            }
            head = outer;
        }
        false
    };
    registry
        .class_subs
        .get(class_name)
        .is_some_and(|subs| !subs.is_empty())
        || registry
            .class_subs
            .keys()
            .any(|k| qualified_by(k, class_name) || qualified_by(class_name, k))
}

/// Normalize a scoped `state`-variable storage key into a form stable across
/// mutsu's two compilations of the same routine (the registered body `&f` and
/// the on-the-fly multi-candidate body `&f/0` reach `state $n` under different
/// `current_package` suffixes and opcode positions). Used as the cross-thread
/// shared-cell key so `start f()` and a direct `f()` agree (Track C). Strips a
/// trailing `@<digits>` (opcode position) and any `/<digits>` candidate suffix.
pub(crate) fn normalize_state_key(key: &str) -> String {
    let trimmed = match key.rfind('@') {
        Some(pos)
            if pos + 1 < key.len() && key[pos + 1..].bytes().all(|b| b.is_ascii_digit()) =>
        {
            &key[..pos]
        }
        _ => key,
    };
    let mut out = String::with_capacity(trimmed.len());
    let mut chars = trimmed.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '/' && chars.peek().is_some_and(|n| n.is_ascii_digit()) {
            while chars.peek().is_some_and(|n| n.is_ascii_digit()) {
                chars.next();
            }
        } else {
            out.push(c);
        }
    }
    out
}

impl crate::runtime::io_state::IoState {
    /// Read access to the shared [`OutputSink`]. Same guard discipline as
    /// [`crate::runtime::io_state::IoState::io_handles`]: never hold the returned guard across a call that
    /// re-enters another output operation.
    #[inline]
    pub(crate) fn output_sink(&self) -> output_sink::OutputSinkReadGuard<'_> {
        output_sink::OutputSinkReadGuard::new(&self.output_sink, "output_sink")
    }

    /// Write access to the shared [`OutputSink`]. Same guard discipline as
    /// [`Self::output_sink`].
    #[inline]
    pub(crate) fn output_sink_mut(&self) -> output_sink::OutputSinkWriteGuard<'_> {
        output_sink::OutputSinkWriteGuard::new(&self.output_sink, "output_sink")
    }

    /// Allocate a fresh handle id, store `state` under it, and return the id.
    /// Build `state` fully (including anything that needs `&self`, e.g.
    /// `default_line_separators()`) *before* calling this.
    // Cost: O(1) amortised.
    pub(super) fn insert_handle_state(&mut self, state: IoHandleState) -> usize {
        self.io_handles.insert(state)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Write access to this execution context's routine tables. Moves the
    /// registry write generation, as a registry write does: memos keyed by it
    /// cover what the routine tables answer too.
    #[inline]
    pub(crate) fn routines_mut(&self) -> crate::runtime::routine_tables::RoutinesWriteGuard<'_> {
        self.registry_write_gen.store(
            crate::runtime::registry_gen::next_generation(),
            std::sync::atomic::Ordering::Relaxed,
        );
        crate::runtime::routine_tables::RoutinesWriteGuard::new(&self.routines)
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Check if a class has scoped subs declared in its body.
    /// True if `class_name` has recorded class-body `my` lexicals (statics)
    /// stored in `package_lexicals` by `register_class_decl`. A method reading
    /// such a static (`class C { my $x = ...; method m { $x } }`) resolves it
    /// via `package_scope_lexical`, which is gated on `current_package` being the
    /// class — so method dispatch must set `current_package` to the class when
    /// this returns true (mirrors the `has_class_scoped_subs` gate).
    pub(crate) fn class_has_package_lexicals(&self, class_name: &str) -> bool {
        self.class_body_static_names.read()
            .get(class_name)
            .is_some_and(|m| !m.is_empty())
    }

    /// The env metadata lanes of `class_name`'s `@`/`%` statics recorded when
    /// its body was left (`leave_class_body_static_type`): each static's
    /// declared element and key type, re-injected with the statics so the
    /// class's methods check their stores against their own declarations.
    // Cost: O(t), t = typed statics of `class_name`.
    pub(crate) fn class_body_static_meta_lanes(&self, class_name: &str) -> Vec<(String, Value)> {
        self.class_body_static_types.read()
            .get(class_name)
            .map(|types| {
                types
                    .iter()
                    .filter(|(k, _)| k.starts_with("__mutsu_"))
                    .map(|(k, v)| (k.clone(), Value::str(v.clone())))
                    .collect()
            })
            .unwrap_or_default()
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn has_class(&self, name: &str) -> bool {
        self.registry().classes.contains_key(name)
    }

    /// Resolve `name` to a registered class entry, returning its registry key
    /// and a clone of its declared parents. The exact key wins; otherwise the
    /// first key whose `::`-tail short name matches (so `Bar` can find
    /// `Foo::Bar`). Clones out of the registry under a single guard so callers
    /// can recurse without holding the borrow.
    ///
    /// The returned KEY is what parent-chain walkers must dedupe on: the
    /// short-name fallback can resolve a *parent* name back to a class already
    /// on the chain. `grammar Bot::Grammar` has parent `Grammar`, which is a
    /// built-in with no registry entry, so the fallback matches the short name
    /// of `Bot::Grammar` itself — an unbounded `Bot::Grammar -> Grammar ->
    /// Bot::Grammar` recursion that overflowed the stack (`Bot::Grammar[R]`,
    /// `todo/deep/grammar-metaclass-parameterize-stack-overflow.md`).
    /// [`Self::resolved_class_parents`] for `quanthash_subclass`, which lives in
    /// another module and needs the same "is this a user-declared class, and
    /// what does it inherit" answer.
    pub(crate) fn resolved_class_parents_for_quanthash(
        &self,
        name: &str,
    ) -> Option<(String, Vec<String>)> {
        self.resolved_class_parents(name)
    }

    fn resolved_class_parents(&self, name: &str) -> Option<(String, Vec<String>)> {
        let reg = self.registry();
        if let Some(cd) = reg.classes.get(name) {
            return Some((name.to_string(), cd.parents.clone()));
        }
        // The fallback below compares `name` against a registry key's `::`-tail,
        // which is by construction everything after the LAST `::` and so never
        // contains one itself. A qualified `name` therefore cannot match any
        // key, and scanning the whole class table to discover that is provably
        // futile — it was measured at 1.0% of a YAMLish parse (148 scans of
        // ~220 entries, each one a `rsplit_once` substring search), because a
        // role name like `YAMLish::Single` reaches here on every `.new` of a
        // class that composes it (`seed_quanthash_storage`).
        if crate::qualified::is_qualified_str(name) {
            return None;
        }
        // A core type name the registry does not hold (`Instant`, `Str`) is
        // that core type, never a user class whose `::`-tail spells it
        // (`Foo::Instant`); and asking the short-name index would build it
        // over every class, ~2.8M instructions once per process, for every
        // `.^mro` of a core type (#19893).
        if crate::runtime::Interpreter::is_builtin_type(name) {
            return None;
        }
        let key = reg.class_key_by_short_name(name)?;
        reg.classes
            .get(key)
            .map(|cd| (key.to_string(), cd.parents.clone()))
    }

    /// Whether one of the methods of `class_name`, a class or a role, declares
    /// a class, role or subset in its body (`Registry::classes_with_method_type_decls`).
    // Cost: O(1) expected, hash lookup.
    pub(crate) fn class_has_method_type_decls(&self, class_name: &str) -> bool {
        self.registry()
            .classes_with_method_type_decls
            .contains(class_name)
    }

    /// Read access to the world declaration [`Registry`] (ADR-17216): this
    /// thread's snapshot, refreshed when another thread published a write.
    /// NEVER `let`-bind it across a call that re-enters user-code execution
    /// (`eval_block_value`/`run_block_raw`/`call_function`): a registry write
    /// on this thread while it lives would panic. Use as
    /// `self.registry().subsets...`.
    #[inline]
    pub(crate) fn registry(&self) -> crate::runtime::registry::RegistryReadGuard<'_> {
        crate::runtime::registry::RegistryReadGuard::new(&self.registry)
    }

    /// Read access to this execution context's routine tables (ADR-17216
    /// §3.2). Same guard discipline as [`Self::registry`].
    #[inline]
    pub(crate) fn routines(&self) -> crate::runtime::routine_tables::RoutinesReadGuard<'_> {
        crate::runtime::routine_tables::RoutinesReadGuard::new(&self.routines)
    }

    /// Current registry write generation: a value that names the content of
    /// both the world registry and this thread's routine tables. It moves on
    /// every `registry_mut()` / `routines_mut()` acquisition here, and when
    /// another thread published a registry write (ADR-17216 §2.3), so a memo
    /// keyed by it is invalidated by a declaration on any thread.
    // Cost: O(1), one or two atomic loads.
    #[inline]
    pub(crate) fn registry_write_generation(&self) -> u64 {
        use std::sync::atomic::Ordering;
        // Both only grow, so the sum moves with either.
        let world = self
            .registry
            .generation()
            .wrapping_add(crate::opcode::frame_name_reader_generation());
        if world != self.registry_world_seen.load(Ordering::Relaxed) {
            self.registry_world_seen.store(world, Ordering::Relaxed);
            let generation = crate::runtime::registry_gen::next_generation();
            self.registry_write_gen.store(generation, Ordering::Relaxed);
            self.registry_decl_gen.store(generation, Ordering::Relaxed);
        }
        self.registry_write_gen.load(Ordering::Relaxed)
    }

    /// The registry's own generation: like [`Self::registry_write_generation`]
    /// it moves on every registry write here and on one another thread
    /// published, but not when this context's routine tables are written or
    /// swapped (`routines_mut`, a closure run on its creator's routine tables).
    /// A memo whose answer reads the registry and never the routine tables --
    /// what a class declares, which methods and accessors it has -- is keyed
    /// by this one, so a worker calling a closure the main thread created
    /// keeps it (#14812).
    // Cost: O(1), one or two atomic loads.
    #[inline]
    pub(crate) fn registry_decl_generation(&self) -> u64 {
        self.registry_write_generation();
        self
            .registry_decl_gen
            .load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Write access to the shared declaration [`Registry`]. Same guard discipline
    /// as [`Self::registry`].
    #[inline]
    pub(crate) fn registry_mut(&self) -> crate::runtime::registry::RegistryWriteGuard<'_> {
        // Any write access may mutate the registry, so move to a generation
        // value no interpreter has had (`registry_gen`): the content after
        // this write is this interpreter's alone.
        let generation = crate::runtime::registry_gen::next_generation();
        self
            .registry_write_gen
            .store(generation, std::sync::atomic::Ordering::Relaxed);
        self
            .registry_decl_gen
            .store(generation, std::sync::atomic::Ordering::Relaxed);
        crate::runtime::registry::RegistryWriteGuard::new(&self.registry)
    }
}

impl crate::runtime::io_state::IoState {
    /// The process-wide IO handle table (ADR-17216 §2.4). Look a handle up with
    /// [`io_handles::IoHandleTable::with`] / [`io_handles::IoHandleTable::with_mut`],
    /// which confine the handle's lock to a closure.
    #[inline]
    pub(crate) fn io_handles(&self) -> &io_handles::IoHandleTable {
        &self.io_handles
    }

    /// What the last output routine got back from a user handle's `print`
    /// (see `OutputSink::last_handle_result`), taken so a later routine's value
    /// cannot be mistaken for it.
    // Cost: O(1).
    pub(crate) fn take_output_handle_result(&self) -> Option<Value> {
        self.output_sink_mut().last_handle_result.take()
    }
}
