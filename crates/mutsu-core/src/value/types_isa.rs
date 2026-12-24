use super::types::allomorph_type_name;
use super::*;
use crate::meta_ns::MetaNs;

impl Value {
    /// Check if this value is an instance of the given type name (Raku `isa` operator).
    ///
    /// `.isa()` checks only the **nominal class hierarchy** (`.^mro`): it is
    /// `False` for a role the value merely *does* (composes), even when an
    /// ancestor class composes that role. `.does()` / `~~` / role-aware
    /// smart-match are role-aware and must stay `True` for those roles — see
    /// `does_check` below, which additionally consults `does_role_hierarchy`.
    pub fn isa_check(&self, type_name: &str) -> bool {
        self.isa_or_does_check(type_name, false)
    }

    /// Shared implementation behind both `isa_check` (nominal-only,
    /// `allow_roles = false`) and `does_check` (nominal-or-role,
    /// `allow_roles = true`). Every wrapper-unwrapping early return threads
    /// `allow_roles` through the recursive call so a wrapped value (Scalar,
    /// ContainerRef, a forced LazyThunk, a HashEntryRef, a VarRef, or a Mixin's
    /// inner value) resolves under the same semantics as the outer call.
    fn isa_or_does_check(&self, type_name: &str, allow_roles: bool) -> bool {
        // For Instance/Package, extract name as owned String for later comparison
        let owned_name: Option<String> = match self.view() {
            ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
            ValueView::Package(name) => Some(name.resolve()),
            _ => None,
        };
        // A `VarRef` is a transient binder wrapper, not a type of its own: it
        // answers as the variable's value.
        if let ValueView::VarRef { value, .. } = self.view() {
            return value.isa_or_does_check(type_name, allow_roles);
        }
        let my_type = match self.view() {
            ValueView::VarRef { .. } => unreachable!("unwrapped above"),
            // `Buf`/`Blob` element storage never surfaces as a Raku-level value:
            // it lives in the buffer instance's attribute cell and only
            // `value::value_buf` reads it. Answer as the buffer it backs.
            ValueView::BufStorage(_) => "Buf",
            ValueView::RakuAst(node) => node.class.printed_name(),
            ValueView::Int(_) | ValueView::BigInt(_) => "Int",
            ValueView::Num(_) => "Num",
            ValueView::Str(_) => "Str",
            ValueView::Bool(_) => "Bool",
            ValueView::Rat(_, _) => "Rat",
            ValueView::FatRat(_, _) => "FatRat",
            ValueView::BigRat(_, _) => {
                if self.is_bigfatrat() {
                    "FatRat"
                } else {
                    "Rat"
                }
            }
            ValueView::Complex(_, _) => "Complex",
            // A native `array[T]` is a *distinct* type from `Array`: its MRO is
            // `array, Cool, Any, Mu`, so `.isa(array)` is True and
            // `.isa(Array)` is False (raku parity). Mirrors the `Map` arm below,
            // which reads the same embedded `declared_type`.
            ValueView::Array(ref items, ..)
                if items
                    .declared_type
                    .as_deref()
                    .is_some_and(|d| d == "array" || d.starts_with("array[")) =>
            {
                "array"
            }
            ValueView::Array(
                _,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList,
            ) => "List",
            ValueView::Array(..) => "Array",
            // A lazy list presents as `Seq` (gather, closure sequence) or
            // `List`/`Array` (context-tagged); `.isa` follows that same type.
            ValueView::LazyList(_) => crate::value::type_name::value_type_name(self),
            // A List that still reads its elements from a Seq's core
            // (`@a.map(...).List`, `$s.cache`) is a List to every type check.
            ValueView::Seq(ref body)
                if matches!(
                    body.view(),
                    crate::value::SeqView::List | crate::value::SeqView::ItemList
                ) =>
            {
                "List"
            }
            ValueView::Seq(_) => "Seq",
            ValueView::HyperSeq(_) => "HyperSeq",
            ValueView::RaceSeq(_) => "RaceSeq",
            ValueView::Hash(ref h) if h.declared_type.as_deref() == Some("Map") => "Map",
            ValueView::Hash(..) => "Hash",
            ValueView::Set(_, is_mutable) => {
                if is_mutable {
                    "SetHash"
                } else {
                    "Set"
                }
            }
            ValueView::Bag(_, is_mutable) => {
                if is_mutable {
                    "BagHash"
                } else {
                    "Bag"
                }
            }
            ValueView::Mix(_, is_mutable) => {
                if is_mutable {
                    "MixHash"
                } else {
                    "Mix"
                }
            }
            ValueView::Pair(_, _) | ValueView::ValuePair(_, _) => "Pair",
            ValueView::Range(_, _)
            | ValueView::RangeExcl(_, _)
            | ValueView::RangeExclStart(_, _)
            | ValueView::RangeExclBoth(_, _)
            | ValueView::GenericRange { .. } => "Range",
            ValueView::Nil => "Nil",
            ValueView::Instance { .. } | ValueView::Package(_) => owned_name.as_deref().unwrap(),
            ValueView::Enum {
                enum_type, value, ..
            } => {
                // Every enum value does the `Enumeration` role, and a numeric
                // or stringy one its marker role too.
                // And every enum value is a `Mu` and an `Any` (a mixin of
                // one, `a but R`, asks here for a `Mu $v` parameter: #22877).
                // Its enum's MRO runs through the base type (`E.^mro` is
                // `(E Int Cool Any Mu)` for `enum E <a b>`).
                return matches!(type_name, "Enumeration" | "Any" | "Mu")
                    || value.marker_role() == Some(type_name)
                    || match value {
                        crate::value::EnumValue::Int(_) => matches!(type_name, "Int" | "Cool"),
                        crate::value::EnumValue::Str(_) => matches!(type_name, "Str" | "Cool"),
                        crate::value::EnumValue::Generic(v) => {
                            v.isa_or_does_check(type_name, allow_roles)
                        }
                    }
                    || enum_type.as_str() == type_name;
            }
            ValueView::Sub(data) => match data.env.get("__mutsu_callable_type").map(Value::view) {
                Some(ValueView::Str(kind)) if kind.as_str() == "Method" => "Method",
                Some(ValueView::Str(kind)) if kind.as_str() == "Submethod" => "Submethod",
                Some(ValueView::Str(kind)) if kind.as_str() == "WhateverCode" => "WhateverCode",
                _ => crate::value::type_name::routine_type_name(data.name),
            },
            ValueView::WeakSub(_) => crate::value::type_name::value_type_name(self),
            ValueView::Routine {
                is_regex: false,
                name,
                ..
            } => crate::value::type_name::routine_type_name(name),
            ValueView::Regex(_)
            | ValueView::RegexWithAdverbs { .. }
            | ValueView::Routine { is_regex: true, .. } => "Regex",
            ValueView::Junction { .. } => "Junction",
            ValueView::Version { .. } => "Version",
            ValueView::Slip(_) => "Slip",
            ValueView::Promise(p) => {
                let cn = p.class_name();
                if cn != crate::sym!("Promise") && cn.as_str() == type_name {
                    return true;
                }
                // Also check if type_name is "Promise" (parent)
                if type_name == "Promise" {
                    return true;
                }
                "Promise"
            }
            ValueView::Channel(_) => "Channel",
            ValueView::Whatever => "Whatever",
            ValueView::HyperWhatever => "HyperWhatever",
            ValueView::Capture { .. } => "Capture",
            ValueView::Uni(u) => &*u.form,
            ValueView::Mixin(inner, mixins) => {
                // Check allomorphic type names (IntStr, NumStr, RatStr, ComplexStr, Allomorph)
                if matches!(
                    type_name,
                    "IntStr" | "NumStr" | "RatStr" | "ComplexStr" | "Allomorph"
                ) {
                    if let Some(allo_name) = allomorph_type_name(inner, mixins)
                        && (type_name == "Allomorph" || type_name == allo_name)
                    {
                        return true;
                    }
                    return false;
                }
                if inner.isa_or_does_check(type_name, allow_roles) {
                    return true;
                }
                // Also check mixin type keys (e.g., allomorphic "Str" mixin) —
                // but NOT for a value mixin, where the key merely names the
                // mixed-in value's type: raku composes an anonymous role there,
                // so `1 but "hi" ~~ Str` and `1 but True ~~ Bool` are both
                // `False` while the genuine allomorph `<42> ~~ Str` is `True`.
                if mixins.contains_key(crate::value::types::VALUE_MIXIN_MARKER) {
                    return false;
                }
                return mixins.contains_key(type_name);
            }
            ValueView::Proxy { .. } => "Proxy",
            ValueView::ParametricRole { base_name, .. } => {
                return base_name.as_str() == type_name;
            }
            ValueView::CustomType(c) => {
                return c.name.as_str() == type_name;
            }
            ValueView::CustomTypeInstance(d) => {
                return d.type_name.as_str() == type_name;
            }
            ValueView::Scalar(inner) => return inner.isa_or_does_check(type_name, allow_roles),
            ValueView::ContainerRef(_) => {
                return self.with_deref(|inner| inner.isa_or_does_check(type_name, allow_roles));
            }
            ValueView::ContainerView(cell) => crate::value::container_view_class(&cell),
            ValueView::LazyThunk(thunk_data) => {
                let cache = thunk_data.cache.lock().unwrap();
                if let Some(ref cached) = *cache {
                    return cached.isa_or_does_check(type_name, allow_roles);
                }
                "Scalar" // unforced lazy thunk
            }
            ValueView::HashEntryRef { .. } => {
                return self
                    .hash_entry_read()
                    .isa_or_does_check(type_name, allow_roles);
            }
        };
        if my_type == type_name {
            return true;
        }
        // A RakuAST type object or node answers from rakudo's measured
        // hierarchy (`src/rakuast/hierarchy.tsv`): its MRO, plus the roles it
        // does when roles count.
        let rakuast_class = match self.view() {
            ValueView::Package(name) => Some(name.resolve()),
            ValueView::RakuAst(node) => Some(node.class.printed_name().to_string()),
            _ => None,
        };
        if let Some(actual) = rakuast_class
            && actual.starts_with("RakuAST::")
            && type_name.starts_with("RakuAST::")
        {
            return if allow_roles {
                crate::rakuast::type_object_does(&actual, type_name)
            } else {
                crate::rakuast::type_object_isa(&actual, type_name)
            };
        }
        // Perl6::Metamodel:: and Metamodel:: are equivalent namespaces
        if let Some(short) = my_type.strip_prefix("Perl6::")
            && short == type_name
        {
            return true;
        }
        if let Some(short) = type_name.strip_prefix("Perl6::")
            && short == my_type
        {
            return true;
        }
        // A builtin value's ancestors and roles come from the builtin type
        // catalog, the one ancestry oracle (ADR-0051 P2). A parameterized
        // role (`Positional[Int]`) narrows past the catalog's role names. An
        // `Instance` is left to the interpreter's registry-aware matcher:
        // its class may be a user class, and the callers that ask this
        // value-only question of an instance (`does_check("Real")` before
        // bridging to a user `Numeric`/`Bridge`) mean "did the user compose
        // it", which a builtin `Duration` answering `Real` would reroute into
        // a coercion loop.
        if !self.0.is_instance_view() {
            if let Some(info) = crate::builtin_types::catalog::builtin_type_info(my_type)
                && info.mro.contains(&type_name)
            {
                return true;
            }
            if allow_roles
                && !type_name.contains('[')
                && crate::builtin_types::catalog::builtin_type_has_role(my_type, type_name)
            {
                return true;
            }
        }
        if allow_roles && self.does_role_hierarchy(type_name) {
            return true;
        }
        self.isa_nominal_hierarchy(type_name)
    }

    /// Nominal class-hierarchy table for built-in/primitive value types —
    /// real `.^mro` ancestors only, no roles. Consulted by `isa_check`
    /// (directly) and by `does_check` (as the "or is a real ancestor" half of
    /// `does = isa OR does-role`). Every entry here was verified against real
    /// `raku -e 'say TYPE.^mro'` output; a role name that merely reads like a
    /// supertype (e.g. `Numeric`, `Positional`, `Callable`) belongs in
    /// `does_role_hierarchy` instead, not here.
    fn isa_nominal_hierarchy(&self, type_name: &str) -> bool {
        match type_name {
            "Any" => true,
            "Mu" => true,
            "SetHash" => self.0.is_set_kind(true),
            "BagHash" => self.0.is_bag_kind(true),
            "MixHash" => self.0.is_mix_kind(true),
            // Every catalog type's `Cool`-ness is answered by the catalog
            // above. Match.^mro is (Match Capture Cool Any Mu); a grammar
            // cursor reports its GRAMMAR's class name, which the catalog does
            // not know, so the Match shape test stays. Capture itself is NOT
            // Cool (Capture.^mro is (Capture Any Mu)).
            "Cool" => self.0.is_instance_view() && self.is_match_instance(),
            "Capture" => {
                self.0.is_capture()
                    || matches!(
                        self.view(),
                        ValueView::Instance { class_name, .. }
                            if class_name == crate::sym!("Capture")
                    )
                    || (self.0.is_instance_view() && self.is_match_instance())
            }
            // A grammar's parse cursor reports the GRAMMAR's class name (raku:
            // `Grammar` IS a `Match` subclass), so the `my_type == type_name`
            // identity above misses it. The registry MRO catches a named
            // grammar (its `Grammar` parent reaches `Match` through the builtin
            // type catalog), but not an anonymous one (`my grammar { ... }`,
            // registered as `<anon|N>`) — and the shape test is exact anyway.
            // rakudo's `Match` does `NQPMatchRole` (the cursor role every
            // match and grammar cursor shares; EEL's `&make` tests it, #16888).
            "Match" | "NQPMatchRole" => self.0.is_instance_view() && self.is_match_instance(),
            "Exception" => self.instance_is_exception_by_name(),
            "X::AdHoc" | "CX::Warn" | "CX::Return" | "X::OS" => {
                if let ValueView::Instance { class_name, .. } = self.view() {
                    class_name.as_str() == type_name
                } else {
                    false
                }
            }
            // Hash.^mro is (Hash Map Cool Any Mu) — Map is a real ancestor of
            // Hash. Pair/Set/Bag/Mix/Capture do NOT nominally descend from Map
            // (they only compose the Associative role): `(1=>2).isa(Map)` and
            // `Set.new.isa(Map)` are both False in real raku, verified
            // 2026-08-22 (`Associative` lives in `does_role_hierarchy`).
            "Map" => {
                self.0.is_hash_view()
                    || matches!(
                        self.view(),
                        ValueView::Instance { attributes, .. }
                            if attributes.contains_key(crate::symbol::wk::hash_storage())
                    )
                    || matches!(
                        self.view(),
                        ValueView::Package(name)
                            if matches!(name.as_str(), "Hash" | "Map")
                    )
            }
            "ObjAt" => {
                // ValueObjAt is a subclass of ObjAt
                matches!(
                    self.view(),
                    ValueView::Instance { class_name, .. }
                        if class_name == crate::sym!("ObjAt") || class_name == crate::sym!("ValueObjAt")
                )
            }
            "Pod::Block" => matches!(
                self.view(),
                ValueView::Instance { class_name, .. }
                    if class_name == crate::sym!("Pod::Block")
                        || class_name == crate::sym!("Pod::Block::Comment")
                        || class_name == crate::sym!("Pod::Block::Para")
                        || class_name == crate::sym!("Pod::Block::Named")
                        || class_name == crate::sym!("Pod::Heading")
                        || class_name == crate::sym!("Pod::Block::Table")
                        || class_name == crate::sym!("Pod::Item")
            ),
            "Pod::Config" => matches!(
                self.view(),
                ValueView::Instance { class_name, .. }
                    if class_name == crate::sym!("Pod::Config")
            ),
            _ => false,
        }
    }

    /// Role table for built-in/primitive value types — role names a value
    /// merely *does* (composes), NOT real `.^mro` ancestors. Consulted only by
    /// `does_check` (`.does()` / `~~` / role-aware smart-match), never by
    /// `isa_check`. The caller (`isa_or_does_check`) has already unwrapped
    /// wrapper views (Scalar, ContainerRef, forced LazyThunk, HashEntryRef,
    /// VarRef), so these arms match `self.view()` directly.
    fn does_role_hierarchy(&self, role_name: &str) -> bool {
        let catalog_type = match self.view() {
            ValueView::Package(name) => Some(name.resolve()),
            ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
            ValueView::Promise(_) => Some("Promise".to_string()),
            ValueView::Channel(_) => Some("Channel".to_string()),
            _ => None,
        };
        if role_name == "Awaitable"
            && let Some(catalog_type) = catalog_type
            && crate::builtin_types::catalog::builtin_type_has_role(&catalog_type, role_name)
        {
            return true;
        }
        match role_name {
            "Numeric" => matches!(
                self.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(_, _)
                    | ValueView::FatRat(_, _)
                    | ValueView::BigRat(_, _)
                    | ValueView::Complex(_, _)
            ),
            "Real" => matches!(
                self.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(_, _)
                    | ValueView::FatRat(_, _)
                    | ValueView::BigRat(_, _)
            ),
            "Rational" => matches!(
                self.view(),
                ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
            ),
            "Dateish" => matches!(
                self.view(),
                ValueView::Instance { class_name, .. } if class_name == crate::sym!("Date") || class_name == crate::sym!("DateTime")
            ),
            "Stringy" => self.0.is_str(),
            "Callable" => {
                matches!(
                    self.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                ) || matches!(
                    self.view(),
                    ValueView::Package(name)
                        if matches!(name.as_str(), "Sub" | "Operator" | "Routine" | "Method" | "Block" | "Code")
                )
            }
            "Positional" => {
                matches!(
                    self.view(),
                    // `HyperSeq`/`RaceSeq` are not here: like `Seq` they do
                    // `PositionalBindFailover`, not `Positional` (rakudo:
                    // `(1,2).hyper ~~ Positional` is False), so binding one
                    // to an `@`/`Positional` parameter caches it to a List.
                    ValueView::Array(..)
                        | ValueView::Range(_, _)
                        | ValueView::RangeExcl(_, _)
                        | ValueView::RangeExclStart(_, _)
                        | ValueView::RangeExclBoth(_, _)
                        | ValueView::GenericRange { .. }
                ) || (
                    // A lazy list is a List or a Seq by its view (`(1...*)`).
                    matches!(self.view(), ValueView::LazyList(_))
                        && crate::value::type_name::value_type_name(self) != "Seq"
                ) || matches!(
                    self.view(),
                    ValueView::Package(name)
                        if matches!(
                            name.as_str(),
                            "Array" | "List" | "Range" | "Buf" | "Blob"
                        )
                ) || matches!(
                    self.view(),
                    ValueView::Instance { attributes, .. }
                        if attributes.contains_key(crate::symbol::wk::array_storage())
                )
            }
            // `Map` is NOT here — it is a real class (nominal, `isa_nominal_hierarchy`
            // handles it), unlike `Associative` which is the role Hash/Pair/Set/
            // Bag/Mix all compose. `(1=>2).does(Map)` is False in real
            // raku (verified 2026-08-22) even though `.does(Associative)` is True.
            "Associative" => {
                matches!(
                    self.view(),
                    ValueView::Hash(..)
                        | ValueView::Pair(_, _)
                        | ValueView::ValuePair(_, _)
                        | ValueView::Set(_, _)
                        | ValueView::Bag(_, _)
                        | ValueView::Mix(_, _)
                ) || matches!(
                    self.view(),
                    ValueView::Instance { attributes, .. }
                        if attributes.contains_key(crate::symbol::wk::hash_storage())
                ) || matches!(
                    self.view(),
                    ValueView::Package(name)
                        if matches!(
                            name.as_str(),
                            "Hash" | "Map" | "Pair" | "Set" | "Bag" | "Mix" | "QuantHash"
                        )
                )
            }
            // A `Range` composes `Iterable` in Raku (`(0..2) ~~ Iterable` and
            // `Range ~~ Iterable` are both True), and so does a `Slip` (a List
            // subclass). Both were missing here even though the *type-name*
            // table in `signature.rs` already lists them, so a role-aware
            // smart-match disagreed with signature binding. `Set`/`Bag`/`Mix`
            // are deliberately NOT here: they do `Associative`, and
            // `(1,2).Set ~~ Iterable` is False in Raku.
            "Iterable" => {
                matches!(
                    self.view(),
                    ValueView::Array(..)
                        | ValueView::LazyList(_)
                        | ValueView::Hash(..)
                        | ValueView::Seq(_)
                        | ValueView::Slip(_)
                        | ValueView::HyperSeq(_)
                        | ValueView::RaceSeq(_)
                        | ValueView::Range(_, _)
                        | ValueView::RangeExcl(_, _)
                        | ValueView::RangeExclStart(_, _)
                        | ValueView::RangeExclBoth(_, _)
                        | ValueView::GenericRange { .. }
                ) || matches!(
                    self.view(),
                    ValueView::Package(name)
                        if matches!(
                            name.as_str(),
                            "Array" | "List" | "Range" | "Seq" | "Slip" | "Hash" | "Map"
                        )
                )
            }
            // `Seq`/`HyperSeq`/`RaceSeq` are the only built-ins that compose
            // `Sequence` and `PositionalBindFailover` in Raku — an ordinary
            // `Array`/`List`/`Range`/`Slip` does neither, even though all of
            // them do `Iterable` above (verified against rakudo: `[1,2,3] ~~
            // Sequence` and `~~ PositionalBindFailover` are both False, while
            // `(1,2,3).sort ~~ Sequence` and a `HyperSeq` from `.hyper.map`
            // are both True for both roles).
            // A Seq core or a lazy list that stands for a List or an Array
            // (`@a.map(...).List`, `(1...*).List`) answers as that type.
            "Sequence" | "PositionalBindFailover" => {
                (matches!(
                    self.view(),
                    ValueView::LazyList(_)
                        | ValueView::Seq(_)
                        | ValueView::HyperSeq(_)
                        | ValueView::RaceSeq(_)
                ) && matches!(
                    crate::value::type_name::value_type_name(self),
                    "Seq" | "HyperSeq" | "RaceSeq"
                )) || matches!(
                    self.view(),
                    ValueView::Package(name)
                        if matches!(name.as_str(), "Seq" | "HyperSeq" | "RaceSeq")
                )
            }
            _ => false,
        }
    }

    /// Check if this value does (composes) the given role name.
    pub fn does_check(&self, role_name: &str) -> bool {
        if let ValueView::Mixin(inner, mixins) = self.view() {
            let key = MetaNs::Role.owned_key_for_str(role_name);
            if mixins.contains_key(&key) {
                return true;
            }
            return inner.does_check(role_name);
        }
        // Check built-in role compositions
        if role_name == "Encoding" {
            if let ValueView::Instance { class_name, .. } = self.view()
                && class_name == crate::sym!("Encoding::Builtin")
            {
                return true;
            }
            if let ValueView::Package(name) = self.view()
                && name == crate::sym!("Encoding::Builtin")
            {
                return true;
            }
        }
        // `does` is `isa OR does-role`: consult the nominal hierarchy too
        // (e.g. `42.does(Cool)` is True in real raku), not just role names.
        self.isa_or_does_check(role_name, true)
    }
}
