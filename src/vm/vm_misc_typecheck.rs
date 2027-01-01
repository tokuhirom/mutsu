use super::vm_misc_ops::*;
use super::*;
use crate::opcode::CodeVarStore;
use crate::value::ValueMap;

pub(super) enum TypeCheckMode {
    /// `feeds_decl_store`: the statement-form declaration store follows the
    /// check directly (see `type_check_plain_scalar_fast`).
    Assignment {
        feeds_decl_store: bool,
    },
    Binding,
    Parameter,
}

impl Interpreter {
    pub(super) fn exec_type_check_op_inner(
        &mut self,
        code: &CompiledCode,
        tc_idx: u32,
        var_name_idx: Option<u32>,
        mode: TypeCheckMode,
        has_explicit_initializer: bool,
    ) -> Result<(), RuntimeError> {
        let (bind_mode, feeds_decl_store) = match mode {
            TypeCheckMode::Assignment { feeds_decl_store } => (false, feeds_decl_store),
            _ => (true, false),
        };
        let parameter_mode = matches!(mode, TypeCheckMode::Parameter);
        let var_name: Option<&str> =
            var_name_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        // Set again below only when this check fully matched the value, so the
        // declaration store right after it can skip a second match.
        self.decl_typechecked_context().set(false);
        if !bind_mode
            && (self.type_check_native_scalar_fast(code, tc_idx, var_name)
                || self.type_check_plain_scalar_fast(code, tc_idx, var_name, feeds_decl_store)?)
        {
            return Ok(());
        }
        if matches!(mode, TypeCheckMode::Binding)
            && self.type_check_bind_builtin_exact(code, tc_idx, var_name)
        {
            return Ok(());
        }
        // A `use variables :D/:U` smiley is already part of the constraint:
        // the compiler applies the (lexical) pragma to the declaration.
        let effective_constraint = crate::value::constraint_without_named_args(
            crate::vm::vm_value_helpers::const_str(code, tc_idx),
        );
        // A `constant` type alias stands for the type it names, so resolve it
        // to that target once, here, before anything below reads the
        // constraint. Everything downstream then sees `Int` rather than
        // `MyInt`: the native/known-type check runs, and the type-check error
        // names the target, which is what rakudo reports ("expected Int but got
        // Str"). Without this the alias reached the unknown-type arm and, since
        // env holds a `Package` under the alias, was reported as a package
        // "insufficiently type-like to qualify a variable" (#8131).
        //
        // Gated on the constraint not already being a known type, so the
        // overwhelmingly common `my Int $x` pays a static `matches!` here
        // rather than an env lookup per typed declaration.
        let effective_constraint = {
            let (base, smiley) = crate::runtime::types::strip_type_smiley(&effective_constraint);
            // A class or role registered under this very spelling is a type
            // in its own right, not an alias to chase (`type_alias_target`
            // draws the same line): the walk below would only prove it by a
            // chain of by-name env misses, ~35k instructions per declaration.
            let declared_type = {
                let registry = self.types.registry();
                registry.classes.contains_key(base) || registry.roles.contains_key(base)
            };
            // A lexical type the running scope binds names its own
            // declaration, even where a same-named package type is
            // registered -- also in a closure that captured it from the block
            // that declared it, after the block exited (#18177).
            let lexical = if (runtime::is_known_type_constraint(base) || is_core_raku_type(base))
                && !self.types.core_type_name_is_imported(&effective_constraint)
            {
                None
            } else {
                self.bound_lexical_type_storage(base)
            };
            let resolved = if let Some(own) = self.package_type_behind_lexical(base) {
                // Pinned: what follows must not read the short name again.
                Some(crate::runtime::types::pinned_type_name(own, smiley))
            } else if let Some(storage) = lexical {
                Some(format!("{}{}", storage.as_str(), smiley.unwrap_or("")))
            } else if runtime::is_known_type_constraint(base)
                || is_core_raku_type(base)
                || declared_type
            {
                None
            } else {
                self.resolve_type_alias_chain(base)
                    // `my K() $x` under `constant K = Int`.
                    .or_else(|| {
                        crate::type_smiley::split_coercion(base)?;
                        Some(self.resolve_parameterized_alias_base(base, &[]))
                            .filter(|resolved| resolved != base)
                    })
                    .or_else(|| self.package_relative_type(base))
                    // `my Pk::E $x` where `Pk` is a lexical package or class
                    // bound to its storage name (`Pk\0<id>`, #17477).
                    .or_else(|| {
                        self.resolve_package_alias_prefix(base)
                            .filter(|real| self.has_type(real))
                    })
                    .map(|target| format!("{}{}", target, smiley.unwrap_or("")))
            };
            match resolved {
                Some(target) => std::borrow::Cow::Owned(target),
                None => effective_constraint,
            }
        };
        let constraint: &str = &effective_constraint;
        let (base_constraint, _) = crate::runtime::types::strip_type_smiley(constraint);
        let declared_constraint = crate::type_smiley::split_coercion(base_constraint)
            .map_or(base_constraint, |(target, _)| {
                crate::runtime::types::strip_type_smiley(target).0
            });
        let mut value = self.stack.last().expect("TypeCheck: empty stack").clone();
        if var_name.is_some_and(|name| name.starts_with('%')) {
            return Ok(());
        }
        // `our Int $x;`: the package has no such variable yet, so `GetOurVar`
        // answered `Any` (`Callable` for `our Int &c;`). The variable starts as
        // its own type.
        let code_var = var_name.is_some_and(|name| name.starts_with('&'));
        if !bind_mode
            && !has_explicit_initializer
            && !var_name.is_some_and(|name| name.starts_with('@'))
            && matches!(value.view(), ValueView::Package(name) if name == crate::symbol::wk::any()
                || code_var && name == crate::sym!("Callable"))
        {
            let own = self.nominal_type_object_sym_for_constraint(constraint);
            value = Value::package(own);
            if let Some(top) = self.stack.last_mut() {
                *top = value.clone();
            }
        }
        // `my int @c = @a`: the check and the store read one copy of a list that
        // other threads may restructure (ADR-0068).
        if !bind_mode && !parameter_mode && var_name.is_some_and(|name| name.starts_with('@')) {
            value = crate::value::container_read::assigned_list(value);
            if let Some(top) = self.stack.last_mut() {
                *top = value.clone();
            }
        }
        // `my T $x = <Proxy>`: `=` reads its RHS in value context, so the
        // declaration checks (and stores) the FETCHed value, not the Proxy
        // container (ADR-0040's store boundary, `fetch_proxy_for_store`).
        // `my K $x = $obj[0]` over an `AT-POS ... is rw` returning a Proxy
        // (`CArray[CStruct]`) otherwise failed the check against `Any (Proxy)`.
        if !bind_mode && has_explicit_initializer && value.is_proxy_value() {
            value = self.fetch_proxy_for_store(value)?;
            if let Some(top) = self.stack.last_mut() {
                *top = value.clone();
            }
        }
        // A scalar bind declaration (`my Str $x := ...`) is checked here and
        // only here: the name then holds the bound container, whose own
        // constraint governs every later store, so the declaration registers
        // none for its slot (#22306). A Proxy is checked by its FETCH value
        // (once; `Mu` accepts anything without a FETCH, as in rakudo) and
        // stays the container the store installs; a Nil binds only where the
        // type accepts Nil itself.
        if matches!(mode, TypeCheckMode::Binding)
            && var_name.is_some_and(|name| name.starts_with('$'))
        {
            let bound = value.unwrap_varref().clone();
            if bound.is_proxy_value() || bound.is_nil() {
                if bound.is_proxy_value() && base_constraint == "Mu" {
                    return Ok(());
                }
                let check_val = if bound.is_proxy_value() {
                    self.auto_fetch_proxy(&bound)?
                } else {
                    bound
                };
                if !self.type_matches_value_checked(constraint, &check_val)? {
                    return Err(self.type_check_binding_failure(constraint, &check_val));
                }
                return Ok(());
            }
            let held = bound.deref_container();
            if let Some(accepts) = self.coercion_type_binds(base_constraint, &held)? {
                if !accepts {
                    return Err(self.type_check_binding_failure(constraint, &held));
                }
                return Ok(());
            }
        }
        // A *non-lazy* lazy-positional RHS (e.g. a plain `gather` coroutine, whose
        // view is `LazyList`, not `Array`/`Seq`) is reified here so both native and
        // boxed typed arrays check/coerce its elements through the normal eager-list
        // paths below. A single-shot coroutine must be reified exactly once, so
        // replace the stack value too (the later SetLocal reuses it). A *genuinely*
        // lazy list is left untouched: native arrays reject it just below as
        // X::Cannot::Lazy, and boxed arrays keep it lazy (Rakudo checks its
        // elements only when reified at access time).
        if var_name.is_some_and(|name| name.starts_with('@'))
            && let ValueView::LazyList(list) = value.view()
            && !list.is_genuinely_lazy()
        {
            let items = self.force_lazy_list_vm(&list)?;
            value = Value::real_array(items);
            if let Some(top) = self.stack.last_mut() {
                *top = value.clone();
            }
        }
        // A parallel sequence RHS (`.hyper`/`.race`) or a `Slip` bound to a typed
        // array is reified to a real array here so the eager-array element check
        // below inspects each element, instead of type-checking the whole
        // `HyperSeq`/`RaceSeq`/`Slip` against the element type ("expected T, got
        // HyperSeq"). Replace the stack value too so the following SetLocal stores
        // the reified array. Mirrors the `LazyList` reify just above.
        if var_name.is_some_and(|name| name.starts_with('@')) {
            self.read_hyper_seq(&value, crate::value::HyperRead::Iterator)?;
            let reified = match value.view() {
                ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => Some(items.to_vec()),
                // A one-item Slip of an unreifiable lazy list (`|(1..*)`) is
                // stored lazily, as the list itself is (below).
                ValueView::Slip(items)
                    if !crate::vm::vm_array_lazy_tail::is_lazy_array_slip(&items) =>
                {
                    Some(items.to_vec())
                }
                // A finite Range (`my Int @a = 1..7`) is reified here too, so
                // the per-element check further below inspects the actual
                // values. Without this, a finite Range fell through to the
                // sentinel spot-check near the end of this function, which
                // tests the constraint against a fixed endpoint/zero value —
                // wrong for a subset whose `where` clause excludes exactly
                // that sentinel (e.g. `subset DoW of Int where { 0 < $_ < 8
                // }`, from the Date::Utils ecosystem distribution: every
                // element of `1..7` is a valid DoW, but the sentinel `0` is
                // not, so the whole assignment was rejected).
                ValueView::Range(a, b)
                | ValueView::RangeExcl(a, b)
                | ValueView::RangeExclStart(a, b)
                | ValueView::RangeExclBoth(a, b)
                    if b != i64::MAX && a != i64::MIN =>
                {
                    Some(runtime::value_to_list(&value))
                }
                ValueView::GenericRange { end, .. }
                    if !matches!(end.as_ref().view(), ValueView::Num(n) if n.is_infinite())
                        && !matches!(
                            end.as_ref().view(),
                            ValueView::Whatever | ValueView::HyperWhatever
                        ) =>
                {
                    Some(runtime::value_to_list(&value))
                }
                _ => None,
            };
            if let Some(items) = reified {
                value = Value::real_array(items);
                if let Some(top) = self.stack.last_mut() {
                    *top = value.clone();
                }
            }
        }
        // A Buf/Blob assigned to a NATIVE typed array spreads element-wise:
        // `my uint32 @W = $blob32` gives one element per buffer element (rakudo's
        // `array[uint32].STORE` reads the buffer directly). This is specific to
        // native arrays — a boxed `my Int @b = $blob` still sees the Blob as a
        // single element and fails its element type check, as in rakudo.
        // Digest::SHA1's message schedule (`my uint32 @W = $M`) needs this.
        if var_name.is_some_and(|name| name.starts_with('@'))
            && crate::runtime::native_types::is_native_array_element_type(base_constraint)
        {
            let spread = match value.view() {
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if crate::runtime::utils::is_native_elems_class(class_name.as_str()) => {
                    crate::value::value_buf::buf_elems_as_array(
                        &attributes.as_map(),
                        crate::value::ArrayKind::List,
                    )
                }
                _ => None,
            };
            if let Some(list) = spread {
                value = list;
                if let Some(top) = self.stack.last_mut() {
                    *top = value.clone();
                }
            }
        }
        // Lazy values cannot be stored in native typed arrays
        if var_name.is_some_and(|name| name.starts_with('@'))
            && crate::runtime::native_types::is_native_array_element_type(base_constraint)
            && crate::builtins::methods_0arg::is_value_lazy(&value)
        {
            let declared = format!("array[{}]", base_constraint);
            return Err(RuntimeError::typed(
                "X::Cannot::Lazy",
                [
                    (
                        "message".to_string(),
                        Value::str(format!("Cannot store a lazy list onto a {}", declared)),
                    ),
                    ("action".to_string(), Value::str_from("store")),
                ]
                .into_iter()
                .collect(),
            ));
        }
        // A genuinely-lazy list bound to a *boxed* typed array stays lazy; accept it
        // without eager element checking (its elements are checked on reification).
        // So do an unbounded Range (`my Int @t = 1..*`) and a slip of a lazy
        // list (`|(1..*)`): the store makes each the array's lazy tail
        // (ADR-19760), which checks every element it reifies (#20119).
        if var_name.is_some_and(|name| name.starts_with('@'))
            && (matches!(value.view(), ValueView::LazyList(_))
                || runtime::unbounded_range::lazy_list(&value).is_some()
                || matches!(value.view(), ValueView::Slip(items) if crate::vm::vm_array_lazy_tail::is_lazy_array_slip(&items)))
        {
            return Ok(());
        }
        // A `Proxy` among the initializer's elements (`my Str @t = $proxy`, the
        // body values of a `do while` over a NativeCall `CArray`) lands in an
        // element container: it is FETCHed on the way in, before the element
        // type check sees it.
        if var_name.is_some_and(|name| name.starts_with('@')) {
            let has_proxy = match value.view() {
                ValueView::Array(items, _) => items.iter().any(Value::is_proxy_value),
                ValueView::Seq(items) => items.iter().any(Value::is_proxy_value),
                _ => false,
            };
            if has_proxy {
                let sources: Vec<Value> = match value.view() {
                    ValueView::Array(items, _) => items.iter().cloned().collect(),
                    ValueView::Seq(items) => items.to_vec(),
                    _ => Vec::new(),
                };
                let mut fetched = Vec::with_capacity(sources.len());
                for item in sources {
                    fetched.push(self.fetch_proxy_for_store(item)?);
                }
                value = match value.view() {
                    ValueView::Array(_, kind) => Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(fetched)),
                        kind,
                    ),
                    _ => Value::seq(fetched),
                };
                if let Some(top) = self.stack.last_mut() {
                    *top = value.clone();
                }
            }
        }
        if var_name.is_some_and(|name| name.starts_with('@'))
            && let Some(unboxed) = self.native_elements_unboxed(constraint, &value)
        {
            value = unboxed;
            if let Some(top) = self.stack.last_mut() {
                *top = value.clone();
            }
        }
        // `my List @a = $(1, 2)`: a list in an item container is one element.
        if !bind_mode
            && var_name.is_some_and(|name| name.starts_with('@'))
            && matches!(value.view(), ValueView::Array(_, kind) if kind.is_itemized() && !kind.is_shaped())
            && !crate::runtime::native_types::is_native_array_element_type(base_constraint)
            && self.declared_type_matches(constraint, &value)
        {
            return Ok(());
        }
        if var_name.is_some_and(|name| name.starts_with('@'))
            && matches!(value.view(), ValueView::Array(..) | ValueView::Seq(_))
        {
            if !self.array_elements_match_constraint(constraint, &value) {
                return Err(self.typed_array_element_error(
                    var_name,
                    base_constraint,
                    constraint,
                    &value,
                ));
            }
            return Ok(());
        }
        // When the constraint is a container type (List, Array, Positional, Seq, Cool, Any, Mu),
        // an Array value directly satisfies it — do NOT descend into element-level matching.
        // Element-level matching is for declarations like `my Int @x = 1, 2, 3`.
        // Also skip element-level matching for subset types whose base type is a container type
        // (e.g., `subset NumArray of Array where { ... }`).
        // Only an `Array` value consults it, and the subset walk allocates, so
        // it is asked lazily rather than for every scalar declaration.
        let is_container_constraint = || {
            matches!(
                declared_constraint,
                "List" | "Array" | "Positional" | "Seq" | "Cool" | "Any" | "Mu" | "Iterable"
            ) || {
                let ultimate_base = self.types.resolve_subset_base_type(declared_constraint);
                matches!(
                    ultimate_base.as_str(),
                    "List"
                        | "Array"
                        | "Positional"
                        | "Seq"
                        | "Cool"
                        | "Any"
                        | "Mu"
                        | "Iterable"
                        | "Hash"
                        | "Map"
                        | "Pair"
                )
            }
        };
        if let ValueView::Array(..) = value.view()
            && !is_container_constraint()
            // Element-level matching is for `@`-sigil typed arrays (`my Int @a`),
            // whose constraint is the ELEMENT type. A `$`-scalar holding an array
            // (`my Array[Numeric] $x = …`, `my Array[Numeric] constant c .= new`)
            // matches the WHOLE value against the (parameterized) type, not its
            // elements — fall through to the whole-value type check below.
            && !var_name.is_some_and(|n| n.starts_with('$'))
        {
            if !self.array_elements_match_constraint(constraint, &value) {
                return Err(self.typed_array_element_error(
                    var_name,
                    base_constraint,
                    constraint,
                    &value,
                ));
            }
            return Ok(());
        }
        // For finite Range values assigned to typed arrays (my Int @a = ^5),
        // check if the range elements match the element type constraint.
        // Integer ranges always contain Int elements.
        {
            let is_finite_int_range = matches!(
                value.view(),
                ValueView::Range(a, b) | ValueView::RangeExcl(a, b) |
                ValueView::RangeExclStart(a, b) | ValueView::RangeExclBoth(a, b)
                if b != i64::MAX && a != i64::MIN
            );
            let is_finite_generic_range = matches!(
                value.view(),
                ValueView::GenericRange { end, .. }
                if !matches!(end.as_ref().view(), ValueView::Num(n) if n.is_infinite())
                    && !matches!(end.as_ref().view(), ValueView::Whatever | ValueView::HyperWhatever)
            );
            let range_ok = if is_finite_int_range {
                loan_env!(self, type_matches_value(constraint, &Value::int(0)))
            } else if is_finite_generic_range {
                match value.view() {
                    ValueView::GenericRange { start, end, .. } => {
                        self.type_matches_value(constraint, start)
                            && self.type_matches_value(constraint, end)
                    }
                    _ => false,
                }
            } else {
                false
            };
            if range_ok {
                return Ok(());
            }
            // Infinite ranges and non-matching types fall through to normal check
        }
        // `our Int:D ($a, $b)` reads the package symbol back, which holds the
        // type object until a value is assigned.
        if !bind_mode
            && !has_explicit_initializer
            && matches!(value.view(), ValueView::Package(_))
            && self.is_definite_constraint(constraint)
        {
            return Ok(());
        }
        // A hash or a set given to an array is its list of Pairs, which are
        // checked as they are stored (`my Pair @a = {a => 1}`).
        if !bind_mode
            && var_name.is_some_and(|name| name.starts_with('@'))
            && matches!(
                value.view(),
                ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
            && !crate::runtime::native_types::is_native_array_element_type(base_constraint)
        {
            return Ok(());
        }
        if value.is_nil() && self.constraint_refuses_nil(constraint) {
            if has_explicit_initializer {
                // The declaration DID write an initializer expression — it just
                // evaluated to Nil at runtime (`my Int:D $i = f()` where `f`
                // returns `Nil`). That is a genuine failing assignment, not a
                // missing one: rakudo raises X::TypeCheck::Assignment here, the
                // same error a later `$i = Nil` reassignment gets.
                let nominal = loan_env!(self, nominal_type_object_name_for_constraint(constraint));
                let reset_value = Value::package(Symbol::intern(&nominal));
                return Err(self.type_check_assignment_failure(
                    var_name.unwrap_or("variable"),
                    constraint,
                    &reset_value,
                ));
            }
            // A subset (named or anon-from-`where`) whose base is `:D` does not
            // require an initializer — only an explicit `:D` smiley on the declared
            // type does. Only raise MissingInitializer when one is truly required;
            // otherwise the Nil (type-object) default is allowed at declaration.
            if self.constraint_requires_initializer(constraint) {
                return Err(RuntimeError::missing_initializer(constraint));
            }
            return Ok(());
        }
        // Native integer type check: validate value is an integer in range.
        // Native types cannot hold Nil/type objects — reject them.
        // A user subset spelled like a native type shadows it (#12359).
        let shadowed_by_subset = self.types.constraint_is_user_subset(base_constraint);
        // A definite native type (`my int:D $n = 3`) takes no value at all:
        // what is assigned is a boxed `Int`/`Num`/`Str`, which is not the
        // `int:D` of the declaration (rakudo's RakuAST frontend, the oracle,
        // reports "expected int:D but got Int (3)"). A native *parameter* of
        // that type binds the value unboxed, so only the declaration is
        // refused here.
        if !bind_mode
            && has_explicit_initializer
            && !shadowed_by_subset
            && !value.is_nil()
            && crate::runtime::types::strip_type_smiley(constraint).1 == Some(":D")
            && (crate::runtime::native_types::is_native_int_type(base_constraint)
                || matches!(base_constraint, "num" | "num32" | "num64" | "str"))
        {
            return Err(self.typecheck_assignment_failure(constraint, &value, var_name));
        }
        // `my MyByte $x;` where `MyByte` is a constant alias of a native type the
        // compiler could not resolve (one imported from a module): the
        // declaration has no initializer, so there is nothing to unbox.
        if value.is_nil()
            && !has_explicit_initializer
            && !shadowed_by_subset
            && crate::runtime::native_types::is_native_int_type(base_constraint)
        {
            return Ok(());
        }
        // A native slot takes the value unboxed (`<3>` is 3 in an `int` and "3"
        // in a `str`), wrapped or narrowed to its width, and refuses a value
        // that holds another kind (#23382).
        //
        // A native `num32` narrows to IEEE-754 single precision here, at the
        // declaration, and not just later when something happens to coerce it:
        // both the statement form (`my num32 $x = …;`) and the expression one
        // (`f((my num32 $x = …))`) compile through this op, and the
        // SetLocal/SetGlobal store paths only cover the first. `CBOR::Simple`'s
        // float encoder decides "can this Num shrink to a 4-byte CBOR float?"
        // by writing into a `num32` temporary and comparing.
        let probe = bind_mode.then(|| value.unwrap_varref().deref_container());
        let source = probe.as_ref().unwrap_or(&value);
        if let Some(stored) = self.types.native_store_value(base_constraint, source) {
            let stored = stored?;
            if !bind_mode {
                *self.stack.last_mut().unwrap() = stored;
            }
            return Ok(());
        }
        // The known-type arm's verdict, reused by the general check below so
        // a known constraint is matched once, not twice (#11467; a subset's
        // `where` block shadowing the name would also have run twice).
        let mut known_matched: Option<bool> = None;
        // Why a subset rejected the value, if its `where` failed by throwing.
        let mut why = None;
        if runtime::is_known_type_constraint(base_constraint) {
            // A `:=` source is a VarRef/container wrapper; the constraint
            // applies to the value it carries (`my Positional[Int] $z := $x`).
            let probe = if bind_mode && value.is_varref() {
                value.unwrap_varref().deref_container()
            } else {
                value.clone()
            };
            let matched =
                !value.is_nil() && self.type_matches_value_why(constraint, &probe, &mut why);
            known_matched = Some(matched);
            if matched {
                self.decl_typechecked_context().set(true);
            }
            if !value.is_nil() && !matched {
                // A subset `where { … or fail "msg" }` that failed by throwing
                // surfaces its own exception (custom message) rather than the
                // generic type-check error.
                if let Some(fail) = why.take() {
                    return Err(*fail);
                }
                if base_constraint == "Int"
                    && matches!(value.view(), ValueView::Num(f) if f.is_nan() || f.is_infinite())
                {
                    let mut attrs = ValueMap::default();
                    attrs.insert("value".to_string(), value.clone());
                    attrs.insert(
                        "vartype".to_string(),
                        Value::package(Symbol::intern(base_constraint)),
                    );
                    let desc = if matches!(value.view(), ValueView::Num(f) if f.is_nan()) {
                        "Cannot convert NaN to Int"
                    } else {
                        "Cannot assign a literal of type Num (Inf) to a variable of type Int"
                    };
                    attrs.insert("message".to_string(), Value::str(desc.to_string()));
                    return Err(RuntimeError::typed("X::Syntax::Number::LiteralType", attrs));
                }
                if bind_mode {
                    return Err(if parameter_mode {
                        self.typecheck_binding_parameter_failure(
                            var_name.unwrap_or(""),
                            base_constraint,
                            &value,
                        )
                    } else {
                        // `Int:D`, not `Int`: the smiley may be what refused.
                        let whole = var_name.is_some_and(|name| name.starts_with('$'));
                        let expected = if whole { constraint } else { base_constraint };
                        self.type_check_binding_failure(expected, &value)
                    });
                }
                let coerced = match base_constraint {
                    "Str" => Some(Value::str(crate::runtime::utils::coerce_to_str(&value))),
                    _ => None,
                };
                if let Some(new_val) = coerced {
                    *self.stack.last_mut().unwrap() = new_val;
                } else {
                    // A typed array's constraint is its ELEMENT type: a lone
                    // initializer value is its one element (`my Int @a = "x"`).
                    if var_name.is_some_and(|name| name.starts_with('@')) {
                        return Err(self.typed_array_element_error(
                            var_name,
                            base_constraint,
                            constraint,
                            &value,
                        ));
                    }
                    return Err(if let Some(var_name) = var_name {
                        self.type_check_assignment_failure(var_name, constraint, &value)
                    } else {
                        self.typecheck_assignment_failure(constraint, &value, None)
                    });
                }
            }
        } else if (!self.has_type(declared_constraint)
            // A module's own type is a declared type only where that module
            // is merged (ADR-11136).
            || self.module_name_hidden_here(declared_constraint))
            && !is_core_raku_type(declared_constraint)
            && !crate::known_types::is_known_type_constraint(declared_constraint)
            && !crate::known_compound_types::is_known_compound_type(declared_constraint)
            && !crate::runtime::undeclared_decl_type::is_setting_only_type(declared_constraint)
            // `CORE::Int` names the setting's type, `CORE::Foo` the registered
            // type a lexical `Foo` hides.
            && !declared_constraint.strip_prefix("CORE::").is_some_and(|own| {
                crate::known_types::is_known_type_constraint(own) || self.has_type_direct(own)
            })
            // A RakuAST node class is a type object, not a registered class
            // (ADR-0011): `my RakuAST::Name $n` is checked like a parameter
            // of that type, by the general match below.
            && !crate::rakuast::is_registered_type_object(declared_constraint)
            // A type the running package declares: a module routine's `EVAL`
            // of `class Foo {...}; my Foo $x`, whose bare `Foo` binding is
            // not in that routine's view of the env (ADR-12529).
            && self
                .resolve_type_in_current_package(declared_constraint)
                .is_none()
            && !loan_env!(self, has_type_capture_binding(declared_constraint))
            // A role body statement runs under the composing class's package,
            // but its short type names (`my Level $x` with `enum Level` in the
            // class enclosing the role) resolve through the role's own chain.
            && !self.lexicals.nested_capture_owners.last().is_some_and(|owner| {
                let resolved = self
                    .resolve_type_name_for_owner(owner.as_str(), declared_constraint.to_string());
                resolved != declared_constraint && self.has_type_direct(&resolved)
            })
        {
            // A constant or an enum value as the type (`constant K = 5; my K
            // $x`) is no type object to start from, and an assignment refuses
            // every value.
            let value_type = (!var_name.is_some_and(|n| n.starts_with(['@', '%'])))
                .then(|| self.declared_value_constraint(declared_constraint))
                .flatten();
            if let Some((_, nominal)) = value_type {
                if value.is_nil() && !has_explicit_initializer {
                    return Err(RuntimeError::missing_initializer(&nominal));
                }
                if !bind_mode {
                    return Err(self.typecheck_assignment_failure(
                        declared_constraint,
                        &value,
                        var_name,
                    ));
                }
            }
            // Check if this is a suppressed nested class name that can be resolved
            else if self.resolve_suppressed_type(declared_constraint).is_none() {
                // A `package`/`module` declared with this name exists but is not
                // type-like enough to constrain a variable (only `class`/`role`/
                // `enum`/`subset` are): throw X::Syntax::Variable::BadType, not the
                // generic "not declared" error.
                if self.is_declared_package(declared_constraint) {
                    // A lexical package is bound to its storage name
                    // (`Name\0<decl_id>`); the program spelled the name.
                    let constraint = crate::value::user_facing_type_name(constraint);
                    let msg = format!(
                        "Package '{}' is insufficiently type-like to qualify a variable.  Did you mean 'class'?",
                        constraint
                    );
                    let mut attrs = ValueMap::default();
                    attrs.insert("type".to_string(), Value::str(constraint.to_string()));
                    attrs.insert("message".to_string(), Value::str(msg));
                    return Err(RuntimeError::typed("X::Syntax::Variable::BadType", attrs));
                }
                // An unknown type that the compile-time check could not judge
                // (a unit whose imports it cannot see): the same error, late.
                return Err(self
                    .types
                    .undeclared_declaration_type(constraint, "my", &[]));
            }
        }
        let matched = match known_matched {
            Some(matched) => matched,
            None => {
                // A bind source is a VarRef/container wrapper; a subset or a
                // user type constrains the value it carries
                // (`my UInt \x = $o`), as in the known-type arm above.
                let probe = if bind_mode && value.is_varref() {
                    value.unwrap_varref().deref_container()
                } else {
                    value.clone()
                };
                !value.is_nil() && self.type_matches_value_why(constraint, &probe, &mut why)
            }
        };
        if matched {
            self.decl_typechecked_context().set(true);
        }
        if !value.is_nil() && !matched && !self.is_container_subclass(constraint) {
            // A subset `where { … or fail "msg" }` that failed by throwing surfaces
            // its own exception (custom message), not the generic type-check error.
            if let Some(fail) = why.take() {
                return Err(*fail);
            }
            // A generic type capture (`sub c(::T $x, ...) { my T $zz = ... }`)
            // is checked against the type `::T` was BOUND to, so the error has
            // to name that type too: rakudo says "expected Int but got Str",
            // not "expected T". `resolved_type_capture_name` is the same
            // resolution the check above performs internally, and it returns
            // the constraint unchanged when no capture of that name is bound.
            let reported = self.resolved_type_capture_name(constraint);
            if bind_mode {
                return Err(if parameter_mode {
                    self.typecheck_binding_parameter_failure(
                        var_name.unwrap_or(""),
                        &reported,
                        &value,
                    )
                } else {
                    self.type_check_binding_failure(&reported, &value)
                });
            }
            // A typed array's constraint is its ELEMENT type: a lone value
            // initializing it (`my Int @a = "x"`) becomes its one element, and
            // the refusal is the element's ("for an element of @a").
            if var_name.is_some_and(|name| name.starts_with('@')) {
                return Err(self.typed_array_element_error(
                    var_name,
                    base_constraint,
                    &reported,
                    &value,
                ));
            }
            return Err(self.typecheck_assignment_failure(&reported, &value, var_name));
        }
        // The elements of an `@` variable are converted as they are stored.
        if !value.is_nil() && !var_name.is_some_and(|name| name.starts_with('@')) {
            let coerced = loan_env!(
                self,
                try_coerce_value_for_constraint(constraint, value.clone())
            )?;
            // A coercion built another container: the variable holds that one,
            // not the one its initializer names (`my Array[Int]() $x = @o`).
            if self.array_share_source_pending()
                && !crate::value::identity::same_aggregate_node(
                    value.deref_container().descalarize(),
                    coerced.deref_container().descalarize(),
                )
            {
                self.array_share_source().set(None);
            }
            *self.stack.last_mut().unwrap() = coerced;
        }
        Ok(())
    }

    /// The common declaration check — a `$` scalar typed with a plain,
    /// unshadowed, non-native builtin name (`my Str $c = "a"`) or a plain
    /// registered user class or role (`my Tag $t`), receiving a value that
    /// matches it or a Nil — answered without the general check's
    /// preamble. Returns `Ok(true)` when it settled the check, `Ok(false)` to
    /// hand it to the general path (which then re-derives everything).
    ///
    /// For such a constraint the general path does exactly this once the value
    /// matches: no alias to resolve (the name is a known type), no element
    /// check (not an `@`/`%` variable), no native-width validation, no
    /// definiteness error (the value is not `Nil`), then the match, the
    /// "already type-checked" mark for the store, and the coercion step. A
    /// value that does not match falls back, so every error is still raised
    /// by the general path. Every `value.view()` of the preamble it skips
    /// costs a refcount round trip on a `Str` (#11467).
    // Cost: O(1) on a memo hit, plus the match itself.
    /// The native counterpart of [`Self::type_check_plain_scalar_fast`]: a
    /// plain `int`/`int64`/`str`/`num`/`num64` scalar declaration whose value
    /// already carries exactly that tag. The general path validates the width
    /// (a `BigInt` or a narrower type could fail) and returns without vouching;
    /// for these constraints and an `Int`/`Str`/`Num` payload there is nothing
    /// to validate, so the check is the tag test (#12151). Anything else,
    /// including every mismatch, falls to the general path and its errors.
    // Cost: O(1) on a memo hit.
    ///
    /// A `Bool` stored into an `int`/`int64` (`my int $hit = $a < $b`, the
    /// shape of every native flag computed in a loop) is the general path's
    /// unboxing to `0`/`1` (`Bool` is an `Int` enum), done here in place.
    fn type_check_native_scalar_fast(
        &mut self,
        code: &CompiledCode,
        tc_idx: u32,
        var_name: Option<&str>,
    ) -> bool {
        if !var_name.is_some_and(|n| n.starts_with('$')) {
            return false;
        }
        let constraint = crate::vm::vm_value_helpers::const_str(code, tc_idx);
        let Some(value) = self.stack.last() else {
            return false;
        };
        let unboxed_bool = match (constraint, value.view()) {
            ("int" | "int64", ValueView::Bool(b)) => Some(Value::int(i64::from(b))),
            ("int" | "int64", ValueView::Int(_))
            | ("str", ValueView::Str(_))
            | ("num" | "num64", ValueView::Num(_)) => None,
            _ => return false,
        };
        if !(self.types.subsets_keep_core_names()
            && self.type_decl_constraint_is_plain_builtin(code, tc_idx, constraint))
        {
            return false;
        }
        if let Some(int) = unboxed_bool
            && let Some(top) = self.stack.last_mut()
        {
            *top = int;
        }
        true
    }

    /// Whether a variable declared with the coercion type `constraint` binds to
    /// `held`: a bind converts nothing, so it takes a value of the target or of
    /// the source type as it is. `None` for a type that is no coercion type.
    // Cost: two type matches, three for a subset of a coercion type.
    pub(super) fn coercion_type_binds(
        &mut self,
        constraint: &str,
        held: &Value,
    ) -> Result<Option<bool>, RuntimeError> {
        let Some(coercion) = self.types.coercion_of(constraint) else {
            return Ok(None);
        };
        let Some((target, source)) = crate::type_smiley::split_coercion(&coercion) else {
            return Ok(None);
        };
        let source = if source.is_empty() { "Any" } else { source };
        // A subset of a coercion type (`subset C of Int() where ...`) has a
        // clause of its own.
        let is_subset = coercion != constraint;
        Ok(Some(
            (self.type_matches_value_checked(target, held)?
                || self.type_matches_value_checked(source, held)?)
                && (!is_subset || self.type_matches_value_checked(constraint, held)?),
        ))
    }

    /// `my Str $x := @a[$i]` (#17874): a scalar bound to a value (or a
    /// container holding one) of exactly the plain builtin type the
    /// declaration names passes the binding check with nothing to coerce.
    /// Anything else -- another constraint, a subtype, a Proxy, a shadowed
    /// type name -- is left to the full check.
    // Cost: O(1) (the plain-builtin answer is memoized per site).
    fn type_check_bind_builtin_exact(
        &mut self,
        code: &CompiledCode,
        tc_idx: u32,
        var_name: Option<&str>,
    ) -> bool {
        if !var_name.is_some_and(|n| n.starts_with('$')) {
            return false;
        }
        let constraint = crate::vm::vm_value_helpers::const_str(code, tc_idx);
        let Some(top) = self.stack.last() else {
            return false;
        };
        let value = top.unwrap_varref().deref_container();
        super::vm_var_assign_set_local::builtin_value_type_exact_named(constraint, &value)
            && self.type_decl_constraint_is_plain_builtin(code, tc_idx, constraint)
    }

    fn type_check_plain_scalar_fast(
        &mut self,
        code: &CompiledCode,
        tc_idx: u32,
        var_name: Option<&str>,
        feeds_decl_store: bool,
    ) -> Result<bool, RuntimeError> {
        let constraint = crate::vm::vm_value_helpers::const_str(code, tc_idx);
        if !var_name.is_some_and(|n| n.starts_with('$')) {
            return Ok(false);
        }
        // `env_checked`: the user-type answer already asked whether an env
        // binding renames the spelling.
        let (plain, env_checked) =
            if self.type_decl_constraint_is_plain_builtin(code, tc_idx, constraint) {
                let non_native = !crate::runtime::native_types::is_native_int_type(constraint)
                    && !matches!(constraint, "num" | "num32" | "num64" | "str");
                (non_native, false)
            } else {
                // A registered user class or role, which the general path
                // checks for visibility (ADR-11136) before matching: a
                // module's type that is not merged here is refused there, so
                // it is left to it.
                let user = self.type_decl_constraint_is_plain_user_type(code, tc_idx, constraint)
                    && !self.module_name_hidden_here(constraint);
                (user, true)
            };
        if !plain {
            return Ok(false);
        }
        let Some(value) = self.stack.last() else {
            return Ok(false);
        };
        if value.is_nil() {
            // A Nil for a plain, non-definite, non-native constraint passes
            // the general path untouched -- nothing to match, coerce or
            // vouch for; the store resets the variable to its type object.
            // When that store is the very next op, the reset is done here,
            // from the site's own constant: the store then finds a vouched
            // type object instead of deriving the same one by name.
            if feeds_decl_store
                && constraint != "Nil"
                && var_name.is_some_and(|n| self.var_default(&n[1..]).is_none())
                && (env_checked || !self.decl_type_name_rebound_in_env(code.const_sym(tc_idx)))
            {
                let seed = Value::package(code.const_sym(tc_idx));
                if let Some(top) = self.stack.last_mut() {
                    *top = seed;
                }
                self.decl_typechecked_context().set(true);
            }
            return Ok(true);
        }
        // An instance of exactly the class a plain user constraint names (the
        // spelling resolves to itself here, `env_checked`) is of that type:
        // no admission, memo key or coercion applies to a plain class name.
        // A class whose metaclass configures its type check keeps the full
        // match, as does every other value (#21148 follow-up).
        if env_checked
            && let ValueView::Instance { class_name, .. } = value.view()
            && class_name == code.const_sym(tc_idx)
            && self.types.class_type_checks.is_empty()
        {
            self.decl_typechecked_context().set(true);
            return Ok(true);
        }
        let value = value.clone();
        if !self.type_matches_value(constraint, &value) {
            return Ok(false);
        }
        self.decl_typechecked_context().set(true);
        let coerced = loan_env!(self, try_coerce_value_for_constraint(constraint, value))?;
        *self.stack.last_mut().unwrap() = coerced;
        Ok(true)
    }

    pub(super) fn exec_indirect_type_lookup_op(
        &mut self,
        code: &CompiledCode,
        types_idx: Option<u32>,
    ) {
        let name_val = self.stack.pop().unwrap_or(Value::NIL);
        let mut name = name_val.to_string_value();
        if let Some(idx) = types_idx
            && let ValueView::Array(types, ..) = code.constants[idx as usize].view()
        {
            // `Dir::In` is the `In` of the `Dir` the code sees.
            let head = crate::qualified::outermost_package(crate::symbol::Symbol::intern(&name))
                .map(|head| head.as_str().to_string())
                .unwrap_or_default();
            let member = name.get(head.len() + 2..);
            let mut known = types.as_chunks::<2>().0.iter();
            let registered = known
                .find(|pair| pair[0].as_str() == Some(head.as_str()))
                .map(|[_, registered]| registered.to_string_value());
            let registered = match (registered, member) {
                (Some(owner), Some(member)) => {
                    Some(crate::qualified::qualified_text(&owner, member).to_string())
                }
                (registered, _) => registered,
            };
            if let Some(registered) = registered {
                if self.has_type_direct(&registered) {
                    self.stack
                        .push(Value::package(crate::symbol::Symbol::intern(&registered)));
                    return;
                }
                if member.is_none()
                    && let Some(key) = self.written_enum_key_value(&registered)
                {
                    self.stack.push(key);
                    return;
                }
            }
        }
        // `::('DYNAMIC::$*x')` is `::('$*x')`.
        if super::vm_misc_codevar::dynamic_variable_name("", &name).is_some() {
            name.drain(.."DYNAMIC::".len());
        }
        self.materialize_pending_for_indirect(&name);
        self.stack
            .push(loan_env!(self, resolve_source_indirect_type_name(&name)));
    }

    /// A qualified constraint written relative to the enclosing package
    /// (`my Globber::Match $m` inside `class IO::Glob`, where the type is
    /// `IO::Glob::Globber::Match`) that does not name a type on its own.
    /// An unqualified name resolves elsewhere, except one a `my` package
    /// declares ([`Self::type_of_lexical_package`]).
    // Cost: O(d), d = package nesting depth (memoized ancestor walk).
    fn package_relative_type(&self, base: &str) -> Option<String> {
        if !crate::qualified::is_qualified(crate::symbol::Symbol::intern(base)) {
            return self.type_of_lexical_package(base);
        }
        if self.has_type(base) {
            return None;
        }
        self.resolve_type_in_current_package(base)
            .filter(|resolved| resolved != base && self.has_type(resolved))
    }

    /// Check the value on top of the stack against the `&` variable `name` it
    /// is about to be stored into, and turn an assigned `Nil` into what the
    /// variable resets to: its default, else its type (#23303).
    // Cost: O(1).
    pub(super) fn check_code_var_value(
        &mut self,
        name: &str,
        store: CodeVarStore,
    ) -> Result<(), RuntimeError> {
        if let Some(attr) = name.strip_prefix("&!") {
            return self.check_code_attr_value(attr);
        }
        let Some(top) = self.stack.last() else {
            return Ok(());
        };
        let value = match top.view() {
            ValueView::VarRef { value, .. } => value.deref_container(),
            _ => top.deref_container(),
        };
        // A `Proxy` answers for itself when it is read.
        if matches!(
            value.view(),
            ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::Proxy { .. }
        ) {
            return Ok(());
        }
        // The store checks a variable that has a type of its own.
        if store != CodeVarStore::Constant && self.var_type_constraint(name).is_some() {
            return Ok(());
        }
        if value.is_nil() && store == CodeVarStore::Assign {
            let reset = self
                .var_default(name)
                .cloned()
                .unwrap_or_else(|| Value::package(crate::sym!("Callable")));
            if let Some(top) = self.stack.last_mut() {
                *top = reset;
            }
            return Ok(());
        }
        if self.type_matches_value("Callable", &value) {
            return Ok(());
        }
        Err(match store {
            CodeVarStore::Assign => self.type_check_assignment_failure(name, "Callable", &value),
            CodeVarStore::Bind => self.type_check_binding_failure("Callable", &value),
            CodeVarStore::Constant => self.type_check_constant_failure(name, "Callable", &value),
        })
    }

    /// [`Self::check_code_var_value`] for `&!attr = VALUE` in a method.
    // Cost: O(d), d = classes in the MRO (the type lookup).
    fn check_code_attr_value(&mut self, attr: &str) -> Result<(), RuntimeError> {
        let Some(invocant) = self.get_env_self() else {
            return Ok(());
        };
        let ValueView::Instance { class_name, .. } = invocant.view() else {
            return Ok(());
        };
        let Some(value) = self.stack.pop() else {
            return Ok(());
        };
        let class_name = class_name.as_str();
        let value = self.attr_store_nil_default(class_name, attr, '&', value);
        let value = self.check_attr_store_type(class_name, attr, '&', value)?;
        self.stack.push(value);
        Ok(())
    }
}
