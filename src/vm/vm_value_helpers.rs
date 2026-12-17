use super::*;
use crate::binding_desc::DeclaredConstraint;
use crate::symbol::Symbol;

impl Interpreter {
    pub(super) fn const_str(code: &CompiledCode, idx: u32) -> &str {
        match code.constants[idx as usize].as_str() {
            Some(s) => s,
            None => unreachable!("expected string constant"),
        }
    }

    /// Index the current `$/` for a positional capture variable (`$0`, `$1`, ...)
    /// when no digit env key exists (i.e. `$/` was bound/assigned directly rather
    /// than set by a match). Mirrors Raku's `$N == $/[N]`: an Array indexes
    /// positionally, and any non-Match scalar self-indexes (`.[0]` is the value,
    /// `.[N>0]` is Nil). A Match a match exported as digit keys is answered by
    /// those keys, but a frame that reads the `$/` it shares with its scope
    /// (`env::routine_owned`) does not see the keys of the frame that matched:
    /// it indexes the Match's positional captures. Other instances are Nil.
    pub(super) fn bound_slash_positional(slash: &Value, i: usize) -> Value {
        slash.with_deref(|v| match v.view() {
            ValueView::Array(data, _) => data.get(i).cloned().unwrap_or(Value::NIL),
            // `$/` bound to a Capture (`$/ = \(7)`) indexes its positionals.
            ValueView::Capture { positional, .. } => {
                positional.get(i).cloned().unwrap_or(Value::NIL)
            }
            // An `is Capture` object (EEL's `$/ = self`) indexes the Capture it
            // carries (`native_base::CAPTURE_PAYLOAD`).
            ValueView::Instance { attributes, .. }
                if attributes
                    .as_map()
                    .contains_key(crate::builtins::native_base::CAPTURE_PAYLOAD) =>
            {
                attributes
                    .as_map()
                    .get(crate::builtins::native_base::CAPTURE_PAYLOAD)
                    .and_then(|c| match c.view() {
                        ValueView::Capture { positional, .. } => positional.get(i).cloned(),
                        _ => None,
                    })
                    .unwrap_or(Value::NIL)
            }
            ValueView::Instance { .. } => v
                .match_list()
                .and_then(|list| match list.view() {
                    ValueView::Array(items, _) => items.get(i).cloned(),
                    _ => None,
                })
                .unwrap_or(Value::NIL),
            _ => {
                if i == 0 {
                    v.clone()
                } else {
                    Value::NIL
                }
            }
        })
    }

    pub(crate) fn string_succ(s: &str) -> String {
        crate::value::str_increment::string_succ(s)
    }

    /// `$x++`'s new value: `.succ` (`builtins::value_succ`, ADR-0118), with
    /// 1 for a value it does not handle.
    pub(super) fn increment_value(value: &Value) -> Value {
        crate::builtins::value_succ(value).unwrap_or_else(|| Value::int(1))
    }

    pub(crate) fn normalize_incdec_source(value: Value) -> Value {
        match value.view() {
            ValueView::Nil => return Value::int(0),
            ValueView::Package(name) => {
                return match name.resolve().as_str() {
                    "Num" | "num" => Value::num(0.0),
                    "Rat" => crate::value::make_rat(0, 1),
                    "Complex" => Value::complex(0.0, 0.0),
                    "Bool" => Value::FALSE,
                    _ => Value::int(0),
                };
            }
            _ => {}
        }
        value
    }

    /// The value an undefined `++`/`--` target starts from, given the declared
    /// type of the container it lives in. Raku's `postfix:<++>` is `.=succ` on
    /// the *current* value, and for an uninitialized slot that value is the
    /// declared type's own zero — `Bool` increments to `True`, not to `Int` 1.
    /// A definiteness/coercion smiley (`Bool:D`) names the same base type, so
    /// it is stripped before the lookup.
    pub(crate) fn incdec_seed_for_constraint(constraint: &str) -> Value {
        let base = match constraint.find(':') {
            Some(i) if matches!(&constraint[i..], ":D" | ":U" | ":_") => &constraint[..i],
            _ => constraint,
        };
        match base {
            "Num" | "num" => Value::num(0.0),
            "Rat" => crate::value::make_rat(0, 1),
            "Complex" => Value::complex(0.0, 0.0),
            "Bool" => Value::FALSE,
            _ => Value::int(0),
        }
    }

    /// Like normalize_incdec_source, but also checks the variable's type
    /// constraint when the value is Nil. This ensures that e.g. `my Num $v; ++$v`
    /// starts from Num(0.0) rather than Int(0).
    pub(crate) fn normalize_incdec_source_with_type(
        &mut self,
        var_name: &str,
        value: Value,
    ) -> Value {
        self.normalize_incdec_source_with_type_for(var_name, None, value)
    }

    /// [`Self::normalize_incdec_source_with_type`] for a caller that already
    /// holds `var_name`'s interned form. See [`Self::maybe_wrap_native_int`].
    pub(crate) fn normalize_incdec_source_with_type_for(
        &mut self,
        var_name: &str,
        name_sym: Option<Symbol>,
        value: Value,
    ) -> Value {
        if value.is_nil() {
            if let Some(tc) = loan_env!(self, var_type_constraint_for(var_name, name_sym)) {
                Self::incdec_seed_for_constraint(&tc)
            } else {
                Value::int(0)
            }
        } else {
            Self::normalize_incdec_source(value)
        }
    }

    /// `$x--`'s new value: `.pred` (`builtins::value_pred`, ADR-0118), with
    /// -1 for a value it does not handle.
    pub(crate) fn decrement_value(value: &Value) -> Value {
        crate::builtins::value_pred(value).unwrap_or_else(|| Value::int(-1))
    }

    pub(super) fn strict_undeclared_error(&self, name: &str) -> RuntimeError {
        let suggestion = if name.is_empty() {
            String::new()
        } else {
            let mut chars = name.chars();
            let first = chars.next().unwrap().to_uppercase().collect::<String>();
            format!("{}{}", first, chars.as_str())
        };
        let var_name = if name.starts_with('$')
            || name.starts_with('@')
            || name.starts_with('%')
            || name.starts_with('&')
        {
            name.to_string()
        } else {
            format!("${name}")
        };
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("variable".to_string(), Value::str(var_name.clone()));
        attrs.insert("suggestions".to_string(), Value::str(suggestion.clone()));
        attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "Variable '{}' is not declared. Did you mean '{}'?",
                var_name, suggestion
            )),
        );
        let ex = Value::make_instance(Symbol::intern("X::Undeclared"), attrs);
        let mut err = RuntimeError::new(format!(
            "X::Undeclared: Variable '{}' is not declared. Did you mean '{}'?",
            var_name, suggestion
        ));
        err.exception = Some(Box::new(ex));
        err
    }

    /// True when a `GetGlobal` read of `name` that resolved through none of
    /// the real stores (env, unit/package/module lexicals, `our`-vars,
    /// per-call state, ...) should still NOT be reported as undeclared by
    /// `use strict`, because it is one of several pseudo-variable / dynamic-
    /// scope shapes `GetGlobal` also carries that are not ordinary lexicals:
    ///
    /// - `*`-prefixed dynamic variables (`$*FOO`): an undeclared dynamic var
    ///   is a *runtime* "Dynamic variable ... not found" error in real Raku,
    ///   raised unconditionally (not gated by `use strict`) by a mechanism
    ///   mutsu does not implement yet (see the read-side ticket this
    ///   exemption came from) — `use strict` must not invent a different
    ///   error for the same case.
    /// - `?`-prefixed compile-time pseudo vars (`$?CLASS`, `$?FILE`, ...):
    ///   these are validated by a separate compile-time mechanism in real
    ///   Raku (also unconditional, not `use strict`-gated); out of scope
    ///   here.
    /// - Internal compiler temporaries (leading `__`), mirroring the
    ///   `SetGlobal` write-side check.
    /// - Fully-qualified names (containing `::`), mirroring the `SetGlobal`
    ///   write-side check.
    /// - Bare `$!` / `$/` (the exception/match magic vars with no twigil
    ///   attached) and pure-digit names (`$0`, `$1`, ... positional
    ///   captures): all legitimately read as Nil when unset, in both raku
    ///   and mutsu, regardless of `use strict`.
    pub(super) fn strict_read_exempt(name: &str) -> bool {
        name.is_empty()
            || name.starts_with('*')
            || name.starts_with('?')
            || name.starts_with("__")
            || crate::qualified::is_qualified(Symbol::intern(name))
            || name == "!"
            || name == "/"
            || name.bytes().all(|b| b.is_ascii_digit())
    }

    /// Check if a bare word is a pseudo-package name (MY, OUTER, CORE, etc.)
    pub(crate) fn is_pseudo_package_bare(name: &str) -> bool {
        crate::runtime::Interpreter::is_pseudo_package_name(name)
    }

    pub(crate) fn is_builtin_type(name: &str) -> bool {
        matches!(
            name,
            "Hash"
                | "Array"
                | "Int"
                | "Num"
                | "Rat"
                | "FatRat"
                | "Complex"
                | "Str"
                | "Bool"
                | "Pair"
                | "Map"
                | "QuantHash"
                | "Set"
                | "Bag"
                | "Mix"
                | "List"
                | "Seq"
                | "HyperSeq"
                | "RaceSeq"
                | "Range"
                | "Any"
                | "Mu"
                | "Cool"
                | "Real"
                | "Numeric"
                | "Rational"
                | "Stringy"
                | "Positional"
                | "Associative"
                | "Enumeration"
                | "Failure"
                | "Exception"
                | "Order"
                | "Unicode"
                | "Uni"
                | "NFC"
                | "NFD"
                | "NFKC"
                | "NFKD"
                | "Version"
                | "Nil"
                | "Regex"
                | "Block"
                | "Routine"
                | "Sub"
                | "Callable"
                | "Method"
                | "IO"
                | "Proc"
                | "Slip"
                | "Duration"
                | "Date"
                | "DateTime"
                | "Dateish"
                | "ObjAt"
                | "ValueObjAt"
                | "Code"
                | "Capture"
                | "Junction"
                | "Match"
                | "NQPMatchRole"
                | "Signature"
                | "Parameter"
                | "WhateverCode"
                | "HyperWhatever"
                | "Stash"
                | "PseudoStash"
                | "StrDistance"
                | "Scalar"
                | "SetHash"
                | "BagHash"
                | "MixHash"
                | "Setty"
                | "Baggy"
                | "Mixy"
                | "Grammar"
                | "Submethod"
                | "Label"
                | "Lock"
                | "Semaphore"
                | "Whatever"
                | "Format"
                | "Formatter"
                | "Formatter::Syntax"
                | "Instant"
                | "Buf"
                | "Blob"
                | "blob8"
                | "buf8"
                | "blob16"
                | "buf16"
                | "blob32"
                | "buf32"
                | "blob64"
                | "buf64"
                | "Endian"
                | "Kernel"
                | "CX::Warn"
                | "CX::Return"
                | "X::AdHoc"
                | "CompUnit"
                | "CompUnit::Handle"
                | "CompUnit::DependencySpecification"
                | "CompUnit::Repository"
                | "CompUnit::Repository::FileSystem"
                | "CompUnit::Repository::Installation"
                | "CompUnit::RepositoryRegistry"
                | "Distribution"
                | "Distribution::Hash"
                | "CompUnit::Repository::Distribution"
                | "CompUnit::Repository::Installation::LazyDistribution"
                | "Distribution::Path"
                | "Proxy"
                | "CallFrame"
                | "Backtrace"
                | "array"
                | "UInt"
                | "NativeInt"
                | "int8"
                | "int16"
                | "int32"
                | "int64"
                | "uint8"
                | "uint16"
                | "uint32"
                | "uint64"
                | "byte"
                | "int"
                | "uint"
                | "atomicint"
                // The C-width aliases from `NativeCall::Types` (see
                // `runtime::native_types::NATIVE_INT_TYPES`): naming one as a
                // term has to yield the type object, or `nativesizeof(ulong)`
                // sees a bare string.
                | "long"
                | "ulong"
                | "longlong"
                | "ulonglong"
                | "size_t"
                | "ssize_t"
                | "bool"
                | "num"
                | "num32"
                | "num64"
                | "str"
                | "IntStr"
                | "NumStr"
                | "RatStr"
                | "ComplexStr"
                | "Allomorph"
                | "Attribute"
                | "Collation"
                | "Cursor"
                | "Deprecation"
                | "X"
                | "Channel"
                | "Supply"
                | "Supplier"
                | "Promise"
                // The `PROCESS` pseudo-package names its own stash.
                | "PROCESS"
        )
        // Every row of the builtin type catalog is a core type too, so a type
        // added there resolves to its type object without a second list here
        // (`Macro` used to fall through to the name as a `Str`).
            || crate::builtin_types::catalog::builtin_type_info(name).is_some()
        // Every core ROLE is a core type name too. Consulting the single
        // core-role oracle instead of re-listing them here is what makes
        // `Sequence` / `PositionalBindFailover` (which have no registry entry of
        // any kind) resolve to their type objects as barewords.
            || crate::runtime::types::is_builtin_role_name(name)
            || {
                // Handle parameterized types like Buf[uint8], Array[Int], etc.
                if let Some(open) = name.find('[')
                    && name.ends_with(']')
                    && open > 0
                {
                    Self::is_builtin_type(&name[..open])
                } else {
                    false
                }
            }
    }

    /// Check if a name is a type with a smiley suffix (:U, :D, :_).
    pub(super) fn is_type_with_smiley(name: &str, interp: &crate::runtime::Interpreter) -> bool {
        let (base, smiley) = crate::runtime::types::strip_type_smiley(name);
        if smiley.is_none() {
            return false;
        }
        // `has_type` (not just `has_class`) so a subset / role / enum base is also
        // recognized — `T:D` for `subset T ...` is a type term, not a bare Str.
        interp.has_type(base) || Self::is_builtin_type(base)
    }

    /// Get the current $*COLLATION settings, falling back to defaults.
    pub(super) fn get_collation_settings(
        &mut self,
    ) -> crate::builtins::collation::CollationSettings {
        // Check local env first (variable stored as "*COLLATION")
        if let Some(val) = self.get_env_with_main_alias("*COLLATION") {
            return crate::builtins::collation::CollationSettings::from_value(&val);
        }
        // Try dynamic lookup through caller stack
        if let Ok(val) = loan_env!(self, get_dynamic_var("*COLLATION")) {
            return crate::builtins::collation::CollationSettings::from_value(&val);
        }
        // Also check with $* prefix
        if let Some(val) = self.env().get("$*COLLATION").map(Value::deref_container) {
            return crate::builtins::collation::CollationSettings::from_value(&val);
        }
        crate::builtins::collation::CollationSettings::default()
    }

    /// If the variable has a native int type constraint, wrap the value.
    /// Used by increment/decrement to implement overflow/underflow wrapping.
    /// `name_sym` is `var_name`'s interned form when the caller holds one — the
    /// read-modify-write ops, whose name operand is a constant-pool index with a
    /// symbol memoized per chunk. The constraint lane is `Symbol`-keyed, so a
    /// `None` costs one re-hash of the name.
    pub(super) fn maybe_wrap_native_int(
        &mut self,
        var_name: &str,
        name_sym: Option<Symbol>,
        value: Value,
    ) -> Value {
        let constraint = loan_env!(self, var_type_constraint_for(var_name, name_sym));
        Self::wrap_native_int_for_constraint(constraint.as_deref(), value)
    }

    /// [`Self::maybe_wrap_native_int`] for a constraint the caller already
    /// resolved.
    // Cost: O(1), plus a BigInt wrap for an out-of-range value.
    pub(super) fn wrap_native_int_for_constraint(constraint: Option<&str>, value: Value) -> Value {
        use crate::runtime::native_types;
        use num_traits::ToPrimitive;

        let Some(constraint) = constraint else {
            return value;
        };
        if !native_types::is_native_int_type(constraint) {
            return value;
        }

        let big_val = match value.view() {
            // The common case, machine arithmetic and no allocation.
            ValueView::Int(n) => {
                return crate::native_values::wrap_native_int_value(constraint, n).unwrap_or(value);
            }
            ValueView::BigInt(n) => (**n).clone(),
            _ => return value,
        };

        let wrapped = native_types::wrap_native_int(constraint, &big_val);
        wrapped
            .to_i64()
            .map(Value::int)
            .unwrap_or_else(|| Value::bigint(wrapped))
    }

    /// Wrap the result of an in-place native integer operation. This differs
    /// from [`Self::maybe_wrap_native_int`]: an ordinary assignment to a full-width
    /// native integer rejects an out-of-range BigInt, while arithmetic on an
    /// existing native value uses machine overflow semantics.
    pub(crate) fn wrap_native_int_arithmetic_result(
        &mut self,
        var_name: &str,
        value: Value,
    ) -> Value {
        self.wrap_native_int_arithmetic_result_for(var_name, None, value)
    }

    /// [`Self::wrap_native_int_arithmetic_result`] for a caller that already
    /// holds `var_name`'s interned form. See [`Self::maybe_wrap_native_int`].
    pub(crate) fn wrap_native_int_arithmetic_result_for(
        &mut self,
        var_name: &str,
        name_sym: Option<Symbol>,
        value: Value,
    ) -> Value {
        let constraint = loan_env!(self, var_type_constraint_for(var_name, name_sym))
            // A private/public attribute local (`$!attr`/`$.attr`) carries no
            // env-scoped `__mutsu_type::` entry: unlike an ordinary `my`
            // lexical, its declaration lives in the class registry, not in
            // this method frame's env. The plain assignment store
            // (`exec_set_local_op_inner`) already falls back to
            // `scalar_attr_type_constraint` for exactly this reason; the
            // increment/decrement read-modify-write must do the same, or a
            // narrow-width attribute (`has int8 $.v`) never wraps on
            // `$!v++`/`$.v++` overflow (#8985).
            .or_else(|| self.scalar_attr_type_constraint(var_name));
        let Some(constraint) = constraint else {
            return value;
        };
        Self::wrap_native_int_arithmetic_for_constraint(&constraint, value)
    }

    /// [`Self::wrap_native_int_arithmetic_result_for`] for a caller that also
    /// holds the target's compile-time-resolved local slot — every `++`/`--`
    /// opcode does, and ran the env probe on every iteration of `my int $i;
    /// $i++` regardless (#8877's second consumer of
    /// [`crate::binding_desc::DeclaredConstraint`], after the `SetLocal` store
    /// path).
    ///
    /// `NativeInt`/`NativeStr`/`NativeNum` answer the wrap without touching
    /// `env` at all: a `str`/`num` constraint is never a native *int* type, so
    /// [`Self::wrap_native_int_arithmetic_for_constraint`] is the identity for
    /// it regardless of the value's shape, and `int`/`int64`/`atomicint` all
    /// wrap at the same 64-bit signed boundary (`native_types::native_type_bits`),
    /// so the exact declared spelling does not matter to the wrap itself —
    /// only whether the slot is full-width. A narrower width (`int8`, ...)
    /// still needs the real string to pick its bound, so `NonNative` falls
    /// through to the probe, exactly like `Unrecorded`/`Conflicting`.
    pub(crate) fn wrap_native_int_arithmetic_result_for_slot(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        var_name: &str,
        name_sym: Option<Symbol>,
        value: Value,
    ) -> Value {
        // A subset anywhere in the program can redirect a native type name
        // (`subset int of ...`), so the bake below would no longer be
        // self-describing — see `native_typed_store_is_identity`'s identical
        // guard.
        if let Some(idx) = slot
            && self.registry().subsets.is_empty()
        {
            match code.declared_constraint(idx as usize) {
                DeclaredConstraint::NativeInt => {
                    return Self::wrap_native_int_arithmetic_for_constraint("int64", value);
                }
                DeclaredConstraint::NativeUint => {
                    return Self::wrap_native_int_arithmetic_for_constraint("uint64", value);
                }
                DeclaredConstraint::NativeStr | DeclaredConstraint::NativeNum => return value,
                // No constraint: no native width to wrap to.
                DeclaredConstraint::Untyped => return value,
                DeclaredConstraint::NonNative
                | DeclaredConstraint::Unrecorded
                | DeclaredConstraint::Declared
                | DeclaredConstraint::Conflicting => {}
            }
        }
        // A slot the code declares answers from itself: its bake, or the
        // running frame's record (ADR-21148).
        if let Some(idx) = slot
            && code.declares_slot(idx as usize)
            && code.locals.get(idx as usize).map(String::as_str)
                == Some(var_name.trim_start_matches('$'))
        {
            return match self.held_slot_scalar_type(code, idx as usize, var_name) {
                Some(constraint) => {
                    Self::wrap_native_int_arithmetic_for_constraint(&constraint, value)
                }
                None => value,
            };
        }
        self.wrap_native_int_arithmetic_result_for(var_name, name_sym, value)
    }

    /// Apply native arithmetic wrapping using an already-known type constraint.
    /// This is also used for native array/hash elements and shared container
    /// cells, where looking up a scalar variable name would be insufficient.
    pub(crate) fn wrap_native_int_arithmetic_for_constraint(
        constraint: &str,
        value: Value,
    ) -> Value {
        use crate::runtime::native_types;
        use num_traits::ToPrimitive;

        let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
        if !native_types::is_native_int_type(base) {
            return value;
        }
        match value.view() {
            ValueView::Int(n) => {
                crate::native_values::wrap_native_int_value(base, n).unwrap_or(value)
            }
            ValueView::BigInt(n) => {
                let wrapped = native_types::wrap_native_int(base, &n);
                wrapped
                    .to_i64()
                    .map(Value::int)
                    .unwrap_or_else(|| Value::bigint(wrapped))
            }
            _ => value,
        }
    }

    /// Recursively flatten a value like a `*@` slurpy would: non-itemized
    /// Array/List elements are expanded, itemized containers are preserved.
    /// Ranges and Seqs are also expanded into their elements.
    pub(super) fn flatten_value_for_slurpy(val: &Value, out: &mut Vec<Value>) {
        match val.view() {
            ValueView::Array(items, kind) if kind.is_real_array() => {
                // Every element of a real Array (the `[...]` constructor or
                // an `@`-var) lives in an implicit Scalar container in
                // Raku, so expanding the array contributes its elements
                // AS-IS -- one level only, never recursing into a nested
                // Array element (`f [[1,2],[3,4]]` is 2 elements, not 4;
                // `f [1,[2,3]]` is `1, $[2,3]`, not `1, 2, 3`).
                for item in items.iter() {
                    out.push(item.clone());
                }
            }
            ValueView::Hash(map) if !val.hash_is_itemized() => {
                out.extend(
                    map.map
                        .iter()
                        .map(|(k, v)| Value::pair(k.to_string(), v.clone())),
                );
            }
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                // List-kind (uncontainerized): flatten fully, e.g.
                // `f (1,(2,3))` is 3 elements.
                for item in items.iter() {
                    Self::flatten_value_for_slurpy(item, out);
                }
            }
            ValueView::Range(a, b) => {
                if b >= a {
                    for i in a..=b {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::RangeExcl(a, b) => {
                if b > a {
                    for i in a..b {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::RangeExclStart(a, b) => {
                let start = a.saturating_add(1);
                if b >= start {
                    for i in start..=b {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::RangeExclBoth(a, b) => {
                let start = a.saturating_add(1);
                if b > start {
                    for i in start..b {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                // Try to convert to integer range for flattening
                let a = crate::runtime::to_int(start);
                let b = crate::runtime::to_int(end);
                let s = if excl_start { a + 1 } else { a };
                let e = if excl_end { b } else { b + 1 };
                for i in s..e {
                    out.push(Value::int(i));
                }
            }
            // A `$`-held Seq (`$s.item`) is one item (ADR-21448 D3).
            ValueView::Seq(_) if val.is_item_seq() => out.push(val.clone()),
            ValueView::Seq(items) => {
                for item in items.iter() {
                    Self::flatten_value_for_slurpy(item, out);
                }
            }
            ValueView::Slip(items) => {
                for item in items.iter() {
                    Self::flatten_value_for_slurpy(item, out);
                }
            }
            _ => {
                out.push(val.clone());
            }
        }
    }
}
