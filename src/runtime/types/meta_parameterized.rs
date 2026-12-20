//! Type constraints `C[T]` where `C` declares its own `method ^parameterize`.
//!
//! Rakudo compiles a parameter or variable typed `C[T]` by evaluating `C[T]`
//! once: a call to `C.HOW.parameterize(C, T)`, which a class can supply as
//! `method ^parameterize`. Upstream NativeCall's `CArray` does
//! (`CArray[int32]` is `CArray.^mixin(IntTypedCArray[int32])`), so an
//! `is native` routine's `CArray[T]` parameter is such a constraint.
//!
//! mutsu keeps a type constraint as its spelling, and the generic checker can
//! only compare that spelling against names. Here the spelling is turned into
//! the type object it denotes -- by the same meta-method call `C[T]` makes as
//! an expression -- and the value is smartmatched against that, which is what
//! `$x ~~ C[T]` already does.

use super::*;

/// Split `C[A, B]` into `C` and its top-level arguments. `None` for anything
/// that is not a single bracketed parameterization.
// Cost: O(n), n = chars of the constraint.
pub(crate) fn split_parameterization(constraint: &str) -> Option<(&str, Vec<&str>)> {
    let open = constraint.find('[')?;
    let base = constraint[..open].trim();
    let inner = constraint[open + 1..].strip_suffix(']')?;
    if base.is_empty() {
        return None;
    }
    let mut args = Vec::new();
    let (mut depth, mut start) = (0usize, 0usize);
    for (i, c) in inner.char_indices() {
        match c {
            '[' | '(' => depth += 1,
            ']' | ')' => depth = depth.checked_sub(1)?,
            ',' if depth == 0 => {
                args.push(inner[start..i].trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    args.push(inner[start..].trim());
    if args.iter().any(|a| a.is_empty()) {
        return None;
    }
    Some((base, args))
}

/// The cache key of `base[args]` when every argument is a type object: the
/// types' registered names, which are unique per type (a lexical class's is
/// its mangled name). `None` when an argument is a value. The leading `\u{1}`
/// keeps the key apart from a constraint spelling in the same cache.
// Cost: O(a), a = arguments.
fn parameterization_key(base: &Value, args: &[Value]) -> Option<String> {
    let ValueView::Package(base) = base.view() else {
        return None;
    };
    let mut key = format!("\u{1}{}", base.resolve());
    for arg in args {
        let ValueView::Package(name) = arg.view() else {
            return None;
        };
        key.push('\u{1}');
        key.push_str(name.as_str());
    }
    Some(key)
}

impl Interpreter {
    /// Whether `value` satisfies the constraint `C[T, ...]`, for a `C` that
    /// declares `method ^parameterize`. `None` when the constraint is not of
    /// that kind (a role, a built-in container, an unknown name), leaving the
    /// generic checker's answer in place.
    // Cost: O(n) to split the spelling, n = its chars; the meta-method runs
    // once per spelling (cached), then one smartmatch per check.
    pub(crate) fn meta_parameterized_match(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> Option<bool> {
        let ty = self.meta_parameterized_type(constraint)?;
        Some(self.value_constraint_accepts(&ty, value))
    }

    /// Check a value constraint supplied as a type spelling or a constant.
    // Cost: one nominal type check and one smartmatch.
    pub(crate) fn value_constraint_accepts(&mut self, ty: &Value, value: &Value) -> bool {
        // A `^parameterize` that returns a value, not a type object, makes
        // the parameter `ValueClass $x where VALUE` on rakudo: the nominal
        // `.WHAT` check (which a class with `:call_accepts` type checking
        // answers itself) and then the smartmatch.
        if let ValueView::Instance { class_name, .. } = ty.view()
            && !self.type_matches_value(class_name.as_str(), value)
        {
            return false;
        }
        self.smart_match(value, ty)
    }

    /// The type object the constraint `C[T, ...]` denotes, for a `C` that
    /// declares `method ^parameterize`; `None` for any other spelling. The
    /// meta-method runs once per spelling and the result is cached, so a
    /// later [`crate::runtime::resolution_caches::ResolutionCaches::cached_meta_parameterized_type`] can answer without
    /// running code.
    // Cost: O(n) to split the spelling, n = its chars; the meta-method runs
    // once per spelling (cached).
    pub(crate) fn meta_parameterized_type(&mut self, constraint: &str) -> Option<Value> {
        if let Some(ty) = self.caches.meta_parameterized_types.get(constraint) {
            return Some(ty.clone());
        }
        // A spelling that is already the name of a minted subset (`Kind[any(A,
        // B)]`, what a constant bound to a parameterization writes into a
        // signature) denotes that type: re-running `^parameterize` on the
        // text would split `any(A, B)` at its comma and mint a different one.
        if constraint.contains('[') && self.types.registry().subsets.contains_key(constraint) {
            return Some(Value::package(Symbol::intern(constraint)));
        }
        let (ty, settled) = self.eval_meta_parameterized(constraint)?;
        if settled {
            self.caches
                .meta_parameterized_types
                .insert(constraint.to_string(), ty.clone());
        }
        Some(ty)
    }


    /// Evaluate every `C[T]` type a routine declaration names -- its
    /// parameters' and its return type -- so that a later `Signature` value,
    /// built with only shared access to the interpreter, reports
    /// `Parameter.type` and `.returns` as the type objects the declaration
    /// denotes. Rakudo evaluates `C[T]` once, when it compiles the signature;
    /// a trait handler (upstream NativeCall's `check_routine_sanity`) reads
    /// `.REPR` and `.^can` off those type objects.
    // Cost: O(p * n) plus each new spelling's meta-method, p = parameters,
    // n = chars of a constraint.
    pub(crate) fn resolve_decl_parameterizations(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        return_type: Option<&str>,
    ) {
        let pending: Vec<String> = param_defs
            .iter()
            .filter_map(|p| p.type_constraint.as_deref())
            .chain(return_type)
            .filter(|t| t.contains('[') && !self.caches.meta_parameterized_types.contains_key(*t))
            .map(str::to_string)
            .collect();
        for t in pending {
            self.meta_parameterized_type(&t);
        }
    }

    /// The type object `C[T, ...]` evaluates to, by calling `C`'s
    /// `^parameterize` with the resolved type arguments, and whether the
    /// result is final. It is not when an argument names a subset this scope
    /// does not bind yet (a routine registered ahead of the `my subset` its
    /// signature names, or a frame that does not see the subset's lexical
    /// storage name): the bare spelling stands in for the type, which binds
    /// by name, but caching it would bake that stand-in into every later
    /// `.signature` in place of the subset's own type object.
    // Cost: O(a) plus the meta-method's own cost, a = type arguments.
    fn eval_meta_parameterized(&mut self, constraint: &str) -> Option<(Value, bool)> {
        let (base, args) = split_parameterization(constraint)?;
        let base_ty = self.constraint_type_value(base)?;
        let ValueView::Package(base_name) = base_ty.view() else {
            return None;
        };
        if self.types.is_role(base_name.as_str())
            || !self.has_user_method(base_name.as_str(), "^parameterize")
        {
            return None;
        }
        let mut how_args = vec![base_ty.clone()];
        let mut settled = true;
        for arg in args {
            let nested = if arg.contains('[') {
                // A nested parameterization (`C[C[int32]]`) is the type
                // object its own `^parameterize` builds, not its spelling.
                self.meta_parameterized_type(arg)
            } else {
                None
            };
            how_args.push(match nested.or_else(|| self.constraint_type_value(arg)) {
                Some(v) => v,
                // A native type name the registry does not list: the
                // spelling is the type.
                // A built-in or native type name the registry does not list:
                // the spelling is the type. So is a subset this scope does
                // not bind yet, provisionally (see above).
                None => {
                    if self.types.registry().subsets.contains_key(arg) {
                        settled = false;
                    }
                    Value::package(Symbol::intern(arg))
                }
            });
        }
        let type_args = how_args.split_off(1);
        let ty = self.parameterize_by_user_metamethod(base_ty, type_args).ok()?;
        Some((ty, settled))
    }

    /// The type [`Self::parameterize_by_user_metamethod`] built for the
    /// `Index` operands on the stack top (`[.., base, arg]`), when both are
    /// type objects and that pair was parameterized before. `None` touches
    /// nothing.
    // Cost: O(1) expected: two tag reads and one hash probe.
    pub(crate) fn remembered_type_parameterization(&self) -> Option<Value> {
        let [base, arg] = self.stack.last_chunk::<2>()?;
        let key = (base.package_symbol()?, arg.package_symbol()?);
        self.caches.meta_parameterized_by_sym.get(&key).cloned()
    }

    /// `base[args]` for a `base` whose metaclass is its own `method
    /// ^parameterize`. A parameterization by type objects only is one type:
    /// Rakudo resolves `C[T]` written in the source once, at compile time
    /// (#17085), so the meta-method runs once per (base, argument types) and
    /// later spellings -- a variable's or parameter's `C[T]` constraint, the
    /// term `C[T]` at run time -- reuse the type it built. Any other argument
    /// (a value) calls the meta-method every time.
    // Cost: O(a) to build the key, a = type arguments, plus the meta-method
    // once per distinct key.
    pub(crate) fn parameterize_by_user_metamethod(
        &mut self,
        base_ty: Value,
        type_args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // One type argument: a symbol-pair probe before any string key.
        let sym_key = match (base_ty.view(), type_args.as_slice()) {
            (ValueView::Package(base), [arg]) => match arg.view() {
                ValueView::Package(arg) => Some((base, arg)),
                _ => None,
            },
            _ => None,
        };
        if let Some(k) = &sym_key
            && let Some(ty) = self.caches.meta_parameterized_by_sym.get(k)
        {
            return Ok(ty.clone());
        }
        let key = parameterization_key(&base_ty, &type_args);
        if let Some(key) = &key
            && let Some(ty) = self.caches.meta_parameterized_types.get(key)
        {
            return Ok(ty.clone());
        }
        let mut how_args = Vec::with_capacity(type_args.len() + 1);
        how_args.push(base_ty.clone());
        how_args.extend(type_args);
        let ty = self.call_method_with_values(base_ty, "^parameterize", how_args)?;
        if let Some(key) = key {
            self.caches
                .meta_parameterized_types
                .insert(key, ty.clone());
            if let Some(k) = sym_key {
                self.caches.meta_parameterized_by_sym.insert(k, ty.clone());
            }
        }
        Ok(ty)
    }

    /// The type object a bare type name in a constraint refers to: a term or
    /// lexical binding first (upstream NativeCall exports
    /// `my constant CArray = NativeCall::Types::CArray`), then a registered
    /// class or role.
    // Cost: O(1).
    pub(crate) fn constraint_type_value(&self, name: &str) -> Option<Value> {
        // Read through the shared cell a term a mainline routine captures is
        // boxed into (`exec_register_sub_op_in_registry`).
        if let Some(v) = self.type_name_binding(name).map(|v| v.deref_container())
            && matches!(v.view(), ValueView::Package(_))
        {
            return Some(v);
        }
        self.resolve_type_object(name)
    }
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// The cached result of [`Interpreter::meta_parameterized_type`], without
    /// evaluating a spelling that has not been seen yet.
    // Cost: O(1) expected, one hash probe.
    pub(crate) fn cached_meta_parameterized_type(&self, constraint: &str) -> Option<Value> {
        self.meta_parameterized_types
            .get(constraint)
            .cloned()
    }
}

impl Interpreter {
    /// The registered class an `is C[T]` parent denotes when `C` is a class
    /// whose `^parameterize` returns a mixin type object (NativeCall's
    /// `CArray[int32]` is `CArray` with `IntTypedCArray[int32]` mixed in):
    /// the class that type object constructs, so a subclass inherits the
    /// role's methods as rakudo's does (#22932). `None` for any other parent.
    // Cost: O(n) to split the spelling, n = its chars; the meta-method and
    // the mixin class's composition run once per spelling.
    pub(crate) fn meta_parameterized_parent_class(
        &mut self,
        parent: &str,
    ) -> Result<Option<String>, RuntimeError> {
        let Some((base, _)) = split_parameterization(parent) else {
            return self.constant_mixin_parent_class(parent);
        };
        {
            let registry = self.types.registry();
            if !registry.classes.contains_key(base) || registry.roles.contains_key(base) {
                return Ok(None);
            }
        }
        let Some(ty) = self.meta_parameterized_type(parent) else {
            return Ok(None);
        };
        let ValueView::Mixin(inner, mixins) = ty.view() else {
            return Ok(None);
        };
        self.mixin_type_object_class(inner, mixins)
    }
}

impl Interpreter {
    /// The class an `is T` parent denotes when `T` is no registered type
    /// but a constant bound to a mixin type object (`constant T =
    /// Foo.^mixin(R)`): the class that type object constructs, `Foo+{R}`
    /// (#22942). `None` for any other parent.
    // Cost: O(1) probes; composing the mixin class runs once per type.
    fn constant_mixin_parent_class(&mut self, parent: &str) -> Result<Option<String>, RuntimeError> {
        {
            let registry = self.types.registry();
            if registry.classes.contains_key(parent)
                || registry.roles.contains_key(parent)
                || registry.enum_types.contains_key(parent)
            {
                return Ok(None);
            }
        }
        let sigilless = format!("\\{parent}");
        let Some(value) = self.env.get(parent).or_else(|| self.env.get(&sigilless)).cloned() else {
            return Ok(None);
        };
        let ValueView::Mixin(inner, mixins) = value.view() else {
            return Ok(None);
        };
        self.mixin_type_object_class(inner, mixins)
    }
}

#[cfg(test)]
mod tests {
    use super::split_parameterization;

    #[test]
    fn splits_top_level_arguments_only() {
        assert_eq!(split_parameterization("C[Str]"), Some(("C", vec!["Str"])));
        assert_eq!(
            split_parameterization("M::C[int32, C[Str]]"),
            Some(("M::C", vec!["int32", "C[Str]"]))
        );
        assert_eq!(split_parameterization("C"), None);
        assert_eq!(split_parameterization("C[]"), None);
        assert_eq!(split_parameterization("C[Str]:D"), None);
    }
}
