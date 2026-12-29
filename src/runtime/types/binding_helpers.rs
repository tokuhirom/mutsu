use super::*;
use crate::value::ValueView;

/// The parameter whose variable `pd` binds: `pd` itself, or the innermost one
/// of a rename (`$own` of `:a(:b($own))`). `None` when it binds no one
/// variable.
// Cost: O(d), d = nested renames.
fn bound_variable_of(mut pd: &ParamDef) -> Option<&ParamDef> {
    while pd.named_alias {
        let [inner] = pd.sub_signature.as_deref()? else {
            return None;
        };
        pd = inner;
    }
    (!pd.name.is_empty()).then_some(pd)
}

impl Interpreter {
    /// Whether a named parameter is a plain readonly scalar `$` param eligible
    /// for container sharing (Slice 2d named follow-up). A scalar named param is
    /// stored sigil-less in `ParamDef::name` (`:$n` -> "n"), unlike `:@l`/`:%h`
    /// which keep their sigil; exclude attribute twigils (`:$!x` -> "!x"), `$_`,
    /// `is copy`/`is rw`/`is raw`, slurpy, and sub-signature params.
    pub(crate) fn named_scalar_container_share_eligible(&self, pd: &crate::ast::ParamDef) -> bool {
        !pd.traits
            .iter()
            .any(|t| t == "copy" || t == "rw" || t == "raw")
            && !pd.slurpy
            && !pd.double_slurpy
            && pd.sub_signature.is_none()
            && pd.name != "_"
            && !pd.name.starts_with(['@', '%', '&', '!', '.'])
            && pd
                .name
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
    }

    /// Evaluate a parameter's default expression under Raku's parameter
    /// scoping: the parameter being bound is in scope (as its undefined type
    /// object) *within its own default*, shadowing any outer symbol of the same
    /// name. This is why `sub f(&foo = &foo)` defaults to the (undefined)
    /// parameter — not the outer routine `foo` — and `$x = $x` is undefined.
    /// Earlier parameters remain visible because they were bound in prior loop
    /// iterations. The topic (`$_`/`_`) is saved/restored so the eval does not
    /// leak it into the caller's scope.
    pub(crate) fn eval_param_default(
        &mut self,
        pd: &ParamDef,
        default_expr: &Expr,
    ) -> Result<Value, RuntimeError> {
        // An immutable scalar literal (`$desc = ''`, `$n = 1`), `*` or `\()` is its own
        // value: nothing in the scoping below can change what it evaluates
        // to, so bind it directly instead of paying a re-entrant
        // `eval_block_value` -- topic save/restore, parameter shadow, a fresh
        // compile of the one-statement block -- on every call that omits the
        // parameter. The same shape the light call path fills from its
        // registration-time table (`CompiledFunction::const_fill_for_param`);
        // a container literal is deliberately NOT short-circuited, because the
        // evaluation below hands every call a fresh container.
        if let Some(v) = crate::opcode::CompiledFunction::constant_default_value(default_expr) {
            crate::vm::vm_stats::record_param_default(false);
            return Ok(v);
        }
        crate::vm::vm_stats::record_param_default(true);
        self.eval_param_default_scoped(pd, default_expr)
    }

    /// [`Self::eval_param_default`]'s scoping and evaluation, without its
    /// constant short cut or its statistics: the method fast binder's default
    /// prologue (`vm_method_default_prologue`) defers only non-constant
    /// defaults and counts them itself.
    // Cost: O(1) env writes beyond running the default (a precompiled chunk).
    pub(crate) fn eval_param_default_scoped(
        &mut self,
        pd: &ParamDef,
        default_expr: &Expr,
    ) -> Result<Value, RuntimeError> {
        // Every key below is probed by symbol: the topic's two spellings are
        // fixed, and the parameter's own name is interned once.
        let topic = crate::symbol::wk::topic();
        let dollar_topic = crate::sym!("$_");
        let saved_topic = self.env.get_sym(topic).cloned();
        let saved_dollar_topic = self.env.get_sym(dollar_topic).cloned();
        // Shadow the parameter with its undefined type object so a
        // self-reference in the default resolves to the parameter rather than
        // an outer symbol of the same name.
        // A named alias (`:d(:$dir)`) names a caller key only, not a body
        // variable -- `d` may be a sibling positional `$d` -- so the variable
        // it binds is the one to shadow.
        let bound = bound_variable_of(pd);
        let storage = bound.map(ParamDef::storage_name).unwrap_or_default();
        let storage_sym = (!storage.is_empty()).then(|| Symbol::intern(&storage));
        let saved_self = if let (Some(pd), Some(storage_sym)) = (bound, storage_sym) {
            let prev = self.env.get_sym(storage_sym).cloned();
            // A parameter starts as what its omission without a default binds:
            // its type object, or an empty `@` / `%` container.
            // An untyped scalar is `Any` here also in a block's signature.
            let untyped = pd.type_constraint.is_none() && !storage.starts_with(['@', '%', '&']);
            let shadow = if untyped {
                Value::package(crate::sym!("Any"))
            } else {
                self.omitted_optional_param_value(pd)
            };
            self.env.insert_sym_noting(storage_sym, shadow);
            Some(prev)
        } else {
            None
        };
        // A default is code of the routine's own lexical scope, not a read of
        // the caller's argument sources: it follows the frame's static link
        // even though the binder around it runs with links suppressed
        // (ADR-12529 phase 3). `:&cmp = &[cmp]` must not find a calling
        // block's `my &infix:<cmp>` (#17630).
        let value = crate::env::with_static_links_honoured(|| {
            self.eval_param_default_expr(pd, default_expr)
        });
        // A readonly parameter binds the value a Proxy default fetches
        // (`method decode($encoded = $.encoded)` with an `is rw` accessor
        // returning a Proxy), as it binds a supplied Proxy argument: its
        // multi dispatch and type checks see the Blob, not the container.
        // An `is rw` / `is raw` parameter keeps the container.
        let value = match value {
            Ok(v)
                if v.is_proxy_value()
                    && !pd.traits.iter().any(|t| matches!(t.as_str(), "rw" | "raw")) =>
            {
                self.auto_fetch_proxy(&v)
            }
            other => other,
        };
        // Restore the parameter's prior env binding; the caller performs the
        // real bind right after. On the error path this prevents the shadow
        // from leaking.
        if let (Some(prev), Some(storage_sym)) = (saved_self, storage_sym) {
            match prev {
                Some(v) => {
                    self.env.insert_sym_noting(storage_sym, v);
                }
                None => {
                    self.env.remove_sym(storage_sym);
                }
            }
        }
        if value.as_ref().is_ok_and(|value| self.topic_is_cell(value)) {
            return value;
        }
        if let Some(t) = saved_topic {
            self.env.insert_sym(topic, t);
        } else {
            self.env.remove_sym(topic);
        }
        if let Some(t) = saved_dollar_topic {
            self.env.insert_sym(dollar_topic, t);
        } else {
            self.env.remove_sym(dollar_topic);
        }
        value
    }

    /// Whether a named argument `key` is consumed by one of `param_defs`'
    /// explicit named parameters (and so stays out of a named slurpy). Mirrors
    /// the slow binder's `explicit_named_keys` (and rakudo): the container
    /// sigil is stripped, then the attribute twigil, so an attributive named
    /// param (`:$!x` -> name "!x") consumes the caller key "x".
    // Cost: O(p), p = parameters.
    pub(crate) fn named_arg_consumed(param_defs: &[ParamDef], key: &str) -> bool {
param_defs
            .iter()
            .filter(|pd| (pd.named || pd.name.starts_with(':')) && !pd.slurpy)
            .any(|pd| {
                let bare = if let Some(rest) = pd.name.strip_prefix(':') {
                    rest
                } else if let Some(rest) = pd
                    .name
                    .strip_prefix("@:")
                    .or_else(|| pd.name.strip_prefix("%:"))
                    .or_else(|| pd.name.strip_prefix("&:"))
                {
                    rest
                } else {
                    let after_sigil = pd
                        .name
                        .strip_prefix('@')
                        .or_else(|| pd.name.strip_prefix('%'))
                        .or_else(|| pd.name.strip_prefix('&'))
                        .unwrap_or(&pd.name);
                    after_sigil
                        .strip_prefix('!')
                        .or_else(|| after_sigil.strip_prefix('.'))
                        .or_else(|| after_sigil.strip_prefix('*'))
                        .unwrap_or(after_sigil)
                };
                // A named alias (`:fb(:$functional-bounds)`) takes its inner
                // parameter's name too.
                bare == key
                    || (pd.named_alias
                        && pd
                            .sub_signature
                            .as_deref()
                            .is_some_and(|inner| Self::named_arg_consumed(inner, key)))
            })
    }

    /// Compute the implicit `*%_` slurpy of a method: a Hash of the named
    /// arguments not consumed by an explicit named parameter (an empty Hash when
    /// there are none). Every method exposes `%_` so its body can reference it --
    /// e.g. forwarding `|%_` -- without declaring it, and so `%_` reads as an
    /// empty Hash rather than `Any` (which would otherwise splat as a stray
    /// positional). A method that declares its own hash slurpy (`*%foo`)
    /// replaces `*%_`; callers skip this then.
    pub(crate) fn implicit_method_named_slurpy(param_defs: &[ParamDef], args: &[Value]) -> Value {
        Value::hash_bare_values(Self::method_named_slurpy_entries(param_defs, args))
    }

    /// The entries of a method's named slurpy
    /// ([`Self::implicit_method_named_slurpy`]).
    // Cost: O(a * p), a = arguments, p = parameters.
    pub(crate) fn method_named_slurpy_entries(param_defs: &[ParamDef], args: &[Value]) -> ValueMap {
        let mut implicit_named = ValueMap::default();
        for arg in args.iter() {
            let unwrapped = arg.unwrap_varref();
            if !unwrapped.is_string_pair_value() {
                continue;
            }
            if let ValueView::Pair(key, val) = unwrapped.view() {
                if key.is_empty() {
                    continue;
                }
                // Mirror the slow binder's `explicit_named_keys` (and rakudo):
                // strip the container sigil, then the attribute twigil, so an
                // attributive named param (`:$!x` -> name "!x") consumes the
                // caller key "x" and keeps it out of `%_`.
                let consumed = Self::named_arg_consumed(param_defs, key);
                if !consumed {
                    implicit_named.insert(key.to_string(), val.clone());
                }
            }
        }
        implicit_named
    }

    /// Check shape constraint for array parameters in signatures.
    pub(crate) fn check_shape_constraint(
        &mut self,
        pd: &ParamDef,
        value: &Value,
        shape_exprs: &[Expr],
        all_args: &[Value],
    ) -> Result<(), RuntimeError> {
        let _ = all_args; // reserved for future use
        let param_name = pd.name.as_str();
        let actual_shape = crate::runtime::utils::shaped_array_shape(value);

        // Evaluate expected dimensions from shape expressions
        let mut expected_dims: Vec<Option<usize>> = Vec::new();
        for (index, expr) in shape_exprs.iter().enumerate() {
            match expr {
                Expr::Whatever | Expr::HyperWhatever => {
                    // * means any size for this dimension
                    expected_dims.push(None);
                }
                _ => {
                    let dim_val = self.eval_param_shape_dim(pd, index)?;
                    match dim_val.view() {
                        ValueView::Whatever | ValueView::HyperWhatever => {
                            expected_dims.push(None);
                        }
                        ValueView::Int(n) => {
                            expected_dims.push(Some(n as usize));
                        }
                        ValueView::BigInt(n) => {
                            use num_traits::ToPrimitive;
                            expected_dims.push(Some(n.to_usize().unwrap_or(0)));
                        }
                        ValueView::Num(n) if n.is_infinite() || n.is_nan() => {
                            // Inf/NaN means wildcard (e.g. * coerced to Inf)
                            expected_dims.push(None);
                        }
                        ValueView::Num(n) => {
                            expected_dims.push(Some(n as usize));
                        }
                        _ => {
                            let coerced = crate::runtime::utils::coerce_to_numeric(dim_val);
                            match coerced.view() {
                                ValueView::Int(n) => expected_dims.push(Some(n as usize)),
                                ValueView::Num(n) if n.is_infinite() || n.is_nan() => {
                                    expected_dims.push(None);
                                }
                                _ => expected_dims.push(None),
                            }
                        }
                    }
                }
            }
        }

        // Get actual shape
        let actual = match &actual_shape {
            Some(shape) => shape.clone(),
            None => {
                // Unshaped array - reject unless shape constraint is just [*]
                // (single wildcard dimension accepts unshaped arrays)
                if expected_dims.len() == 1 && expected_dims[0].is_none() {
                    return Ok(());
                }
                return Err(RuntimeError::new(format!(
                    "X::TypeCheck::Binding::Parameter: Type check failed in binding to parameter '{}'; expected shaped array with {} dimension(s)",
                    param_name,
                    expected_dims.len()
                )));
            }
        };

        // Check number of dimensions matches
        if actual.len() != expected_dims.len() {
            return Err(RuntimeError::new(format!(
                "X::TypeCheck::Binding::Parameter: Type check failed in binding to parameter '{}'; expected {} dimension(s), got {}",
                param_name,
                expected_dims.len(),
                actual.len()
            )));
        }

        // Check each dimension
        for (i, (expected, &actual_dim)) in expected_dims.iter().zip(actual.iter()).enumerate() {
            if let Some(expected_dim) = expected
                && *expected_dim != actual_dim
            {
                return Err(RuntimeError::new(format!(
                    "X::TypeCheck::Binding::Parameter: Type check failed in binding to parameter '{}'; dimension {} expected {}, got {}",
                    param_name, i, expected_dim, actual_dim
                )));
            }
        }

        Ok(())
    }

    /// Is the type named `sub` the type named `sup` or one of its subtypes?
    /// Resolves user classes, roles and subsets through the registry; used by
    /// `Signature ~~ Signature` to compare parameter types the pure-value
    /// helper in `value::signature_smartmatch` cannot decide.
    // Cost: O(m), m = size of `sub`'s MRO and composed-role set.
    ///
    /// Two built-in names are left to that helper's curated table: the runtime
    /// type check is looser there than a signature comparison may be (a `Seq`
    /// passes a `Positional` parameter through `PositionalBindFailover`, but
    /// `:(Seq) ~~ :(Positional)` is False).
    pub(crate) fn type_name_accepts_type_name(&mut self, sup: &str, sub: &str) -> bool {
        if Self::is_builtin_type(sup) && Self::is_builtin_type(sub) {
            return false;
        }
        let sub_type = self.type_arg_value_from_name(sub);
        self.type_matches_value(sup, &sub_type)
    }
}
