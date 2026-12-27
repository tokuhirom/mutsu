//! Named attribute initialization for the generic constructor.

use super::*;

/// The value a named argument gives its attribute, as
/// [`Interpreter::constructor_provided_attrs`] computed it: which argument it
/// came from, and whether that argument's value was `Nil` (so the stored value
/// is the attribute's reset default and takes no type check).
pub(super) struct ProvidedAttr {
    pub(super) arg_idx: usize,
    pub(super) value: Value,
    pub(super) from_nil: bool,
}

/// Whether `value` is a type object.
// Cost: O(1).
pub(super) fn is_type_object(value: &Value) -> bool {
    matches!(value.view(), ValueView::Package(_))
}

impl Interpreter {
    /// The value each attribute gets from the named arguments, coerced as the
    /// attribute's store coerces it: for every attribute, the last argument
    /// naming it (`bless(*%attrinit)` keeps only that one), unless its `is
    /// Type` coercion fails, which the store reports afterwards. Visited in
    /// attribute order, as BUILDALL visits them.
    // Cost: O(n log n + a), a = class attributes, n = provided arguments, plus coercions.
    pub(super) fn constructor_provided_attrs(
        &mut self,
        cn_resolved: &str,
        args: &[Value],
        plan: &NativeCtorPlan,
        arg_attr_idx: &[Option<u32>],
    ) -> Vec<Option<ProvidedAttr>> {
        let mut provided: Vec<Option<ProvidedAttr>> =
            std::iter::repeat_with(|| None).take(plan.class_attrs.len()).collect();
        let mut order: Vec<(u32, usize)> = arg_attr_idx
            .iter()
            .enumerate()
            .filter_map(|(arg_idx, attr_idx)| attr_idx.map(|i| (i, arg_idx)))
            .collect();
        order.sort_unstable();
        // Only the last argument naming each attribute.
        order.dedup_by(|later, earlier| {
            later.0 == earlier.0 && {
                earlier.1 = later.1;
                true
            }
        });
        for (i, arg_idx) in order {
            let i = i as usize;
            let attr = &plan.class_attrs[i];
            let ValueView::Pair(key, value) = args[arg_idx].view() else {
                continue;
            };
            if plan.attr_binds[i] {
                provided[i] = Some(ProvidedAttr {
                    arg_idx,
                    value: value.clone(),
                    from_nil: false,
                });
                continue;
            }
            let mut value = value.deref_container();
            // A Proxy is FETCHed as it lands in the attribute's Scalar.
            if attr.sigil == '$' && value.is_proxy_value() {
                match self.auto_fetch_proxy(&value) {
                    Ok(fetched) => value = fetched,
                    // Raised when the argument is stored.
                    Err(_) => continue,
                }
            }
            let coerced = if let Some(type_name) = plan.attr_is_types.get(key.as_str()) {
                match self.coerce_value_to_is_type(type_name, attr.sigil, value.clone(), true) {
                    Ok(v) => v,
                    Err(_) => continue,
                }
            } else {
                // An error is raised when the argument is stored.
                let Ok(value) =
                    self.attr_assignment_source(cn_resolved, &attr.name, attr.sigil, value.clone())
                else {
                    continue;
                };
                crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(value, attr.sigil)
            };
            // A coercion-typed attribute (`has Str() $.x`) coerces a
            // provided value through its target type, as `.new` does.
            let coerced = match plan.attr_constraints[i].as_ref() {
                Some(tc)
                    if attr.sigil == '$' =>
                {
                    match self.attr_converted_value(&attr.name, tc, coerced) {
                        Ok(value) => value,
                        // Raised when the argument is stored.
                        Err(_) => continue,
                    }
                }
                _ => coerced,
            };
            // Raku: assigning `Nil` to a scalar container resets it
            // to the container's declared type default, exactly
            // like `has $.x = Nil` and plain `$x = Nil` do — not
            // the provided `Nil` itself.
            let from_nil = matches!(attr.sigil, '$' | '&') && coerced.is_nil();
            let coerced = if from_nil {
                self.attr_store_nil_default(cn_resolved, &attr.name, attr.sigil, coerced)
            } else {
                coerced
            };
            provided[i] = Some(ProvidedAttr {
                arg_idx,
                value: coerced,
                from_nil,
            });
        }
        provided
    }
}

impl Interpreter {
    // Cost: O(a), a = class attributes, plus coercions and checks.
    pub(super) fn store_ctor_named_value(
        &mut self,
        class_key: &str,
        plan: &NativeCtorPlan,
        attrs: &mut AttrMap,
        attribute: (&str, char),
        value: Value,
    ) -> Result<(), RuntimeError> {
        let (key, sigil) = attribute;
        let class_attrs_info = &*plan.class_attrs;
        let attr_type_constraints = &*plan.type_constraints;
        if let Some(attr) = class_attrs_info.iter().find(|attr| attr.name == key && attr.sigil == sigil)
            && self.attribute_binds_in_mro(class_key, attr)
        {
            self.check_attr_store_type(class_key, key, sigil, value.deref_container())?;
            let storage = super::attribute_storage_key(class_attrs_info, key, sigil);
            crate::runtime::constructor_binding::bind_constructor_attribute(attrs, storage, key, value);
            return Ok(());
        }
        let mut value = value.deref_container();
        // A `Proxy` is FETCHed as it lands in the attribute's
        // Scalar (ADR-0040 §9).
        if sigil == '$' && value.is_proxy_value() {
            value = self.auto_fetch_proxy(&value)?;
        }
        let attr_type_constraint = class_attrs_info
            .iter()
            .find(|attr| attr.name == *key && attr.sigil == sigil)
            .and_then(|attr| {
                super::attribute_type_constraint(
                    class_attrs_info,
                    attr,
                    attr_type_constraints,
                )
            });
        // A coercion-typed attribute (`has Int() $.x`)
        // coerces its provided value through the target
        // type (built-in coercion or a user COERCE method); a
        // native one unboxes it.
        if sigil == '$'
            && let Some(tc) = attr_type_constraint.as_ref()
        {
            value = self.attr_converted_value(key, tc, value)?;
        }
        // An `is Type` container attribute (`has @.a is
        // Buf`) is owned by its DECLARED container type,
        // which coerces the provided value itself (Buf,
        // BagHash, Array[T], ...). It must see the value
        // as supplied: running the generic sigil
        // coercion first list-assigns an already-correct
        // `Buf` into a one-element array (`my @a = $buf`
        // is `[Buf]` in raku too), and the declared type
        // was then rebuilt from that wrapper.
        let is_type = matches!(sigil, '@' | '%')
            .then(|| self.types.attribute_is_type_in_mro(class_key, key))
            .flatten();
        let coerced = if let Some(type_name) = is_type {
            self.coerce_value_to_is_type(&type_name, sigil, value, true)?
        } else {
            let value = self.attr_assignment_source(class_key, key, sigil, value)?;
            crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(value, sigil)
        };
        // Assigning `Nil` to a scalar attribute resets it to its declared
        // type's default (`has T $.value` built with `value => Nil` holds
        // `Any`/`Int`, not `Nil`), as the native constructor path does.
        let coerced = if matches!(sigil, '$' | '&') && coerced.is_nil() {
            self.attr_store_nil_default(class_key, key, sigil, coerced)
        } else if sigil == '&' {
            self.check_attr_store_type(class_key, key, sigil, coerced)?
        } else if is_type_object(&coerced)
            && class_attrs_info
                .iter()
                .any(|attr| attr.name == key && attr.sigil == sigil && attr.where_constraint.is_some())
        {
            // The check of the finished object takes a type object for an
            // attribute nobody set.
            self.check_attr_store_type(class_key, key, sigil, coerced)?
        } else {
            coerced
        };
        let storage_key =
            super::attribute_storage_key(class_attrs_info, key, sigil);
        attrs.insert(
            storage_key,
            Self::itemize_attr_store_value(sigil, coerced),
        );
        Ok(())
    }
}
