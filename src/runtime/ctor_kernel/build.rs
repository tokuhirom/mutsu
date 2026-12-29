//! Building a construction kernel for one class shape and key set (see the
//! parent module's doc).

use super::*;

impl Interpreter {

    /// Build the kernel for one key set, or `None` when an attribute or
    /// argument needs something the kernel does not express.
    // Cost: O(a + n) plus a registry probe per typed attribute, once per shape.
    pub(super) fn build_ctor_kernel(
        &mut self,
        class_name: Symbol,
        plan: &NativeCtorPlan,
        keys: &[Box<str>],
    ) -> Option<CtorKernel> {
        let cn = class_name.as_str();
        let n = plan.class_attrs.len();
        let mut provided = vec![false; n];
        let mut steps = Vec::with_capacity(keys.len());
        // Definedness smileys (`Str:D $.x`): checked per call for a provided
        // value, and once here for an unprovided attribute's seed.
        let smileys = self.types.plan_smiley_rules(cn, plan);
        let definite_of = |attr: &crate::runtime::ClassAttributeDef| {
            smileys
                .smileys
                .iter()
                .find(|(name, _, _)| *name == attr.name)
                .and_then(|(_, smiley, _)| match smiley.as_str() {
                    "D" => Some(true),
                    "U" => Some(false),
                    _ => None,
                })
        };
        for (pos, key) in keys.iter().enumerate() {
            // `bless(*%attrinit)` keeps the last of a repeated name; the
            // kernel does not model that.
            if keys[..pos].contains(key) {
                return None;
            }
            let Some(i) = plan
                .attr_index
                .get(&**key)
                .map(|&i| i as usize)
                .filter(|&i| plan.attr_buildable[i])
            else {
                // The general path builds a Match from its own arguments.
                if plan.is_match_class && is_match_argument(key) {
                    return None;
                }
                steps.push(ArgStep::Skip);
                continue;
            };
            let attr = &plan.class_attrs[i];
            let native = plan.attr_constraints[i]
                .as_deref()
                .filter(|_| attr.sigil == '$')
                .and_then(NativeKind::of);
            // An `@`/`%` attribute of a plain nominal element type
            // (`has Node %.children`): the general path's typed-container
            // finalization runs per call (`finalize_typed_container_attr`).
            let elem_typed =
                matches!(attr.sigil, '@' | '%') && plan.attr_constraints[i].as_deref().is_some_and(plain_elem_type);
            let typed = match plan.attr_constraints[i].as_deref() {
                Some(_) if native.is_some() || elem_typed => false,
                None => false,
                Some(_) if attr.sigil != '$' => return None,
                Some(tc)
                    if crate::runtime::methods_object::native_scalar_default(tc).is_some()
                        || self.types.coercion_of(tc).is_some()
                        || crate::runtime::methods_object::is_native_coercion_ctor_constraint(tc)
                        || tc.contains(['[', ':', '('])
                        // The general path tells the package's type from a
                        // caller's lexical one (#23111).
                        || self.type_object_spelling(tc).is_some() =>
                {
                    return None;
                }
                Some(_) => true,
            };
            if !typed
                && native.is_none()
                && !elem_typed
                && self.attr_store_has_constraint(cn, &attr.name)
            {
                return None;
            }
            // A smiley on an `@`/`%` attribute constrains its elements: the
            // general path's.
            let definite = definite_of(attr);
            if native.is_some() && definite.is_some() {
                return None;
            }
            if definite.is_some() && attr.sigil != '$' {
                return None;
            }
            provided[i] = true;
            // The type an attribute names is fixed by the class shape the
            // kernel is built for, so its memo key is too.
            let memo = plan.attr_constraints[i]
                .as_deref()
                .filter(|_| typed)
                .and_then(|tc| self.declared_type_memo_key(tc));
            steps.push(ArgStep::Store {
                attr_idx: i as u32,
                sym: plan.attr_syms[i],
                slot: kernel_slot(plan, plan.attr_syms[i]),
                sigil: attr.sigil,
                check: StoreCheck {
                    typed,
                    memo,
                    definite,
                    native,
                    elem_typed,
                },
            });
        }
        let mut template = AttrMap::with_layout(plan.layout.clone());
        let mut fresh = Vec::new();
        let mut fresh_typed = Vec::new();
        for (i, (attr, &sym)) in plan.class_attrs.iter().zip(plan.attr_syms.iter()).enumerate() {
            if provided[i] {
                continue;
            }
            if attr.is_required.is_some() {
                return None;
            }
            // A default the attribute's coercion type converts
            // (`has Int() $.x = "42"`): the general path coerces it in its
            // final pass, which the template does not repeat.
            if attr.default.is_some()
                && plan.attr_constraints[i].as_deref().is_some_and(|tc| {
                    self.types.coercion_of(tc).is_some()
                        || crate::runtime::methods_object::is_native_coercion_ctor_constraint(tc)
                        || tc.contains('(')
                })
            {
                return None;
            }
            match &attr.default {
                default
                    if matches!(attr.sigil, '@' | '%')
                        || (attr.sigil == '$'
                            && !attr.default_is_seed
                            && plan.attr_constraints[i].is_none()
                            && default.as_ref().is_some_and(is_constant_container)) =>
                {
                    let contents = match default {
                        Some(arg) => Some(self.constant_attr_container(class_name, attr, arg)?),
                        None => None,
                    };
                    let own = FreshAttr {
                        attr_idx: i as u32,
                        sym,
                        sigil: attr.sigil,
                        slot: kernel_slot(plan, sym),
                        contents,
                    };
                    match plan.attr_constraints[i].as_deref() {
                        None => fresh.push(own),
                        Some(tc) if plain_elem_type(tc) => fresh_typed.push(own),
                        Some(_) => return None,
                    }
                }
                None => {
                    let seed = match plan.attr_seeds[i] {
                        AttrSeed::NativeInt => Value::int(0),
                        AttrSeed::NativeNum => Value::num(0.0),
                        AttrSeed::NativeStr => Value::str(String::new()),
                        AttrSeed::TypeObject(t) => Value::package(t),
                        AttrSeed::Container => return None,
                    };
                    template.insert_seed(sym, Self::itemize_attr_store_value(attr.sigil, seed));
                }
                Some(_) if attr.sigil != '$' => return None,
                Some(arg) if attr.default_is_seed => {
                    // The zero the parser gives every native attribute
                    // (`has int $.n`) is known now, as a literal of the
                    // native's own kind; any other seed default (one a
                    // coercion type converts, `has Int() $.x = "42"`) once
                    // the general path has evaluated it.
                    let native_zero = self.module.decl_arg_constant(arg).filter(|lit| {
                        matches!(
                            (&plan.attr_seeds[i], lit.view()),
                            (AttrSeed::NativeInt, ValueView::Int(_))
                                | (AttrSeed::NativeNum, ValueView::Num(_))
                                | (AttrSeed::NativeStr, ValueView::Str(_))
                        )
                    });
                    let seed = match native_zero {
                        Some(lit) => lit.into_owned(),
                        None => plan.seed_defaults.get(i)?.get()?.clone(),
                    };
                    let seed = crate::runtime::methods_signature::coerce_attr_value_by_sigil(seed, '$');
                    template.insert_seed(sym, Self::itemize_attr_store_value('$', seed));
                }
                Some(arg) => {
                    let lit = self.module.decl_arg_constant(arg)?.into_owned();
                    if lit.is_nil() || !lit.is_inert_scalar_store_payload() {
                        return None;
                    }
                    let lit = match plan.attr_constraints[i]
                        .as_deref()
                        .and_then(|tc| self.types.native_store_value(tc, &lit))
                    {
                        Some(stored) => stored.ok()?,
                        None => lit,
                    };
                    // One its type refuses is the general path's error.
                    let constraint = plan.attr_constraints[i].as_deref();
                    if !crate::runtime::literal_needs_no_type_check('$', &lit, constraint)
                        && !matches!(self.declared_type_accepts(constraint?, &lit), Ok(true))
                    {
                        return None;
                    }
                    let val = crate::runtime::methods_signature::coerce_attr_value_by_sigil(lit, '$');
                    template.insert(sym, Self::itemize_attr_store_value('$', val));
                }
            }
        }
        // An unprovided attribute's seed that violates its smiley is the
        // general path's error, raised on every such construction.
        for (i, (attr, &sym)) in plan.class_attrs.iter().zip(plan.attr_syms.iter()).enumerate() {
            if provided[i] {
                continue;
            }
            if let Some(want) = definite_of(attr) {
                if attr.sigil != '$' {
                    return None;
                }
                let seed = template.get(sym)?;
                if crate::runtime::types::value_is_defined(seed) != want {
                    return None;
                }
            }
        }
        // An object of a `Match` class, given none of `Match`'s own
        // arguments, is an empty one.
        if plan.is_match_class {
            template.insert(crate::value::match_view::cursor_match_marker(), Value::FALSE);
        }
        Some(CtorKernel {
            steps: steps.into_boxed_slice(),
            template,
            fresh: fresh.into_boxed_slice(),
            fresh_typed: fresh_typed.into_boxed_slice(),
        })
    }

}

/// `sym`'s slot in the layout a kernel's template uses.
// Cost: O(1).
fn kernel_slot(plan: &NativeCtorPlan, sym: Symbol) -> Option<u32> {
    plan.layout
        .slot_of(sym)
        .and_then(|slot| u32::try_from(slot).ok())
}

/// Whether the default `arg` builds a container of constants.
// Cost: O(n), n = ops of the default.
fn is_constant_container(arg: &crate::opcode::DeclTraitArg) -> bool {
    matches!(arg, crate::opcode::DeclTraitArg::Compiled(chunk) if chunk.builds_constant_container())
}

/// Whether an `@`/`%` attribute's element type is a plain nominal name the kernel
/// leaves to `finalize_typed_container_attr`: no parameterization, coercion,
/// object-hash key type, smiley or native type.
// Cost: O(|tc|).
fn plain_elem_type(tc: &str) -> bool {
    !tc.contains(['[', '(', '{'])
        && crate::runtime::types::strip_type_smiley(tc).1.is_none()
        && crate::runtime::methods_object::native_scalar_default(tc).is_none()
}
