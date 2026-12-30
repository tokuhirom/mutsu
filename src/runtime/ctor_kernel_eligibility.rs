use super::*;

impl Interpreter {
    /// Whether `class_name`'s construction is one a kernel can express at
    /// all, whatever the arguments (see the kernel module docs), answered
    /// once per class shape.
    // Cost: O(1) once memoized; the first answer is O(n) over the attributes
    // plus the class-level registry probes.
    pub(crate) fn ctor_kernel_class_ok(
        &mut self,
        class_name: Symbol,
        plan: &NativeCtorPlan,
    ) -> bool {
        if let Some(&ok) = plan.ctor_kernel_class_ok.get() {
            return ok;
        }
        let ok = self.compute_ctor_kernel_class_ok(class_name, plan);
        let _ = plan.ctor_kernel_class_ok.set(ok);
        ok
    }

    // Cost: O(n), n = attributes, plus the class-level registry probes.
    fn compute_ctor_kernel_class_ok(&mut self, class_name: Symbol, plan: &NativeCtorPlan) -> bool {
        let cn = class_name.as_str();
        if plan.defers_initializers()
            || plan.has_build_overrides
            || !plan.attrs_fully_known
            || plan.has_custom_bless
            || plan.has_container_defaults
            || plan.boxing_base.is_some()
            || plan.has_subset_attr
            || plan.user_populate
            || !plan.attr_is_types.is_empty()
            || plan.attr_binds.iter().any(|&b| b)
        {
            return false;
        }
        // A parent's own copy of an attribute is not a slot of the layout
        // (`ctor_by_layer.rs` builds such a class).
        if !self.per_class_attrs_shared(cn).is_empty() {
            return false;
        }
        if plan.class_attrs.iter().any(|a| {
            a.where_constraint.is_some() || a.default_is_trait || a.declared_shape.is_some()
        }) {
            return false;
        }
        if !self.plain_method_lane_class_eligible(class_name)
            || self.types.uninstantiable_error(cn).is_some()
            || self.types.is_carray_repr_class(cn)
            || self.types.buildplan_replaced_in_mro(class_name)
            || self.types.registry().roles.contains_key(cn)
        {
            return false;
        }
        // The payload seeders (`seed_native_subclass_payloads` and kin) and the
        // container-subclass storage key off a builtin class in the MRO; a
        // class whose MRO is its own declarations plus the roots has none.
        // A role the program declared and the class composes carries no
        // builtin payload either.
        self.types.mro_is_user_declared(cn)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether every class and role in `class_name`'s MRO but `Any` and `Mu`
    /// is one the program declares, so that its objects carry no value of a
    /// built-in type.
    // Cost: O(m), m = MRO length.
    pub(crate) fn mro_is_user_declared(&self, class_name: &str) -> bool {
        let mro = self.class_mro(class_name);
        let user_declared = &self.user_declared_classes;
        let registry = self.registry();
        mro.iter().all(|c| {
            *c == crate::sym!("Any")
                || *c == crate::sym!("Mu")
                || user_declared.contains(c.as_str())
                || registry.user_declared_roles.contains(c.as_str())
        })
    }
}
