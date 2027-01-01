//! The element constraint an element store (`@a[i] = v`, `%h{k} = v`, and
//! their slice forms) checks the stored value against.
//!
//! The constraint belongs to the container (ADR-0042): `@P::a` reached through
//! its package-qualified name is the same `Array[Int]` as `@a` inside
//! `package P { our Int @a }`, but only the declaring name has an entry in the
//! by-name `__mutsu_type::<name>` lane. Reading the lane alone let
//! `@P::a[5] = "x"` through while `@P::a.push("x")` (which reads the container)
//! was refused (#10411).
use super::*;

impl Interpreter {
    /// The element type an element store into the `@`/`%` variable `var_name`
    /// must satisfy: the by-name constraint when the variable has one,
    /// otherwise the element type its current container carries
    /// (`Array[Int]`, `Hash[Int]`). `None` for an unconstrained container.
    ///
    /// A `$`-sigil name only consults the by-name lane, as before: its lane
    /// constraint describes the scalar, and the callers reduce it to an element
    /// type themselves.
    // Cost: O(1) amortized (one env probe and one metadata read; the
    // returned name is cloned, O(t), t = type-name length).
    pub(crate) fn element_store_constraint(
        &self,
        decl: StoreDecl<'_>,
        var_name: &str,
    ) -> Option<String> {
        if let Some(constraint) = self.decl_type_constraint(decl, var_name) {
            return Some(constraint);
        }
        if !var_name.starts_with(['@', '%']) {
            return None;
        }
        // The env shows a module's routine the caller's variable of the name.
        let container = match self.unit_lexical_slot(var_name, None) {
            Some(own) => own.deref_container(),
            None => self.env().get(var_name)?.deref_container(),
        };
        if !matches!(container.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            return None;
        }
        let info = self.types.container_type_metadata(&container)?;
        if matches!(info.value_type.as_str(), "" | "Any" | "Mu") {
            return None;
        }
        Some(info.value_type)
    }

    /// The element type of the container a subscript of `var_name` stores
    /// into: an `@`/`%` variable's own, and for a `$` variable or a sigilless
    /// name that of the container it holds (`my $a = Array[Int].new`), else
    /// the one its declared container type implies (`my array[uint8] $a`).
    // Cost: O(1), as the lookups it combines.
    pub(super) fn subscripted_element_constraint(
        &self,
        decl: StoreDecl<'_>,
        var_name: &str,
        held: &Option<Value>,
    ) -> Option<String> {
        if var_name.starts_with(['@', '%']) {
            return self.element_store_constraint(decl, var_name);
        }
        let held = held.as_ref().map(Value::descalarize);
        self.bound_container_element_constraint(held).or_else(|| {
            if crate::runtime::term_names::term_spelling(var_name).is_some() {
                return None;
            }
            let declared = self.element_store_constraint(decl, var_name)?;
            self.scalar_container_element_constraint(&declared)
        })
    }

    /// The type of the elements of the container the variable `var_name` holds,
    /// from the type `declared` for the variable: an `@`/`%` variable is
    /// declared with its element type, a `$` variable or a sigilless name with
    /// that of the container (`my Array $a` says nothing of the elements).
    // Cost: O(t), t = length of the type name.
    pub(super) fn declared_element_type(
        &self,
        var_name: &str,
        declared: Option<String>,
    ) -> Option<String> {
        if var_name.starts_with(['@', '%']) {
            return declared;
        }
        declared.and_then(|declared| self.scalar_container_element_constraint(&declared))
    }

    /// The element type a store through a sigilless name is checked against:
    /// the name is the bound container itself, which carries its own.
    // Cost: O(1).
    pub(crate) fn bound_container_element_constraint(
        &self,
        container: Option<&Value>,
    ) -> Option<String> {
        let container =
            container.filter(|c| matches!(c.view(), ValueView::Array(..) | ValueView::Hash(..)))?;
        let info = self.types.container_type_metadata(container)?;
        Some(info.value_type).filter(|ty| !matches!(ty.as_str(), "" | "Any" | "Mu"))
    }
}
