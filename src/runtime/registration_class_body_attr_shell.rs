//! A nested class declaration's attribute traits run once, in its
//! compile-time shell (#21944).
//!
//! A class declared inside code (`HoistedShell::Nested`, #10470) is composed
//! at compile time by its shell, and registered again in place on every entry
//! of the enclosing code. Rakudo runs the attribute traits once, as the `has`
//! is compiled, before the class composes its roles at the closing brace. The
//! shell therefore runs them, and the in-place registration reuses what they
//! did instead of running them again.

use super::attribute_core_traits::AttrCoreTraitEffects;
use super::registration_class_body::{ClassBodyCx, PendingAttrCompose};
use super::*;

/// What the traits of one attribute left for its class when a nested
/// declaration's shell ran them (see `Registry::nested_shell_attr_traits`).
#[derive(Clone, Default)]
pub(crate) struct ShellAttrTraits {
    /// The `compose` hooks the traits mixed in, held for the real
    /// declaration.
    composes: Vec<PendingAttrCompose>,
    /// The methods the traits added through the MOP (`^add_method`,
    /// `^add_multi_method`), in the order they were added.
    methods: Vec<(Symbol, MethodDef)>,
    /// The attributes the traits added (`^add_attribute`), with their types.
    attributes: Vec<AddedAttribute>,
}

/// An attribute a trait added to the class being declared, and its type.
type AddedAttribute = (ClassAttributeDef, Option<String>);

impl Interpreter {
    /// Run the traits of one class-body attribute, or reuse the run of the
    /// declaration's compile-time shell.
    ///
    /// The shell of a nested declaration runs them when every one of them has
    /// a handler in scope at compile time, and records the `compose` hooks
    /// they queued (instead of running them) and the methods they added in
    /// `Registry::nested_shell_attr_traits`. The in-place registration of that
    /// declaration, which starts the class's methods afresh, then queues those
    /// hooks, adds those methods again and reads CORE's effects off the
    /// attribute's stored meta-object, without dispatching any trait again. An attribute the
    /// shell left alone (a handler declared later than the shell runs) has
    /// its traits run in place, as before.
    // Cost: O(t + m) plus the handlers, t = the attribute's traits, m = the
    // class's user method rows (a shell compares them before and after).
    pub(super) fn apply_attribute_traits_once(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        decl: &crate::opcode::CompiledAttrDecl,
        attr_name: &str,
    ) -> Result<AttrCoreTraitEffects, RuntimeError> {
        if decl.unknown_traits.is_empty() {
            return self.apply_attribute_traits(decl, attr_name, cx.name, &mut cx.pending_attr_composes);
        }
        let key = (cx.name.to_string(), attr_name.to_string());
        if cx.traits_ran_in_shell
            && !cx.is_hoisted_shell.is_shell()
            && let Some(left) = self.types.registry().nested_shell_attr_traits.get(&key).cloned()
        {
            cx.pending_attr_composes.extend(left.composes);
            let owner = Symbol::intern(cx.name);
            for (name, def) in left.methods {
                self.types.registry_mut().push_user_method(owner, name, def);
            }
            if let Some(class) = self.types.registry_mut().classes.get_mut(cx.name) {
                add_attributes(class, left.attributes);
            }
            return Ok(self
                .types.registry()
                .class_attribute_trait_objects
                .get(&key)
                .map(|obj| AttrCoreTraitEffects::read(obj, decl.is_public))
                .unwrap_or_default());
        }
        if cx.is_hoisted_shell != HoistedShell::Nested {
            return self.apply_attribute_traits(decl, attr_name, cx.name, &mut cx.pending_attr_composes);
        }
        if !self.attribute_traits_have_handlers(decl) {
            return Ok(AttrCoreTraitEffects::default());
        }
        let queued_before = cx.pending_attr_composes.len();
        let owner = Symbol::intern(cx.name);
        let methods_before: HashMap<Symbol, usize> = self
            .types.registry()
            .user_method_rows_for_owner(owner)
            .into_iter()
            .map(|(name, defs)| (name, defs.len()))
            .collect();
        let effects =
            self.apply_attribute_traits(decl, attr_name, cx.name, &mut cx.pending_attr_composes)?;
        let methods = self
            .types.registry()
            .user_method_rows_for_owner(owner)
            .into_iter()
            .flat_map(|(name, defs)| {
                let known = methods_before.get(&name).copied().unwrap_or(0);
                defs.into_iter().skip(known).map(move |def| (name, def))
            })
            .collect();
        let attributes = self.attributes_added_to_published(cx);
        // The hooks run at the real declaration, as a class trait's HOW
        // `compose` hook does: the in-place registration rebuilds the class's
        // methods, so a method a hook adds in the shell would not survive.
        let composes = cx.pending_attr_composes.split_off(queued_before);
        self.types.registry_mut()
            .nested_shell_attr_traits
            .insert(key, ShellAttrTraits { composes, methods, attributes });
        Ok(effects)
    }

    /// Take the attributes a trait handler added to the class with
    /// `^add_attribute` into the definition its body is building. The handler
    /// adds them to the published definition, which the next statement of the
    /// body publishes over (Method::Protected, #24215).
    // Cost: O(a), a = the class's attributes.
    pub(super) fn adopt_attributes_added_by_traits(&mut self, cx: &mut ClassBodyCx<'_>) {
        let added = self.attributes_added_to_published(cx);
        add_attributes(&mut cx.class_def, added);
    }

    /// The attributes the published definition of the class has and the one
    /// its body is building lacks.
    // Cost: O(a), a = the class's attributes.
    fn attributes_added_to_published(&self, cx: &ClassBodyCx<'_>) -> Vec<AddedAttribute> {
        let registry = self.types.registry();
        let Some(published) = registry.classes.get(cx.name) else {
            return Vec::new();
        };
        let known: HashSet<(char, &str)> = cx
            .class_def
            .attributes
            .iter()
            .map(|attr| (attr.sigil, attr.name.as_str()))
            .collect();
        published
            .attributes
            .iter()
            .filter(|attr| !known.contains(&(attr.sigil, attr.name.as_str())))
            .map(|attr| (attr.clone(), published.attribute_types.get(&attr.name).cloned()))
            .collect()
    }

    /// Whether every trait of `decl` that dispatches to a `trait_mod:<...>`
    /// handler has one in scope now, with a constant argument if any. `does`
    /// and CORE's own `is box_target` dispatch nothing.
    // Cost: O(t) handler lookups, t = the attribute's traits.
    fn attribute_traits_have_handlers(&mut self, decl: &crate::opcode::CompiledAttrDecl) -> bool {
        decl.unknown_traits.iter().all(|(kind, trait_name, arg)| {
            if kind == "does" || (kind == "is" && trait_name == "box_target") {
                return true;
            }
            // An argument expression is evaluated where the trait runs. The
            // shell runs before the enclosing code (and the class body) has
            // installed its routines and variables, so `is entry(:&coerce)`
            // would capture Nil there (PDF::COS::Tie, #22198): only a
            // constant argument is safe to evaluate in the shell.
            if arg.as_ref().is_some_and(|arg| arg.literal().is_none()) {
                return false;
            }
            let trait_mod_name = format!("trait_mod:<{kind}>");
            !self.trait_handler_packages(&trait_mod_name).is_empty()
                || self.imported_trait_dispatcher(&trait_mod_name).is_some()
        })
    }
}

/// Add `added` to the attributes of `class`.
// Cost: O(n), n = the attributes added.
fn add_attributes(class: &mut ClassDef, added: Vec<AddedAttribute>) {
    for (attribute, type_constraint) in added {
        if let Some(tc) = type_constraint {
            class.attribute_types.insert(attribute.name.clone(), tc);
        }
        class.attributes.push(attribute);
    }
}
