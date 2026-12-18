//! CORE's `trait_mod:<handles>(Attribute:D $target, $thunk)` candidate,
//! reached when a routine calls it by name on an attribute meta-object.
//!
//! A `handles` written on a `has` line is parsed into `HandleSpec`s and
//! applied while the class body registers. A meta-programming module builds
//! the attribute itself (`Attribute.new(...)` plus `.^add_attribute`) and then
//! calls the trait as a sub, the way the declarator would have (ADT:
//! `trait_mod:<handles>($attr, -> { %handlers{$name} })`). The thunk's value is
//! turned into the same `HandleSpec`s and applied to the attribute's package
//! through the same resolver the `has` line uses, so both forms delegate alike.

use super::*;
use crate::ast::HandleSpec;
use super::registration_class::{ResolvedHandle, make_delegation_method};

/// How deeply nested a `handles` list may be. A list that contains itself
/// (`my @a; @a.push: @a`) would otherwise recurse until the stack overflows.
const MAX_HANDLES_NESTING: usize = 64;

/// The `HandleSpec`s a `handles` thunk's value stands for, the way rakudo's
/// `apply_handles` reads it: a string names a method, a `Pair` renames one
/// (`exposed => target`), a type object forwards that type's methods, a regex
/// forwards the matching names, `*` forwards every unknown method, and a
/// `Positional` (itemized or not) contributes each of its elements.
// Cost: O(n), n = elements of the (possibly nested) value.
pub(crate) fn handle_specs_from_value(
    value: &Value,
    depth: usize,
    out: &mut Vec<HandleSpec>,
) -> Result<(), RuntimeError> {
    if depth > MAX_HANDLES_NESTING {
        return Err(RuntimeError::new(format!(
            "trait_mod:<handles>: list nested deeper than {MAX_HANDLES_NESTING} levels"
        )));
    }
    match value.view() {
        ValueView::VarRef { value, .. } => handle_specs_from_value(value, depth + 1, out)?,
        // An itemized pair is still a pair: the colon pairs of a `«...»` word
        // list come itemized (`handles«fg :bg-pattern<pattern>»`).
        ValueView::Scalar(inner) => handle_specs_from_value(inner, depth + 1, out)?,
        ValueView::Whatever => out.push(HandleSpec::Wildcard),
        ValueView::Pair(key, target) => out.push(HandleSpec::Rename {
            exposed: key.to_string(),
            target: target.to_string_value(),
        }),
        ValueView::ValuePair(key, target) => out.push(HandleSpec::Rename {
            exposed: key.to_string_value(),
            target: target.to_string_value(),
        }),
        ValueView::Package(name) => out.push(HandleSpec::Type(name.resolve().to_string())),
        ValueView::Regex(pattern) => out.push(HandleSpec::Regex(pattern.to_string())),
        // An itemized array is still `Positional`: rakudo's applier iterates
        // its `.list`, so `-> { %h{$k} }` holding an array names each element.
        ValueView::Array(items, kind) => {
            for item in items.items_with_default(kind).iter() {
                handle_specs_from_value(item, depth + 1, out)?;
            }
        }
        ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_) => {
            for item in crate::runtime::utils::value_to_list(value) {
                handle_specs_from_value(&item, depth + 1, out)?;
            }
        }
        _ => out.push(HandleSpec::Name(value.to_string_value())),
    }
    Ok(())
}

impl Interpreter {
    /// CORE's `trait_mod:<handles>(Attribute:D $target, $thunk)`: delegate the
    /// methods the thunk names to the attribute `$target` of its package.
    /// `None` when the first argument is not an attribute meta-object with a
    /// package, so a user candidate or the no-match error answers instead.
    // Cost: O(h + m), h = handled names, m = methods of a handled type.
    pub(crate) fn try_native_attribute_handles(
        &mut self,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [target, thunk] = args else {
            return None;
        };
        let mut obj: &Value = match target.view() {
            ValueView::VarRef { value, .. } => value,
            _ => target,
        };
        while let ValueView::Mixin(inner, _) = obj.view() {
            obj = inner.as_ref();
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = obj.view()
        else {
            return None;
        };
        if !crate::value::attribute_class::is_attribute_class(class_name) {
            return None;
        }
        let (raw_name, package, has_accessor) = {
            let map = attributes.as_map();
            let raw_name = map.get("name").map(|v| v.to_string_value())?;
            let package = match crate::builtins::method_table::attribute_package(obj)?.view() {
                ValueView::Package(p) => p.resolve().to_string(),
                _ => return None,
            };
            let has_accessor = map.get("has_accessor").is_some_and(|v| v.truthy());
            (raw_name, package, has_accessor)
        };
        // Only a class the program declared (or built through the MOP) takes
        // the delegation methods; an attribute with no package answers `Any`.
        if !self.types.registry().classes.contains_key(&package) {
            return None;
        }
        let bare = raw_name.trim_start_matches(|c: char| "$@%&.!".contains(c));
        let attr_var = if has_accessor {
            format!(".{bare}")
        } else {
            format!("!{bare}")
        };
        let value = if matches!(thunk.view(), ValueView::Sub(_)) {
            match self.call_sub_value(thunk.clone(), Vec::new()) {
                Ok(v) => v,
                Err(e) => return Some(Err(e)),
            }
        } else {
            thunk.clone()
        };
        let mut specs = Vec::new();
        if let Err(e) = handle_specs_from_value(&value, 0, &mut specs) {
            return Some(Err(e));
        }
        let resolved = self.resolve_handle_specs_to_names(&specs, &attr_var);
        let owner = Symbol::intern(&package);
        let mut wildcards = Vec::new();
        {
            let mut registry = self.types.registry_mut();
            for handle in &resolved {
                match handle {
                    ResolvedHandle::Method {
                        exposed,
                        target,
                        attr_var,
                    } => {
                        registry.push_user_method(
                            owner,
                            Symbol::intern(exposed),
                            make_delegation_method(attr_var, target),
                        );
                    }
                    ResolvedHandle::Regex { attr_var, pattern } => {
                        wildcards.push(format!("{attr_var}:regex:{pattern}"));
                    }
                    ResolvedHandle::WildcardHandle(attr_var) => wildcards.push(attr_var.clone()),
                }
            }
            if !wildcards.is_empty()
                && let Some(class_def) = registry.classes.get_mut(&package)
            {
                class_def.wildcard_handles.extend(wildcards);
            }
        }
        Some(Ok(Value::NIL))
    }
}
