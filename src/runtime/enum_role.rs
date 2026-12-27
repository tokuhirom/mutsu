//! The role an enum composes as: `class C does Day`, `5 but Day`.
//!
//! An enum is no role, but rakudo's `EnumHOW` answers one when the enum is
//! composed (its "composalizer"): a role of the enum's name with an attribute
//! `$.Day` of the enum's type, and one method per member that compares it:
//!
//! ```raku
//! role { has Day $.Day; method Sun { self.Day == 0 }; method Mon { self.Day == 1 } }
//! ```
//!
//! The role is built the first time the enum is composed. It is stored under
//! the enum's key with [`ENUM_ROLE_SITE`] behind it, so it displays as the enum
//! (`Int+{Day}`) and stays a type of its own (`C.new ~~ Day` is `False`).

use super::Interpreter;
use crate::ast::{Expr, HostValue, Stmt};
use crate::symbol::Symbol;
use crate::value::{ENUM_ROLE_SITE, EnumValue, HostValueExt, RuntimeError, Value, ValueView};

/// The parts of the role's source that stand for the enum's own: the
/// attribute's type and a member's value are put into the parsed tree, since
/// neither has a spelling that is valid everywhere.
const MEMBER_VALUE: &str = "__MUTSU_ENUM_MEMBER_VALUE__";

impl Interpreter {
    /// The registry key of the role the enum `key` composes as, which is built
    /// here unless it is already. `None` when `key` is no enum's key.
    // Cost: O(1) hash probes once built; O(m) to build, m = members.
    pub(crate) fn enum_composition_role(
        &mut self,
        key: &str,
    ) -> Result<Option<String>, RuntimeError> {
        let Some(variants) = self.types.registry().enum_types.get(key).cloned() else {
            return Ok(None);
        };
        let role_key = format!("{key}{ENUM_ROLE_SITE}");
        if self.types.registry().roles.contains_key(&role_key) {
            return Ok(Some(role_key));
        }
        let shown = crate::value::user_facing_type_name(key).into_owned();
        let attr = crate::qualified::unqualified_part(Symbol::intern(&shown)).resolve();
        let mut src = format!("role R {{ has $.{attr};");
        for (member, _) in &variants {
            let quoted = member.replace('\\', "\\\\").replace('\'', "\\'");
            src.push_str(&format!(
                " method ::('{quoted}') {{ self.{attr} == {MEMBER_VALUE} }};"
            ));
        }
        src.push('}');
        let mut stmts = crate::runtime::prelude_source::parse_prelude_source(&src)?.0;
        for stmt in &mut stmts {
            if let Stmt::RoleDecl { name, body, .. } = stmt {
                // `GLOBAL::` keeps the key whole in every package.
                *name = Symbol::intern(&format!("GLOBAL::{role_key}"));
                let mut values = variants.iter().map(|(_, value)| value);
                for part in body.iter_mut() {
                    match part {
                        Stmt::HasDecl {
                            type_constraint,
                            default,
                            ..
                        } => {
                            *type_constraint = Some(key.to_string());
                            // Unset, it is the enum itself.
                            let unset = Value::package(Symbol::intern(key));
                            *default = Some(Expr::Host(HostValue::new(unset)));
                        }
                        Stmt::MethodDecl { body, .. } => {
                            if let Some(value) = values.next() {
                                put_member_value(body, value);
                            }
                        }
                        _ => {}
                    }
                }
            }
        }
        self.eval_block_value(&stmts)?;
        Ok(Some(role_key))
    }

    /// The right side of `does`/`but` with an enum in it (or in the list it is)
    /// replaced by the role it composes as; every other value as it is.
    // Cost: O(1) for a single value, O(n) for a list of n roles.
    pub(crate) fn enums_as_roles(&mut self, rhs: Value) -> Result<Value, RuntimeError> {
        if let ValueView::Array(items, kind) = rhs.view() {
            if !items.iter().any(|item| self.is_enum_type_object(item)) {
                return Ok(rhs);
            }
            let mut roles = Vec::with_capacity(items.len());
            for item in items.iter() {
                roles.push(self.enum_as_role(item.clone())?);
            }
            return Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(roles)),
                kind,
            ));
        }
        self.enum_as_role(rhs)
    }

    /// `CALL-ME` and `Range` of an enum's type object or member `target`:
    /// calling either looks the argument up, and an enum of integers has the
    /// range of `Int`. `None` for anything else, and where the enum composes a
    /// role with the method.
    // Cost: O(1) probes, plus the lookup of the argument.
    pub(crate) fn enum_type_call_or_range(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (type_name, is_member) = match target.view() {
            ValueView::Enum { enum_type, .. } => (enum_type, true),
            ValueView::Package(name) if self.is_enum_type_object(target) => (name, false),
            _ => return None,
        };
        if self
            .types
            .registry()
            .user_method_overloads(type_name.as_str(), method)
            .is_some()
        {
            return None;
        }
        if method == "CALL-ME" {
            return Some(if args.is_empty() {
                Err(RuntimeError::new(
                    "Too few positionals passed; expected 2 arguments but got 1",
                ))
            } else {
                self.vm_call_on_value(Value::package(type_name), args.to_vec(), None)
            });
        }
        if !args.is_empty()
            || !self
                .enum_base_type_mro(type_name.as_str())
                .is_some_and(|mro| mro.contains(&"Int"))
        {
            return None;
        }
        Some(if is_member {
            Err(RuntimeError::parameter_invalid_concreteness(
                "Int",
                &crate::value::user_facing_type_name(type_name.as_str()),
                "Range",
                "self",
                false,
                true,
            ))
        } else {
            let end = Value::num(f64::INFINITY);
            Ok(Value::generic_range(
                Value::num(f64::NEG_INFINITY),
                end,
                true,
                true,
            ))
        })
    }

    pub(super) fn is_enum_type_object(&self, value: &Value) -> bool {
        matches!(value.view(), ValueView::Package(name)
            if self.types.registry().enum_types.contains_key(name.as_str()))
    }

    fn enum_as_role(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if !self.is_enum_type_object(&value) {
            return Ok(value);
        }
        let ValueView::Package(name) = value.view() else {
            return Ok(value);
        };
        Ok(match self.enum_composition_role(name.as_str())? {
            Some(role) => Value::package(Symbol::intern(&role)),
            None => value,
        })
    }

    /// The name a `does` clause composes: the role of the enum it names, or the
    /// name as it is.
    // Cost: as `resolve_enum_type_key`, plus building the role once.
    pub(crate) fn does_name_through_enum(&mut self, name: String) -> Result<String, RuntimeError> {
        if self.types.registry().roles.contains_key(name.as_str()) {
            return Ok(name);
        }
        let Some(key) = self.resolve_enum_type_key(&name) else {
            return Ok(name);
        };
        Ok(self.enum_composition_role(&key)?.unwrap_or(name))
    }

    /// The role that `NAME(value)` on the right of `does`/`but` initializes:
    /// the role `name`, or the one the enum `name` composes as.
    // Cost: as `mixin_role_sym`, for an enum plus building its role once.
    pub(crate) fn mixin_role_or_enum(
        &mut self,
        name: Symbol,
    ) -> Result<Option<Symbol>, RuntimeError> {
        if let Some(role) = self.mixin_role_sym(name) {
            return Ok(Some(role));
        }
        let Some(key) = self.resolve_enum_type_key(name.as_str()) else {
            return Ok(None);
        };
        let role = self.enum_composition_role(&key)?;
        Ok(role.map(|role| Symbol::intern(&role)))
    }
}

/// The methods every enum has of its own, as rakudo's `EnumHOW` composes them
/// (`Day.^methods(:local)`).
const ENUM_METHODS: &[&str] = &[
    "new", "enums", "pair", "CALL-ME", "COERCE", "pred", "succ", "clone", "Str", "kv", "gist",
    "raku", "pick", "roll", "Numeric", "Int", "Real", "WHICH", "ACCEPTS", "key", "value",
];

impl crate::runtime::type_state::TypeState {
    /// The methods of the enum `key` of its own; `None` when `key` is no enum.
    /// `Str` is one only of an enum of numbers or strings, whose marker role
    /// has it.
    // Cost: O(1).
    pub(crate) fn enum_own_methods(&self, key: &str) -> Option<Vec<&'static str>> {
        let registry = self.registry();
        let variants = registry.enum_types.get(key)?;
        let mut names = ENUM_METHODS.to_vec();
        if variants
            .first()
            .is_some_and(|(_, value)| value.marker_role().is_none())
        {
            names.retain(|name| *name != "Str");
        }
        Some(names)
    }

    /// Whether `method` is one of the enum `key`'s own, which no role the enum
    /// does replaces.
    // Cost: O(1).
    pub(crate) fn enum_declares(&self, key: &str, method: &str) -> bool {
        self.enum_own_methods(key)
            .is_some_and(|names| names.contains(&method))
            && self.registry().user_method_overloads(key, method).is_none()
    }
}

/// Put `value` in the place of [`MEMBER_VALUE`] in a member's method.
fn put_member_value(body: &mut [Stmt], value: &EnumValue) {
    let value = value.to_value();
    for stmt in body {
        if let Stmt::Expr(Expr::Binary { right, .. }) = stmt {
            **right = Expr::Host(HostValue::new(value.clone()));
        }
    }
}
