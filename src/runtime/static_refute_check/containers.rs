//! What the sigil of an argument says about it (#25469): `@v` is `Positional`,
//! `%v` is `Associative`, `&v` is `Callable`, whatever they are bound to, and
//! a variable declared with an element type is that of it (`my Int @v` is
//! `Positional[Int]`).

use std::collections::HashMap;

use crate::ast::{Expr, ParamDef, Stmt};
use crate::value::{Value, ValueView};

use super::Survey;
use super::args::core_type_object;

/// The declarations of one variable name, sigil and `!` twigil included.
#[derive(Default)]
pub(super) struct Containers {
    /// The type each says the variable has; `None` for one that is not judged.
    types: Vec<Option<String>>,
    /// The declarations the walk reported by name, less `bare_params`.
    named: usize,
    /// The block parameters without a `ParamDef`, which have no type.
    bare_params: usize,
}

impl Containers {
    /// The type of the variable `name`, when every declaration gives the same.
    // Cost: O(d), d = declarations.
    fn static_type(&self, name: &str) -> Option<&str> {
        if self.types.len() != self.named {
            return None;
        }
        let bare = (self.bare_params > 0).then(|| sigil_role(name)).flatten();
        let mut types = self.types.iter().map(Option::as_deref).chain(bare.map(Some));
        let first = types.next()??;
        types.all(|ty| ty == Some(first)).then_some(first)
    }
}

/// The role every value of a variable with the sigil of `name` does.
// Cost: O(1).
pub(super) fn sigil_role(name: &str) -> Option<&'static str> {
    match name.as_bytes().first()? {
        b'@' => Some("Positional"),
        b'%' => Some("Associative"),
        b'&' => Some("Callable"),
        _ => None,
    }
}

/// [`sigil_role`] of a plain name: a placeholder (`@^v`) and `@_` are not
/// judged.
// Cost: O(1).
fn judged_role(name: &str) -> Option<&'static str> {
    let plain = !matches!(name, "@_" | "%_")
        && name.get(1..)?.starts_with(|c: char| c.is_alphabetic() || c == '_');
    plain.then(|| sigil_role(name)).flatten()
}

/// `role` with the element type written `element` (`Int`, or `Int{Str}` for a
/// hash with a key type).
// Cost: O(t), t = length of `element`.
fn parameterized(role: &str, element: Option<&str>) -> String {
    match element {
        None => role.to_string(),
        Some(element) => match element.strip_suffix('}').and_then(|e| e.split_once('{')) {
            Some((value, key)) => format!("{role}[{value},{key}]"),
            None => format!("{role}[{element}]"),
        },
    }
}

/// The type of an argument with a sigil, without its element type.
// Cost: O(t), t = length of the type.
pub(super) fn sigil_argument(arg: &Value) -> Option<(&'static str, Option<&'static str>)> {
    let ValueView::Package(name) = arg.view() else {
        return None;
    };
    let name = name.as_str();
    let (role, element) = match name.strip_suffix(']').and_then(|n| n.split_once('[')) {
        Some((role, element)) => (role, Some(element)),
        None => (name, None),
    };
    ["Positional", "Associative", "Callable"]
        .into_iter()
        .find(|known| *known == role)
        .map(|role| (role, element))
}

impl<'ast> Survey<'ast> {
    // Cost: O(1) expected.
    fn containers_of(&mut self, name: &str) -> &mut Containers {
        self.containers.entry(name.to_string()).or_default()
    }

    /// Record what the variable or attribute declaration `stmt` says about a
    /// name with a sigil.
    // Cost: O(t), t = traits.
    pub(super) fn note_container_decl(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::VarDecl {
                name,
                type_constraint,
                custom_traits,
                constant,
                is_dynamic,
                ..
            } => {
                let Some(role) = judged_role(name) else {
                    return;
                };
                let mut kinds = custom_traits
                    .iter()
                    .map(|(name, _)| name.as_str())
                    .filter(|name| !super::callees::is_core_trait(name));
                let ty = match (kinds.next(), kinds.next()) {
                    _ if constant.is_some() || *is_dynamic => None,
                    (None, _) => Some(parameterized(role, type_constraint.as_deref())),
                    // `my %v is SetHash`.
                    (Some(kind), None) if type_constraint.is_none() => {
                        core_type_object(kind).map(|_| kind.to_string())
                    }
                    _ => None,
                };
                self.containers_of(name).types.push(ty);
            }
            Stmt::HasDecl {
                name,
                sigil,
                type_constraint,
                hash_key_type,
                type_smiley,
                is_type,
                is_alias,
                ..
            } => {
                let full = format!("{sigil}!{name}");
                let Some(role) = sigil_role(&full) else {
                    return;
                };
                let element = type_constraint
                    .as_ref()
                    .map(|ty| match type_smiley {
                        Some(smiley) if !ty.contains(':') => format!("{ty}:{smiley}"),
                        _ => ty.clone(),
                    });
                let ty = match (element, hash_key_type) {
                    (element, None) => parameterized(role, element.as_deref()),
                    (element, Some(key)) => {
                        format!("{role}[{},{key}]", element.as_deref().unwrap_or("Any"))
                    }
                };
                let declared = self.containers_of(&full);
                declared.types.push(is_type.is_none().then_some(ty));
                declared.named += 1;
                // `has @v` is also read as `@v`.
                if *is_alias {
                    let read = self.containers_of(&format!("{sigil}{name}"));
                    read.types.push(None);
                    read.named += 1;
                }
            }
            _ => {}
        }
    }

    /// Record what the parameter `param` says about a name with a sigil.
    // Cost: O(t), t = length of the type.
    pub(super) fn note_container_param(&mut self, param: &ParamDef) {
        let Some(role) = judged_role(&param.name) else {
            return;
        };
        let slurps = param.slurpy || param.double_slurpy || param.onearg;
        let ty = match param.type_constraint.as_deref() {
            Some(_) if slurps => None,
            element => Some(parameterized(role, element)),
        };
        self.containers_of(&param.name).types.push(ty);
    }

    /// Record that the walk reported a declaration of `name`: a block's
    /// parameter, whose `ParamDef` may follow, when `block`.
    // Cost: O(1) expected.
    pub(super) fn note_container_name(&mut self, name: &str, block: bool) {
        if judged_role(name).is_none() {
            return;
        }
        let declared = self.containers_of(name);
        if block {
            declared.bare_params += 1;
        } else {
            declared.named += 1;
        }
    }

    /// The `ParamDef` of the block parameter `name`, reported before, follows.
    // Cost: O(1) expected.
    pub(super) fn note_param_def_of(&mut self, name: &str) {
        if let Some(declared) = self.containers.get_mut(name) {
            declared.bare_params = declared.bare_params.saturating_sub(1);
            declared.named += 1;
        }
    }
}

/// The type object an argument with a sigil stands for: a variable, an
/// attribute (`@!v`), a declaration (`f(my @v)`), or a core routine (`&say`,
/// a `Sub`).
// Cost: O(d), d = declarations of the name.
pub(super) fn sigil_arg(
    arg: &Expr,
    survey: &Survey<'_>,
    core_subs: bool,
) -> Option<Value> {
    let (sigil, name) = match arg {
        Expr::ArrayVar(name) => ('@', name.as_str()),
        Expr::HashVar(name) => ('%', name.as_str()),
        Expr::CodeVar(name) => ('&', name.as_str()),
        Expr::DoStmt(stmt) => match stmt.as_ref() {
            Stmt::VarDecl { name, .. } => (name.chars().next()?, name.get(1..)?),
            _ => return None,
        },
        _ => return None,
    };
    let full = format!("{sigil}{name}");
    let ty = match survey.containers.get(&full) {
        Some(declared) => declared.static_type(&full)?,
        None if sigil == '&'
            && core_subs
            && !survey.imports
            && !survey.decls.contains_key(name)
            && !survey.code_vars.contains(name)
            && crate::builtins::rakudo_candidates::is_core_sub_name(name) =>
        {
            "Sub"
        }
        None => return None,
    };
    Some(Value::package(crate::symbol::Symbol::intern(ty)))
}

/// Whether `arg` is an expression [`sigil_arg`] may know the type of.
// Cost: O(1).
pub(super) fn sigil_shaped(arg: &Expr) -> bool {
    match arg {
        Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::CodeVar(_) => true,
        Expr::DoStmt(stmt) => {
            matches!(stmt.as_ref(), Stmt::VarDecl { name, .. } if sigil_role(name).is_some())
        }
        _ => false,
    }
}

/// [`Survey::containers`].
pub(super) type ContainerDecls = HashMap<String, Containers>;
