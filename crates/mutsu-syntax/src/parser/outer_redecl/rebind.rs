//! A `:=` whose target a signature or a declaration fixed for good:
//! `sub f($x) { $x := 1 }` is `X::Bind::Rebind` at compile time, and so is a
//! bind of a term, a type or a routine. A target that names no lexical at all
//! (`$?FILE`, `$0`, `$Foo::x`) is `X::Bind`.
//!
//! The scope walk (the parent module) records, for every name a scope
//! declares, whether it can be bound again; a bind asks the innermost scope
//! that declares its target.

use super::{Ctx, ScopeDiagnostic};
use crate::ast::var_marks::TermMark;
use crate::ast::{ConstantSigil, ParamDef, Stmt};

/// Whether a declared name can be the target of `:=`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rebind {
    Allowed,
    /// A parameter without `is rw` or `is copy`.
    Parameter,
    /// An `&` parameter.
    Code,
    /// A sigilless name.
    Term,
    /// A class, role, subset, enumeration or other package.
    Type,
    /// A constant with a sigil, a native variable or the variable of a
    /// placeholder: no target of `:=` at all.
    NoTarget,
    /// The bare name of a routine (`f := 3`), a call that lacks its argument.
    RoutineName,
}

/// The key of a declared or bound name: its sigil and name, with `\` for a
/// sigilless one. `None` for a name with a twigil and for a package-qualified
/// or compiler-made one.
// Cost: O(|name|).
pub(super) fn bind_key(name: &str, sigilless: bool) -> Option<String> {
    let (sigil, base) = match name.chars().next()? {
        c @ ('@' | '%' | '$' | '&' | '\\') => (c, &name[1..]),
        _ => ('$', name),
    };
    let sigil = if sigilless { '\\' } else { sigil };
    let first = base.chars().next()?;
    // A type is declared under its qualified name, a sigilless target.
    let qualified = base.contains(':') && sigil != '\\';
    if !(first.is_alphabetic() || first == '_') || base.starts_with("__") || qualified {
        return None;
    }
    Some(format!("{sigil}{base}"))
}

/// The key of the dynamic variable `name` (`*x`, `@*x`), `None` for any other
/// name.
// Cost: O(|name|).
fn dynamic_key(name: &str) -> Option<String> {
    let (sigil, base) = match name.chars().next()? {
        c @ ('@' | '%' | '&') => (c, &name[1..]),
        _ => ('$', name),
    };
    base.starts_with('*').then(|| format!("{sigil}{base}"))
}

/// Whether a sigiled name (`x`, `@x`) can never be the target of `:=`: one
/// with a twigil that names no container of its own (`$.x`, `$^x`, `$:x`,
/// `$?X`), a match variable (`$0`), and a variable of a package. The
/// pseudo-packages that lead to a scope (`$MY::x`, `$OUTER::x`) are targets.
// Cost: O(|name|).
fn names_no_target(name: &str) -> bool {
    let base = name.strip_prefix(['@', '%', '$', '&']).unwrap_or(name);
    let operator = name.starts_with('&') && base.contains(":<");
    if base.starts_with("::") || operator {
        return false;
    }
    if let Some((package, _)) = base.split_once("::") {
        let scope = !package.starts_with(['!', '*'])
            && crate::parser::primary::var::is_pseudo_package(package)
            && !matches!(package, "GLOBAL" | "PROCESS");
        return !scope && !package.is_empty();
    }
    base.len() > 1 && base.starts_with(['.', '^', ':', '?'])
        || !base.is_empty() && base.bytes().all(|b| b.is_ascii_digit())
}

/// Whether a declaration's type is a native one (`int $x`), whose variable
/// holds a value and no container.
// Cost: O(|name|).
fn is_native(type_constraint: Option<&str>) -> bool {
    type_constraint.is_some_and(crate::native_types::is_native_type_name)
}

/// What a parameter lets `:=` do to its name.
// Cost: O(t), t = traits of the parameter.
fn param_rebind(def: &ParamDef) -> Rebind {
    if def.sigilless {
        Rebind::Term
    } else if def.traits.iter().any(|t| t == "rw")
        || def.traits.iter().any(|t| t == "copy") && !is_native(def.type_constraint.as_deref())
    {
        Rebind::Allowed
    } else if def.name.starts_with('&') {
        Rebind::Code
    } else {
        Rebind::Parameter
    }
}

/// A name of a signature.
pub(super) struct Param {
    key: String,
    rebind: Rebind,
    /// Whether the name is a variable of the routine. The `x` of `:x($y)`
    /// only names the argument.
    symbol: bool,
}

/// What each of `defs`, sub-signatures included, declares.
// Cost: O(p), p = parameters, nested ones included.
pub(super) fn param_rebinds<'a>(defs: impl IntoIterator<Item = &'a ParamDef>) -> Vec<Param> {
    let mut declared = Vec::new();
    let mut pending: Vec<&ParamDef> = defs.into_iter().collect();
    while let Some(def) = pending.pop() {
        if let Some(nested) = &def.sub_signature {
            pending.extend(nested);
        }
        if let Some(nested) = &def.outer_sub_signature {
            pending.extend(nested);
        }
        let captured = def.type_capture.as_deref();
        declared.extend(captured.and_then(|t| bind_key(t, true)).map(|key| Param {
            key,
            rebind: Rebind::Type,
            symbol: false,
        }));
        // The `self` of `method m(A:D: $x)` is no variable.
        let alias = def.named_alias && def.sub_signature.is_some();
        let key = bind_key(&def.name, def.sigilless).or_else(|| dynamic_key(&def.name));
        declared.extend(key.map(|key| Param {
            key,
            rebind: param_rebind(def),
            symbol: !alias && !def.implicit_invocant,
        }));
    }
    declared
}

/// [`param_rebinds`] of a `<->` block, whose parameters are all `is rw`.
// Cost: as `param_rebinds`.
pub(super) fn rw_param_rebinds<'a>(defs: impl IntoIterator<Item = &'a ParamDef>) -> Vec<Param> {
    let mut declared = param_rebinds(defs);
    for param in &mut declared {
        if matches!(param.rebind, Rebind::Parameter) {
            param.rebind = Rebind::Allowed;
        }
    }
    declared
}

impl Ctx {
    /// Records that the innermost scope declares `name`.
    // Cost: O(|name|).
    pub(super) fn note_rebind(&mut self, name: &str, sigilless: bool, rebind: Rebind) {
        if let Some(key) = bind_key(name, sigilless)
            && let Some(scope) = self.scopes.last_mut()
        {
            scope.rebinds.insert(key, rebind);
        }
    }

    /// Records the one parameter of a block, which has no traits: `name` with
    /// a `\` in front if it is sigilless.
    // Cost: O(|name|).
    pub(super) fn note_block_param(&mut self, name: &str) {
        let rebind = match name.chars().next() {
            Some('\\') => Rebind::Term,
            Some('&') => Rebind::Code,
            _ => Rebind::Parameter,
        };
        self.note_rebind(name, name.starts_with('\\'), rebind);
        self.note_name(name, false);
        self.imply_param(name, name.starts_with('\\'));
    }

    /// Records the parameters of the innermost scope ([`param_rebinds`]).
    // Cost: O(p), p = parameters.
    pub(super) fn note_params(&mut self, params: Vec<Param>) {
        for Param {
            key,
            rebind,
            symbol,
        } in params
        {
            if symbol {
                self.imply_param(&key, key.starts_with('\\'));
            }
            self.note_name(&key, false);
            if let Some(scope) = self.scopes.last_mut() {
                scope.rebinds.insert(key, rebind);
            }
        }
    }

    /// Records the variable a `Stmt::VarDecl` declares.
    // Cost: O(|name|).
    pub(super) fn note_var_decl(&mut self, stmt: &Stmt) {
        if let Stmt::VarDecl {
            name,
            marks,
            constant,
            type_constraint,
            is_our,
            ..
        } = stmt
        {
            let native =
                !name.starts_with(['@', '%', '&']) && is_native(type_constraint.as_deref());
            let term_constant = matches!(constant, Some(ConstantSigil::Term));
            let sigilless = marks.term != TermMark::No || term_constant;
            let rebind = if marks.term == TermMark::Slot {
                // The bind of its initializer, under a statement modifier, is
                // still to come (`my \x = $_ given 5`).
                Rebind::Allowed
            } else if sigilless {
                Rebind::Term
            } else if constant.is_some() || native {
                Rebind::NoTarget
            } else if marks.pointy_readonly {
                // The parameter of a `with` or `given` block.
                Rebind::Parameter
            } else {
                Rebind::Allowed
            };
            self.note_rebind(name, sigilless, rebind);
            if sigilless || name.starts_with('&') {
                self.note_name(name, *is_our);
            }
        }
    }

    /// Records a type or package declaration.
    // Cost: O(|name|).
    pub(super) fn note_type(&mut self, name: &str) {
        self.note_rebind(name, true, Rebind::Type);
    }

    /// Records a routine declaration, which is in effect in its whole scope: a
    /// bind before it is refused too.
    // Cost: O(|name|).
    pub(super) fn note_routine(&mut self, name: &str) {
        let Some(key) = bind_key(&format!("&{name}"), false) else {
            return;
        };
        let Some(scope) = self.scopes.last_mut() else {
            return;
        };
        let bare = scope.code_binds.remove(&format!("\\{name}"));
        let earlier = scope.code_binds.remove(&key);
        scope.rebinds.insert(key.clone(), Rebind::Code);
        if let Some(line) = earlier
            && self.found.is_none()
        {
            self.found = Some(ScopeDiagnostic::Rebind(key, Rebind::Code, line));
        } else if let Some(line) = bare
            && self.found.is_none()
        {
            self.found = Some(ScopeDiagnostic::BindAfterRoutine(line));
        }
    }

    /// Records the plain name a placeholder parameter (`$^x`, `$:x`) declares.
    // Cost: O(|name|).
    pub(super) fn note_placeholder(&mut self, sigil: char, name: &str) {
        if let Some(plain) = name.strip_prefix(['^', ':'])
            && !plain.starts_with(':')
        {
            self.note_rebind(&format!("{sigil}{plain}"), false, Rebind::NoTarget);
            self.declare_placeholder(sigil, name);
        }
    }

    /// Checks the target of a `:=`; `sigilless` for a term, whose name may
    /// also say so itself with a `\`.
    // Cost: O(d + |name|), d = lexical scope depth.
    pub(super) fn check_rebind(&mut self, name: &str, sigilless: bool) {
        if self.found.is_some() || self.in_signature_bind {
            return;
        }
        let sigilless = sigilless || name.starts_with('\\');
        if name == "\\self" || !sigilless && names_no_target(name) {
            self.found = Some(ScopeDiagnostic::NoBindTarget(self.line));
            return;
        }
        let Some(key) = bind_key(name, sigilless) else {
            return;
        };
        let declared = self
            .scopes
            .iter()
            .rev()
            .find_map(|scope| scope.rebinds.get(&key).copied());
        let rebind = declared.unwrap_or_else(|| self.undeclared_rebind(&key));
        self.found = match rebind {
            Rebind::Allowed => None,
            Rebind::NoTarget => Some(ScopeDiagnostic::NoBindTarget(self.line)),
            Rebind::RoutineName => Some(ScopeDiagnostic::BindAfterRoutine(self.line)),
            _ => {
                let symbol = key.trim_start_matches('\\').to_string();
                Some(ScopeDiagnostic::Rebind(symbol, rebind, self.line))
            }
        };
    }

    /// What `:=` may do to `key`, which no scope of the unit has declared so
    /// far. A bind of a `&` name is remembered for [`Self::note_routine`].
    // Cost: O(d + |key|), d = lexical scope depth.
    fn undeclared_rebind(&mut self, key: &str) -> Rebind {
        if let Some(routine) = key.strip_prefix('&') {
            if crate::core_routine_names::is_core_routine(routine) {
                return Rebind::NoTarget;
            }
            for scope in &mut self.scopes {
                scope.code_binds.entry(key.to_string()).or_insert(self.line);
            }
            return Rebind::Allowed;
        }
        match key.strip_prefix('\\') {
            Some("i") => Rebind::Term,
            Some(term) if crate::known_types::is_known_type_constraint(term) => Rebind::Type,
            // The implicit slurpies of a block that does not declare them.
            None if key == "@_" || key == "%_" => Rebind::NoTarget,
            Some(name) => {
                let routine = format!("&{name}");
                if self.scopes.iter().any(|s| s.rebinds.contains_key(&routine)) {
                    return Rebind::RoutineName;
                }
                for scope in &mut self.scopes {
                    scope.code_binds.entry(key.to_string()).or_insert(self.line);
                }
                Rebind::Allowed
            }
            _ => Rebind::Allowed,
        }
    }
}
