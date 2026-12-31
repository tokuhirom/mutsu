//! The names through which a native variable or element is read.
//!
//! `my $m := $n` over a `my int $n`, `my \m = $n`, the `$_` of `given $n`, and
//! the topic or raw parameter of a loop or `.map` over a `my int @n` are the
//! native container under another name, so `multi b(int)` takes them as it takes
//! `$n` (#23866). A parameter that copies its argument holds a boxed value.

use super::*;

/// The key of the sigilless term `name`; a `$name` beside it is another variable.
// Cost: O(n), n = bytes of the name.
fn term_key(name: &str) -> String {
    format!("\\{}", name.trim_start_matches('\\'))
}

/// The variables a signature declares, those of the signatures nested in it
/// (`($v, $b)`) among them.
// Cost: O(p), p = parameters at every depth.
pub(super) fn signature_names<'a>(
    params: &'a [String],
    param_defs: &'a [crate::ast::ParamDef],
) -> Vec<&'a str> {
    let mut names: Vec<&str> = params.iter().map(String::as_str).collect();
    let mut pending: Vec<&crate::ast::ParamDef> = param_defs.iter().collect();
    while let Some(param) = pending.pop() {
        names.push(&param.name);
        for nested in [&param.sub_signature, &param.outer_sub_signature] {
            pending.extend(nested.iter().flatten());
        }
    }
    names
}

impl Compiler {
    /// The declared type of the variable `name`, or the native type of what it
    /// is an alias of.
    // Cost: O(1).
    pub(super) fn declared_or_viewed_type(&self, name: &str) -> Option<&String> {
        self.local_types
            .get(name)
            .or_else(|| self.native_attributes.get(name))
            .or_else(|| self.native_views.get(name))
    }

    /// The native type of the sigilless term `name`.
    // Cost: O(1).
    pub(super) fn native_term_type(&self, name: &str) -> Option<&str> {
        if self.native_views.is_empty() {
            return None;
        }
        self.native_views.get(&term_key(name)).map(String::as_str)
    }

    /// Note that the scalar `name` is declared or bound here: to `source`, or
    /// to a container of its own.
    // Cost: O(d), d = dimensions of a subscript in `source`.
    pub(super) fn note_native_view(&mut self, name: &str, term: bool, source: Option<&Expr>) {
        let native = source.and_then(|source| self.viewed_native_type(source));
        if native.is_none() && self.native_views.is_empty() {
            return;
        }
        let key = if term {
            term_key(name)
        } else {
            name.to_string()
        };
        match native {
            Some(native) => self.native_views.insert(key, native),
            None => self.native_views.remove(&key),
        };
    }

    /// Note that the constant `name` is declared here with the type
    /// `type_constraint`: `my int constant P = 5` is a native value, which a
    /// lone `multi f(int)` takes.
    // Cost: O(n), n = bytes of the name.
    pub(super) fn note_native_constant(&mut self, name: &str, type_constraint: Option<&str>) {
        let native = type_constraint
            .filter(|spelled| crate::native_types::is_native_array_element_type(spelled));
        if native.is_none() && self.native_views.is_empty() {
            return;
        }
        match native {
            Some(native) => self.native_views.insert(term_key(name), native.to_string()),
            None => self.native_views.remove(&term_key(name)),
        };
    }

    /// The native type of the container `source` names.
    // Cost: O(d), d = dimensions of a subscript.
    // ast-walkers: allow -- a spine: the one container a bind names
    fn viewed_native_type(&self, source: &Expr) -> Option<String> {
        match source.peel_parens() {
            source @ (Expr::Var(_)
            | Expr::BareWord(_)
            | Expr::Index { .. }
            | Expr::MultiDimIndex { .. }) => {
                self.declared_native_arg_type(source).map(str::to_string)
            }
            // `my @b := @n`.
            Expr::ArrayVar(_) => self.native_item_type(source),
            // `given $n -> \x { ... }`.
            Expr::GivenPointyTopic => self.native_views.get("_").cloned(),
            _ => None,
        }
    }

    /// The native type of the items a loop over `iterable` hands its body.
    // Cost: O(d), d = depth of the calls and prefixes around the array.
    // ast-walkers: allow -- a spine: follows the array whose elements are listed
    pub(super) fn native_item_type(&self, iterable: &Expr) -> Option<String> {
        match iterable.peel_parens() {
            Expr::ArrayVar(name) => {
                // `@.n` reads the attribute `@!n`.
                let array = match name.strip_prefix('.') {
                    Some(attribute) => format!("@!{attribute}"),
                    None => format!("@{name}"),
                };
                self.declared_or_viewed_type(&array)
                    .filter(|element| crate::native_types::is_native_array_element_type(element))
                    .cloned()
            }
            // `for $n { ... }`.
            scalar @ Expr::Var(_) => self.viewed_native_type(scalar),
            // `for @n[0, 1]`.
            Expr::Index {
                target,
                is_positional: true,
                ..
            } if matches!(target.as_ref(), Expr::ArrayVar(_)) => self.native_item_type(target),
            // `for |@n`.
            Expr::Unary {
                op: TokenKind::Pipe,
                expr,
                ..
            } => self.native_item_type(expr),
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty()
                && name.with_str(|n| matches!(n, "values" | "reverse"))
                && matches!(target.as_ref(), Expr::ArrayVar(_)) =>
            {
                self.native_item_type(target)
            }
            _ => None,
        }
    }

    /// Enter a body whose `$_` is an item of the native type `native`, or of
    /// none. Returns what [`Self::leave_native_topic`] takes.
    // Cost: O(1).
    pub(super) fn enter_native_topic(&mut self, native: Option<String>) -> Option<String> {
        match native {
            Some(native) => self.native_views.insert("_".to_string(), native),
            None => self.native_views.remove("_"),
        }
    }

    // Cost: O(1).
    pub(super) fn leave_native_topic(&mut self, outer: Option<String>) {
        self.enter_native_topic(outer);
    }

    /// Note the parameters of a block whose items are of the native type
    /// `native`: a raw or `is rw` one is the item, another a copy.
    // Cost: O(p), p = parameters.
    pub(super) fn note_native_params<'p>(
        &mut self,
        param_defs: impl IntoIterator<Item = &'p crate::ast::ParamDef>,
        native: Option<&String>,
        rw_block: bool,
    ) {
        for def in param_defs {
            let holds_item =
                rw_block || def.sigilless || def.traits.iter().any(|t| t == "rw" || t == "raw");
            let native = native.filter(|_| {
                holds_item
                    && !def.is_variadic()
                    && !def.named
                    && def.type_constraint.is_none()
                    && !def.name.starts_with(['@', '%', '&'])
            });
            let key = if def.sigilless {
                term_key(&def.name)
            } else {
                def.name.clone()
            };
            match native {
                Some(native) => self.native_views.insert(key, native.clone()),
                None => self.native_views.remove(&key),
            };
        }
    }

    /// Give the block `callee` compiles the native names around it.
    // Cost: O(v), v = typed variables in scope.
    pub(super) fn pass_native_views(
        &mut self,
        callee: &mut Compiler,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
    ) {
        let native = self.pending_callback_native.take();
        if self.native_views.is_empty() && native.is_none() && self.local_types.is_empty() {
            return;
        }
        callee.native_views = self.native_views.clone();
        for name in params {
            callee.native_views.remove(name);
        }
        callee.note_native_params(param_defs, native.as_ref(), false);
        callee.enter_native_topic(native.filter(|_| params.is_empty() && param_defs.is_empty()));
        let declared = callee
            .local_types
            .iter()
            .filter(|(_, tc)| crate::native_types::is_native_array_element_type(tc))
            .map(|(name, tc)| (Symbol::intern(name), Symbol::intern(tc), true));
        let viewed = callee
            .native_views
            .iter()
            .map(|(name, tc)| (Symbol::intern(name), Symbol::intern(tc), false));
        let mut natives: Vec<_> = declared.chain(viewed).collect();
        natives.sort_by_key(|(name, _, declared)| (name.as_str(), !declared));
        callee.code.visible_natives = natives;
    }

    /// Tell the routine `callee` compiles which variables declared before
    /// it are native integers: `$v + 1` wraps there too (#25837). Of other
    /// types it knows nothing, since a routine may run before the declaration
    /// of the variable does.
    // Cost: O(v + p), v = typed variables in scope, p = parameters.
    pub(super) fn pass_native_int_types(
        &self,
        callee: &mut Compiler,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
    ) {
        if self.local_types.is_empty() {
            return;
        }
        let own = signature_names(params, param_defs);
        let natives: Vec<_> = self
            .local_types
            .iter()
            .filter(|(name, constraint)| {
                let base = crate::type_smiley::strip_type_smiley(constraint);
                crate::native_types::is_native_int_type(base) && !own.contains(&name.as_str())
            })
            .map(|(name, constraint)| (name.clone(), constraint.clone()))
            .collect();
        for (name, constraint) in &natives {
            let note = (Symbol::intern(name), Symbol::intern(constraint), true);
            callee.code.visible_natives.push(note);
        }
        callee
            .code
            .visible_natives
            .sort_by_key(|(name, ..)| name.as_str());
        callee.outer_native_ints =
            std::rc::Rc::new(natives.iter().map(|(name, _)| name.clone()).collect());
        callee.local_types.extend(natives);
    }

    /// Compile a body that was compiled as `origin` before, on its own.
    // Cost: O(v), v = native names visible in the body.
    pub fn seed_native_views_from(&mut self, origin: &CompiledCode) {
        for (name, tc, declared) in &origin.visible_natives {
            let types = if *declared {
                &mut self.local_types
            } else {
                &mut self.native_views
            };
            types.insert(name.as_str().to_string(), tc.as_str().to_string());
        }
    }
}
