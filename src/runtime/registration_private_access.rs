//! Compile-time checks of private-method calls in a class's method bodies.
//!
//! Rakudo resolves `$obj!Owner::meth` and `self!meth` while compiling the
//! method, so an untrusted qualified call or a call to a private method the
//! class does not have is a compile-time error wherever in the body it is
//! written. Both checks walk the body with the typed AST visitor (ADR-0137),
//! so every position is searched — a named argument, a hash value, a
//! parameter default of a nested closure — not only the forms an older
//! hand-rolled walker happened to list.

use super::methods_signature_errors::{make_private_not_found_error, make_private_permission_error};
use super::*;
use crate::ast_visit::{Visit, walk_expr, walk_stmt, walk_stmts};

impl Interpreter {
    /// Whether the running code is in a class, a role or a grammar, or in a
    /// package inside one: a private call there may be to a method of it.
    // Cost: O(d), d = nesting depth of the package.
    pub(super) fn in_class_package(&self) -> bool {
        if self.frame_invocant().is_some() {
            return true;
        }
        let Some(package) = self.private_calling_package() else {
            return false;
        };
        crate::qualified::package_ancestors(Symbol::intern(&package))
            .any(|name| name.with_str(|n| self.types.has_class(n) || self.types.has_role(n)))
    }

    /// Reject a qualified private call (`$o!Owner::meth`) in `stmts` whose
    /// owner does not trust `caller_class`.
    // Cost: O(n), n = size of the AST of `stmts` (one trust lookup per
    // qualified private call).
    pub(super) fn validate_private_access_in_stmts(
        &self,
        caller_class: &str,
        stmts: &[Stmt],
        type_aliases: &[(String, String)],
    ) -> Result<(), RuntimeError> {
        let mut scan = PrivateAccess {
            interp: self,
            caller_class,
            type_aliases,
            nested: Vec::new(),
            err: None,
        };
        walk_stmts(&mut scan, stmts);
        scan.err.map_or(Ok(()), Err)
    }

    /// Validate that all `self!method()` calls in the class body reference
    /// private methods that actually exist on the class (compile-time check).
    // Cost: O(m * n), m = methods of the class, n = size of one method body.
    pub(super) fn validate_private_method_existence(
        &self,
        class_name: &str,
    ) -> Result<(), RuntimeError> {
        if !self.types.registry().classes.contains_key(class_name) {
            return Ok(());
        }
        // ADR-0019 F4c-1: enumerate via the canonical reverse index instead
        // of `class_def.methods.values()` (zero-mismatch shadow-checked
        // across the full local `t/` suite before this cutover).
        let registry = self.types.registry();
        for method_name in registry.owner_method_names(class_name) {
            let method_name = method_name.resolve();
            let Some(overloads) = registry.user_method_overloads(class_name, &method_name) else {
                continue;
            };
            for method_def in &overloads {
                // A method composed from a role is the role's: rakudo does not
                // judge its `self!meth` calls against the composing class, so
                // a role may call a private method the class supplies later or
                // only on a path that is never taken.
                if method_def.role_origin.is_some() {
                    continue;
                }
                self.check_private_calls_exist(class_name, &method_def.body)?;
            }
        }
        Ok(())
    }

    /// Validate `self!method()` private calls in freshly compiled statements
    /// (e.g. an EVAL'd string) against the class of the lexical `self` in scope.
    /// Raku resolves private method dispatch at compile time, so a call to a
    /// nonexistent private method is an error even when a preceding `return`
    /// would short-circuit it at runtime — this reproduces that for EVAL bodies
    /// running inside a method.
    // Cost: O(n), n = size of the AST of `stmts`.
    pub(crate) fn validate_private_calls_against_self(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        let self_value = self.frame_invocant();
        let class_name = match self_value.as_ref().map(Value::view) {
            Some(ValueView::Instance { class_name, .. }) => class_name.resolve(),
            _ => return Ok(()),
        };
        if !self.types.registry().classes.contains_key(&class_name) {
            return Ok(());
        }
        self.check_private_calls_exist(&class_name, stmts)
    }

    /// `X::Method::NotFound` of the private method `method` that the class
    /// `class_name` does not have, with the names it and its parents declare as
    /// suggestions.
    // Cost: O(m) plus the search for similar names, m = methods along the MRO
    // (error path only).
    pub(super) fn private_method_miss(&self, method: &str, class_name: &str) -> RuntimeError {
        let mut private = Vec::new();
        let mut public = Vec::new();
        let registry = self.types.registry();
        let mro = registry.class_mro_readonly(class_name);
        for class in mro.iter().flat_map(|mro| mro.iter()) {
            let class = class.resolve();
            for name in registry.owner_method_names(&class) {
                let name = name.resolve();
                let is_private = registry
                    .user_method_overloads(&class, &name)
                    .is_some_and(|overloads| overloads.iter().any(|md| md.is_private));
                if !is_private {
                    public.push((name, class.clone()));
                } else if class == class_name {
                    private.push(name);
                }
            }
            let attributes = registry.classes.get(&class).map(|def| &def.attributes);
            for attr in attributes.into_iter().flatten().filter(|attr| attr.is_public) {
                if !public.iter().any(|(name, _)| *name == attr.name) {
                    public.push((attr.name.clone(), class.clone()));
                }
            }
        }
        make_private_not_found_error(method, class_name, &private, &public)
    }

    // Cost: O(n), n = size of the AST of `stmts`.
    fn check_private_calls_exist(
        &self,
        class_name: &str,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        let mut scan = PrivateCallsExist {
            interp: self,
            class_name,
            err: None,
        };
        walk_stmts(&mut scan, stmts);
        scan.err.map_or(Ok(()), Err)
    }
}

/// The trust check of [`Interpreter::validate_private_access_in_stmts`].
struct PrivateAccess<'a> {
    interp: &'a Interpreter,
    caller_class: &'a str,
    /// `constant NAME = Type` aliases of the enclosing class body.
    type_aliases: &'a [(String, String)],
    /// Classes declared inside the walked body, with the `trusts` list written
    /// in their own body. They are not registered yet while the enclosing
    /// class registers, so `class_trusts` cannot answer for them.
    nested: Vec<(String, Vec<String>)>,
    err: Option<RuntimeError>,
}

impl<'ast> Visit<'ast> for PrivateAccess<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.err.is_some() {
            return;
        }
        match stmt {
            // A nested class is its own caller: its methods' private calls are
            // checked against it when it registers. Remember its `trusts`
            // list so a call into it from this body can be decided now.
            Stmt::ClassDecl { name, body, .. } => {
                let trusts = body
                    .iter()
                    .filter_map(|s| match s {
                        Stmt::TrustsDecl { name } => Some(name.resolve()),
                        _ => None,
                    })
                    .collect();
                self.nested.push((name.resolve(), trusts));
            }
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.err.is_some() {
            return;
        }
        match expr {
            // Not checked inside a `try` body: the untrusted call is left to
            // fail at run time, where the `try` catches it. Its CATCH-like
            // `catch` half is still checked.
            Expr::Try { body: _, catch } => {
                if let Some(catch) = catch {
                    walk_stmts(self, catch);
                }
            }
            Expr::MethodCall {
                name,
                modifier: Some('!'),
                ..
            } => {
                walk_expr(self, expr);
                if self.err.is_some() {
                    return;
                }
                // Split at the LAST `::`: the owner class of a qualified private
                // call may itself be a nested name (`$c!Cookie::Jar::Cookie::match`
                // is owner `Cookie::Jar::Cookie`, not `Cookie::Jar`).
                let name = name.resolve();
                if let Some((owner_class, method_name)) =
                    crate::qualified::split_qualified(crate::qualified::known_symbol(&name))
                        .map(|(head, tail)| (head.as_str(), tail.as_str()))
                {
                    let owner_class = self
                        .type_aliases
                        .iter()
                        .find(|(alias, _)| alias == owner_class)
                        .map_or(owner_class, |(_, target)| target.as_str());
                    // `owner_class` is the short name as written in source
                    // (`Renderer`), while `caller_class` is always the fully
                    // qualified registered name (`Outer::Inner::Renderer`).
                    // Canonicalize before comparing, the same way an ordinary
                    // bareword type reference resolves against its enclosing
                    // package chain — otherwise a perfectly legal self-call
                    // written from inside a `module` false-positives here.
                    let (canonical_owner, trusted) =
                        match self.nested.iter().find(|(n, _)| n == owner_class) {
                            Some((_, trusts)) => (
                                owner_class.to_string(),
                                trusts.iter().any(|t| {
                                    // `caller_class` may be a mangled `my class`
                                    // storage name; `t` is the name as written.
                                    let caller =
                                        crate::value::user_facing_type_name(self.caller_class);
                                    *t == caller || caller.rsplit("::").next() == Some(t.as_str())
                                }),
                            ),
                            None => self.interp.resolve_and_check_private_owner(
                                Some(self.caller_class),
                                owner_class,
                            ),
                        };
                    // An owner that is still a stub (`class Owner { ... }`
                    // before this class) has not declared its `trusts` yet:
                    // the run-time check decides once it is complete (#21511).
                    let owner_stubbed = || {
                        self.interp
                            .types.registry()
                            .class_stubs
                            .contains(canonical_owner.as_str())
                    };
                    if !trusted && !owner_stubbed() {
                        self.err = Some(make_private_permission_error(
                            method_name,
                            &canonical_owner,
                            self.caller_class,
                        ));
                    }
                }
            }
            _ => walk_expr(self, expr),
        }
    }
}

/// The existence check of [`Interpreter::validate_private_method_existence`]:
/// every unqualified `self!meth` names a private method of `class_name`.
struct PrivateCallsExist<'a> {
    interp: &'a Interpreter,
    class_name: &'a str,
    err: Option<RuntimeError>,
}

impl<'ast> Visit<'ast> for PrivateCallsExist<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.err.is_some() {
            return;
        }
        match stmt {
            // `self` inside a nested class or role body is that type's
            // invocant, not `class_name`'s.
            Stmt::ClassDecl {
                name: nested_name,
                body,
                does_parents,
                ..
            } if does_parents.is_empty() => {
                // The nested class is not registered while the enclosing
                // class registers, so check its methods against the private
                // methods its own body declares.
                let own: Vec<String> = body
                    .iter()
                    .filter_map(|s| match s {
                        Stmt::MethodDecl {
                            name,
                            is_private: true,
                            ..
                        } => Some(name.resolve()),
                        _ => None,
                    })
                    .collect();
                for s in body {
                    if let Stmt::MethodDecl { body, .. } = s {
                        let mut scan = NestedPrivateCalls {
                            class_name: crate::qualified::qualified(
                                Symbol::intern(self.class_name),
                                *nested_name,
                            )
                            .resolve(),
                            own: &own,
                            err: None,
                        };
                        walk_stmts(&mut scan, body);
                        if let Some(err) = scan.err {
                            self.err = Some(err);
                            return;
                        }
                    }
                }
            }
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.err.is_some() {
            return;
        }
        walk_expr(self, expr);
        if self.err.is_some() {
            return;
        }
        if let Expr::MethodCall {
            target,
            name,
            modifier: Some('!'),
            quoted: false,
            ..
        } = expr
            && matches!(target.as_ref(), Expr::BareWord(w) if w == "self")
        {
            let method_name = name.resolve();
            // Skip owner-qualified calls (e.g., Class::method)
            if crate::qualified::is_qualified_str(&method_name) {
                return;
            }
            let has_method = self
                .interp
                .types.registry()
                .user_method_overloads(self.class_name, &method_name)
                .is_some_and(|overloads| overloads.iter().any(|md| md.is_private));
            if !has_method {
                self.err = Some(
                    self.interp
                        .private_method_miss(&method_name, self.class_name),
                );
            }
        }
    }
}

/// The existence check for a class declared inside a method body: every
/// unqualified `self!meth` in its methods names a private method its own body
/// declares.
struct NestedPrivateCalls<'a> {
    class_name: String,
    own: &'a [String],
    err: Option<RuntimeError>,
}

impl<'ast> Visit<'ast> for NestedPrivateCalls<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.err.is_some() {
            return;
        }
        match stmt {
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.err.is_some() {
            return;
        }
        walk_expr(self, expr);
        if self.err.is_some() {
            return;
        }
        if let Expr::MethodCall {
            target,
            name,
            modifier: Some('!'),
            quoted: false,
            ..
        } = expr
            && matches!(target.as_ref(), Expr::BareWord(w) if w == "self")
        {
            let method_name = name.resolve();
            if !crate::qualified::is_qualified(*name) && !self.own.contains(&method_name) {
                self.err = Some(make_private_not_found_error(
                    &method_name,
                    &self.class_name,
                    self.own,
                    &[],
                ));
            }
        }
    }
}
