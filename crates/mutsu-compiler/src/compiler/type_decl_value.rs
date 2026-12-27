//! A type declaration in value position.

use super::*;

impl Compiler {
    /// Whether a `my package` of this name is stored under the name itself, and
    /// not under one of its declaration's own. `EXPORT` / `EXPORTHOW` (and their
    /// tags) are found by name by the export machinery; a qualified name
    /// (`my package My::Package`) is looked up segment by segment, which a
    /// storage name would break.
    // Cost: O(n), n = length of the name.
    pub(super) fn keeps_package_name(name: &str) -> bool {
        matches!(name, "EXPORT" | "EXPORTHOW") || crate::qualified::is_qualified_str(name)
    }

    /// Compile a class, role, subset or package declaration (`my` or `our`)
    /// in value position: register it, then leave its type object on the
    /// stack — a declaration is an expression whose value is the type
    /// (`sub f { my class B { } }` returns `B`). Returns `false`, compiling
    /// nothing, for any other statement. Shared by every value-tail path (a
    /// `do` statement, a routine/block/branch tail) so they cannot drift.
    pub(super) fn compile_type_decl_value(&mut self, stmt: &Stmt) -> bool {
        match stmt {
            Stmt::ClassDecl { name_expr, .. } => {
                // Register the class and return the type object.
                //
                // `PushLastRegisteredClass` pushes the type object the
                // `RegisterClass` op immediately above JUST created, read
                // off `Interpreter::last_registered_class_key` — the actual
                // registry key it was stored under (package-qualified
                // and/or lexically mangled per `exec_register_class_op`),
                // not a fresh bareword lookup of the source-level name. A
                // bareword lookup here can resolve to an unrelated,
                // same-named class from a completely different scope: e.g.
                // `class A { has $.x }` written as an expression inside
                // `EVAL`'d code that executes in a different package than
                // the caller resolves the bare name `A` to whichever `A`
                // the CALLER already declared, not the class this
                // declaration just created (see
                // `news/2026-08/class-decl-expr-is-not-a-name-lookup.md`).
                self.compile_stmt(stmt);
                if let Some(expr) = name_expr {
                    self.compile_expr(expr);
                    self.code.emit(OpCode::IndirectTypeLookup);
                } else {
                    self.code.emit(OpCode::PushLastRegisteredClass);
                }
            }
            Stmt::RoleDecl { .. } => {
                // Register the role and return the role type object. Rakudo
                // hands back the INDIVIDUAL parametric role just declared (a
                // `ParametricRoleHOW`), not the same-named role *group* the
                // installed name resolves to (a `ParametricRoleGroupHOW`) —
                // `PushLastRegisteredRole` starts from the actual qualified
                // group this declaration installed; a bareword lookup can
                // select an unrelated same-named role from another scope.
                // `RoleGroupToCandidate` then narrows that group to the new
                // individual candidate.
                self.compile_stmt(stmt);
                self.code.emit(OpCode::PushLastRegisteredRole);
                self.code.emit(OpCode::RoleGroupToCandidate);
            }
            Stmt::SubsetDecl { .. } => self.compile_subset_decl(stmt, true),
            // The name of a `my package` is bound in this scope, unless it is
            // stored under its own name; any other is
            // installed under its qualified name, which a package around it
            // does not resolve from the name as written, and which a module
            // still loading cannot look up (`package EXPORT::DEFAULT`).
            Stmt::Package {
                name, is_my: true, ..
            } if !Self::keeps_package_name(name.as_str()) => {
                self.compile_stmt(stmt);
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                self.emit_bare_word(name_idx);
            }
            Stmt::Package { name, .. } => {
                let installed = self.qualify_package_name(name.as_str());
                self.compile_stmt(stmt);
                let package = Value::package(Symbol::intern(&installed));
                let idx = self.code.add_constant(package);
                self.code.emit(OpCode::LoadConst(idx));
            }
            _ => return false,
        }
        true
    }
}
