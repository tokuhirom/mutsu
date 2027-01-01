//! The free variables of a class or role body's statement chunks, as seen by
//! the code that declares the type.
use super::*;

impl CompiledCode {
    /// The precompiled chunks of every statement the class bodies declared in
    /// this code run when the class is declared (`$log ~= 'body;'` in `sub f
    /// { my class K { $log ~= 'body;' } }`). Each chunk is compiled as its
    /// own code, so the declaring code's op scan never sees the names it
    /// uses.
    /// So is a role body's, which runs when the role is composed.
    // Cost: O(c), c = statements across this code's class and role bodies.
    pub(super) fn type_body_chunk_codes(&self) -> impl Iterator<Item = &CompiledCode> {
        self.class_decl_plans
            .iter()
            .flat_map(|plan| plan.body_plan.iter())
            .filter_map(|op| match op {
                ClassBodyOp::ClassSub { chunk, .. }
                | ClassBodyOp::CodeAlias { chunk, .. }
                | ClassBodyOp::ProtoMethod { chunk, .. }
                | ClassBodyOp::LeavePhaser { chunk, .. }
                | ClassBodyOp::Other { chunk, .. } => chunk.as_ref(),
                _ => None,
            })
            .chain(
                self.role_decl_plans
                    .iter()
                    .flat_map(|plan| plan.deferred_body_ops.iter())
                    .filter(|op| {
                        matches!(
                            op.kind,
                            DeferredBodyOpKind::Plain | DeferredBodyOpKind::Begin
                        )
                    })
                    .filter_map(|op| op.chunk.as_ref()),
            )
            .map(|chunk| chunk.code.as_ref())
    }

    /// The variables of this code, or of one further out, that a statement of a
    /// type's body declared in this code binds with `:=`. A `BEGIN` in the
    /// body that ran at parse time does, for the variables it used.
    /// A variable the body declares itself is the body's: each statement is a
    /// chunk of its own, so the others name it as a free one.
    // Cost: O(c * d), c = statements across this code's class and role bodies,
    // d = variables a body declares.
    pub(super) fn type_body_rebinds(&self) -> Vec<Symbol> {
        let mut rebinds = Vec::new();
        let classes = self.class_decl_plans.iter().map(|plan| {
            let members: Vec<(&Stmt, Option<&CompiledDeclExpr>)> = plan
                .body_plan
                .iter()
                .filter_map(|op| match op {
                    ClassBodyOp::ClassSub { raw, chunk, .. }
                    | ClassBodyOp::CodeAlias { raw, chunk, .. }
                    | ClassBodyOp::LeavePhaser { raw, chunk, .. }
                    | ClassBodyOp::Other { raw, chunk, .. } => Some((raw, chunk.as_ref())),
                    _ => None,
                })
                .collect();
            members
        });
        let roles = self.role_decl_plans.iter().map(|plan| {
            plan.deferred_body_ops
                .iter()
                .map(|op| (&op.raw, op.chunk.as_ref()))
                .collect()
        });
        for members in classes.chain(roles) {
            let binds = || {
                members
                    .iter()
                    .filter_map(|(_, chunk)| *chunk)
                    .flat_map(|chunk| chunk.code.free_var_rebinds.iter())
            };
            if binds().next().is_none() {
                continue;
            }
            let own: Vec<Symbol> = members
                .iter()
                .flat_map(|(raw, _)| crate::ast::scope_members(std::slice::from_ref(*raw)))
                .filter_map(|stmt| match stmt {
                    Stmt::VarDecl { name, .. } => Some(Symbol::intern(name)),
                    _ => None,
                })
                .collect();
            rebinds.extend(binds().filter(|sym| !own.contains(sym)));
        }
        rebinds
    }

    /// Whether a chunk of a class or role declared in this code (a statement
    /// of its body, an attribute's default) names a lexical by string, as an
    /// `EVAL` does. The chunk finds the lexicals of this code by name, so this
    /// code has to keep them where a name finds them.
    // Cost: O(c), c = the chunks of this code's class and role declarations.
    pub(super) fn type_chunks_name_lexicals_by_string(&self) -> bool {
        let attributes = self
            .class_decl_plans
            .iter()
            .flat_map(|plan| plan.attr_decls.iter())
            .chain(
                self.role_decl_plans
                    .iter()
                    .flat_map(|plan| plan.attr_decls.iter()),
            );
        self.type_body_chunk_codes()
            .any(|code| code.static_name_lookup)
            || attributes
                .flat_map(|(_, decl)| decl.declaration_args())
                .any(|arg| {
                    matches!(arg, DeclTraitArg::Compiled(chunk) if chunk.code.static_name_lookup)
                })
    }

    /// The names the scopes around the `EVAL` calls of this chunk and of the
    /// closures in it declare: an `EVAL`'d string may use any of them.
    // Cost: O(c + n), c = the closures at every depth, n = those names; O(1)
    // for a chunk that names no lexical by string.
    pub fn eval_reachable_syms(&self) -> impl Iterator<Item = Symbol> + '_ {
        let mut pending = Vec::new();
        if self.static_name_lookup {
            pending.push(self);
        }
        std::iter::from_fn(move || {
            let code = pending.pop()?;
            pending.extend(
                code.closure_compiled_codes
                    .iter()
                    .map(|closure| closure.as_ref())
                    .filter(|closure| closure.static_name_lookup),
            );
            Some(code)
        })
        .flat_map(|code| code.eval_scopes.iter().flat_map(|scope| &scope.names))
        .map(|name| Symbol::intern(name))
    }
}
