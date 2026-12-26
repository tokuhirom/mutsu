//! A stubbed type and the declaration that completes it are one type:
//! `my class C {...}` followed by `my class C { ... }` of the same scope. The
//! registry names a lexical type by the declaration it comes from, so the
//! completion takes the identity of its stub, and the code of its body names
//! the types it nests by the name they are registered under.

use super::{Stmt, Symbol, package_header};

/// What names a type in the registry: the id of its declaration and whether
/// it is lexical.
type Identity = (u64, bool);

/// The name, identity and stubness of the class or role `stmt` declares.
// Cost: O(m), m = markers at the start of its body.
fn declared(stmt: &mut Stmt) -> Option<(Symbol, &mut u64, &mut bool, bool)> {
    match package_header::declaration_mut(stmt)? {
        Stmt::ClassDecl {
            name,
            name_expr: None,
            decl_id,
            is_lexical,
            body,
            ..
        }
        | Stmt::RoleDecl {
            name,
            decl_id,
            is_lexical,
            body,
            ..
        } => Some((*name, decl_id, is_lexical, super::stub::is_stub_body(body))),
        _ => None,
    }
}

/// Give each completion in the statement list `stmts` the identity of the stub
/// ahead of it.
// Cost: O(s * p), s = statements, p = stubs awaiting their completion.
pub(super) fn share_identity(stmts: &mut [Stmt]) {
    let mut awaiting: Vec<(Symbol, Identity)> = Vec::new();
    for stmt in stmts {
        let Some((name, decl_id, is_lexical, is_stub)) = declared(stmt) else {
            continue;
        };
        let stub = awaiting.iter().position(|(stubbed, _)| *stubbed == name);
        match (stub, is_stub) {
            (Some(at), false) => (*decl_id, *is_lexical) = awaiting.swap_remove(at).1,
            (None, true) => awaiting.push((name, (*decl_id, *is_lexical))),
            _ => {}
        }
    }
}
