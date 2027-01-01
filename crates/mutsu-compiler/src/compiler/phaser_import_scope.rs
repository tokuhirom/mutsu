//! The scope a phaser block gives the imports of a `use` in it (#20312) and
//! the lexical types it declares.

use super::*;
use std::borrow::Cow;

impl Compiler {
    /// `body`, a `BEGIN`/`CHECK`/`INIT`/`ENTER` phaser's, as the phaser compiles it.
    /// A block form (`BEGIN { use M; ... }`) whose body has a `use` becomes
    /// a block of its own: the import is lexical to it, as in any block, and
    /// the block's scope is what rolls it back out of the routine registry
    /// when the phaser ends. A statement form (`BEGIN use M;`, `bare`)
    /// imports into the enclosing scope, where its `BEGIN my $x` declares.
    /// So does a block that declares a `my class`, `my role`, `my enum` or `my constant`: the name may
    /// be taken outside of it (`my class C { }; BEGIN { my class C { } }`).
    // Cost: O(s), s = statements of `body`, plus a copy of `body` for a block
    // that has a `use` or declares a type.
    pub(super) fn phaser_scoped_body(body: &[Stmt], bare: bool) -> Cow<'_, [Stmt]> {
        if !bare
            && (Self::import_region_start(body).is_some()
                || declares_lexical_type(body)
                || declares_dynamic_variable(body)
                || our_sub_beside_lexicals(body))
        {
            Cow::Owned(vec![Stmt::Block(body.to_vec())])
        } else {
            Cow::Borrowed(body)
        }
    }
}

/// Whether one of `body`'s own statements declares a lexical class, role,
/// enum or constant.
/// An exported class does not count: a `use` of the unit finds it by the
/// binding its `BEGIN` leaves.
// Cost: O(s), s = statements of `body`.
fn declares_lexical_type(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| {
        matches!(
            stmt,
            Stmt::ClassDecl {
                is_lexical: true,
                export_tags: None,
                ..
            } | Stmt::RoleDecl {
                is_lexical: true,
                ..
            } | Stmt::EnumDecl {
                is_my: true,
                is_export: false,
                ..
            } | Stmt::VarDecl {
                constant: Some(_),
                is_our: false,
                is_export: false,
                ..
            }
        )
    })
}

/// Whether `body` declares an `our sub` beside a lexical that the sub can use
/// after the phaser: the sub holds the scalars and routines that a block
/// declares around it. An array or a hash it finds as the phaser's own only,
/// and a `state` variable a routine beside it.
// Cost: O(s), s = statements of `body`.
fn our_sub_beside_lexicals(body: &[Stmt]) -> bool {
    use crate::ast::SubScope;
    let our_sub =
        |stmt: &Stmt| matches!(stmt, Stmt::SubDecl { scope, .. } if *scope == SubScope::Our);
    let routine =
        |stmt: &Stmt| matches!(stmt, Stmt::SubDecl { scope, .. } if *scope != SubScope::Our);
    let variable = |stmt: &Stmt, aggregate: bool| {
        matches!(stmt, Stmt::VarDecl { name, is_our: false, .. }
            if name.starts_with(['@', '%']) == aggregate)
    };
    let state = |stmt: &Stmt| matches!(stmt, Stmt::VarDecl { is_state: true, .. });
    body.iter().any(our_sub)
        && !body.iter().any(state)
        && (body.iter().any(routine)
            || body.iter().any(|stmt| variable(stmt, false))
                && !body.iter().any(|stmt| variable(stmt, true)))
}

/// Whether one of `body`'s own statements is a `my $*x`: code that runs after
/// the phaser finds no such variable (#25432).
// Cost: O(s), s = statements of `body`.
fn declares_dynamic_variable(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| {
        matches!(stmt, Stmt::VarDecl { is_dynamic: true, is_our: false, name, .. }
            if name.trim_start_matches(['$', '@', '%', '&']).starts_with('*'))
    })
}
