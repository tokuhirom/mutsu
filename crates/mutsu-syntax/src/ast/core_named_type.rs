//! A package-scoped class or role that takes a core type's name, as the
//! lexical declaration it is compiled as (#23539).
//!
//! The package half of the declaration is kept by exporting the type under
//! every tag: a module's types are merged into the program that uses it.

use crate::ast::Stmt;

/// The tag every `use` of a module imports.
const EVERY_TAG: &str = "MANDATORY";

/// Whether `name` is the bare name of a core type.
// Cost: O(n), n = length of the name.
pub fn is_core_type_name(name: &str) -> bool {
    crate::builtin_types::catalog::builtin_type_info(name).is_some()
        || crate::known_types::is_known_type_constraint(name)
}

/// Whether `stmt` declares a package-scoped class or role with a core name.
/// The name is one of the package the statement is in: the caller knows
/// whether that is `GLOBAL`.
// Cost: O(n), n = length of the name.
pub fn takes_core_name(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::ClassDecl {
            name,
            name_expr: None,
            is_lexical: false,
            marks,
            ..
        }
        | Stmt::RoleDecl {
            name,
            is_lexical: false,
            marks,
            ..
        } => !marks.anon && is_core_type_name(name.as_str()),
        _ => false,
    }
}

/// The core type's name that `stmt`, a `my` type declaration, takes over in its
/// scope. An exported one is a type of other scopes too, so it is left out. So is
/// a native type's name: what makes a native variable or parameter of it knows
/// the type by its plain spelling, which must stay as it is outside that scope
/// (#24875).
// Cost: O(n), n = length of the name.
pub fn lexical_core_name(stmt: &Stmt) -> Option<&str> {
    let name = match stmt {
        Stmt::ClassDecl {
            name,
            is_lexical: true,
            export_tags: None,
            ..
        }
        | Stmt::RoleDecl {
            name,
            is_lexical: true,
            is_export: false,
            ..
        }
        | Stmt::EnumDecl {
            name,
            is_my: true,
            is_export: false,
            ..
        }
        | Stmt::SubsetDecl {
            name,
            is_my: true,
            is_export: false,
            ..
        } => name.as_str(),
        _ => return None,
    };
    (is_core_type_name(name) && !crate::native_types::is_core_native_type_name(name))
        .then_some(name)
}

/// Make a declaration of [`takes_core_name`] a lexical one. Returns whether
/// `stmt` was such a declaration.
// Cost: O(n), n = length of the name.
pub fn make_lexical(stmt: &mut Stmt) -> bool {
    if !takes_core_name(stmt) {
        return false;
    }
    match stmt {
        Stmt::ClassDecl {
            is_lexical,
            export_tags,
            ..
        } => {
            *is_lexical = true;
            export_tags
                .get_or_insert_default()
                .push(EVERY_TAG.to_string());
        }
        Stmt::RoleDecl {
            is_lexical,
            is_export,
            export_tags,
            ..
        } => {
            *is_lexical = true;
            *is_export = true;
            export_tags.push(EVERY_TAG.to_string());
        }
        _ => {}
    }
    true
}

/// `stmt` as the lexical declaration the parser composes, or `None` when it
/// stays as written. It carries no export tag, as an exported class is not
/// composed at parse time; the unit's own declaration exports it.
// Cost: O(n), n = size of the declaration when it is copied.
pub fn lexical_copy(stmt: &Stmt) -> Option<Stmt> {
    takes_core_name(stmt).then(|| {
        let mut copy = stmt.clone();
        if let Stmt::ClassDecl { is_lexical, .. } | Stmt::RoleDecl { is_lexical, .. } = &mut copy {
            *is_lexical = true;
        }
        copy
    })
}
