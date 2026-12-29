//! The variables an enum's keys declare: `enum E <$a b>; say $a` (#25190).
//!
//! A key is a symbol of the scope under its own spelling, so one that is
//! spelled like a variable is that variable. The enum's stash holds the value
//! under the spelling already; the enum is followed by a constant that reads
//! it: `my constant $a = E::{'$a'}`.

use crate::ast::var_marks::VarMarks;
use crate::ast::{ConstantSigil, Expr, Literal, Stmt};

/// The name of the variable that the key `$a` is spelled like. An `@a`, `%a`
/// or `&a` is an enum value in Rakudo too, which no constant of that sigil can
/// hold.
// Cost: O(n), n = length of the key.
fn variable(key: &str) -> Option<&str> {
    let name = key.strip_prefix('$')?;
    let is_name = name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''));
    is_name.then_some(name)
}

/// Put the constants of the keys of the named enum `stmt` behind it.
// Cost: O(k), k = the enum's keys.
pub(super) fn declare(stmt: &mut Stmt) {
    let Stmt::EnumDecl { name, variants, .. } = &*stmt else {
        return;
    };
    let stash = name.resolve();
    if stash.is_empty() {
        return;
    }
    let constants: Vec<Stmt> = variants
        .iter()
        .filter(|(key, _)| variants.iter().filter(|(other, _)| other == key).count() == 1)
        .filter_map(|(key, _)| Some(constant(variable(key)?, &stash, key)))
        .collect();
    if constants.is_empty() {
        return;
    }
    let declaration = std::mem::replace(stmt, Stmt::SyntheticBlock(Vec::new()));
    if let Stmt::SyntheticBlock(list) = stmt {
        list.push(declaration);
        list.extend(constants);
    }
}

/// `my constant $<name> = <stash>::{<key>}`.
// Cost: O(n), n = length of the names.
fn constant(name: &str, stash: &str, key: &str) -> Stmt {
    Stmt::VarDecl {
        name: name.to_string(),
        anonymous: false,
        expr: Expr::Index {
            target: Box::new(Expr::PseudoStash(format!("{stash}::"))),
            index: Box::new(Expr::Literal(Literal::str(key.to_string()))),
            is_positional: false,
            spelling: Default::default(),
        },
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: true,
        constant: Some(ConstantSigil::Scalar),
        bind: None,
        marks: VarMarks::default(),
        where_constraint: None,
    }
}
