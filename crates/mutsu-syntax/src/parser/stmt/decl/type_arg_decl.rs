//! A package declared as a type argument of a declaration's type:
//! `my Positional[my class X1 { }] $t`.
//!
//! The type parser keeps a type's arguments as written. A package declaration
//! among them is parsed here as the statement it is, so the package exists
//! before the variable's type names it, and the type is spelled with the
//! package's name (`Positional[X1]`). The declaration becomes a
//! `ParsedStmt::TypeArgDecl` around the variable's declaration.

use super::super::keyword;
use crate::ast::Stmt;
use crate::parser::parse_result::PError;

/// The keywords that open a package declaration.
const PACKAGE_DECLARATORS: &[&str] = &[
    "class", "role", "grammar", "module", "package", "enum", "subset",
];

/// Whether `arg` (a type argument as written) opens a package declaration.
// Cost: O(k), k = declarator keywords.
fn declares_package(arg: &str) -> bool {
    let arg = keyword("my", arg)
        .or_else(|| keyword("our", arg))
        .map_or(arg, str::trim_start);
    PACKAGE_DECLARATORS
        .iter()
        .any(|kw| keyword(kw, arg).is_some())
}

/// Package declarations hoisted out of a type, each with its argument index,
/// and the type spelled with their names.
pub(super) type Hoisted = (Vec<(usize, Stmt)>, String);

/// The name a package declaration statement declares.
// Cost: O(1).
fn declared_name(stmt: &Stmt) -> Option<String> {
    if let Stmt::EnumDecl { name, .. } | Stmt::SubsetDecl { name, .. } = stmt {
        return Some(name.resolve().to_string());
    }
    match crate::ast::package_header::declaration(stmt)? {
        Stmt::ClassDecl { name, .. } | Stmt::Package { name, .. } | Stmt::RoleDecl { name, .. } => {
            Some(name.resolve().to_string())
        }
        _ => None,
    }
}

/// The package declarations among the arguments of `type_name` (the type a
/// declaration's parser recorded, spelled as written at the start of
/// `source`), each with its argument index, and the type spelled with their
/// names. `None` when no argument declares a package.
// Cost: O(n), n = length of the type, besides parsing the declarations.
pub(super) fn hoist(source: &str, type_name: &str) -> Result<Option<Hoisted>, PError> {
    let Some(open) = type_name.find('[') else {
        return Ok(None);
    };
    if !source.starts_with(type_name) || !type_name.ends_with(']') {
        return Ok(None);
    }
    let close = type_name.len() - 1;
    let mut decls = Vec::new();
    let mut spelled = String::with_capacity(type_name.len());
    spelled.push_str(&type_name[..=open]);
    let mut pos = open + 1;
    let mut index = 0usize;
    while pos < close {
        let lead = type_name[pos..].len() - type_name[pos..].trim_start().len();
        let arg_start = pos + lead;
        let arg_end = if declares_package(&type_name[arg_start..]) {
            let (rest, stmt) = super::super::statement_pub(&source[arg_start..])?;
            let end = source.len() - rest.len();
            let after = type_name.get(end..close).unwrap_or("");
            let after_trimmed = after.trim_start();
            if end > close || !(after_trimmed.is_empty() || after_trimmed.starts_with(',')) {
                return Ok(None);
            }
            let Some(name) = declared_name(&stmt) else {
                return Ok(None);
            };
            spelled.push_str(&type_name[pos..arg_start]);
            spelled.push_str(&name);
            decls.push((index, stmt));
            end
        } else {
            let end = arg_start + top_level_arg_len(&type_name[arg_start..close]);
            spelled.push_str(&type_name[pos..end]);
            end
        };
        // The separator (and the whitespace before it) up to the next argument.
        let sep = &type_name[arg_end..close];
        let skip = sep.len() - sep.trim_start().len();
        let next = arg_end + skip;
        if type_name[next..close].starts_with(',') {
            spelled.push_str(&type_name[arg_end..=next]);
            pos = next + 1;
            index += 1;
        } else {
            spelled.push_str(&type_name[arg_end..next]);
            pos = next;
            if pos < close {
                return Ok(None);
            }
        }
    }
    if decls.is_empty() {
        return Ok(None);
    }
    spelled.push(']');
    Ok(Some((decls, spelled)))
}

/// The length of the argument at the start of `args`: up to its top-level
/// `,` or the end.
// Cost: O(n), n = length of the argument.
fn top_level_arg_len(args: &str) -> usize {
    let mut depth = 0usize;
    for (idx, ch) in args.char_indices() {
        match ch {
            '[' | '(' | '{' => depth += 1,
            ']' | ')' | '}' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => return idx,
            _ => {}
        }
    }
    args.len()
}
