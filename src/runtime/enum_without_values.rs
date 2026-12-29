//! The worry about an `enum` whose list came out empty: a variable in it has
//! no value yet while the unit compiles (`my @n = <x y>; enum E (@n)`).

use crate::ast::Expr;
use crate::ast_visit::{Visit, walk_expr};
use crate::value::{Value, ValueMap, ValueView};

/// The variables an expression reads, in source order.
#[derive(Default)]
struct Variables(Vec<String>);

impl<'ast> Visit<'ast> for Variables {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        let (sigil, name) = match expr {
            Expr::Var(name) => ('$', name),
            Expr::ArrayVar(name) => ('@', name),
            Expr::HashVar(name) => ('%', name),
            _ => return walk_expr(self, expr),
        };
        // `@*ARGS` and `$!x` are no lexical variables.
        if name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
            self.0.push(format!("{sigil}{name}"));
        }
    }
}

/// Where the `enum` that declares `name` stands in `source`.
// Cost: O(s), s = length of `source`.
fn place_of(source: &str, name: &str) -> Option<usize> {
    let part_of_word = |c: char| c.is_alphanumeric() || "_-'$@%&:".contains(c);
    source.match_indices("enum").map(|(at, _)| at).find(|&at| {
        let line = source[..at].rsplit('\n').next().unwrap_or_default();
        let behind = &source[at + "enum".len()..];
        let declared = behind.trim_start();
        !line.contains('#')
            && !line.ends_with(part_of_word)
            && if name.is_empty() {
                declared.starts_with(['(', '<', '«'])
            } else {
                declared.len() < behind.len()
                    && declared
                        .strip_prefix(name)
                        .is_some_and(|rest| !rest.starts_with(part_of_word))
            }
    })
}

/// Queue rakudo's worry for each variable in `list`, the list of the enum
/// `name`, which gave it no value. Nothing once the unit is compiled. `file`
/// is the unit's own `$?FILE` (`EVAL_0`).
// Cost: O(n + v * s), n = size of `list`, v = its variables, s = length of the
// unit's text.
pub(super) fn worry(name: &str, list: &Expr, file: Option<&Value>) {
    let mut variables = Variables::default();
    variables.visit_expr(list);
    if variables.0.is_empty() {
        return;
    }
    let Some(source) = crate::unit_source_text::innermost_source() else {
        return;
    };
    let shown = crate::value::user_facing_type_name(name);
    // A member of a package is kept by its full name and written by its own.
    let own = crate::qualified::segments(crate::symbol::Symbol::intern(&shown));
    let own = own.last().map_or("", |segment| segment.as_str());
    let Some(at) = place_of(&source, &shown).or_else(|| place_of(&source, own)) else {
        return;
    };
    for variable in variables.0 {
        let message = format!(
            "No values supplied to enum (does {variable} need to be declared constant?)"
        );
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str_from(&message));
        attrs.insert("payload".to_string(), Value::str(message));
        let worry = Value::make_instance(crate::sym!("X::Comp::AdHoc"), attrs);
        if crate::unit_diagnostics::add_parse_worry(&worry, &source, at)
            && let Some(file) = file
            && let ValueView::Instance { attributes, .. } = worry.view()
        {
            attributes.insert("filename".to_string(), file.clone());
        }
    }
}
