//! The argument of `is export` on a declaration: the export tags.
use super::*;
use crate::ast::LitView;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::simple;
use crate::token_kind::TokenKind;

/// The tags of the `is export` whose argument, if it has one, starts `input`:
/// the keys of its pairs. Goes on behind the argument.
// Cost: O(n), n = length of the argument.
pub fn parse_export_trait_tags(input: &str) -> PResult<'_, Vec<String>> {
    let mut tags = Vec::new();
    let (trait_argument, _) = ws(input)?;
    // `is export<tag>`
    if input.starts_with('<')
        && let Ok((_, value)) = expression(input)
    {
        add_tags(&value, &mut tags).map_err(|refusal| refusal.at(input, input))?;
    }
    let Some(inner) = trait_argument.strip_prefix('(') else {
        return Ok((trait_argument, tags));
    };
    let (mut rest, _) = ws(inner)?;
    while !rest.starts_with(')') {
        let (after, value) = expression(rest)?;
        add_tags(&value, &mut tags).map_err(|refusal| refusal.at(rest, trait_argument))?;
        let (after, _) = ws(after)?;
        rest = match after.strip_prefix(',') {
            Some(next) => ws(next)?.0,
            // `:a :b`
            None if after.starts_with([')', ':']) => after,
            None => return Err(PError::expected("closing ')' in export trait")),
        };
    }
    let (rest, _) = ws(&rest[1..])?;
    Ok((rest, tags))
}

/// Why a value names no tags.
enum Refusal {
    /// A routine nothing declares, named as `foo` or as `&foo`.
    Undeclared(String, bool),
    /// A value of this text and type.
    Value(String, &'static str),
    /// The type object of this type.
    Type(String),
}

impl Refusal {
    /// The error for the argument that starts at `argument`, on the value at
    /// `value`.
    // Cost: O(n), n = length of the source before `value`.
    fn at(self, value: &str, argument: &str) -> PError {
        let invalid = |text: &str, kind: &str| {
            let message = format!(
                "Invalid value '{text}' of type '{kind}' in trait 'is export'. Use a Pair or a list of Pairs, with keys as tag names."
            );
            PError::fatal_at(message, argument)
        };
        match self {
            Self::Undeclared(name, sigiled) => {
                use crate::ast::compile_error::CompileError;
                // Applying the trait fails first. CHECK then reports the
                // missing routine at its written line (#25039).
                let line = crate::parser::primary::current_line_number(value);
                let report = |symbol: &str, line: i64| {
                    format!("Undeclared routine:\n    {symbol} used at line {line}\n")
                };
                let (first, sorrow) = if sigiled {
                    let text = format!("Could not find a compile-time-value for lexical &{name}");
                    let error = PError::adhoc_exception(&text);
                    (text, error)
                } else {
                    let symbol = format!("&{name}");
                    let text = report(&symbol, -1);
                    let error = CompileError::undeclared_routine_symbols(&symbol, text.clone());
                    (text, error)
                };
                let last = report(&name, line);
                let message = format!("{first}\n{last}");
                let panic = CompileError::undeclared_routine_symbols(&name, last);
                PError::comp_group_with_panic(sorrow, false, panic, message)
            }
            Self::Value(text, kind) => invalid(&text, kind),
            Self::Type(name) => invalid(&format!("({name})"), &name),
        }
    }
}

/// Adds the tags that `value` names. A value that is known at run time only,
/// or that a module the parse cannot read may declare, adds none.
// Cost: O(n), n = size of `value`.
// ast-walkers: allow -- reads the nested lists of one trait argument
fn add_tags(value: &Expr, tags: &mut Vec<String>) -> Result<(), Refusal> {
    let mut add = |tag: String| {
        if !tags.contains(&tag) {
            tags.push(tag);
        }
    };
    match value.peel_parens() {
        Expr::PositionalPair(inner)
        | Expr::Unary {
            op: TokenKind::Pipe,
            expr: inner,
            ..
        } => add_tags(inner, tags)?,
        Expr::ArrayLiteral(items) => {
            for item in items {
                add_tags(item, tags)?;
            }
        }
        Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            ..
        } => {
            if let Expr::Literal(key) = left.peel_parens()
                && let LitView::Str(key) = key.view()
            {
                add(key.to_string());
            }
        }
        Expr::Literal(literal) => match literal.view() {
            LitView::Str(text) => return Err(Refusal::Value(text.to_string(), "Str")),
            LitView::Int(n) => return Err(Refusal::Value(n.to_string(), "Int")),
            _ => {}
        },
        Expr::CodeVar(name) => {
            if simple::is_user_declared_sub(name)
                || crate::builtin_functions::is_builtin_function(name)
            {
                return Err(Refusal::Value(format!("&{name}"), "Sub"));
            }
            refuse_unknown(name, true)?;
        }
        // A constant whose value is a list of colon pairs (`constant TAGS =
        // |(:a, :b)`) names the tags its pairs carry, as rakudo reads it when
        // it applies the trait at compile time (FindBin's `OPTION-TAGS`).
        Expr::Var(name) => simple::lookup_export_tag_constant(name)
            .into_iter()
            .flatten()
            .for_each(add),
        value => {
            let name = match value {
                Expr::Call { name, args, .. } if args.is_empty() => name.to_string(),
                Expr::BareWord(name) => name.to_string(),
                _ => return Ok(()),
            };
            match simple::lookup_export_tag_constant(&name) {
                Some(keys) => keys.into_iter().for_each(add),
                None if crate::core_type_names::contains(&name)
                    || simple::is_user_declared_type(&name) =>
                {
                    return Err(Refusal::Type(name));
                }
                None => refuse_unknown(&name, false)?,
            }
        }
    }
    Ok(())
}

/// Refuses the routine `name`, written with its `&` or without, when nothing
/// can declare it.
// Cost: O(s), s = open scopes.
fn refuse_unknown(name: &str, sigil: bool) -> Result<(), Refusal> {
    let known = simple::is_user_declared_sub(name)
        || simple::is_user_declared_value_term(name)
        || simple::is_imported_value_term(name)
        || simple::is_imported_function(name)
        || simple::has_unknown_imports()
        || crate::builtin_functions::is_builtin_function(name)
        || name.contains("::");
    match known {
        true => Ok(()),
        false => Err(Refusal::Undeclared(name.to_string(), sigil)),
    }
}
