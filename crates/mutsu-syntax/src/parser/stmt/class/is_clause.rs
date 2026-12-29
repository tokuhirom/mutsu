//! The `is NAME` clauses of a class or grammar header, block and `unit` form
//! alike.
//!
//! A name rakudo's setting gives a type a trait for (`is rw`, `is export`,
//! `is repr(...)`, ...) is read here. Any other name may be a parent or a trait
//! of the program's own: without an argument it is recorded as a parent, which
//! registration resolves or hands to a user `trait_mod:<is>`
//! (`validate_class_parents`), and with one as a custom trait. Nothing else is
//! dropped, so `class C is required { }` is refused as rakudo refuses it
//! (#24573).

use super::class_decl::{
    circumfix_argument, note_is, note_parent, parent_smiley, parse_bracket_arg_exprs,
    parse_custom_is_trait, push_export_tags, refuse_repr, skip_deprecation, skip_trait_value,
};
use super::parse_optional_bracket_suffix;
use super::repr_argument::repr_name;
use crate::ast::Expr;
use crate::ast::routine_trait::{ParentKind, RoutineTrait};
use crate::parser::helpers::{skip_balanced_parens, ws, ws1};
use crate::parser::parse_result::PError;
use crate::parser::stmt::qualified_ident;

/// What the clauses of a header read so far say. The header's other clauses
/// (`does`, `hides`, `will`) add to the same lists.
#[derive(Default)]
pub(super) struct TypeHeader {
    pub(super) parents: Vec<String>,
    pub(super) parent_args: Vec<(String, Vec<Expr>)>,
    pub(super) custom_traits: Vec<(String, Option<Expr>)>,
    pub(super) is_rw: bool,
    pub(super) is_hidden: bool,
    pub(super) repr: Option<String>,
    pub(super) is_export: bool,
    pub(super) export_tags: Vec<String>,
    /// The traits as written, for a parse that keeps spellings.
    pub(super) written: Vec<RoutineTrait>,
    /// A grammar's tree spells every parent as a type.
    pub(super) is_grammar: bool,
}

impl TypeHeader {
    /// Read the clause that follows the word `is` of the type `type_name`,
    /// and the space after it. `declared` is where the declaration starts.
    // Cost: O(n), n = length of the clause.
    pub(super) fn is_clause<'a>(
        &mut self,
        after_is: &'a str,
        type_name: &str,
        declared: &str,
    ) -> Result<&'a str, PError> {
        crate::parser::stmt::decl::malformed_declarator::require_trait_name(after_is)?;
        let (rest, _) = ws1(after_is)?;
        // `is ::Foo` (indirect name lookup): the `::Foo` is the parent's name,
        // which validation refuses when it is unknown.
        let (rest, name) = match rest.strip_prefix("::") {
            Some(stripped) => {
                let (rest, ident) = qualified_ident(stripped)?;
                (rest, format!("::{ident}"))
            }
            None => qualified_ident(rest)?,
        };
        match name.as_str() {
            "hidden" => {
                self.is_hidden = true;
                note_is(&mut self.written, &name, None);
                return skip_trait_value(rest);
            }
            "rw" => {
                if std::mem::replace(&mut self.is_rw, true) {
                    crate::parser::stmt::decl::warn_duplicate_trait("rw", declared);
                }
                note_is(&mut self.written, &name, None);
                return skip_trait_value(rest);
            }
            // Like `is ctype<...>`, a NativeHOW trait and no parent
            // (`native ulong is Int is unsigned { }`).
            "unsigned" | "ctype" | "nativesize"
                if name == "unsigned"
                    || !(rest.starts_with(['<', '('])
                        || crate::parser::stmt::simple::is_user_declared_type(&name)) =>
            {
                note_is(&mut self.written, &name, None);
                self.custom_traits.push((name, None));
                return Ok(ws(rest)?.0);
            }
            "repr" => {
                let (after, repr) = repr_name(rest)?;
                let written = rest[..rest.len() - after.len()].trim();
                if let Some(name) = &repr {
                    refuse_repr(written, name, rest)?;
                }
                let rest = after;
                self.repr = repr.or(self.repr.take());
                return Ok(rest);
            }
            "DEPRECATED" => return skip_deprecation(rest),
            // `is export` uses the DEFAULT tag, `is export(:TAG)` each `:TAG`;
            // both are imported under `:ALL`.
            "export" => {
                self.is_export = true;
                push_export_tags(rest, &mut self.export_tags)?;
                return Ok(ws(skip_balanced_parens(rest))?.0);
            }
            _ => {}
        }
        if rest.starts_with(['<', '('])
            || (rest.starts_with('{') && circumfix_argument(rest).is_some())
        {
            let (rest, ()) =
                parse_custom_is_trait(rest, &name, &mut self.written, &mut self.custom_traits)?;
            return Ok(ws(rest)?.0);
        }
        let names_type =
            name.starts_with(|c: char| c.is_ascii_uppercase()) || name.starts_with("::");
        let brackets = rest;
        let (mut rest, bracket_suffix) = parse_optional_bracket_suffix(rest)?;
        if names_type {
            rest = parent_smiley(rest, &name, type_name, ParentKind::Is)?.0;
        }
        let full_name = format!("{name}{bracket_suffix}");
        if let Some(exprs) = parse_bracket_arg_exprs(bracket_suffix) {
            self.parent_args.push((full_name.clone(), exprs));
        } else if let Some(inner) = brackets.strip_prefix('[') {
            crate::parser::stmt::sub::refuse_broken_argument(inner)?;
        }
        if names_type || self.is_grammar || !bracket_suffix.is_empty() {
            note_parent(
                &mut self.written,
                ParentKind::Is,
                &full_name,
                &self.parent_args,
            );
        } else {
            note_is(&mut self.written, &name, None);
        }
        self.parents.push(full_name);
        Ok(ws(rest)?.0)
    }
}
