//! `also is TRAIT;` in a routine body (#23182): the body's own spelling of a
//! header trait. The parser reads it as a statement
//! (`class::also_trait_stmt`) and the routine takes it out of its body here.

use super::SubTraits;
use crate::ast::routine_trait::{RoutineTrait, TraitArgument, also_at, also_place};
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{VisitMut, walk_stmt_mut, walk_stmts_mut};
use crate::parser::stmt::class::{stmt_also_is, written_also_traits};

/// Move every `also TRAIT` statement written in a nested block of `body` to
/// the end of `body` itself: in rakudo the target is the innermost enclosing
/// routine or type, however deep the statement sits. A nested routine or type
/// has taken its own statements when its declaration was parsed. `source` is
/// the text of the body.
// Cost: O(t), t = length of the text; O(n), n = AST nodes, when it says `also`.
pub fn hoist_nested_also(source: &str, body: &mut Vec<Stmt>) {
    if !source.contains("also") {
        return;
    }
    let mut take = TakeAlso::default();
    walk_stmts_mut(&mut take, body);
    body.append(&mut take.roles);
    if !take.traits.is_empty() {
        body.push(also_place(Vec::new()));
        body.append(&mut take.traits);
    }
}

/// The statements of nested blocks, apart from their routine. The `traits` go
/// behind an empty [`also_place`]: their own stays where they were written.
#[derive(Default)]
struct TakeAlso {
    roles: Vec<Stmt>,
    traits: Vec<Stmt>,
}

impl VisitMut for TakeAlso {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        for stmt in std::mem::take(body) {
            if matches!(stmt, Stmt::DoesDecl { also: true, .. }) {
                self.roles.push(stmt);
            } else if let Some(group) = also_is_group(&stmt) {
                body.push(place_of(group));
                self.traits.extend_from_slice(group);
            } else {
                body.push(stmt);
            }
        }
        walk_stmts_mut(self, body);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        // One of the routine's own statements: `take_also` applies it.
        if also_is_group(stmt).is_some() {
            return;
        }
        // `also does` stays a statement of the type it is written in.
        if !matches!(
            stmt,
            Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::AugmentClass { .. }
                | Stmt::Package { .. }
        ) {
            walk_stmt_mut(self, stmt);
        }
    }
}

/// The `also is TRAIT` statements `stmt` is: itself, or each trait of an `also
/// is A is B`.
// Cost: O(t), t = traits of the statement.
fn also_is_group(stmt: &Stmt) -> Option<&[Stmt]> {
    match stmt {
        crate::ast::sequence!(group)
            if !group.is_empty() && group.iter().all(|one| stmt_also_is(one).is_some()) =>
        {
            Some(group)
        }
        _ => stmt_also_is(stmt).map(|_| std::slice::from_ref(stmt)),
    }
}

/// The mark of the place of the `also` statement with the traits `group`.
// Cost: O(t + a), t = traits, a = size of their arguments.
fn place_of(group: &[Stmt]) -> Stmt {
    let traits = written_also_traits(&mut group.to_vec());
    let unwrapped = traits.into_iter().map(|item| match item {
        RoutineTrait::Also(item) => *item,
        other => other,
    });
    also_place(unwrapped.collect())
}

impl SubTraits {
    /// Move the `also is TRAIT` statements of `body` into these traits, after
    /// the ones the header wrote. What marks its place stays of each.
    // Cost: O(s), s = statements of the body, plus the traits moved.
    pub fn take_also(&mut self, body: &mut Vec<Stmt>) {
        if !body.iter().any(|stmt| also_is_group(stmt).is_some()) {
            return;
        }
        let mut hoisted = false;
        for stmt in std::mem::take(body) {
            let Some(group) = also_is_group(&stmt) else {
                match also_at(&stmt) {
                    Some([]) => hoisted = true,
                    _ => body.push(stmt),
                }
                continue;
            };
            for one in group {
                if let Some((name, argument)) = stmt_also_is(one) {
                    self.add_is(name, argument);
                }
            }
            if !hoisted {
                body.push(place_of(group));
            }
        }
    }

    /// Add `is NAME` with its argument, as `parse_sub_traits` records it.
    // Cost: O(1) plus the argument.
    fn add_is(&mut self, name: String, argument: Option<Expr>) {
        self.source_traits
            .push(RoutineTrait::Also(Box::new(RoutineTrait::Is {
                name: name.clone(),
                argument: argument.clone().map(TraitArgument::Parentheses),
            })));
        self.source_spans.push(Default::default());
        let text = argument.as_ref().and_then(|argument| match argument {
            Expr::Literal(literal) => literal.as_str().map(str::to_string),
            _ => None,
        });
        match name.as_str() {
            "rw" => self.is_rw = true,
            "raw" => self.is_raw = true,
            "hidden-from-backtrace" => self.is_hidden_from_backtrace = true,
            "assoc" => self.associativity = text,
            "pure" | "nodal" => self.custom_traits.extend(
                crate::ast::routine_trait::core_mark(&name).map(|mark| (mark.to_string(), None)),
            ),
            "DEPRECATED" => self.custom_traits.push(match text {
                Some(message) => (format!("DEPRECATED:{message}"), None),
                None => (name, argument),
            }),
            _ => {
                self.is_test_assertion |= name == "test-assertion";
                self.custom_traits.push((name, argument));
            }
        }
    }
}

/// An anonymous routine literal that has no trait yet, with the `also is
/// TRAIT` statements of its body applied.
// Cost: O(s), s = statements of the body, plus the traits moved.
pub fn anon_routine_with_also(mut literal: Expr) -> Expr {
    let (body, rw, raw) = match &mut literal {
        Expr::AnonSub {
            body,
            is_rw,
            is_raw,
            is_block: false,
            ..
        }
        | Expr::AnonSubParams {
            body,
            is_rw,
            is_raw,
            ..
        } => (body, is_rw, is_raw),
        _ => return literal,
    };
    let mut traits = SubTraits::default();
    traits.take_also(body);
    if traits.source_traits.is_empty() {
        return literal;
    }
    crate::ast::routine_trait::attach(body, traits.source_traits);
    *rw |= traits.is_rw;
    *raw |= traits.is_raw;
    // The compiler reads `hidden-from-backtrace` off a literal with parameters.
    if traits.custom_traits.is_empty() && !traits.is_hidden_from_backtrace {
        return literal;
    }
    match literal {
        Expr::AnonSubParams {
            params,
            param_defs,
            return_type,
            body,
            is_rw,
            is_raw,
            custom_traits: _,
            is_whatever_code,
            declarator,
        } => Expr::AnonSubParams {
            params,
            param_defs,
            return_type,
            body,
            is_rw,
            is_raw,
            custom_traits: traits.custom_traits.into(),
            is_whatever_code,
            declarator,
        },
        Expr::AnonSub {
            body,
            is_rw,
            is_raw,
            ..
        } => {
            let (params, param_defs) =
                crate::ast::implicit_placeholder_signature(Vec::new(), Vec::new(), &body);
            Expr::AnonSubParams {
                params,
                param_defs,
                return_type: None,
                body,
                is_rw,
                is_raw,
                custom_traits: traits.custom_traits.into(),
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::Sub,
            }
        }
        other => other,
    }
}
