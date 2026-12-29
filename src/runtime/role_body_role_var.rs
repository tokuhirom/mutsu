//! `$?ROLE` in a role's own body (#19926).
//!
//! A role body's statements run at each composition
//! (`run_role_body_for_composition`, `run_composed_role_deferred_body`), not
//! inside a method. `?ROLE` lives in the frame record (ADR-14843), which a
//! method's call fills, but nothing filled it for the body's own statements,
//! so `role R { say $?ROLE.^name }` printed `Nil` where rakudo prints `R`.
//! The body now runs in a record scope whose `?ROLE` is the role, as a class
//! body runs in one whose `?CLASS` is the class (`begin_class_scope`). A body
//! composed into a class sees that class as `?CLASS` and the role as `?ROLE`
//! (`begin_role_body_scope`); a body run inside an existing scope keeps that
//! scope's invocant and `?CLASS` (`with_role_body_role_var`).

use crate::symbol::Symbol;

use super::{Interpreter, Value};

impl Interpreter {
    /// Open the record scope a role body composed into `class` runs in:
    /// `?CLASS` is the class being composed, `?ROLE` the role. Closed by
    /// [`Self::end_scoped_fixtures`].
    // Cost: O(1) amortized.
    pub(crate) fn begin_role_body_scope(&mut self, class: Symbol, role: Symbol) -> usize {
        self.push_scoped_fixtures(crate::value::frame_fixtures::FrameFixtures {
            invocant: None,
            class: Some(crate::value::Value::package(class)),
            role: Some(role),
        })
    }

    /// Run `body` with `?ROLE` bound to the role `role` (its qualified name).
    // Cost: O(1) amortized plus `body`.
    pub(crate) fn with_role_body_role_var<R>(
        &mut self,
        role: &str,
        body: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let (invocant, class) = self
            .frame_fixtures()
            .map_or((None, None), |f| (f.invocant.clone(), f.class.clone()));
        let mark = self.push_scoped_fixtures(crate::value::frame_fixtures::FrameFixtures {
            invocant,
            class,
            role: Some(Symbol::intern(role)),
        });
        let result = body(self);
        self.end_scoped_fixtures(mark);
        result
    }

    /// Give the role body about to run a topic of its own: an undefined,
    /// writable `$_`, whatever the topic where the role is composed is.
    // Cost: O(1).
    pub(crate) fn begin_role_body_topic(&mut self) -> RoleBodyTopic {
        let topic = crate::symbol::wk::topic();
        let around = self.env.get_sym(topic).cloned();
        let around_readonly = self.lexicals.readonly_kind_sym(topic);
        self.lexicals.unmark_readonly_topic();
        RoleBodyTopic {
            own: Value::package(crate::symbol::wk::any()).into_container_ref(),
            around,
            around_readonly,
        }
    }

    /// Show the body's topic to its next statement: the one before published
    /// its value through `$_`.
    // Cost: O(1).
    pub(crate) fn show_role_body_topic(&mut self, topic: &RoleBodyTopic) {
        self.env
            .insert_sym(crate::symbol::wk::topic(), topic.own.clone());
    }

    /// Restore the topic around the role body.
    // Cost: O(1).
    pub(crate) fn end_role_body_topic(&mut self, topic: RoleBodyTopic) {
        let name = crate::symbol::wk::topic();
        match topic.around {
            Some(value) => {
                self.env.insert_sym(name, value);
            }
            None => {
                self.env.remove_sym(name);
            }
        }
        if let Some(kind) = topic.around_readonly {
            self.lexicals.mark_readonly_sym_with(name, kind);
        }
    }
}

/// The topic of a running role body ([`Interpreter::begin_role_body_topic`]).
pub(crate) struct RoleBodyTopic {
    own: Value,
    around: Option<Value>,
    around_readonly: Option<crate::ast::ReadonlyKind>,
}
