//! The topic of `given $!a { ... }` / `with $!a { ... }`: `$_` is the
//! attribute's own container, as it is a lexical's for `given $x`.
//!
//! A method frame reads `$!a` out of a seeded local slot, so the slot's cell is
//! not the attribute's: the topicalizer has to take the container out of
//! `self`, which promotes the attribute's value to a shared cell
//! (`OpCode::AttrContainerRef`). Every later read of that attribute then goes
//! through the cell. A body that cannot tell a container from a copy of the
//! value (`attribute_topic_unobservable`) keeps the plain value, so the common
//! `given $!state { when 1 { ... } }` leaves the attribute as it is.

use super::*;
use crate::ast::var_marks::TermMark;

/// Whether `body` cannot observe that its topic is a container: no statement
/// writes, captures or passes `$_`, and none reads it after something else may
/// have written the attribute.
// Cost: O(n), n = AST nodes of the body.
pub(super) fn attribute_topic_unobservable(body: &[Stmt]) -> bool {
    let plain = |stmts: &[Stmt]| {
        for_topic_alias::topic_alias_unobservable(stmts) || given_topic_slot::topic_unused(stmts)
    };
    plain(body)
        || body.iter().all(|stmt| match stmt {
            Stmt::When { cond, body, .. } => plain_matcher(cond) && plain(body),
            Stmt::Default(body) => plain(body),
            Stmt::SetLine(..) => true,
            _ => false,
        })
}

/// Whether `body` writes the topic it is given, by name or through a writable
/// parameter, for a `topic` whose container takes work to reach: `$y.item`,
/// `do { $y }`, `try $y`.
// Cost: O(n), n = AST nodes of the body, for such a topic, else O(w), w =
// wrappers around the topic.
pub(super) fn writes_given_topic(topic: &Expr, body: &[Stmt]) -> bool {
    (is_block_topic(topic) || Compiler::container_behind_item(topic).is_some())
        && (writable_scalar_param(body).is_some() || body_scans::may_write_topic(body))
}

/// Whether `topic` is a `do` or `try` block, or a statement in parentheses
/// (`($x if $c)`), whose last value it answers.
// Cost: O(d), d = the parentheses around `topic`.
pub(super) fn is_block_topic(topic: &Expr) -> bool {
    match topic.peel_parens() {
        Expr::Try { .. } | Expr::DoBlock { label: None, .. } => true,
        topic => Compiler::answers_through_statement(topic),
    }
}

/// The scalar that `topic` declares (`given my $x = 5`), whose container the
/// topic is.
// Cost: O(d), d = the parentheses around `topic`.
pub(super) fn declared_scalar(topic: &Expr) -> Option<&String> {
    let Expr::DoStmt(stmt) = topic.peel_parens() else {
        return None;
    };
    match stmt.as_ref() {
        Stmt::VarDecl { name, .. } if !name.starts_with(['@', '%', '&']) => Some(name),
        _ => None,
    }
}

/// Whether `topic` is an element of an element (`@a[0][1]`).
// Cost: O(1).
pub(super) fn is_nested_element(topic: &Expr) -> bool {
    matches!(topic, Expr::Index { target, .. } if matches!(target.peel_parens(), Expr::Index { .. }))
}

/// The scalar pointy parameter declared writable at the head of `body`. `is
/// copy`, a native type and a destructuring parameter hold no container of the
/// topic. Second, whether it needs a container: `-> \x` and `-> $x is raw`
/// take a bare value too.
// Cost: O(1).
fn writable_scalar_param(body: &[Stmt]) -> Option<(&str, bool)> {
    let parameter = body.first().map(crate::ast::var_marks::pointy_parameter);
    let Some(Stmt::BindGroup(group)) = parameter else {
        return None;
    };
    match group.first() {
        Some(Stmt::VarDecl { name, marks, .. })
            if marks.bound
                && (!marks.pointy_readonly || marks.pointy_raw)
                && !marks.pointy_native_param
                && !name.starts_with(['@', '%', '&', '!', '.'])
                && name != crate::ast::PARENS_PARAM =>
        {
            Some((name, marks.term == TermMark::No && !marks.pointy_raw))
        }
        _ => None,
    }
}

/// A `when` matcher that runs no user code: a literal or a type name.
fn plain_matcher(cond: &Expr) -> bool {
    match cond.peel_parens() {
        Expr::Literal(_) => true,
        Expr::BareWord(name) => name.starts_with(|c: char| c.is_uppercase()),
        _ => false,
    }
}

impl Compiler {
    /// Compile a topic of [`is_block_topic`] as the container its block ends
    /// in, an element that does not exist yet included.
    // Cost: O(n), n = AST nodes of the topic.
    pub(super) fn compile_block_topic(&mut self, topic: &Expr) {
        let vivify = std::mem::replace(&mut self.scalar_bind_autovivify, true);
        let terminal = std::mem::replace(&mut self.bind_terminal, true);
        // The topic is not the value a `.map` block around it answers.
        let elems_only = std::mem::replace(&mut self.rw_tail_elems_only, false);
        self.compile_return_rw_arg(topic.peel_parens());
        self.rw_tail_elems_only = elems_only;
        self.scalar_bind_autovivify = vivify;
        self.bind_terminal = terminal;
    }

    /// Whether `body` starts by declaring a writable scalar parameter.
    // Cost: O(1).
    pub(super) fn has_writable_pointy_param(body: &[Stmt]) -> bool {
        writable_scalar_param(body).is_some()
    }

    /// The scalar parameter `body` declares as writable (`-> $v is rw`, `<->
    /// $v`), which the topicalizer binds to the container of `topic`. A
    /// read-only parameter holds the value. Second, the parameter's name when
    /// a topic without a container is refused.
    // Cost: O(|name| + d), d = the grouping depth of `topic`.
    pub(super) fn writable_pointy_param(
        &mut self,
        topic: &Expr,
        body: &[Stmt],
    ) -> (bool, Option<u32>) {
        self.note_hidden_arg(crate::rakuast::pointy_bind::GIVEN_POINTY_ARG, topic);
        let Some((param, needs_container)) = writable_scalar_param(body) else {
            return (false, None);
        };
        let must_hold = needs_container
            && match topic.peel_parens() {
                Expr::Var(name) if crate::with_desugar::is_tmp_name(name) => {
                    self.with_value_temps.contains(name)
                }
                // An attribute that holds an aggregate, and a dynamic variable, are
                // written back by name.
                Expr::Var(name) => {
                    crate::value::attr_twigil_base(name).is_none()
                        && !name.starts_with('*')
                        && !name.contains("::")
                }
                Expr::Index { target, .. } => {
                    !matches!(&**target, Expr::HashVar(name) | Expr::ArrayVar(name)
                        if name.starts_with('*'))
                }
                Expr::Itemize(inner) => {
                    matches!(&**inner, Expr::Var(name) if self.with_value_temps.contains(name))
                }
                Expr::Literal(_)
                | Expr::BracketArray(..)
                | Expr::ArrayLiteral(_)
                | Expr::Hash(..)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
                | Expr::PostfixOp { .. }
                | Expr::Unary { .. }
                | Expr::Binary { .. }
                | Expr::BareWord(_)
                | Expr::CallOn { .. }
                | Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. } => true,
                // These calls answer a container in rakudo and a value here.
                Expr::Call { name, .. } => !matches!(name.as_str(), "EVAL" | "item"),
                Expr::MethodCall { target, name, .. } => {
                    !matches!(name.as_str(), "item" | "AT-POS" | "AT-KEY")
                        && !matches!(&**target, Expr::BareWord(name) if name == "self")
                }
                other => Self::is_choice_topic(other) || is_block_topic(other),
            };
        let written = match param {
            crate::rakuast::pointy_bind::GIVEN_POINTY_TOPIC => "_",
            param => param,
        };
        let name = must_hold.then(|| self.code.add_constant(Value::str(written.to_string())));
        (true, name)
    }

    /// Whether `stmt` is the declaration of a pointy block's parameter that
    /// [`crate::rakuast::pointy_bind`] put at the head of the block.
    // Cost: O(1).
    pub(super) fn declares_pointy_param(stmt: &Stmt) -> bool {
        let first = match stmt {
            crate::ast::sequence!(group) => group.first(),
            single => Some(single),
        };
        matches!(first, Some(Stmt::VarDecl { marks, .. }) if marks.pointy_param)
    }

    /// A `with`'s once-evaluated condition as the topic of a writable
    /// parameter: the temp's raw content, a container included.
    // Cost: O(1).
    pub(super) fn with_temp_topic(topic: &Expr, pointy_rw: bool) -> &Expr {
        match topic {
            Expr::Itemize(inner)
                if pointy_rw
                    && matches!(&**inner, Expr::Var(name) if crate::with_desugar::is_tmp_name(name)) =>
            {
                inner
            }
            _ => topic,
        }
    }

    /// `topic` without the parentheses around a variable or an element: `given
    /// ($x)` is `given $x`.
    // Cost: O(d), d = the grouping depth.
    pub(super) fn topic_variable(topic: &Expr) -> &Expr {
        match topic.peel_parens() {
            var @ (Expr::Var(_) | Expr::Index { .. } | Expr::MultiDimIndex { .. }) => var,
            _ => topic,
        }
    }

    /// After the read of the topic `source`: tag it as what `$_` writes back
    /// to, and answer whether it was tagged. The scalar attribute whose
    /// container `body` can observe (or a parameter is bound to) is replaced
    /// on the stack by that container; one that holds an aggregate has none to
    /// give, and keeps the write back by name. `$.a` is `self.a`: a container
    /// when it is `is rw`, else a value nothing is written back from.
    // Cost: O(n), n = AST nodes of the body.
    pub(super) fn tag_topic_source(
        &mut self,
        source: &str,
        body: &[Stmt],
        bound_to_param: bool,
    ) -> bool {
        let accessor = source
            .strip_prefix('.')
            .filter(|_| Self::is_dot_twigil_scalar(source));
        let attr = accessor.map(str::to_string);
        if let Some(attr) = attr.or_else(|| Self::rw_tail_attribute_name(source))
            && (bound_to_param || !attribute_topic_unobservable(body))
        {
            let idx = self.code.add_constant(Value::str(attr));
            self.code.emit(match accessor {
                Some(_) => OpCode::PublicRwAttrContainerRef(idx),
                None => OpCode::AttrContainerRef(idx),
            });
        }
        if accessor.is_some() {
            return false;
        }
        let slot = self.local_map.get(source).copied();
        let name_idx = self.variable_name_constant(source);
        self.code.emit(OpCode::TagContainerRef(name_idx, slot));
        true
    }
}
