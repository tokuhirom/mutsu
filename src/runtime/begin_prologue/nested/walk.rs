//! The traversal of the nested-BEGIN lift: a [`VisitMut`] (ADR-10499) that
//! keeps one [`Frame`] per statement list, so a lifted BEGIN can resolve the
//! lexicals of every scope around it and edit that scope's list.
//!
//! The walk reaches every child, except at the deliberate stops below: a
//! package or type body (a BEGIN there "sits in a package body"), a method
//! or proto declaration (which blocks the frame instead; a token's code blocks are
//! walked for their `BEGIN`s, see [`decl_regex`](super::decl_regex)), and the
//! grouped declarations of a `SyntheticBlock`.

use super::cell_ast::slot_read;
use super::{Edit, Frame, Walker, lazy_vivify, next_slot};
use crate::ast::{Expr, ParamDef, PhaserKind, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut};

impl VisitMut for Walker<'_> {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let frame = Frame {
            owner: std::mem::take(&mut self.next_owner),
            ..Frame::default()
        };
        self.walk_list(body, frame, |_| {});
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        self.walk_stmt(stmt, None);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        self.walk_expr(expr);
    }
}

/// Expose a nested `will begin` declaration and its phasers to the enclosing
/// list's lift. The synthetic group has no lexical scope of its own.
fn expand_will_begin_groups(list: &mut Vec<Stmt>) {
    if !list.iter().any(|stmt| {
        matches!(stmt, Stmt::WillGroup(inner) if crate::ast::var_will::has_begin(inner))
    }) {
        return;
    }
    let mut expanded = Vec::with_capacity(list.len());
    for stmt in std::mem::take(list) {
        match stmt {
            Stmt::WillGroup(inner) if crate::ast::var_will::has_begin(&inner) => {
                let mut members = inner.into_iter();
                let decl = members.next().expect("will begin group has a declaration");
                let name = match &decl {
                    Stmt::VarDecl { name, .. } => name.clone(),
                    _ => unreachable!("will begin group starts with a declaration"),
                };
                expanded.push(decl);
                for mut member in members {
                    if let Stmt::Phaser {
                        kind: PhaserKind::Begin,
                        body,
                        ..
                    } = &mut member
                        && let [Stmt::Given { topic, .. }] = body.as_mut_slice()
                    {
                        *topic = Expr::Var(name.clone());
                    }
                    expanded.push(member);
                }
            }
            other => expanded.push(other),
        }
    }
    *list = expanded;
}

/// The names of the routines `list` itself declares.
fn declared_routines(list: &[Stmt]) -> std::collections::HashSet<crate::symbol::Symbol> {
    list.iter()
        .filter_map(|stmt| match stmt {
            Stmt::SubDecl { name, .. } => Some(*name),
            _ => None,
        })
        .collect()
}

impl Walker<'_> {
    /// Walks `list` in a new scope `frame`, after `pre` has walked what is
    /// in that scope ahead of the list (a signature's defaults), then applies
    /// the edits the scope collected.
    pub(super) fn walk_list(
        &mut self,
        list: &mut Vec<Stmt>,
        frame: Frame,
        pre: impl FnOnce(&mut Self),
    ) {
        self.walk_marked_list(list, frame, pre, |_, _| {});
    }

    /// Report each statement's position among the effects before the
    /// walker removes lifted BEGINs from the run-time body.
    pub(super) fn walk_marked_list(
        &mut self,
        list: &mut Vec<Stmt>,
        mut frame: Frame,
        pre: impl FnOnce(&mut Self),
        mut mark: impl FnMut(&Stmt, usize),
    ) {
        expand_will_begin_groups(list);
        frame.declared = declared_routines(list);
        self.frames.push(frame);
        pre(self);
        let len = list.len();
        for (i, stmt) in list.iter_mut().enumerate() {
            mark(stmt, self.lifted.effects.len());
            self.walk_stmt(unlabel(stmt), Some((i, i + 1 == len)));
        }
        self.finish_scope(list);
    }

    /// Leaves the scope whose statements `list` holds, and applies the edits
    /// it collected to `list`.
    pub(super) fn finish_scope(&mut self, list: &mut Vec<Stmt>) {
        let len = list.len();
        let frame = self.frames.pop().expect("a scope is being walked");
        if frame.edits.is_empty() && frame.entry.is_empty() && frame.lazy.is_empty() {
            return;
        }
        let mut edits: Vec<Option<Edit>> = (0..len).map(|_| None).collect();
        for (i, edit) in frame.edits {
            edits[i] = Some(edit);
        }
        let mut head = Vec::new();
        let mut out = Vec::with_capacity(len);
        for (stmt, edit) in std::mem::take(list).into_iter().zip(edits) {
            match edit {
                None => out.push(stmt),
                Some(Edit::Remove) => {}
                Some(Edit::Replace(replacement)) => out.push(*replacement),
                Some(Edit::Split { head: decl, assign }) => {
                    head.push(*decl);
                    out.extend(assign.map(|a| *a));
                }
            }
        }
        lazy_vivify::detach_assignments(&mut out, &frame.lazy);
        lazy_vivify::insert_refreshes(&mut out, &frame.lazy);
        let stores_routine = frame.entry.iter().any(super::routines::stores_routine);
        for stmt in frame.entry {
            // A variable that takes its cell's value at its first touch has
            // been touched by the store of the routine.
            let touched = super::routines::stored_routine_name(&stmt)
                .and_then(|name| frame.lazy.iter().find(|var| var.name == name))
                .map(|var| super::lazy_vivify::mark_touched(&var.flag));
            head.push(stmt);
            head.extend(touched);
        }
        head.append(&mut out);
        *list = head;
        if stores_routine {
            crate::parser::later_vars::declare_ahead_of_routine_uses(list);
        }
    }


    // ast-walkers: allow -- rewrites in place and keeps a frame per scope;
    // every other variant goes on through `walk_expr_mut`.
    pub(super) fn walk_expr(&mut self, expr: &mut Expr) {
        match expr {
            // A declaration in term position belongs to code, even in a
            // unit-level initializer. Its body follows its header too.
            Expr::DoStmt(decl)
                if self.frames.is_empty() && super::super::may_have_type_traits(decl)
                    && matches!(decl.as_ref(), Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. }) =>
            {
                self.frames.push(Frame::default());
                self.walk_type_in_code(decl);
                self.frames.pop();
            }
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                body,
            } => {
                // One whose value is a routine of the scopes around it gives
                // the scope's own routine, which sees the run-time lexicals:
                // only what runs ahead of that value is lifted.
                if let Some((tail, ahead)) = self.scope_routine_tail(body) {
                    if ahead.is_empty() || self.lift(&ahead, None, &PhaserKind::Begin) {
                        *expr = tail;
                    }
                    return;
                }
                let slot = next_slot(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX);
                // A BEGIN whose value is a unit-level scalar is that scalar's
                // container: the unit's static lexpad entry, which the
                // declaration fills at run time. The site reads the scalar
                // itself; the lifted body still runs for its effects
                // (ADR-19885).
                let container = self.begin_container_tail(body);
                // The replay of one that ran at parse time and ended with a
                // scope variable is that variable's bindings, then its static
                // container as a literal (`run_unit_begin_value`): the
                // bindings lift as a statement-form `BEGIN`, and the site
                // keeps the container itself, which a value slot would
                // decontainerize.
                if let Some((tail, binds)) = replayed_bindings(body) {
                    let tail = tail.clone();
                    let binds = binds.to_vec();
                    if self.lift(&binds, None, &PhaserKind::Begin) {
                        *expr = tail;
                    }
                    return;
                }
                let own_scalar = crate::runtime::phasers::ends_with_own_scalar(body);
                if self.lift(body, Some(&slot), &PhaserKind::Begin) {
                    *expr = match container {
                        Some(var) => Expr::Var(var),
                        None if own_scalar => Expr::Var(slot),
                        None => slot_read(slot),
                    };
                }
            }
            Expr::PhaserExpr {
                kind: kind @ (PhaserKind::Init | PhaserKind::Check),
                body,
            } => {
                let slot = next_slot("__init_value_");
                let own_scalar = crate::runtime::phasers::ends_with_own_scalar(body);
                if self.lift(body, Some(&slot), &kind.clone()) {
                    *expr = if own_scalar {
                        Expr::Var(slot)
                    } else {
                        slot_read(slot)
                    };
                } else {
                    walk_expr_mut(self, expr);
                }
            }
            // `sub { ... }`: its body is the next statement list walked.
            Expr::AnonSub {
                is_block: false, ..
            } => {
                self.next_owner = "Sub";
                walk_expr_mut(self, expr);
                self.next_owner = "";
            }
            Expr::AnonSubParams {
                params,
                param_defs,
                custom_traits,
                body,
                ..
            } => {
                let mut frame = Self::params_frame(params.iter().cloned(), param_defs);
                frame.owner = "Sub";
                self.walk_list(body, frame, |w| {
                    w.visit_params(param_defs);
                    for e in custom_traits
                        .as_mut_slice()
                        .iter_mut()
                        .filter_map(|(_, a)| a.as_mut())
                    {
                        w.visit_expr_mut(e);
                    }
                });
            }
            // `target`/`rhs` are a model-layer copy of the `expanded` form the
            // compiler runs (RakuAST); lifting from both would run the BEGIN
            // twice.
            Expr::CompoundAssign { expanded, .. } => self.visit_expr_mut(expanded),
            Expr::Lambda { param, body, .. } => {
                self.walk_list(body, Self::params_frame([param.clone()], &[]), |_| {})
            }
            // A regex literal's lifted `BEGIN`s leave its pattern text too,
            // which the `:g` and `<$r>` matchers compile from (#20868).
            Expr::RegexLiteral { value, tree } | Expr::MatchRegexTree { value, tree } => {
                self.lift_literal_begins(value, tree)
            }
            _ => walk_expr_mut(self, expr),
        }
    }

    pub(super) fn visit_params(&mut self, defs: &mut [ParamDef]) {
        for p in defs {
            self.visit_param_mut(p);
        }
    }
}

/// The statement a (possibly labelled) list member stands for: a label is
/// transparent to the member's position in its list.
fn unlabel(mut stmt: &mut Stmt) -> &mut Stmt {
    while let Stmt::Label { stmt: inner, .. } = stmt {
        stmt = inner;
    }
    stmt
}

/// The value and the bindings of a value-form `BEGIN` that ran at parse time
/// and bound the variables it reached to their static containers
/// (`run_unit_begin_value`).
// Cost: O(s), s = statements of `body`.
pub(super) fn replayed_bindings(body: &[Stmt]) -> Option<(&Expr, &[Stmt])> {
    let (Stmt::Expr(tail @ (Expr::Literal(_) | Expr::Host(_))), binds) = body.split_last()? else {
        return None;
    };
    let bind = |stmt: &Stmt| {
        matches!(
            stmt,
            Stmt::Assign {
                expr: Expr::Literal(_) | Expr::Host(_),
                op: crate::ast::AssignOp::Bind,
                ..
            }
        )
    };
    (!binds.is_empty() && binds.iter().all(bind)).then_some((tail, binds))
}

/// Whether `body` is what a `BEGIN` of either form that ran at parse time left
/// behind, with a variable among it.
// Cost: O(s), s = statements of `body`.
pub(super) fn is_replay(body: &[Stmt]) -> bool {
    Stmt::is_begin_bind_replay(body) || replayed_bindings(body).is_some()
}

/// The value of a `BEGIN` that ran at parse time, in a container of its own
/// when it is a variable's: the variable takes its initializer before the
/// declaration reads the value.
// Cost: O(1).
fn as_begin_left_it(tail: &Expr) -> Expr {
    use crate::value::HostValueExt;
    match tail {
        Expr::Host(host) if host.value().is_container_ref() => Expr::Host(
            crate::ast::HostValue::new(host.value().deref_container().into_container_ref()),
        ),
        _ => tail.clone(),
    }
}

impl Walker<'_> {
    /// Lift `expr`, a value-form `BEGIN` a declaration holds. In a package
    /// that the unit's level declares, the declaration takes the value, so the
    /// `BEGIN` runs ahead of the package. One that needs something of the
    /// package stays in its place, where it runs at its first use.
    // Cost: O(n), n = size of `expr`, besides the lift.
    // ast-walkers: allow -- replaces one node; it does not recurse itself.
    pub(super) fn lift_attribute_begin(&mut self, expr: &mut Expr) {
        if !self.directly_in_real_package() {
            return self.walk_expr(expr);
        }
        let Expr::PhaserExpr { body, .. } = expr else {
            return;
        };
        let outside = self.frames.iter().all(|frame| {
            frame.member_names.as_ref().is_some_and(|names| {
                super::super::package_phasers::movable(body, names, true)
            })
        });
        if !outside || self.lifted.halted {
            return;
        }
        let slot = next_slot(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX);
        self.lifted.decls.push(super::cell_ast::static_scalar(&slot));
        self.lifted.effects.push(Stmt::Phaser {
            spans: Default::default(),
            kind: PhaserKind::Begin,
            body: vec![Stmt::Assign {
                name: slot.clone(),
                expr: Expr::DoBlock {
                    body: std::mem::take(body),
                    label: None,
                    origin: crate::ast::DoBlockOrigin::Desugar,
                },
                op: crate::ast::AssignOp::Assign,
                target_is_sigilless: false,
            }],
            condition: None,
            end_index: None,
            bare: false,
            scope: self.begin_scope,
        });
        *expr = slot_read(slot);
    }
}

/// Lifts the `BEGIN`s in an attribute's default, and nothing else of it. What
/// one that ran at parse time left behind is lifted too: run with the default,
/// the bindings would replace a variable (or fail on a parameter) in every
/// `.new`.
pub(super) struct AttributeBegins<'a, 'w>(pub(super) &'a mut Walker<'w>);

impl VisitMut for AttributeBegins<'_, '_> {
    // Cost: O(n), n = size of `expr`, besides the lifts.
    // ast-walkers: allow -- a `VisitMut` impl whose other nodes go through
    // `walk_expr_mut`.
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        let Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body,
        } = expr
        else {
            return walk_expr_mut(self, expr);
        };
        let Some((tail, binds)) = replayed_bindings(body) else {
            return self.0.lift_attribute_begin(expr);
        };
        // The unit's own variables are bound in the unit, ahead of the
        // declaration.
        let of_unit = self.0.frames.iter().all(|frame| {
            let declares = |stmt: &Stmt| {
                matches!(stmt, Stmt::Assign { name, .. }
                    if frame.bindings.iter().any(|binding| binding.name == *name))
            };
            !frame.blocked && !binds.iter().any(declares)
        });
        if !of_unit {
            // Those of a package's own variables are statements of its body
            // by now ([`state_replays_of_package`]).
            if self.0.innermost_package_frame().is_none() {
                self.0.walk_expr(expr);
            }
            return;
        }
        self.0.lifted.effects.push(Stmt::Phaser {
            spans: Default::default(),
            kind: PhaserKind::Begin,
            body: binds.to_vec(),
            condition: None,
            end_index: None,
            bare: false,
            scope: self.0.begin_scope,
        });
        *expr = tail.clone();
    }
}

/// Makes a statement `BEGIN` of the bindings a value-form one that ran at parse
/// time left in a member of a package body, when they are of the package's own
/// variables (`bindings`): `my $t; has $.x = BEGIN { $t = 7; 1 }` becomes
/// `my $t; BEGIN $t := CELL; has $.x = 1`. The body runs a statement `BEGIN`
/// ahead of its initializers; in the member's place the bindings would undo
/// them, or wait for the first `.new`.
// Cost: O(n), n = size of the members, besides the nested scopes.
pub(super) fn state_replays_of_package(body: &mut Vec<Stmt>, bindings: &[super::Binding]) {
    struct Replays<'a> {
        bindings: &'a [super::Binding],
        found: Vec<Stmt>,
    }
    impl VisitMut for Replays<'_> {
        fn visit_stmts_mut(&mut self, _: &mut Vec<Stmt>) {}
        // ast-walkers: allow -- a `VisitMut` impl whose other nodes go through
        // `walk_expr_mut`.
        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            let Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                body,
            } = expr
            else {
                return walk_expr_mut(self, expr);
            };
            let Some((tail, binds)) = replayed_bindings(body) else {
                return;
            };
            let of_package = |stmt: &Stmt| {
                matches!(stmt, Stmt::Assign { name, .. }
                    if self.bindings.iter().any(|binding| binding.name == *name))
            };
            if !binds.iter().any(of_package) {
                return;
            }
            self.found.push(Stmt::Phaser {
                spans: Default::default(),
                kind: PhaserKind::Begin,
                body: binds.to_vec(),
                condition: None,
                end_index: None,
                bare: false,
                scope: 0,
            });
            *expr = as_begin_left_it(tail);
        }
    }
    let mut index = 0;
    while index < body.len() {
        let mut replays = Replays {
            bindings,
            found: Vec::new(),
        };
        match &mut body[index] {
            Stmt::HasDecl {
                default,
                is_default,
                ..
            } => {
                for value in [default, is_default].into_iter().flatten() {
                    replays.visit_expr_mut(value);
                }
            }
            Stmt::VarDecl { expr, .. } => replays.visit_expr_mut(expr),
            _ => {}
        }
        let found = replays.found;
        let count = found.len();
        body.splice(index..index, found);
        index += count + 1;
    }
}
