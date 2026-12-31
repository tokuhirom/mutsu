//! Targets of a list assignment whose subscript only the run time can size.
//!
//! `($a, @b[1, 2], $c) = LIST` gives each target as many values as it has
//! elements. A subscript made of literals, scalars and arithmetic says so in
//! the source ([`target_width`]). Any other one (`@b[@i]`, `@b[^$n]`,
//! `%h{f()}`) is evaluated before the right-hand side, in the order of the
//! targets, and replaced by a temporary holding the list of indices;
//! `Interpreter::list_assign_step` counts them and takes that many values.

use super::Compiler;
use crate::ast::{Expr, LitView, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut};
use crate::opcode::{ListAssignStep, OpCode};
use crate::rakuast::compound::expansion::subscript_runs_no_code;
use crate::token_kind::TokenKind;
use crate::value::Value;

/// The targets of a list assignment with their run-time sized subscripts
/// replaced, and for each of those the temporary its width is in.
pub(super) struct SizedTargets {
    pub(super) targets: Vec<Expr>,
    /// The constant naming the width of the target at the same position.
    pub(super) widths: Vec<Option<u32>>,
    /// Whether the target at the same position takes one value although it is
    /// an array or a hash: `@b` in `(($a, @b), $c) = LIST`.
    pub(super) one_value: Vec<bool>,
    /// What the target at the same position gets.
    pub(super) takes: Vec<Takes>,
}

/// What a target of a list assignment gets of the list.
///
/// The first array or hash takes what is left, and it does so when the others
/// have theirs: a scalar after it gets nothing, but a slice or a list of
/// variables still takes its values first (`(@x, @a[0, 1]) = 1, 2, 3` leaves
/// `[3]` in `@x`), and so do the scalars after that one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Takes {
    /// As many values as it has elements.
    Values,
    /// What the other targets leave.
    Rest,
    Nothing,
    /// One value if the target whose width this constant names took any.
    ValueIfAny(u32),
}

impl SizedTargets {
    pub(super) fn has_run_time_width(&self) -> bool {
        self.widths.iter().any(Option::is_some)
    }

    /// Whether a target after the array or hash that takes the rest gets
    /// values, so that the rest is known only after it.
    // Cost: O(n), n = targets.
    pub(super) fn rest_is_late(&self) -> bool {
        self.takes
            .iter()
            .skip_while(|takes| **takes != Takes::Rest)
            .any(|takes| matches!(takes, Takes::Values | Takes::ValueIfAny(_)))
    }

    /// The number of values the targets take that the source sizes. They are
    /// read before any target is written.
    // Cost: O(n), n = targets.
    pub(super) fn value_count(&self) -> usize {
        self.targets
            .iter()
            .zip(&self.takes)
            .filter(|(_, takes)| **takes == Takes::Values)
            .map(|(target, _)| match target {
                Expr::Index { index, .. } => target_width(index),
                _ => 1,
            })
            .sum()
    }
}

/// The object of `target` when that is a call of `.list` or `.hash`, and
/// whether a contextualizer (`@$r`, `%$r`) stands for the call.
// Cost: O(1).
fn list_or_hash_call(target: &Expr) -> Option<(&Expr, bool)> {
    match target {
        Expr::MethodCall {
            target: object,
            name,
            args,
            modifier: None,
            quoted: false,
            sugar,
        } if args.is_empty() && (*name == crate::sym!("list") || *name == crate::sym!("hash")) => {
            // `.list` on the topic is written as sugar too, but is a call.
            let topic = matches!(object.as_ref(), Expr::Var(name) if name == "_");
            Some((object, *sugar && !topic))
        }
        _ => None,
    }
}

/// Whether `target` is the array or the hash that a scalar holds (`@$r`,
/// `%$r`), which takes a list as an array or hash variable does.
// Cost: O(1).
fn is_held_aggregate(target: &Expr) -> bool {
    matches!(list_or_hash_call(target), Some((_, true)))
}

/// The object of `$r.list` or `$r.hash`, an array or a hash if that is what
/// `$r` holds, and else an accessor of that name. Only for an object that can
/// be read a second time.
// Cost: O(n), n = nodes of the target.
fn maybe_held_aggregate(target: &Expr) -> Option<&Expr> {
    match list_or_hash_call(target) {
        Some((object, false)) if reads_again(object) => Some(object),
        _ => None,
    }
}

/// Whether `target` is an array or a hash: a variable, read or declared there,
/// or what a scalar holds ([`is_held_aggregate`]).
// Cost: O(n), n = length of a declared name.
pub(super) fn is_aggregate(target: &Expr) -> bool {
    let declared = declared_variable(target);
    matches!(
        declared.as_ref().unwrap_or(target),
        Expr::ArrayVar(_) | Expr::HashVar(_)
    ) || is_held_aggregate(target)
}

/// Whether the source of a target without a run-time width says that it is a
/// slice: `@a[0, 1]`.
fn is_written_slice(target: &Expr) -> bool {
    matches!(target, Expr::Index { index, .. } if matches!(**index, Expr::ArrayLiteral(_)))
}

/// How many values a subscripted target takes when the source says it.
// Cost: O(1).
pub(super) fn target_width(index: &Expr) -> usize {
    match index {
        Expr::ArrayLiteral(items) => items.len().max(1),
        _ => 1,
    }
}

/// The scalars that earlier targets of the same list assignment write.
fn written_scalars(targets: &[FlatTarget]) -> Vec<&str> {
    targets
        .iter()
        .filter_map(|(target, _)| match target {
            Expr::Var(name) => Some(name.as_str()),
            _ => None,
        })
        .collect()
}

/// Whether `index` names one element whatever it holds: a literal, a scalar
/// no earlier target writes, or arithmetic on those.
// Cost: O(n), n = nodes of the subscript.
fn names_one_element(index: &Expr, written: &[&str]) -> bool {
    /// Clears `one` at the first node that may stand for several elements.
    struct OneElement<'a> {
        written: &'a [&'a str],
        one: bool,
    }
    impl<'ast> Visit<'ast> for OneElement<'_> {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.one &= match expr {
                Expr::Literal(lit) => matches!(
                    lit.view(),
                    LitView::Int(_) | LitView::BigInt(_) | LitView::Str(_) | LitView::Num(_)
                ),
                Expr::Var(name) => !self.written.contains(&name.as_str()),
                Expr::WhateverArg | Expr::WhateverCurry(..) => true,
                Expr::Binary { op, .. } => matches!(
                    op,
                    TokenKind::Plus
                        | TokenKind::Minus
                        | TokenKind::Star
                        | TokenKind::Percent
                        | TokenKind::Tilde
                ),
                _ => false,
            };
            if self.one {
                walk_expr(self, expr);
            }
        }
    }
    let mut check = OneElement { written, one: true };
    check.visit_expr(index);
    check.one
}

fn sized_by_the_source(index: &Expr, written: &[&str]) -> bool {
    match index {
        Expr::ArrayLiteral(items) => {
            !items.is_empty() && items.iter().all(|item| names_one_element(item, written))
        }
        _ => names_one_element(index, written),
    }
}

/// Whether reading `target` a second time does nothing but read.
// Cost: O(n), n = nodes of the target.
fn reads_again(mut target: &Expr) -> bool {
    while let Expr::Index {
        target: container,
        index,
        ..
    } = target
    {
        if !sized_by_the_source(index, &[]) {
            return false;
        }
        target = container;
    }
    matches!(target, Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
}

/// A target of a list assignment, and whether it takes one value whatever its
/// sigil is.
type FlatTarget = (Expr, bool);

/// `(($a, @b), $c)` as `($a, @b, $c)`: a list of variables takes one value for
/// each, an array or a hash among them too.
// Cost: O(n), n = targets.
pub(super) fn flatten_variable_lists(targets: &[Expr]) -> Vec<FlatTarget> {
    let mut flat = Vec::with_capacity(targets.len());
    for target in targets {
        match target.peel_parens() {
            Expr::ArrayLiteral(items) if is_variable_list(target) => {
                flat.extend(items.iter().map(|item| (item.clone(), true)));
            }
            _ => flat.push((target.clone(), false)),
        }
    }
    flat
}

/// Whether `target` is a list of scalar, array and hash variables, read or
/// declared there.
pub(super) fn is_variable_list(target: &Expr) -> bool {
    matches!(target.peel_parens(), Expr::ArrayLiteral(items)
    if !items.is_empty() && items.iter().all(|item| {
        matches!(item, Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
            || declared_variable(item).is_some()
    }))
}

/// The variable an inline declaration (`my $b` in `(my $a, my $b) = LIST`)
/// leaves in the list.
// Cost: O(n), n = length of the name.
pub(super) fn declared_variable(target: &Expr) -> Option<Expr> {
    match target {
        Expr::DoStmt(stmt) => match stmt.as_ref() {
            Stmt::VarDecl { name, .. } => Some(match name.split_at_checked(1) {
                Some(("@", rest)) => Expr::ArrayVar(rest.to_string()),
                Some(("%", rest)) => Expr::HashVar(rest.to_string()),
                Some(("&", rest)) => Expr::CodeVar(rest.to_string()),
                _ => Expr::Var(name.clone()),
            }),
            _ => None,
        },
        _ => None,
    }
}

/// The container that a `temp` or `let` in the list (`(temp $x, $y) = LIST`)
/// saves and leaves there to be assigned.
// Cost: O(n), n = size of the target.
fn saved_target(target: &Expr) -> Option<Expr> {
    let Expr::DoStmt(stmt) = target.peel_parens() else {
        return None;
    };
    match stmt.as_ref() {
        Stmt::Let {
            value: Some(element),
            nested_lvalue: true,
            undefine_first: false,
            ..
        } if matches!(element.as_ref(), Expr::Index { .. }) => Some(element.as_ref().clone()),
        Stmt::Let {
            name,
            index,
            value: None,
            undefine_first: false,
            ..
        } => Some(match index {
            Some(index) => crate::ast::temporize::element_expr(
                name,
                index,
                !name.starts_with('%'),
                Default::default(),
            ),
            None => crate::ast::temporize::variable_expr(name),
        }),
        Stmt::TempMethodAssign {
            var_name,
            method_name,
            method_args,
            value: None,
            is_attribute: false,
            type_invocant: false,
            invocant_expr: None,
            method_expr: None,
            ..
        } => Some(Expr::MethodCall {
            target: Box::new(crate::ast::temporize::variable_expr(var_name)),
            name: crate::symbol::Symbol::intern(method_name),
            args: method_args.clone(),
            modifier: None,
            quoted: false,
            sugar: false,
        }),
        _ => None,
    }
}

/// `targets` with each `temp` and `let` ([`saved_target`]) replaced by the
/// container it saves, and the statements that save them. `None` without one.
// Cost: O(n), n = size of `targets`.
pub(super) fn split_saves(targets: &[Expr]) -> Option<(Vec<Stmt>, Vec<Expr>)> {
    let mut saves = Vec::new();
    let targets = targets
        .iter()
        .map(|target| {
            let Some(saved) = saved_target(target) else {
                return target.clone();
            };
            // What the target computes is held, since it is named twice.
            let target = target.peel_parens().clone();
            match crate::rakuast::assign_target::temporized_lvalue(target) {
                Ok((body, lvalue)) => {
                    saves.extend(body);
                    lvalue
                }
                Err(Expr::DoStmt(stmt)) => {
                    saves.push(*stmt);
                    saved
                }
                Err(_) => saved,
            }
        })
        .collect();
    (!saves.is_empty()).then_some((saves, targets))
}

/// The innermost container of the target `target` that an earlier target of the
/// same list assignment writes: `$r` in `($r, $r[0]) = LIST`.
// Cost: O(d * n), d = subscripts of `target`, n = `earlier`.
fn holder_written_before<'e>(target: &'e mut Expr, earlier: &[FlatTarget]) -> Option<&'e mut Expr> {
    if earlier.is_empty() {
        return None;
    }
    let mut holder = target;
    loop {
        holder = match holder {
            Expr::Index { target, .. }
            | Expr::MultiDimIndex { target, .. }
            | Expr::MethodCall { target, .. } => target.as_mut(),
            Expr::Grouped(inner) | Expr::Contextualizer { inner, .. } => inner.as_mut(),
            _ => return None,
        };
        if earlier
            .iter()
            .any(|(written, _)| same_item(written, holder))
        {
            return Some(holder);
        }
    }
}

/// The scalars of `written` that `target`'s subscripts read, renamed there to
/// a temporary each: the name and that of its temporary. A subscript that runs
/// code is left alone, since it is evaluated before the first assignment.
// Cost: O(n * w), n = nodes of `target`, w = `written`.
fn rename_written_subscripts(target: &mut Expr, written: &[&str]) -> Vec<(String, String)> {
    struct Rename<'a> {
        written: &'a [&'a str],
        renamed: Vec<(String, String)>,
    }
    impl VisitMut for Rename<'_> {
        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            if let Expr::Var(name) = expr {
                if !self.written.contains(&name.as_str()) {
                    return;
                }
                let known = self.renamed.iter().find(|(from, _)| from == name);
                let temp = match known {
                    Some((_, temp)) => temp.clone(),
                    None => {
                        let temp = crate::rakuast::compound::expansion::subscript_temp_name();
                        self.renamed.push((name.clone(), temp.clone()));
                        temp
                    }
                };
                *name = temp;
                return;
            }
            walk_expr_mut(self, expr);
        }
    }
    let mut rename = Rename {
        written,
        renamed: Vec::new(),
    };
    if written.is_empty() {
        return rename.renamed;
    }
    // The subscripts run from the innermost on: one that follows a subscript
    // that runs code (`@a[$i++][$i]`) reads what the code left.
    let mut before_code = None;
    let mut level = &*target;
    let mut depth = 0;
    while let Some((holder, subscripts)) = subscript_level(level) {
        if subscripts
            .iter()
            .any(|index| !subscript_runs_no_code(index))
        {
            before_code = Some(depth);
        }
        depth += 1;
        level = holder;
    }
    let mut level = target;
    let mut depth = 0;
    loop {
        let subscripts = match level {
            Expr::Index { index, .. } => std::slice::from_mut(&mut **index),
            Expr::MultiDimIndex { dimensions, .. } => &mut dimensions[..],
            _ => &mut [],
        };
        if before_code.is_none_or(|code| depth >= code) {
            for index in subscripts
                .iter_mut()
                .take_while(|index| subscript_runs_no_code(index))
            {
                rename.visit_expr_mut(index);
            }
        }
        level = match level {
            Expr::Index { target, .. }
            | Expr::MultiDimIndex { target, .. }
            | Expr::MethodCall { target, .. } => target,
            Expr::Grouped(inner) => inner,
            _ => return rename.renamed,
        };
        depth += 1;
    }
}

/// What the outermost node of the target `expr` applies to, and the subscripts
/// it applies.
// Cost: O(1).
fn subscript_level(expr: &Expr) -> Option<(&Expr, &[Expr])> {
    match expr {
        Expr::Index { target, index, .. } => Some((target, std::slice::from_ref(&**index))),
        Expr::MultiDimIndex {
            target, dimensions, ..
        } => Some((target, dimensions)),
        Expr::MethodCall { target, .. } => Some((target, &[])),
        Expr::Grouped(inner) => Some((inner, &[])),
        _ => None,
    }
}

/// Whether both are the same scalar variable, the same attribute read through
/// an accessor, or the same element by a literal or a scalar.
// Cost: O(d), d = subscripts and accessors.
fn same_item(mut a: &Expr, mut b: &Expr) -> bool {
    if let (Some((a_object, a_name)), Some((b_object, b_name))) =
        (accessor_read(a), accessor_read(b))
    {
        return a_name == b_name
            && matches!((a_object, b_object), (Expr::Var(a), Expr::Var(b)) if a == b);
    }
    let mut subscripted = false;
    while let (
        Expr::Index {
            target: a_holder,
            index: a_index,
            ..
        },
        Expr::Index {
            target: b_holder,
            index: b_index,
            ..
        },
    ) = (a, b)
    {
        let same = match (a_index.as_ref(), b_index.as_ref()) {
            (Expr::Literal(a), Expr::Literal(b)) => match (a.view(), b.view()) {
                (LitView::Int(a), LitView::Int(b)) => a == b,
                (LitView::Str(a), LitView::Str(b)) => a == b,
                _ => false,
            },
            (Expr::Var(a), Expr::Var(b)) => a == b,
            _ => false,
        };
        if !same {
            return false;
        }
        subscripted = true;
        (a, b) = (a_holder, b_holder);
    }
    match (a, b) {
        (Expr::Var(a), Expr::Var(b)) => a == b,
        (Expr::ArrayVar(a), Expr::ArrayVar(b)) | (Expr::HashVar(a), Expr::HashVar(b)) => {
            subscripted && a == b
        }
        _ => false,
    }
}

/// The object and the name of a method call without arguments.
// Cost: O(1).
fn accessor_read(expr: &Expr) -> Option<(&Expr, crate::symbol::Symbol)> {
    match expr {
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            ..
        } if args.is_empty() && !is_held_aggregate(expr) => Some((target.peel_parens(), *name)),
        _ => None,
    }
}

/// Whether `dimensions` hold a `*`, a list or a Range, which select several
/// elements.
fn selects_along_a_dimension(dimensions: &[Expr]) -> bool {
    dimensions.iter().any(|dim| {
        matches!(
            dim,
            Expr::Whatever
                | Expr::ArrayLiteral(_)
                | Expr::Binary {
                    op: TokenKind::DotDot
                        | TokenKind::DotDotCaret
                        | TokenKind::CaretDotDot
                        | TokenKind::CaretDotDotCaret,
                    ..
                }
        )
    })
}

impl Compiler {
    /// Evaluate the subscripts of `targets` that the source does not size,
    /// leaving each index list and its width in temporaries. A composed array
    /// (`[$b, $c]`) is a new one, kept in a temporary of its own: it takes the
    /// rest of the list as an array variable does, and `$b` and `$c` nothing.
    // Cost: O(n), n = nodes of the targets.
    pub(super) fn size_list_assign_targets(&mut self, targets: &[FlatTarget]) -> SizedTargets {
        let mut sized = SizedTargets {
            targets: Vec::with_capacity(targets.len()),
            widths: Vec::with_capacity(targets.len()),
            one_value: targets.iter().map(|(_, one)| *one).collect(),
            takes: Vec::with_capacity(targets.len()),
        };
        // What a scalar gets here.
        let mut scalar = Takes::Values;
        for (at, (target, one_value)) in targets.iter().enumerate() {
            // `@a[f][g]`: the inner subscripts run here as well, once.
            let mut target = target.clone();
            // `($r, $r[0]) = LIST` writes an element of what `$r` holds now.
            if let Some(holder) = holder_written_before(&mut target, &targets[..at]) {
                self.compile_expr(holder);
                let (_, held) = self.store_list_assign_temp("", "holder");
                *holder = Expr::Var(held);
            }
            // `($i, @a[$i][$i]) = LIST` names the element by what `$i` holds now.
            for (name, temp) in
                rename_written_subscripts(&mut target, &written_scalars(&targets[..at]))
            {
                self.compile_expr(&Expr::Var(name));
                let idx = self.code.add_constant(Value::str(temp));
                self.emit_store_by_name(idx);
            }
            if let Expr::Index {
                target: container,
                index,
                ..
            } = &mut target
            {
                for declaration in
                    crate::rakuast::compound::expansion::hoist_inner_subscripts(container, index)
                {
                    self.compile_stmt(&declaration);
                }
            }
            // `@a[$i++; $i]`: the dimensions run here too, in order.
            if let Expr::MultiDimIndex {
                target: container,
                dimensions,
                ..
            } = &mut target
                && reads_again(container)
                && !selects_along_a_dimension(dimensions)
                && !dimensions.iter().all(subscript_runs_no_code)
            {
                for dimension in dimensions.iter_mut().filter(|dimension| {
                    !names_one_element(dimension, &[]) || matches!(dimension, Expr::Var(_))
                }) {
                    self.compile_expr(dimension);
                    let (_, held) = self.store_list_assign_temp("", "dimension");
                    *dimension = Expr::Var(held);
                }
            }
            let (target, width) = match &target {
                Expr::Index {
                    target: container,
                    index,
                    is_positional,
                    spelling,
                } if !sized_by_the_source(index, &written_scalars(&targets[..at])) => {
                    if reads_again(container) {
                        self.compile_expr(container);
                    } else {
                        let nil = self.code.add_constant(Value::NIL);
                        self.code.emit(OpCode::LoadConst(nil));
                    }
                    self.compile_expr(index);
                    self.code
                        .emit(OpCode::ListAssignStep(ListAssignStep::Width {
                            is_positional: *is_positional,
                            after_rest: scalar == Takes::Nothing,
                        }));
                    let width = self.store_list_assign_temp("", "width").0;
                    // An `@` variable: a list in a scalar would name one key.
                    let (_, index) = self.store_list_assign_temp("@", "index");
                    let target = Expr::Index {
                        target: container.clone(),
                        index: Box::new(Expr::ArrayVar(index)),
                        is_positional: *is_positional,
                        spelling: *spelling,
                    };
                    (target, Some(width))
                }
                Expr::MultiDimIndex { dimensions, .. } if selects_along_a_dimension(dimensions) => {
                    self.compile_expr(&Expr::MethodCall {
                        target: Box::new(target.clone()),
                        name: crate::symbol::Symbol::intern("elems"),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    });
                    let width = self.store_list_assign_temp("", "width").0;
                    (target.clone(), Some(width))
                }
                Expr::BracketArray(..) => {
                    self.compile_expr(&target);
                    let (_, array) = self.store_list_assign_temp("@", "array");
                    (Expr::ArrayVar(array), None)
                }
                _ => (target.clone(), None),
            };
            let takes = if *one_value || width.is_some() || is_written_slice(&target) {
                if scalar != Takes::Values {
                    scalar = width.map_or(Takes::Values, Takes::ValueIfAny);
                }
                Takes::Values
            } else if is_aggregate(&target)
                || at + 1 == targets.len()
                    && scalar == Takes::Values
                    && maybe_held_aggregate(&target).is_some()
            {
                scalar = Takes::Nothing;
                if sized.takes.contains(&Takes::Rest) {
                    Takes::Nothing
                } else {
                    Takes::Rest
                }
            } else {
                scalar
            };
            sized.targets.push(target);
            sized.widths.push(width);
            sized.takes.push(takes);
        }
        sized
    }

    /// Move the top of the stack into a new temporary with `sigil` (empty for
    /// a scalar); its name constant and its name without the sigil.
    // Cost: O(1).
    pub(super) fn store_list_assign_temp(&mut self, sigil: &str, what: &str) -> (u32, String) {
        let name = format!("__mutsu_list_assign_{what}_{}", self.code.constants.len());
        let idx = self.code.add_constant(Value::str(format!("{sigil}{name}")));
        self.emit_store_by_name(idx);
        (idx, name)
    }

    /// Take the values of a target of run-time width from the list in `rest`,
    /// past the `offset` values the targets before it took, and leave what
    /// follows them there. Answers the temporary with the values.
    /// `at_most_one`: see [`ListAssignStep::Take`].
    // Cost: O(1).
    pub(super) fn take_list_assign_values(
        &mut self,
        rest: u32,
        width: u32,
        offset: usize,
        at_most_one: bool,
    ) -> String {
        self.emit_read_by_name(rest);
        self.emit_read_by_name(width);
        self.code.emit(OpCode::ListAssignStep(ListAssignStep::Take {
            offset: offset as u32,
            at_most_one,
        }));
        let (_, value) = self.store_list_assign_temp("", "value");
        self.emit_store_by_name(rest);
        value
    }

    /// Assign to the array or hash `target` what the list in `source` holds
    /// past its first `offset` values, or nothing.
    // Cost: O(1).
    pub(super) fn assign_list_rest(&mut self, target: &Expr, source: Option<(&str, usize)>) {
        let skipped = |list: &str, offset: usize| Expr::MethodCall {
            target: Box::new(Expr::Var(list.to_string())),
            name: crate::symbol::Symbol::intern("skip"),
            args: vec![Expr::Literal(crate::ast::Literal::int(offset as i64))],
            modifier: None,
            quoted: false,
            sugar: false,
        };
        if is_held_aggregate(target) {
            let rest = match source {
                None => Expr::ArrayLiteral(Vec::new()),
                Some((list, offset)) => skipped(list, offset),
            };
            self.compile_expr(&crate::parser::assign_to_target_expr(target.clone(), rest));
            self.code.emit(OpCode::Pop);
            return;
        }
        if let (Some(object), Some((list, offset))) = (maybe_held_aggregate(target), source) {
            // `($a, $r.list) = LIST`: only the run time knows whether that is
            // the array in `$r` or an accessor, which takes one value.
            let first = Expr::Index {
                target: Box::new(Expr::Var(list.to_string())),
                index: Box::new(Expr::Literal(crate::ast::Literal::int(offset as i64))),
                is_positional: true,
                spelling: Default::default(),
            };
            let assign =
                |value| Box::new(crate::parser::assign_to_target_expr(target.clone(), value));
            self.compile_expr(&Expr::Ternary {
                cond: Box::new(Expr::Binary {
                    left: Box::new(object.clone()),
                    op: TokenKind::SmartMatch,
                    right: Box::new(Expr::BareWord("Iterable".to_string())),
                    form: Default::default(),
                }),
                then_expr: assign(skipped(list, offset)),
                else_expr: assign(first),
            });
            self.code.emit(OpCode::Pop);
            return;
        }
        let (name, empty) = match target {
            Expr::HashVar(name) => (
                format!("%{name}"),
                Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer),
            ),
            Expr::ArrayVar(name) => (format!("@{name}"), Expr::ArrayLiteral(Vec::new())),
            _ => return,
        };
        let rest = match source {
            None => empty,
            Some((list, 0)) => Expr::Var(list.to_string()),
            Some((list, offset)) => skipped(list, offset),
        };
        self.compile_expr(&rest);
        self.emit_assign_local_or_name(&name);
        self.code.emit(OpCode::Pop);
    }
}

/// Whether `target` can stand in the list on the left of a list assignment.
pub(super) fn is_list_assign_target(target: &Expr) -> bool {
    match target {
        Expr::Var(_)
        | Expr::ArrayVar(_)
        | Expr::HashVar(_)
        | Expr::CodeVar(_)
        | Expr::Whatever
        | Expr::BracketArray(..)
        | Expr::Index { .. }
        | Expr::MultiDimIndex { .. }
        | Expr::MethodCall { .. }
        | Expr::DynamicMethodCall { .. } => true,
        Expr::DoStmt(stmt) => matches!(stmt.as_ref(), Stmt::VarDecl { .. }),
        _ => is_variable_list(target),
    }
}
