//! Which binding a write through `OUTER::` (or a read past a shadow) targets,
//! and how the compiler reaches it (#10676, #10827).
//!
//! `OUTER::` names one lexical scope, so the binding it denotes is settled by
//! the scope chain alone. When no scope between here and the target shadows the
//! name, `$OUTER::x` is exactly the plain `$x` and compiles as a write to it
//! (#10676). Otherwise the plain name denotes the shadow -- in its slot, its env
//! entry and every by-name write path alike -- so the target is reached through
//! a key of its own: the target's slot is given a shared cell, published in the
//! env under `__mutsu_outer::<scope>:<name>` (`OpCode::BoxOuterRef`, see
//! `src/vm/vm_outer_capture.rs`), and the write is an ordinary by-name store of
//! that key, which lands in the cell (a `:=` reseats a binding cell, ADR-0097
//! §14.1).
//!
//! Where the cell is published depends on where the target lives:
//!
//! - **In this compilation frame** (a shadowing inner block): right at the
//!   write site, since the target slot is addressable here.
//! - **In an enclosing frame** (`sub s { my $x; $OUTER::x = 1 }`): by the frame
//!   that declares it, right before it creates the closure or sub. The nested
//!   body records the binding in
//!   [`CompiledCode::outer_captures`](crate::opcode::CompiledCode::outer_captures)
//!   and [`Compiler::absorb_outer_captures`] turns each entry into that op
//!   (or passes it on outward); the closure capture then carries the key like
//!   every other `__mutsu_*` key.
//!
//! An `@`/`%` binding takes the same route with an `@`/`%` key
//! (`@__mutsu_outer::<scope>:<name>`), so a whole-container store keeps its
//! list-assignment semantics, and a mutating method call writes its result
//! back through that key. An element store (`@OUTER::a[0] = v`) needs no key:
//! it stores into the container the lexical read yields (#10857).

use std::collections::{BTreeSet, HashMap};

use super::own_pad_write::OwnPadWrite;
use super::symbolic_name_store::{SymbolicName, symbolic_name};
use super::{Compiler, lex_scope};
use crate::ast::{AssignOp, Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::meta_ns::MetaNs;
use crate::opcode::{CompiledCode, OpCode, OuterCapture};
use crate::token_kind::TokenKind;
use crate::value::Value;

/// The entry of `Compiler::outer_write_names` that stands for every name: the
/// unit writes a variable whose name only the run time knows.
const ANY_NAME: &str = "";

/// Collects the names a tree writes through `OUTER::` -- a scalar assigned,
/// bound or stepped, or any mention of an `@`/`%` container -- each with
/// whether one of the writes is a `:=` (see `Compiler::outer_write_names`).
#[derive(Default)]
struct OuterWriteScan {
    names: HashMap<String, bool>,
    /// See `Compiler::caller_scope_names`.
    caller_names: BTreeSet<String>,
}

impl OuterWriteScan {
    fn record(&mut self, target: &str, rebinds: bool) {
        if let Some((name, _)) = Compiler::split_outer_name(target)
            .or_else(|| Compiler::split_outers_name(target).map(|name| (name, 0)))
            .or_else(|| split_enclosing_name(target).map(|name| (name, 0)))
            .or_else(|| super::pseudo_stash_store::plain_lexical_name(target).map(|name| (name, 0)))
            && !name.starts_with('&')
        {
            *self.names.entry(name).or_default() |= rebinds;
        }
    }

    /// Record the variable `$::(name) = v` stores to.
    // Cost: O(n), n = size of `name`.
    fn record_symbolic(&mut self, sigil: &str, name: &Expr) {
        let written = match symbolic_name(sigil, name) {
            None => return,
            Some(SymbolicName::Entry { stash, key }) => {
                let written = super::pseudo_stash_store::literal_variable_key(&key)
                    .map(|(sigil, bare)| format!("{sigil}{bare}"));
                if let Some(name) = &written
                    && super::runtime_key_store::is_caller_stash(&stash)
                {
                    self.caller_names.insert(name.clone());
                }
                written
            }
            Some(SymbolicName::AnyLexical) => None,
        };
        self.names
            .entry(written.unwrap_or_else(|| ANY_NAME.to_string()))
            .or_default();
    }
}

/// The variable a `[sigil]UNIT::name` spelling names, and a
/// `CALLER::`/`CALLERS::` one, which in an immediate block is the enclosing
/// scope's (#23397). `CALLER::OUTER::name` names one of a caller's scopes.
// Cost: O(l), l = the length of the name.
fn split_enclosing_name(name: &str) -> Option<String> {
    let (sigil, rest) = match name.as_bytes().first() {
        Some(b'@' | b'%') => name.split_at(1),
        _ => ("", name),
    };
    let mut bare = rest;
    while let Some(inner) = ["UNIT::", "CALLER::", "CALLERS::", "OUTER::", "OUTERS::"]
        .iter()
        .find_map(|scope| bare.strip_prefix(scope))
    {
        bare = inner;
    }
    (bare.len() < rest.len()).then(|| format!("{sigil}{bare}"))
}

impl<'ast> Visit<'ast> for OuterWriteScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Assign { name, op, .. } = stmt {
            self.record(name, matches!(op, AssignOp::Bind));
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::AssignExpr { name, is_bind, .. } => self.record(name, *is_bind),
            Expr::SymbolicDerefAssign { sigil, expr, .. } => self.record_symbolic(sigil, expr),
            Expr::CompoundAssign { target, .. }
                if let Expr::SymbolicDeref { sigil, expr } = target.as_ref() =>
            {
                self.record_symbolic(sigil, expr);
            }
            Expr::PostfixOp { expr: operand, .. } | Expr::Unary { expr: operand, .. }
                if let Expr::SymbolicDeref { sigil, expr } = operand.peel_parens() =>
            {
                self.record_symbolic(sigil, expr);
            }
            // `$::('LEXICAL::x')` reads `LEXICAL::<$x>`.
            Expr::SymbolicDeref { sigil, expr: name }
                if matches!(name.as_ref(), Expr::Literal(name)
                    if name.as_str().is_some_and(|name| name.starts_with("LEXICAL::"))) =>
            {
                self.record_symbolic(sigil, name);
            }
            // `LEXICAL::{$k}` may read any variable, one declared further down
            // too.
            Expr::Index { target, index, .. }
                if !matches!(index.as_ref(), Expr::Literal(_))
                    && matches!(target.as_ref(), Expr::PseudoStash(stash)
                        if stash == "LEXICAL::"
                            || stash == "DYNAMIC::"
                                && super::dynamic_key_choice::plain_names_are_lexical()) =>
            {
                self.names.entry(ANY_NAME.to_string()).or_default();
            }
            // An Array/Hash is mutable through every path that reaches it --
            // a method call, an element store -- so any mention of one through
            // `OUTER::` counts as a write (#10857).
            // A read of `$OUTER::x` finds a variable declared further down
            // through its cell only.
            Expr::Var(name)
                if ["OUTER::", "OUTERS::", "UNIT::", "LEXICAL::"]
                    .iter()
                    .any(|scope| name.starts_with(scope)) =>
            {
                self.record(name, false);
            }
            Expr::ArrayVar(name) => self.record(&format!("@{name}"), false),
            Expr::HashVar(name) => self.record(&format!("%{name}"), false),
            Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
                ..
            } => {
                if let Expr::Var(name) = target.peel_parens() {
                    self.record(name, false);
                }
            }
            // `OUTER::{$k} = v` may write any variable.
            Expr::IndexAssign {
                target,
                index,
                value,
                ..
            } if super::runtime_key_store::writes_any_variable(target, index) => {
                *self.names.entry(ANY_NAME.to_string()).or_default() |=
                    matches!(value.as_ref(), Expr::IndexBindValue(_));
            }
            Expr::PostfixOp { expr: operand, .. } | Expr::Unary { expr: operand, .. }
                if matches!(operand.peel_parens(), Expr::Index { target, index, .. }
                    if super::runtime_key_store::writes_any_variable(target, index)) =>
            {
                self.names.entry(ANY_NAME.to_string()).or_default();
            }
            // `OUTER::<$x>`, the subscript spelling (#23397). It is read far
            // more rarely than written, so a read counts too.
            Expr::IndexAssign { target, index, .. } | Expr::Index { target, index, .. } => {
                if let Expr::PseudoStash(stash) = target.as_ref()
                    && let Some(name) = super::caller_stash_store::written_name(stash, index)
                {
                    self.caller_names.insert(name.clone());
                    self.names.entry(name).or_default();
                } else if let Expr::PseudoStash(stash) = target.as_ref()
                    && let Some(name) = super::pseudo_stash_store::qualified_name(stash, index)
                {
                    if stash.starts_with("CALLERS::")
                        && let Some(bare) = split_enclosing_name(&name)
                    {
                        self.caller_names.insert(bare);
                    }
                    if name.contains("::") {
                        self.record(&name, false);
                    } else {
                        // `LEXICAL::<$x>` is the plain `$x`, or one declared
                        // further down.
                        self.names.entry(name).or_default();
                    }
                } else if matches!(target.as_ref(), Expr::PseudoStash(stash)
                    if stash.starts_with("OUTER::"))
                {
                    // `OUTER::{$k}` may read any variable.
                    self.names.entry(ANY_NAME.to_string()).or_default();
                }
            }
            _ => {}
        }
        walk_expr(self, expr);
    }
}

/// [`names_outer_scope`] of one expression.
// Cost: O(n), n = size of the tree.
pub(super) fn expr_names_outer_scope(expr: &Expr) -> bool {
    let mut scan = OuterWriteScan::default();
    scan.visit_expr(expr);
    !scan.names.is_empty()
}

/// Whether `stmts` name a scope around them.
// Cost: O(n), n = size of the tree.
pub(super) fn names_outer_scope(stmts: &[Stmt]) -> bool {
    let mut scan = OuterWriteScan::default();
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    !scan.names.is_empty()
}

/// The key of `name` in the scope at index `scope`, the body of the class or
/// role `type_body` if any (see [`Compiler::outer_cell_key`]).
// Cost: O(l), l = the length of the names.
fn cell_key(name: &str, scope: usize, type_body: Option<&str>) -> String {
    let sigil = usize::from(name.starts_with(['@', '%']));
    let (sigil, bare) = name.split_at(sigil);
    let key = match type_body {
        Some(body) => format!("{scope}/{body}:{bare}"),
        None => format!("{scope}:{bare}"),
    };
    format!("{sigil}{}", MetaNs::Outer.owned_key_for_str(key))
}

impl Compiler {
    /// Record the names `stmts` write through `OUTER::` (see
    /// [`Compiler::outer_write_names`]).
    // Cost: O(n), n = size of the tree.
    pub(super) fn seed_outer_write_names(&mut self, stmts: &[Stmt]) {
        let mut scan = OuterWriteScan::default();
        for stmt in stmts {
            scan.visit_stmt(stmt);
        }
        if scan.names.is_empty() {
            return;
        }
        if !scan.caller_names.is_empty() {
            let mut names = (*self.caller_scope_names).clone();
            names.append(&mut scan.caller_names);
            self.caller_scope_names = std::sync::Arc::new(names);
        }
        let mut names = (*self.outer_write_names).clone();
        for (name, rebinds) in scan.names {
            *names.entry(name).or_default() |= rebinds;
        }
        self.outer_write_names = std::sync::Arc::new(names);
    }

    /// Read each of [`Self::caller_scope_names`] an enclosing scope declares, so
    /// that the closure about to be compiled captures it.
    // Cost: O(n * s), n = such names, s = scopes in the chain.
    pub(super) fn keep_caller_scope_names(&mut self) {
        let names = std::sync::Arc::clone(&self.caller_scope_names);
        for name in names.iter() {
            let Some(depth) = self.outers_declaring_depth(name) else {
                continue;
            };
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            self.code.emit(OpCode::GetOuterVar {
                name_idx,
                depth: depth as u32,
                slot: None,
            });
            self.code.emit(OpCode::Pop);
        }
    }

    /// After `stmt`, if it is a `my $x` declaration: when the unit writes `$x` through
    /// `OUTER::` somewhere, share the new binding in a cell right away, while
    /// the name still denotes it. A write that later reaches it past a shadow
    /// then lands in the cell the slot and the env entry both hold -- so every
    /// by-name reader, and the block/loop exits that re-seed an enclosing slot
    /// from its env entry, see it too. The cell is also published under the
    /// binding's `OUTER::` key, which is how that write finds it.
    pub(super) fn share_outer_written_decl(&mut self, stmt: &Stmt) {
        if self.outer_write_names.is_empty() && self.keys_shared_ahead.is_empty() {
            return;
        }
        let Stmt::VarDecl {
            name,
            is_our: false,
            has_initializer,
            ..
        } = stmt
        else {
            return;
        };
        let names = &self.outer_write_names;
        let rebinds = names.get(name).or_else(|| names.get(ANY_NAME)).copied();
        if rebinds.is_none() && self.keys_shared_ahead.is_empty() {
            return;
        }
        let Some(&slot) = self.local_map.get(name) else {
            return;
        };
        let scope = self.declaring_scope_index(self.local_scopes.len() - 1);
        let key = self.outer_cell_key(name, scope);
        let ahead = self
            .keys_shared_ahead
            .remove(&key)
            .then_some(*has_initializer);
        if rebinds.is_none() && ahead.is_none() {
            return;
        }
        let rebinds = rebinds.unwrap_or(false);
        let key_idx = self.code.add_constant(Value::str(key));
        self.code.note_rebound_slot(rebinds.then_some(slot));
        self.code.emit(OpCode::BoxOuterRef {
            slot,
            key_idx,
            rebinds,
            visible: true,
            ahead,
        });
    }

    /// At the entry of the scope with the statements `stmts`: share each
    /// variable it declares that the unit reaches through `OUTER::`, or that a
    /// sub of the scope can use (`used_ahead`), before the declaration runs.
    // Cost: O(s), s = statements, plus what `used_ahead` costs.
    pub(super) fn share_later_decls(&mut self, stmts: &[Stmt]) {
        let used_ahead = super::used_ahead::used_ahead(stmts);
        if self.outer_write_names.is_empty() && used_ahead.is_empty() {
            return;
        }
        // A `for` body's frame is parked while its routines are hoisted.
        let parked = self.pending_scope_frame.as_ref();
        let scope =
            self.declaring_scope_index(self.local_scopes.len() - usize::from(parked.is_none()));
        for stmt in stmts {
            let Stmt::VarDecl {
                name,
                is_our: false,
                is_state: false,
                bind: None,
                constant: None,
                type_constraint,
                ..
            } = stmt
            else {
                continue;
            };
            let names = &self.outer_write_names;
            if name.starts_with(['&', '\\', '*'])
                || (name.starts_with(['@', '%']) && type_constraint.is_some())
                || !(names.contains_key(name)
                    || names.contains_key(ANY_NAME)
                    || used_ahead.contains(name))
                || self
                    .pending_scope_frame
                    .as_ref()
                    .or(self.local_scopes.last().map(|frame| &**frame))
                    .is_some_and(|frame| frame.contains_key(name))
            {
                continue;
            }
            let rebinds = [name.as_str(), ANY_NAME]
                .iter()
                .any(|name| names.get(*name).copied().unwrap_or(false));
            let key = self.outer_cell_key(name, scope);
            // The subs of the scope find it by its plain name, unless that
            // names a variable of an enclosing scope up to the declaration.
            let named = used_ahead.contains(name) && !self.declared_further_out(name, scope);
            if self.keys_shared_ahead.insert(key.clone()) {
                let name_idx = named.then(|| self.code.add_constant(Value::str(name.clone())));
                let key_idx = self.code.add_constant(Value::str(key));
                // A type of the program is not known by its name alone here.
                let type_name = type_constraint
                    .as_deref()
                    .filter(|ty| crate::compile_shared::is_builtin_type(ty))
                    .unwrap_or("Any");
                let type_idx = self
                    .code
                    .add_constant(Value::package(crate::symbol::Symbol::intern(type_name)));
                self.code.emit(OpCode::ShareLaterDecl {
                    key_idx,
                    type_idx,
                    name_idx,
                    rebinds,
                });
            }
        }
    }

    /// The keys that the unit's `OUTER::` accesses may find `names` by, when the
    /// scope opened next declares them.
    // Cost: O(n), n = `names`.
    pub(super) fn outer_cell_keys_of_next_scope(
        &self,
        names: &[String],
        type_body: Option<&str>,
    ) -> Vec<String> {
        let scope = self.enclosing_scopes.len() + self.local_scopes.len();
        let written = &self.outer_write_names;
        names
            .iter()
            .filter(|name| written.contains_key(*name) || written.contains_key(ANY_NAME))
            .filter(|name| !name.starts_with('&'))
            .map(|name| cell_key(name, scope, type_body))
            .collect()
    }

    /// The index, in the full scope chain, of the scope that a declaration in
    /// the scope `local` of this frame belongs to.
    // Cost: O(1).
    fn declaring_scope_index(&self, local: usize) -> usize {
        self.enclosing_scopes.len() + local - usize::from(self.runs_in_type_body && local == 0)
    }

    /// The scope of the class or role whose body, and no block or routine in
    /// it, is compiled here.
    // Cost: O(s), s = scopes here that no block opens.
    pub(super) fn type_body_right_here(&self) -> Option<&super::lex_scope::ScopeFrame> {
        let block = self.local_scopes.iter().rev().find(|scope| !scope.no_block);
        let scope = match block {
            None if self.runs_in_type_body => self.enclosing_scopes.last(),
            None => self.local_scopes.last(),
            block => block,
        };
        scope
            .map(std::rc::Rc::as_ref)
            .filter(|scope| scope.type_body.is_some())
    }

    /// Whether a scope outside the one at index `scope` of the full scope chain
    /// declares `name`.
    // Cost: O(s), s = scopes in the chain.
    fn declared_further_out(&self, name: &str, scope: usize) -> bool {
        self.enclosing_scopes
            .iter()
            .chain(self.local_scopes.iter())
            .take(scope)
            .any(|frame| frame.declares(name))
    }

    /// Emit a read of `name`, which the scope `depth` out of this frame
    /// declares further down, or return `false` when there is none.
    // Cost: O(1).
    pub(super) fn emit_later_decl_read(&mut self, name: &str, depth: usize) -> bool {
        let Some(key) = self.key_shared_ahead(name, depth) else {
            return false;
        };
        let key_idx = self.code.add_constant(Value::str(key));
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        self.code.emit(OpCode::GetOuterCapture {
            key_idx,
            name_idx,
            depth: depth as u32,
        });
        true
    }

    /// The key `name` is shared under when the scope `depth` out of this frame
    /// declares it further down.
    // Cost: O(1).
    pub(super) fn key_shared_ahead(&self, name: &str, depth: usize) -> Option<String> {
        let scopes = self.enclosing_scopes.len() + self.local_scopes.len();
        let key = self.outer_cell_key(name, scopes.checked_sub(depth + 1)?);
        self.keys_shared_ahead.contains(&key).then_some(key)
    }

    /// Split a `[sigil]OUTERS::name` spelling into the name a scope frame
    /// records (the sigil kept for `@`/`%`/`&`).
    fn split_outers_name(name: &str) -> Option<String> {
        let (sigil, rest) = match name.as_bytes().first() {
            Some(b'@' | b'%' | b'&') => name.split_at(1),
            _ => ("", name),
        };
        let bare = Self::parse_outers_prefix(rest)?;
        Some(format!("{sigil}{bare}"))
    }

    /// Split a `[sigil]OUTER::...::name` spelling into the name a scope frame
    /// records (the sigil kept for `@`/`%`/`&`) and the `OUTER::` depth.
    fn split_outer_name(name: &str) -> Option<(String, usize)> {
        let (sigil, rest) = match name.as_bytes().first() {
            Some(b'@' | b'%' | b'&') => name.split_at(1),
            _ => ("", name),
        };
        let (bare, depth) = Self::parse_outer_prefix(rest)?;
        Some((format!("{sigil}{bare}"), depth))
    }

    /// Note that the scope just entered is no block of the source.
    // Cost: O(1).
    pub(super) fn mark_scope_no_block(&mut self) {
        if let Some(frame) = self.local_scopes.last_mut() {
            std::rc::Rc::make_mut(frame).no_block = true;
        }
    }

    /// Whether `stmts` is a body that a lowering made around one construct,
    /// not a block of the source: an `elsif`, the `given` of a `with`, the
    /// loop of `while C -> $x { }`. A written statement has its line in front.
    // Cost: O(n), n = `stmts`.
    fn wraps_construct(stmts: &[Stmt]) -> bool {
        let construct = match stmts.last() {
            Some(
                Stmt::If { .. }
                | Stmt::Given { .. }
                | Stmt::While { .. }
                | Stmt::Loop { .. }
                | Stmt::For { .. },
            ) => true,
            // A branch in a scope of its own (`scope_dynamic_branch`), and one
            // whose signature a pointy block binds.
            Some(Stmt::Expr(Expr::DoBlock { .. })) => true,
            Some(Stmt::Expr(Expr::CallOn { target, .. })) => matches!(
                target.as_ref(),
                Expr::AnonSubParams {
                    declarator: crate::ast::RoutineDeclarator::PointyBlock,
                    ..
                }
            ),
            _ => false,
        };
        construct && !stmts.iter().any(|stmt| matches!(stmt, Stmt::SetLine(..)))
    }

    /// Enter the scope of the body `stmts`.
    // Cost: as `push_dynamic_scope_lexical`, plus O(n), n = `stmts`.
    pub(super) fn push_body_scope(
        &mut self,
        stmts: &[Stmt],
    ) -> super::helpers_dynamic::LexicalScopeSnapshot {
        let part_of_block = std::mem::take(&mut self.next_body_wraps_construct);
        let mut saved = self.push_dynamic_scope_lexical();
        if part_of_block || Self::wraps_construct(stmts) {
            self.mark_scope_no_block();
        } else {
            self.open_own_match_var(&mut saved, stmts);
        }
        saved
    }

    /// How many scopes of the compiler's chain out the `name` is that the
    /// source reaches with `depth` times `OUTER::`. The two differ by the
    /// scopes that are no block (`ScopeFrame::no_block`): such a one is a
    /// part of the block inside it.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn written_outer_depth(&self, name: &str, depth: usize) -> usize {
        let frame = |out: usize| {
            let local = self.local_scopes.len();
            match local.checked_sub(out + 1) {
                Some(index) => self.local_scopes.get(index),
                None => (self.enclosing_scopes.len() + local)
                    .checked_sub(out + 1)
                    .and_then(|index| self.enclosing_scopes.get(index)),
            }
        };
        let no_block = |out: usize| frame(out).is_some_and(|frame| frame.no_block);
        let mut out = 0;
        while no_block(out) {
            out += 1;
        }
        for _ in 0..depth {
            out += 1;
            while no_block(out) {
                out += 1;
            }
        }
        // The block's own parameters are declared in the scope around it.
        let mut around = out;
        while depth > 0 && !frame(around).is_some_and(|frame| frame.declares(name)) {
            around += 1;
            if !no_block(around) {
                return out;
            }
        }
        around
    }

    /// Whether `name` is a `$OUTER::x` spelling whose target scope, inside
    /// this compilation's scope chain, does not declare `x`. Such a
    /// `$OUTER::x` is `Nil`, as a read of it is (`emit_outer_resolution`), so a
    /// write through it -- an assignment, `++`/`--` -- is a write to `Nil` and
    /// dies as on rakudo ("Cannot modify an immutable Nil value"), instead of
    /// storing under the literal spelling (#17839). A scope beyond this
    /// compilation is the runtime's to resolve, and an `@`/`%`/`&` name is not
    /// asked here.
    // Cost: O(d), d = the `OUTER::` depth.
    pub(super) fn outer_write_undeclared(&self, name: &str) -> bool {
        if let Some(own) = self.own_pad_write(name) {
            return matches!(own, OwnPadWrite::Missing(_));
        }
        let Some((key, depth)) = Self::split_outer_name(name) else {
            return false;
        };
        let depth = self.written_outer_depth(&key, depth);
        !key.starts_with(['@', '%', '&'])
            && !self.outer_declared_later(&key, depth)
            && lex_scope::resolve_outer(&self.full_scope_chain(), &self.local_map, &key, depth)
                == lex_scope::OuterResolution::NotDeclared
    }

    /// The name a write through `OUTER::` (`$OUTER::x := $y`, `$OUTER::x = 5`,
    /// `$OUTER::x++`) stores under: the plain name when it denotes the target
    /// binding here, else the key the target's shared cell is published under
    /// (emitting the publication when the target is in this frame). `None`
    /// when `name` is not such a spelling or names no binding this compilation
    /// can see; the write then keeps its literal by-name store. `rebinds` is
    /// whether the write is a `:=`.
    pub(super) fn outer_write_target(&mut self, name: &str, rebinds: bool) -> Option<String> {
        match self.own_pad_write(name) {
            Some(OwnPadWrite::Declared(own)) => return Some(own),
            Some(OwnPadWrite::Missing(_)) if !rebinds => return Some("Nil".to_string()),
            Some(OwnPadWrite::Missing(symbol)) => {
                self.emit_missing_lexical_bind(&symbol);
                return None;
            }
            None => {}
        }
        let chain = self.full_scope_chain();
        let (key, depth) = match Self::split_outer_name(name) {
            Some((key, depth)) => {
                self.code.names_enclosing_scope = true;
                let depth = self.written_outer_depth(&key, depth);
                (key, depth)
            }
            // `$OUTERS::x`: the innermost ENCLOSING scope that declares `x`,
            // which is `OUTER::` at that depth (the current scope is excluded).
            None => {
                let key = Self::split_outers_name(name)?;
                self.code.names_enclosing_scope = true;
                let n = chain.len();
                match (1..n).find(|d| chain[n - 1 - d].declares(&key)) {
                    Some(depth) => (key, depth),
                    // A method body is compiled without the enclosing scope
                    // chain, so a name none of its own scopes declares lives
                    // further out: the plain name reaches the innermost one
                    // that declares it, which is what `OUTERS::` names. (When
                    // the body declares it too, the plain name would hit that
                    // one, so leave the write alone.)
                    None if self.lexically_in_method
                        && !chain.iter().any(|scope| scope.contains_key(&key)) =>
                    {
                        return Some(key);
                    }
                    None => return None,
                }
            }
        };
        // `sub f { $OUTER::x = 5 }; my $x`: the scope declares the name further
        // down, and shares it under its key there (`share_outer_written_decl`).
        if let Some(scope) = self.later_declaring_scope(&key, depth) {
            return Some(self.outer_capture_key(&key, scope, rebinds));
        }
        // The same in a block of this frame: `{ $OUTER::x = 5 }; my $x = 1`.
        // The declaration's own value replaces the stored one.
        if self.outer_declared_later(&key, depth) {
            return Some(self.outer_cell_key(&key, chain.len() - 1 - depth));
        }
        // The scope `OUTER::` names does not declare the name: `$OUTER::x`
        // is `Nil` there, so an assignment through it is an assignment to
        // `Nil` (see [`Self::outer_write_undeclared`]).
        if !rebinds && self.outer_write_undeclared(name) {
            return Some("Nil".to_string());
        }
        if rebinds && self.outer_write_undeclared(name) {
            // There is no binding to replace.
            self.emit_missing_lexical_bind(&format!("${key}"));
            return None;
        }
        if lex_scope::outer_is_visible_binding(&chain, &key, depth)
            && !self.outer_hidden_ahead(&key, depth)
        {
            return Some(key);
        }
        let scope = lex_scope::outer_target_index(&chain, &key, depth)?;
        // A `&` binding has no shadowed-write form worth a key of its own.
        if key.starts_with('&') {
            return None;
        }
        if scope < self.enclosing_scopes.len() {
            return Some(self.outer_capture_key(&key, scope, rebinds));
        }
        let slot = lex_scope::slot_at_index(&chain, &self.local_map, &key, scope)?;
        let cell_key = self.outer_cell_key(&key, scope);
        let key_idx = self.code.add_constant(Value::str(cell_key.clone()));
        self.code.note_rebound_slot(rebinds.then_some(slot));
        self.code.emit(OpCode::BoxOuterRef {
            slot,
            key_idx,
            rebinds,
            visible: false,
            ahead: None,
        });
        Some(cell_key)
    }

    /// The index, in the full scope chain, of the scope `depth` out when it is
    /// one of an enclosing frame and declares `name` after the code being
    /// compiled.
    // Cost: O(1), hash probes.
    pub(super) fn later_declaring_scope(&self, name: &str, depth: usize) -> Option<usize> {
        let scopes = self.enclosing_scopes.len() + self.local_scopes.len();
        let scope = scopes.checked_sub(depth + 1)?;
        let frame = self.enclosing_scopes.get(scope)?;
        (depth > 0 && !frame.contains_key(name) && frame.declares(name)).then_some(scope)
    }

    /// Whether the scope `depth` out, of this frame or an enclosing one,
    /// declares `name` after the code being compiled.
    // Cost: O(1), hash probes.
    fn outer_declared_later(&self, name: &str, depth: usize) -> bool {
        if depth == 0 {
            return false;
        }
        let frame = match self.local_scopes.len().checked_sub(depth + 1) {
            Some(local) => self.local_scopes.get(local),
            None => (self.enclosing_scopes.len() + self.local_scopes.len())
                .checked_sub(depth + 1)
                .and_then(|scope| self.enclosing_scopes.get(scope)),
        };
        frame.is_some_and(|frame| !frame.contains_key(name) && frame.declares(name))
    }

    /// The env key the shared cell of `name`, declared in the scope at index
    /// `scope` of the full scope chain, is published under. An `@`/`%` name
    /// keeps its sigil in front (`@__mutsu_outer::1:a`): a whole-container
    /// store takes its list-assignment semantics from the sigil of the name it
    /// stores under, and the Array/Hash itself is what the key holds -- it is
    /// reference-shared, so storing into it reaches the declaring slot (#10857).
    // Cost: O(l), l = the length of the name.
    fn outer_cell_key(&self, name: &str, scope: usize) -> String {
        let frame = match scope.checked_sub(self.enclosing_scopes.len()) {
            Some(local) => self.local_scopes.get(local),
            None => self.enclosing_scopes.get(scope),
        };
        cell_key(
            name,
            scope,
            frame.and_then(|frame| frame.type_body.as_deref()),
        )
    }

    /// Record that this code reaches `name` of the enclosing-frame scope
    /// `scope` through a capture, and return the capture's env key.
    fn outer_capture_key(&mut self, name: &str, scope: usize, rebinds: bool) -> String {
        let key = self.outer_cell_key(name, scope);
        match self.code.outer_captures.iter_mut().find(|c| c.key == key) {
            Some(capture) => capture.rebinds |= rebinds,
            None => self.code.outer_captures.push(OuterCapture {
                key: key.clone(),
                name: name.to_string(),
                scope,
                rebinds,
            }),
        }
        key
    }

    /// How many scopes out the nearest scope enclosing the current one that
    /// declares `bare` sits, or `None` when no enclosing scope known to this
    /// compilation declares it.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn outers_declaring_depth(&self, bare: &str) -> Option<usize> {
        let chain = self.full_scope_chain();
        let n = chain.len();
        (1..n).find(|&depth| chain[n - 1 - depth].declares(bare))
    }

    /// Emit a read of `bare` (`$OUTER::x`, `OUTER::<$x>`) through a capture
    /// when it names a binding of an enclosing compilation frame that a scope
    /// in between shadows. Returns `false` (nothing emitted) for every other
    /// shape, which `GetOuterVar` resolves.
    pub(super) fn try_emit_outer_capture_read(&mut self, bare: &str, depth: usize) -> bool {
        let chain = self.full_scope_chain();
        (!lex_scope::outer_is_visible_binding(&chain, bare, depth)
            || self.outer_hidden_ahead(bare, depth))
            && self.emit_enclosing_frame_capture(bare, depth)
    }

    /// Whether `OUTER::` at `depth` names a binding of an enclosing frame and a
    /// scope in between declares `bare` at or after the code being compiled:
    /// the initializer of `my $n = $OUTER::n` runs when the name already
    /// denotes the new `$n`, and a loop body runs again after its `my $n`.
    // Cost: O(d), d = the scopes between this code and that scope.
    fn outer_hidden_ahead(&self, bare: &str, depth: usize) -> bool {
        let base = self.enclosing_scopes.len();
        let len = base + self.local_scopes.len();
        let Some(target) = len.checked_sub(depth + 1) else {
            return false;
        };
        target < base
            && self.enclosing_scopes[target + 1..]
                .iter()
                .chain(self.local_scopes.iter())
                .any(|frame| frame.declares(bare))
    }

    /// Emit a read of the `bare` declared `depth` scopes out through a capture,
    /// or return `false` when that scope is one of this frame's own.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn emit_enclosing_frame_capture(&mut self, bare: &str, depth: usize) -> bool {
        let chain = self.full_scope_chain();
        let Some(scope) = lex_scope::outer_target_index(&chain, bare, depth)
            .or_else(|| self.later_declaring_scope(bare, depth))
        else {
            return false;
        };
        if scope >= self.enclosing_scopes.len() {
            return false;
        }
        let key = self.outer_capture_key(bare, scope, false);
        let key_idx = self.code.add_constant(Value::str(key));
        let name_idx = self.code.add_constant(Value::str(bare.to_string()));
        self.code.emit(OpCode::GetOuterCapture {
            key_idx,
            name_idx,
            depth: depth as u32,
        });
        true
    }

    /// Record that this code may reach `name` of the enclosing-frame scope
    /// `scope`.
    // Cost: O(c), c = captures recorded so far.
    pub(super) fn capture_outer_name(&mut self, name: &str, scope: usize) {
        self.outer_capture_key(name, scope, false);
    }

    /// Take over the captures of a body nested in this one, just compiled and
    /// about to be turned into a closure or sub: a binding declared in this
    /// frame is boxed and published right here, before the creation op; one
    /// declared further out becomes this code's own capture, so the frame that
    /// creates *this* code publishes it.
    pub(super) fn absorb_outer_captures(&mut self, nested: &CompiledCode) {
        if nested.outer_captures.is_empty() {
            return;
        }
        let chain = self.full_scope_chain();
        let base = self.enclosing_scopes.len();
        for capture in &nested.outer_captures {
            if capture.scope < base {
                self.outer_capture_key(&capture.name, capture.scope, capture.rebinds);
                continue;
            }
            // Declared further down: the key already holds its container, and
            // the slot is still a sibling scope's.
            if self.keys_shared_ahead.contains(&capture.key) {
                continue;
            }
            let Some(slot) =
                lex_scope::slot_at_index(&chain, &self.local_map, &capture.name, capture.scope)
            else {
                continue;
            };
            let visible = self.local_map.get(&capture.name) == Some(&slot);
            self.code.note_rebound_slot(capture.rebinds.then_some(slot));
            let key_idx = self.code.add_constant(Value::str(capture.key.clone()));
            self.code.emit(OpCode::BoxOuterRef {
                slot,
                key_idx,
                rebinds: capture.rebinds,
                visible,
                ahead: None,
            });
        }
    }
}
