//! Which free variables of a nested body mean an enclosing `my`, in a unit that
//! also declares a package variable of the name.
//!
//! A routine of a package names the package's `our $x` by its bare name, which
//! the VM resolves through the package (`vm_our_package_vars`). In
//! `module M { my $q = 3; { our $q = 5 }; sub g { $q } }` the nearest
//! declaration around `g` is the `my`, and only the compiler knows that: it
//! records the name in `CompiledCode::my_over_our` and the VM then leaves
//! the package variable alone (#23622).

use super::Compiler;
use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::value::Value;
use std::collections::HashSet;
use std::sync::Arc;

/// The names a unit declares with `our`, at any depth, and the variables it
/// declares as constants alone.
// Cost: O(n), n = size of the unit's AST.
pub fn unit_our_names(stmts: &[Stmt]) -> (HashSet<String>, HashSet<String>) {
    let mut scan = Scan::default();
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    let others = scan.others;
    scan.constants.retain(|name| !others.contains(name));
    (scan.names, scan.constants)
}

#[derive(Default)]
struct Scan {
    names: HashSet<String>,
    constants: HashSet<String>,
    others: HashSet<String>,
}

impl<'ast> Visit<'ast> for Scan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl {
            name,
            is_our,
            constant,
            ..
        } = stmt
        {
            if *is_our {
                self.names.insert(name.clone());
            }
            let kind = match constant {
                Some(_) => &mut self.constants,
                None => &mut self.others,
            };
            kind.insert(name.clone());
        }
        walk_stmt(self, stmt);
    }
}

/// The variables a class body declares at its own level. They belong to no
/// scope frame, since each statement of the body compiles alone.
#[derive(Default, Clone)]
pub struct ClassBodyNames {
    lexical: HashSet<String>,
    package: HashSet<String>,
}

impl ClassBodyNames {
    // Cost: O(n), n = statements at the body's own level.
    fn of(body: &[Stmt]) -> Self {
        let mut names = Self::default();
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl { name, is_our, .. } = stmt {
                let own = if *is_our {
                    &mut names.package
                } else {
                    &mut names.lexical
                };
                own.insert(name.clone());
            }
        }
        names
    }
}

/// `names` interned, in the order of their text.
// Cost: O(m log m), m = `names`; no allocation for none.
pub(super) fn sorted_symbols(names: &HashSet<String>) -> Vec<Symbol> {
    let mut names: Vec<&String> = names.iter().collect();
    names.sort_unstable();
    names.into_iter().map(|n| Symbol::intern(n)).collect()
}

impl Compiler {
    /// Compile the parts of a class body with `f`, its own declarations known
    /// to `inherit_my_over_our`.
    // Cost: O(n) as `ClassBodyNames::of`, plus `f`.
    pub(super) fn within_class_body_names<R>(
        &mut self,
        body: &[Stmt],
        class: Option<&str>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let unit_has_our = self.unit_our_names.as_ref().is_some_and(|n| !n.is_empty());
        let own = unit_has_our.then(|| ClassBodyNames::of(body));
        let saved = std::mem::replace(&mut self.class_body_names, own);
        let around_homes = self.hide_homes_of_class_body(body);
        let mut beside = super::type_beside_scalar::types_beside_scalars(body);
        // Those of the bodies further out are visible here as well.
        beside.extend(self.types_beside_scalars.iter().cloned());
        let saved_beside = std::mem::replace(&mut self.types_beside_scalars, beside);
        // A class of a role body belongs to a composition, which names it.
        let class = class.filter(|_| !self.in_role_body);
        let result = self.within_body_types(body, class, f);
        self.package_homes = around_homes;
        self.class_body_names = saved;
        self.types_beside_scalars = saved_beside;
        result
    }

    /// Note the unit's `our` names, once: a nested body's compiler was handed
    /// its unit's.
    // Cost: as `unit_our_names` the first time, then O(1).
    pub(super) fn note_unit_our_names(&mut self, stmts: &[Stmt]) {
        if self.unit_our_names.is_none() {
            let (ours, constants) = unit_our_names(stmts);
            self.unit_our_names = Some(Arc::new(ours));
            self.unit_constants = Arc::new(constants);
        }
    }

    /// Hand a nested body's compiler the unit's `our` names, and those of them
    /// whose nearest declaration around the body is not an `our`.
    // Cost: O(o * s), o = names the unit declares `our`, s = open scopes.
    pub(super) fn inherit_my_over_our(&self, sub: &mut Compiler) {
        sub.unit_our_names.clone_from(&self.unit_our_names);
        sub.unit_constants.clone_from(&self.unit_constants);
        sub.types_beside_scalars
            .clone_from(&self.types_beside_scalars);
        self.inherit_package_homes(sub);
        sub.class_body_types.clone_from(&self.class_body_types);
        self.inherit_our_beside_my(sub);
    }

    /// This is the unit `body` of an `EVAL` called by `caller`: a name that
    /// means a package variable there although a `my` is around, or the other
    /// way round, does here too. A method (`in_method`) that stands in a block
    /// of its class does not know the block's `our`, so only the former counts.
    // Cost: O(1) when the caller has no such name; else O(m + n), m = those
    // names, n = size of the unit's AST.
    pub fn seed_eval_our_beside_my(
        &mut self,
        caller: &crate::opcode::CompiledCode,
        in_method: bool,
        body: &[Stmt],
    ) {
        let my_over_our: &[Symbol] = if in_method { &[] } else { &caller.my_over_our };
        if caller.our_over_my.is_empty() && my_over_our.is_empty() {
            return;
        }
        self.eval_our_beside_my = true;
        let names = |known: &[Symbol]| -> HashSet<String> {
            known.iter().map(|name| name.as_str().to_string()).collect()
        };
        self.our_over_my = names(&caller.our_over_my);
        self.my_over_our = names(my_over_our);
        let (mut ours, constants) = unit_our_names(body);
        ours.extend(self.our_over_my.iter().cloned());
        ours.extend(self.my_over_our.iter().cloned());
        self.unit_our_names = Some(Arc::new(ours));
        self.unit_constants = Arc::new(constants);
    }

    /// The unit of an `EVAL` in code that means the variables `names` of a
    /// block in a package body (`CompiledCode::body_block_free`).
    // Cost: O(n), n = `names`.
    pub fn seed_body_block_names(&mut self, names: &[Symbol]) {
        for name in names {
            self.body_block_names.insert(name.as_str().to_string());
            self.evalled_block_names.insert(name.as_str().to_string());
        }
    }

    /// Hand the compiler of code written here the names that mean an `our`
    /// variable although a `my` is around, and those the other way round.
    // Cost: O(o * s), o = names the unit declares `our`, s = open scopes.
    pub(super) fn inherit_our_beside_my(&self, sub: &mut Compiler) {
        let Some(names) = self.unit_our_names.as_ref().filter(|n| !n.is_empty()) else {
            return;
        };
        sub.my_over_our = names
            .iter()
            .filter(|name| self.nearest_is_my(name, &self.local_scopes))
            .cloned()
            .collect();
        sub.our_over_my = names
            .iter()
            .filter(|name| !sub.my_over_our.contains(*name) && self.my_is_around(name))
            .cloned()
            .collect();
    }

    /// The body being compiled was hoisted out of a block that declares `names`
    /// with `my`, nearer than an `our` of the class.
    // Cost: O(m), m = `names`; O(1) in a unit without an `our`.
    pub(super) fn mean_block_variables(&mut self, names: &HashSet<String>) {
        let Some(ours) = self.unit_our_names.as_ref().filter(|n| !n.is_empty()) else {
            return;
        };
        for name in names.iter().filter(|name| ours.contains(*name)) {
            self.our_over_my.remove(name);
            self.my_over_our.insert(name.clone());
        }
    }

    /// Whether a scope around code in the innermost one declares `name` with
    /// `my`, however far out.
    // Cost: O(s), s = open scopes.
    fn my_is_around(&self, name: &str) -> bool {
        self.my_over_our.contains(name)
            || self.our_over_my.contains(name)
            || self
                .class_body_names
                .as_ref()
                .is_some_and(|body| body.lexical.contains(name))
            || self
                .local_scopes
                .iter()
                .any(|frame| frame.declares(name) && !frame.declares_our(name))
    }

    /// Whether the declaration of `name` nearest to code directly inside
    /// `scopes` is not an `our`, for a name the unit declares `our` somewhere.
    // Cost: O(s), s = `scopes`.
    fn nearest_is_my(
        &self,
        name: &str,
        scopes: &[std::rc::Rc<super::lex_scope::ScopeFrame>],
    ) -> bool {
        if let Some(body) = &self.class_body_names {
            if body.package.contains(name) {
                return false;
            }
            if body.lexical.contains(name) {
                return true;
            }
        }
        let nearest = scopes.iter().rposition(|frame| frame.declares(name));
        let (around_shell, shell_ours) = &self.shell_ours;
        if nearest.is_none_or(|at| at < *around_shell) && shell_ours.iter().any(|n| n == name) {
            return false;
        }
        match nearest {
            Some(at) => !scopes[at].declares_our(name),
            None => self.my_over_our.contains(name),
        }
    }

    /// Whether a scope open here, or one around this code that has a `my` of
    /// the name further out, declares `name` nearest, and as an `our`.
    // Cost: O(s), s = open scopes.
    pub(super) fn nearest_is_our(&self, name: &str) -> bool {
        match self.local_scopes.iter().rev().find(|f| f.declares(name)) {
            Some(frame) => frame.declares_our(name),
            None => self.our_over_my.contains(name),
        }
    }

    /// Whether the local `name` is one that a `constant` declares.
    // Cost: O(n), n = the name's length.
    pub(super) fn names_constant(&self, name: &str) -> bool {
        let spelled = name.strip_prefix(crate::term_names::TERM_PREFIX);
        self.constant_vars.contains(spelled.unwrap_or(name))
    }

    /// The `our` slots of the chunk whose name means an enclosing `my` once the
    /// innermost scope ends: the block's exit leaves that `my` alone instead of
    /// refreshing the name from the package variable
    /// (`CompiledCode::block_scope_protected_slots`).
    // Cost: O(o * s), o = `our` slots of the chunk, s = open scopes.
    pub(super) fn our_slots_over_enclosing_my(&self) -> Vec<(Symbol, u32)> {
        let Some((_, around)) = self.local_scopes.split_last() else {
            return Vec::new();
        };
        self.code
            .our_locals
            .iter()
            .filter_map(|(slot, _)| {
                let name = self.code.locals.get(*slot)?;
                self.nearest_is_my(name, around)
                    .then(|| (Symbol::intern(name), *slot as u32))
            })
            .collect()
    }

    /// The names the innermost scope declares with `my` while the unit declares
    /// a package variable of the name somewhere.
    // Cost: O(o), o = names the unit declares `our`.
    pub(super) fn scope_my_beside_our(&self) -> Vec<String> {
        let (Some(names), Some(frame)) = (&self.unit_our_names, self.local_scopes.last()) else {
            return Vec::new();
        };
        let mut own: Vec<String> = names
            .iter()
            .filter(|name| frame.declares(name) && !frame.declares_our(name))
            .cloned()
            .collect();
        own.sort_unstable();
        own
    }

    /// Fill `CompiledCode::my_over_our` and `CompiledCode::our_over_my`.
    // Cost: O(m log m), m = the names; O(1) for most units.
    pub(super) fn record_my_over_our(&mut self) {
        self.code.my_over_our = sorted_symbols(&self.my_over_our);
        self.code.our_over_my = sorted_symbols(&self.our_over_my);
        self.record_package_homes();
    }

    /// Emit `OpCode::RedeclareOurContainer` for the `our` container in `slot`
    /// stored under `key`, and the jump over the declaration's own stores,
    /// which the caller patches. `None`, emitting nothing, for a file-scope
    /// name a `my` around has too: both are stored under that spelling.
    // Cost: O(s), s = open scopes.
    pub(super) fn emit_redeclare_our_container(
        &mut self,
        slot: u32,
        key: String,
        assign: bool,
    ) -> Option<usize> {
        if self.code.locals[slot as usize] == key && self.my_is_around(&key) {
            return None;
        }
        let qualified_idx = self.code.add_constant(Value::str(key));
        self.code.emit(OpCode::RedeclareOurContainer {
            slot,
            qualified_idx,
            assign,
        });
        Some(self.code.emit(OpCode::JumpIfFalse(0)))
    }

    /// Before a declaration of `name`: when the slot it would take over from a
    /// scope that has ended belongs to a variable of the other kind (`my`
    /// against `our`), leave that slot to it. What a store to a slot does
    /// beyond the slot follows from `CompiledCode::our_locals`, so one slot
    /// cannot be both (`{ my $q = 3 }; our $q = 5`).
    // Cost: O(s + o), s = open scopes, o = `our` slots of the chunk.
    pub(super) fn keep_my_and_our_slots_apart(&mut self, name: &str, is_our: bool) {
        let Some(&slot) = self.local_map.get(name) else {
            return;
        };
        if self.declared_slots.contains(&slot)
            && self
                .code
                .our_locals
                .iter()
                .any(|(s, _)| *s == slot as usize)
                != is_our
            && !self
                .local_scopes
                .iter()
                .any(|frame| frame.contains_key(name))
        {
            self.local_map.remove(name);
        }
    }
}
