//! A routine a `BEGIN`-time expression calls before the routine's declaration
//! (#9927).
//!
//! Rakudo runs a `BEGIN` body, a `constant` or enum initializer and a trait's
//! argument while it compiles, when the routines declared further down do not
//! exist yet: `constant X = f(); sub f { 42 }` is `Undeclared routine`, and
//! `BEGIN say &f; sub f { 42 }` has no value for `&f`. mutsu installs a
//! scope's routines at the scope's head, and rolls the unreached ones back
//! while a `BEGIN`-time region runs (`runtime::hoist_visibility`), which
//! covers a call the region reaches through other code. The names the
//! expression itself holds are judged here instead, on the unit as parsed: that
//! also covers the regions a type body or a routine body holds, and a branch
//! that does not run.
//!
//! The calls of a nested block of the expression are not looked at: rakudo
//! compiles it as a thunk or a closure, whose calls resolve when it runs. A
//! `&name` in a block of a `BEGIN` or of the initializer of a `constant` is
//! looked up with the `BEGIN` or the initializer itself.

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::require_targets::is_prefix_try_body;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};
use std::collections::HashSet;

use super::conditional;
use super::names::bare_name;
use super::{no_compile_time_value_error, no_such_operator, operators, undeclared_routine_error};
use crate::runtime::Interpreter;
use crate::runtime::type_name_place::{place_begin_time, place_declared};
use crate::runtime::undeclared_decl_type::comp_group_of;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};
use crate::vm::begin_time_exception;

/// The use of a routine before its declaration, or of one the unit does not
/// declare at all.
#[derive(Clone)]
pub(crate) struct EarlyUse {
    pub(crate) name: String,
    line: i64,
    /// Written `&name`, not a call.
    pub(crate) as_value: bool,
    /// No statement of the unit declares it.
    pub(crate) undeclared: bool,
    place: Place,
    /// The name of the routine whose trait it is the argument of.
    host: Option<Symbol>,
}

/// Where a `BEGIN`-time value is written.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Place {
    /// A `BEGIN` or the argument of a `use`, which ends the compile.
    Initializer,
    /// The initializer of a `constant`, which ends it as an exception that
    /// left a `BEGIN`.
    Constant,
    /// The argument of a trait or a value of an enum: the compile goes on,
    /// and also reports the undeclared routine.
    Trait,
    /// The operator of `is equiv<+>`, which is looked up by its symbol.
    Symbol,
}

impl EarlyUse {
    /// Whether it is a `&name` in a `BEGIN` or the initializer of a `constant`.
    // Cost: O(1).
    pub(crate) fn is_initializer_value(&self) -> bool {
        self.as_value && matches!(self.place, Place::Initializer | Place::Constant)
    }

    /// The error rakudo's compile reports for it.
    // Cost: O(n + s), n = length of the name, s = length of `source`; with
    // suggestions plus that of `static_routine_suggestions`.
    pub(crate) fn error(&self, source: Option<&str>) -> RuntimeError {
        if self.place == Place::Symbol {
            return no_such_operator(&self.name, self.line);
        }
        if self.as_value {
            let mut missing = no_compile_time_value_error(&self.name, self.line);
            if let Some((source, host)) = source.zip(self.host) {
                place_declared(&mut missing, source, host.as_str());
            }
            if self.undeclared && self.place == Place::Trait {
                let suggestions =
                    Interpreter::static_routine_suggestions(&self.name, &HashSet::new());
                return comp_group_of(
                    missing,
                    undeclared_routine_error(&self.name, self.line, suggestions),
                );
            }
            if self.place == Place::Constant {
                let message = missing.message.to_string();
                let exception = missing.exception.as_deref().cloned().unwrap_or(Value::NIL);
                let class = "X::Comp::AdHoc";
                missing = begin_time_exception(exception, class, "BEGIN", &message, self.line, None);
            }
            if let Some(source) = source.filter(|_| self.is_initializer_value()) {
                place_begin_time(&mut missing, source);
            }
            missing
        } else {
            undeclared_routine_error(&self.name, self.line, Vec::new())
        }
    }
}

/// The routines one statement list declares.
#[derive(Default)]
struct List {
    all: HashSet<String>,
    /// Those declared before the walk's position, and the imported ones.
    reached: HashSet<String>,
}

/// What the walk is inside of.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Region {
    /// Code that runs later.
    None,
    /// The body of a `BEGIN`.
    Begin,
    /// An initializer or a trait argument, whose `try STMT` is no thunk.
    Initializer,
}

struct Walk {
    lists: Vec<List>,
    region: Region,
    /// In a block inside the region.
    nested: bool,
    place: Place,
    /// The unit loads a module, whose exports are not all known by name.
    loads_modules: bool,
    line: i64,
    host: Option<Symbol>,
    /// The unit imports names the walk cannot see.
    opaque: bool,
    found: Vec<EarlyUse>,
}

/// The uses, in source order, that nothing but a later routine declaration of
/// an enclosing statement list explains, and the `&name` values of a routine
/// that no declaration explains. The caller still has to rule out the
/// names known without a declaration.
// Cost: O(n), n = size of the unit's AST (twice when there is such a use).
pub(super) fn early_uses(stmts: &[Stmt]) -> Vec<EarlyUse> {
    let mut walk = Walk {
        lists: Vec::new(),
        region: Region::None,
        nested: false,
        place: Place::Initializer,
        loads_modules: false,
        line: 1,
        host: None,
        opaque: false,
        found: Vec::new(),
    };
    walk.visit_stmts(stmts);
    if walk.opaque || walk.found.is_empty() {
        return Vec::new();
    }
    let mut callables = Callables::default();
    walk_stmts(&mut callables, stmts);
    let loads_modules = walk.loads_modules;
    walk.found.retain(|early| {
        let declared = |name: &str| callables.names.contains(name);
        // Another list's routine may be reachable in ways the walk does not
        // model, and a metaoperator is known by its operator.
        let elsewhere = |name: &str| declared(name) || callables.routines.contains(name);
        !declared(&early.name)
            && !(early.undeclared
                && (loads_modules || operators::is_made_of(&early.name, &elsewhere)))
    });
    walk.found
}

/// Adds the routines `stmts` declares in its own list.
// Cost: O(s), s = statements of the list.
fn declared_in_list(stmts: &[Stmt], into: &mut HashSet<String>) {
    for stmt in crate::ast::scope_members(stmts) {
        if let Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } = stmt {
            into.insert(bare_name(name.as_str()).to_string());
        }
    }
}

impl Walk {
    fn list(&mut self, stmts: &[Stmt], all_reached: bool) {
        let mut list = List::default();
        declared_in_list(stmts, &mut list.all);
        if all_reached {
            list.reached.clone_from(&list.all);
        }
        self.lists.push(list);
        walk_stmts(self, stmts);
        self.lists.pop();
    }

    fn reach(&mut self, name: &str) {
        if let Some(list) = self.lists.last_mut() {
            list.reached.insert(bare_name(name).to_string());
        }
    }

    fn in_region(&mut self, region: Region, walk: impl FnOnce(&mut Self)) {
        // A region inside a region is part of the outer one.
        let outer = self.region;
        if outer == Region::None {
            self.region = region;
        }
        walk(self);
        self.region = outer;
    }

    /// The body of a `BEGIN`.
    fn begin(&mut self, body: &[Stmt]) {
        // `constant x = BEGIN …`: the `BEGIN` is what fails.
        let place = match self.place {
            Place::Constant => Place::Initializer,
            place => place,
        };
        self.at(place, |walk| walk.in_region(Region::Begin, |walk| walk.list(body, true)));
    }

    fn initializers<'e>(&mut self, exprs: impl IntoIterator<Item = &'e Expr>) {
        for expr in exprs {
            self.in_region(Region::Initializer, |walk| walk.visit_expr(expr));
        }
    }

    fn judge(&mut self, name: &str, as_value: bool) {
        let judged = !name.contains(':') || as_value && operators::is_operator(name);
        if self.region == Region::None
            || !judged
            || self.nested && !as_value
            || self.lists.iter().any(|list| list.reached.contains(name))
        {
            return;
        }
        let undeclared = !self.lists.iter().any(|list| list.all.contains(name));
        // The ordinary check reports a call nothing declares.
        if undeclared && !(as_value && is_plain_or_operator(name)) {
            return;
        }
        self.found.push(EarlyUse {
            name: name.to_string(),
            line: self.line,
            as_value,
            undeclared,
            place: self.place,
            host: self.host.filter(|_| self.place == Place::Trait),
        });
    }

    /// The operator a precedence trait names: `is equiv(&infix:<+>)` reads the
    /// routine, `is equiv<+>` looks the symbol up.
    // Cost: O(l), l = length of the reference.
    fn precedence_reference(&mut self, reference: &str) {
        let name = crate::op_prec::trait_target_routine(reference);
        let by_routine = reference.trim_start().starts_with('&');
        let place = if by_routine { Place::Trait } else { Place::Symbol };
        self.at(place, |walk| {
            walk.in_region(Region::Initializer, |walk| walk.judge(&name, true));
        });
    }

    fn at(&mut self, place: Place, walk: impl FnOnce(&mut Self)) {
        let outer = std::mem::replace(&mut self.place, place);
        walk(self);
        self.place = outer;
    }

    /// The arguments of traits, or the values of an enum.
    fn traits<'e>(&mut self, exprs: impl IntoIterator<Item = &'e Expr>) {
        self.at(Place::Trait, |walk| walk.initializers(exprs));
    }
}

/// Whether `name` is an identifier or an operator: `&?ROUTINE`, `&*dyn` and
/// `&Pkg::name` are looked up otherwise.
// Cost: O(n), n = length of the name.
fn is_plain_or_operator(name: &str) -> bool {
    operators::is_operator(name)
        || name.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && name.chars().all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
}

impl<'ast> Visit<'ast> for Walk {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        match self.region {
            Region::None => self.list(body, false),
            Region::Begin => {
                let outer = std::mem::replace(&mut self.nested, true);
                self.list(body, true);
                self.nested = outer;
            }
            // A block of a constant's initializer is compiled with it.
            Region::Initializer if self.place == Place::Constant => {
                let outer = std::mem::replace(&mut self.nested, true);
                self.list(body, true);
                self.nested = outer;
            }
            Region::Initializer => {}
        }
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SetLine(line, _) => self.line = *line,
            Stmt::SubDecl { name, custom_traits, precedence_trait, .. } => {
                self.reach(name.as_str());
                self.host = Some(*name);
                if let Some((_, reference)) = precedence_trait {
                    self.precedence_reference(reference);
                }
                self.traits(custom_traits.iter().filter_map(|(_, arg)| arg.as_ref()));
                self.host = None;
            }
            Stmt::ProtoDecl { name, .. } => self.reach(name.as_str()),
            Stmt::MethodDecl { custom_traits, .. } | Stmt::Package { custom_traits, .. } => {
                self.traits(custom_traits.iter().filter_map(|(_, arg)| arg.as_ref()));
            }
            Stmt::ClassDecl { custom_traits, parent_args, .. } => {
                self.traits(custom_traits.iter().filter_map(|(_, arg)| arg.as_ref()));
                self.traits(parent_args.iter().flat_map(|(_, args)| args));
                // So is the body of a type that is the value of a constant.
                if self.region == Region::Initializer && !self.nested {
                    return;
                }
            }
            Stmt::VarDecl { expr, constant, custom_traits, .. } => {
                if constant.is_some() {
                    let begin = self.region == Region::Begin;
                    let place = if begin { self.place } else { Place::Constant };
                    self.at(place, |walk| walk.initializers([expr]));
                }
                self.traits(custom_traits.iter().filter_map(|(_, arg)| arg.as_ref()));
            }
            Stmt::HasDecl { is_default, unknown_traits, .. } => {
                self.traits(is_default);
                self.traits(unknown_traits.iter().filter_map(|(_, _, arg)| arg.as_ref()));
            }
            Stmt::EnumDecl { variants, .. } => {
                self.traits(variants.iter().filter_map(|(_, value)| value.as_ref()));
            }
            Stmt::Use { module, arg, imports, site, .. } => {
                self.initializers(arg);
                for name in imports {
                    self.reach(name);
                }
                if !conditional::imports_no_routines(module) {
                    self.loads_modules = true;
                    self.opaque |= *site == 0;
                }
            }
            Stmt::Import { .. } | Stmt::Need { .. } => self.opaque = true,
            Stmt::Phaser { kind: PhaserKind::Begin, body, .. } => {
                self.begin(body);
                return;
            }
            crate::ast::sequence!(body) => {
                walk_stmts(self, body);
                return;
            }
            // A statement modifier makes no block of its statement.
            Stmt::If { cond, then_branch, else_branch, is_statement_modifier: true, .. } => {
                self.visit_expr(cond);
                walk_stmts(self, then_branch);
                walk_stmts(self, else_branch);
                return;
            }
            Stmt::For { iterable: head, body, is_statement_modifier: true, .. }
            | Stmt::Given { topic: head, body, is_statement_modifier: true, .. }
            | Stmt::While { cond: head, body, is_statement_modifier: true, .. } => {
                self.visit_expr(head);
                walk_stmts(self, body);
                return;
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::PhaserExpr { kind: PhaserKind::Begin, body } => {
                self.begin(body);
                return;
            }
            Expr::Try { body, .. }
                if self.region == Region::Initializer && is_prefix_try_body(body) =>
            {
                walk_stmts(self, body);
                return;
            }
            // A closure that is a value is compiled when it is first needed; one
            // in a block of the initializer is compiled with that block.
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. }
                if self.region == Region::Initializer && !self.nested =>
            {
                return;
            }
            Expr::BareWord(name) => self.judge(name, false),
            Expr::CodeVar(name) => self.judge(name, true),
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::Call | NameKind::UserRoutineCall) {
            if matches!(name, "require" | "import" | "need" | "EVALFILE") {
                self.opaque = true;
            }
            self.judge(name, false);
        }
    }
}

/// The names a unit declares as something callable other than a routine: a
/// `&f` variable or parameter, a term, a `my token f`.
#[derive(Default)]
struct Callables {
    names: HashSet<String>,
    /// The routines, wherever they are declared.
    routines: HashSet<String>,
}

impl<'ast> Visit<'ast> for Callables {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl { name, constant, marks, .. } = stmt
            && (constant.is_some() || marks.sigilless_decl)
        {
            self.names.insert(name.clone());
        }
        if let Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } = stmt {
            self.names.insert(bare_name(name.as_str()).to_string());
        }
        walk_stmt(self, stmt);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if kind == NameKind::SubDecl {
            self.routines.insert(bare_name(name).to_string());
        }
        if matches!(kind, NameKind::VarDecl | NameKind::Param | NameKind::BlockParam)
            && let Some(code) = name.strip_prefix('&')
        {
            self.names.insert(code.to_string());
        }
    }
}
