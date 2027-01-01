//! `sort(@a)`, `slip(|@a)`, ... where the program has a routine of its own by
//! that name (#24347).
//!
//! [`list_item_cells`](super::list_item_cells) rewrites a list so that it hands
//! out its elements' containers, and knows what the core list routines answer.
//! It reads the AST alone, in which a call is only a name, so it is asked here:
//! a call of a routine the program declares, binds or imports is first marked
//! as one, and stays the call it is.

use super::*;
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut};

/// The routines `list_item_cells` rewrites a call of.
// Cost: O(1).
fn is_core_list_routine(name: &str) -> bool {
    matches!(
        name,
        "values"
            | "pairs"
            | "kv"
            | "list"
            | "reverse"
            | "sort"
            | "unique"
            | "squish"
            | "slip"
            | "map"
    )
}

/// The routines whose call by name `compile_expr_call_inner` compiles into
/// something else than a call.
// Cost: O(1).
fn is_core_call_form(name: &str) -> bool {
    matches!(name, "map" | "grep" | "first" | "undefine" | "return-rw")
}

/// Whether a call of the core routine `name` is compiled into a form of its
/// own, which keeps the containers of its operands and asks for no routine by
/// name.
// Cost: O(1).
pub(super) fn has_compiled_form(name: &str) -> bool {
    is_core_call_form(name) || super::mop_macro_call::is_rewritten(name)
}

/// Whether a call of the core routine `name` with `args` is compiled into the
/// method call on the container that its first argument names
/// (`push(%h<q>, 1)`), which makes a missing container and asks for no routine
/// by name.
// Cost: O(a), a = number of arguments.
pub(super) fn is_method_on_container(name: &str, args: &[Expr]) -> bool {
    let Some(target) = args.first() else {
        return false;
    };
    match name {
        "push" | "unshift" | "append" | "prepend" => {
            let has_named = args[1..].iter().any(|arg| {
                matches!(arg, Expr::Binary { op: TokenKind::FatArrow, left, .. }
                    if matches!(left.as_ref(), Expr::Literal(lit) if lit.as_str().is_some()))
            });
            has_named
                || matches!(
                    target,
                    Expr::ArrayVar(_) | Expr::Var(_) | Expr::Index { .. }
                )
        }
        "pop" | "shift" => args.len() == 1 && matches!(target, Expr::ArrayVar(_)),
        "splice" => matches!(target, Expr::ArrayVar(_)),
        _ => false,
    }
}

/// Marks the calls of the program's own list routines.
struct MarkOwnCalls<'a> {
    compiler: &'a Compiler,
    marked: bool,
}

impl VisitMut for MarkOwnCalls<'_> {
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        walk_expr_mut(self, expr);
        if let Expr::Call { name, args, listop } = expr
            && name.with_str(is_core_list_routine)
            && self.compiler.routine_name_taken(*name, name.as_str())
        {
            *expr = Expr::UserRoutineCall {
                name: *name,
                args: std::mem::take(args),
                listop: *listop,
            };
            self.marked = true;
        }
    }
}

/// Looks for a call of a method that the unit may have put into a core class.
struct FindAugmented<'a> {
    unit: &'a super::late_writes::UnitWrites,
    found: bool,
}

impl<'ast> Visit<'ast> for FindAugmented<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::MethodCall { name, .. } = expr {
            self.found |= name.with_str(|name| self.unit.may_augment_with(name));
        }
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

impl Compiler {
    /// The routines declared around code compiled here.
    // Cost: O(1); O(d) to run through, d = routines the enclosing scopes
    // declare.
    fn routines_around(&self) -> impl Iterator<Item = Symbol> {
        self.inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .map(|&(_, decl)| decl)
            .chain(self.type_body_routine_names.iter().copied())
            .chain(self.outer_routine_names.iter().copied())
    }

    /// [`Self::routines_around`] for a method or a declaration chunk compiled
    /// here (`outer_routine_names`).
    // Cost: O(d), d = routines the enclosing scopes declare.
    pub(super) fn routine_names_here(&self) -> Vec<Symbol> {
        self.routines_around().collect()
    }

    /// Those of them named like a core routine a call of which is rewritten
    /// (`CompiledCode::own_rewritten_routines`).
    // Cost: O(d), d = routines the enclosing scopes declare.
    pub(super) fn own_rewritten_routines(&self) -> Vec<Symbol> {
        self.routines_around()
            .filter(|name| name.with_str(|n| is_core_list_routine(n) || has_compiled_form(n)))
            .collect()
    }

    /// Whether a routine the program declares, a `&name` binding or an import
    /// gives `name` (spelled `text`) a meaning of its own here.
    // Cost: O(d), d = routines the enclosing scopes declare.
    pub(super) fn routine_name_taken(&self, name: Symbol, text: &str) -> bool {
        self.routines_around().any(|decl| decl == name)
            || !matches!(self.amp_binding_state(text), AmpBinding::None)
            || self.enclosing_local_names.contains(&format!("&{text}"))
            || super::compile_inputs::is_imported_function(text)
    }

    /// `&CORE::name` for a core routine that a sub of another scope of the unit
    /// is named like (`UnitWrites::hidden_core`), where that sub is not in
    /// scope: the scope that calls this code may be the one declaring it.
    // Cost: O(1) in a unit without such a sub, else as `routine_name_taken`.
    pub(super) fn core_routine_hidden_elsewhere(&self, name: Symbol) -> Option<Expr> {
        let hidden = &self.unit_writes.hidden_core;
        (!hidden.is_empty()
            && hidden.contains(&name)
            && !self.routine_name_taken(name, name.as_str())
            && !self.reads_enclosing_lexsub(name))
        .then(|| Expr::CodeVar(format!("CORE::{name}")))
    }

    /// Whether a call of `name` is one of the program's own routine by the name
    /// of a core one that is compiled as a form of its own.
    // Cost: O(1); O(d) for such a name, d = routines the enclosing scopes
    // declare.
    pub(super) fn calls_own_call_form(&self, name: Symbol) -> bool {
        name.with_str(is_core_call_form) && self.routine_name_taken(name, name.as_str())
    }

    /// `rewrite` (an entry of `list_item_cells`) of `list`, in which only the
    /// calls that reach a core routine count as one. `None` for a list with a
    /// method that the unit adds to a core class.
    // Cost: that of `rewrite`; when it answers a list, also O(n * d),
    // n = AST nodes of `list`, d = routines the enclosing scopes declare.
    pub(super) fn core_list_cells(
        &self,
        list: &Expr,
        rewrite: impl Fn(&Expr) -> Option<Expr>,
    ) -> Option<Expr> {
        let cells = rewrite(list)?;
        let mut augmented = FindAugmented {
            unit: &self.unit_writes,
            found: false,
        };
        augmented.visit_expr(list);
        if augmented.found {
            return None;
        }
        let mut own = list.clone();
        let mut mark = MarkOwnCalls {
            compiler: self,
            marked: false,
        };
        mark.visit_expr_mut(&mut own);
        if mark.marked {
            rewrite(&own)
        } else {
            Some(cells)
        }
    }
}
