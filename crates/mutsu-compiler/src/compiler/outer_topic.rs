//! `$OUTER::_`, the topic of the scope around a block.
//!
//! `$_` is no lexical of a scope frame here: a `for`, `given` or closure binds
//! the one name `_` anew and puts the enclosing topic back at its end, so
//! inside it the plain name is the block's own. In a unit that mentions
//! `$OUTER::_`, each construct that binds a topic is therefore preceded by
//! `my $h := $_` with a name of its own, and an `$OUTER::_` that reaches past
//! the construct is a use of `$h`.

use super::Compiler;
use crate::ast::bind_decl::BindKind;
use crate::ast::var_marks::{TermMark, VarMarks, bind_group};
use crate::ast::{Expr, Stmt};

/// The topic saved in front of a construct that binds its own.
#[derive(Clone)]
pub(super) struct SavedTopic {
    /// The index, in the full scope chain, of the scope the construct is in.
    scope: usize,
    /// The variable bound to that scope's topic.
    name: String,
}

/// How the variables with a saved topic are named, before the index of the
/// scope and a number.
const SAVED_TOPIC_PREFIX: &str = "outer-topic-";

/// Whether `stmt` runs its body with a topic of its own.
// Cost: O(1).
fn stmt_binds_topic(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::For { .. } | Stmt::Given { .. } => true,
        Stmt::If { binding_var, .. } => binding_var.as_deref() == Some("_"),
        _ => false,
    }
}

/// Whether `expr` contains code that runs with a topic of its own.
// Cost: O(1).
fn expr_binds_topic(expr: &Expr) -> bool {
    match expr {
        Expr::DoStmt(stmt) => stmt_binds_topic(stmt),
        Expr::AnonSub { .. }
        | Expr::AnonSubParams { .. }
        | Expr::Lambda { .. }
        | Expr::Gather(_) => true,
        _ => false,
    }
}

impl Compiler {
    /// Whether the unit mentions `$OUTER::_`.
    // Cost: O(1).
    pub(super) fn uses_outer_topic(&self) -> bool {
        self.saves_method_topics
            || !self.outer_write_names.is_empty() && self.outer_write_names.contains_key("_")
    }

    /// The scopes around this point, those of enclosing frames included.
    // Cost: O(1).
    fn scope_count(&self) -> usize {
        self.missing_scopes + self.enclosing_scopes.len() + self.local_scopes.len()
    }

    /// Hand the saved topics to the compiler of a nested body.
    // Cost: O(c), c = enclosing constructs that bind a topic.
    pub(super) fn inherit_saved_topics(&self, sub: &mut Compiler) {
        sub.saves_method_topics = self.saves_method_topics;
        sub.missing_scopes = self.missing_scopes;
        if !self.saved_topics.is_empty() {
            sub.saved_topics.clone_from(&self.saved_topics);
            sub.code.enclosing_scope_count = self.scope_count() as u32;
        }
    }

    /// Seed a recompile of `origin`'s body on its own with the saved topics
    /// the body reads.
    // Cost: O(f), f = `origin`'s free variables.
    pub(super) fn seed_saved_topics_from(&mut self, origin: &crate::opcode::CompiledCode) {
        if origin.enclosing_scope_count == 0 {
            return;
        }
        self.missing_scopes = origin.enclosing_scope_count as usize;
        for sym in &origin.free_var_syms {
            let name = sym.as_str();
            if let Some((scope, _)) = name
                .strip_prefix(SAVED_TOPIC_PREFIX)
                .and_then(|rest| rest.split_once('_'))
                && let Ok(scope) = scope.parse()
            {
                let name = name.to_string();
                self.saved_topics.push(SavedTopic { scope, name });
            }
        }
        self.saved_topics.sort_by_key(|saved| saved.scope);
    }

    /// In front of `stmt`: save the topic when the statement binds its own.
    /// The answer goes to [`Self::leave_topic_construct`].
    // Cost: O(1).
    pub(super) fn enter_topic_stmt(&mut self, stmt: &Stmt) -> bool {
        self.uses_outer_topic() && stmt_binds_topic(stmt) && self.save_topic()
    }

    /// [`Self::enter_topic_stmt`] for an expression.
    // Cost: O(1).
    pub(super) fn enter_topic_expr(&mut self, expr: &Expr) -> bool {
        self.uses_outer_topic() && expr_binds_topic(expr) && self.save_topic()
    }

    // Cost: O(1).
    pub(super) fn leave_topic_construct(&mut self, entered: bool) {
        if entered {
            self.saved_topics.pop();
        }
    }

    /// Emit `my $h := $_` and record it for the construct compiled next.
    // Cost: O(1).
    fn save_topic(&mut self) -> bool {
        let scope = self.scope_count() - 1;
        // Unique in the frame: the declaration below emits ops. No program can
        // spell the name (a hyphen before a digit), but closures capture it as they do a user's variable.
        let name = format!("{SAVED_TOPIC_PREFIX}{scope}_{}", self.code.ops.len());
        self.compile_stmt(&bind_group(vec![Stmt::VarDecl {
            marks: VarMarks {
                bound: true,
                term: TermMark::No,
                ..Default::default()
            },
            anonymous: false,
            name: name.clone(),
            expr: Expr::Var("_".to_string()),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: Some(BindKind::Scalar),
            where_constraint: None,
        }]));
        self.saved_topics.push(SavedTopic { scope, name });
        true
    }

    /// The variable `$OUTER::_`, `depth` scopes out, is here: the topic saved
    /// in front of the outermost construct between that scope and this one, or
    /// `_` itself when none is between. `None` when the scope is one of an
    /// enclosing frame with no such construct, which the run time resolves.
    // Cost: O(c), c = enclosing constructs that bind a topic.
    pub(super) fn outer_topic_name(&self, depth: usize) -> Option<String> {
        let target = self.scope_count().checked_sub(depth + 1)?;
        if let Some(saved) = self.saved_topics.iter().find(|s| s.scope >= target) {
            return Some(saved.name.clone());
        }
        (target >= self.missing_scopes + self.enclosing_scopes.len()).then(|| "_".to_string())
    }
}
