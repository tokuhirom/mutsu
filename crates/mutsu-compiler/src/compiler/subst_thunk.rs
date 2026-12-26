//! The assignment-form substitution RHS (`s[pat] = EXPR`, `S[pat] = EXPR`),
//! compiled as a thunk closure the substitution op calls once per match.

use super::*;
use crate::ast_visit::{Visit, walk_regex_node, walk_regex_tree};
use crate::regex_tree::{RegexExtension, RegexNode, RegexTree};
use crate::symbol::Symbol;

/// The variables a pattern's own `:my` clauses declare, each under the name it
/// is stored by: routines as `&name`, sigilless variables and constants as terms.
#[derive(Default)]
pub(super) struct PatternVariables {
    pub(super) names: Vec<String>,
}

impl PatternVariables {
    /// Add what the statements of one `:my` clause declare.
    // Cost: O(s), s = statements of the clause.
    pub(super) fn add_clause(&mut self, body: &[Stmt]) {
        for stmt in body {
            if let crate::ast::sequence!(parts) = stmt {
                parts.iter().for_each(|part| self.add(part));
            } else {
                self.add(stmt);
            }
        }
    }

    fn add(&mut self, stmt: &Stmt) {
        let name = match stmt {
            Stmt::VarDecl { name, .. } => {
                crate::term_names::stmt_decl_storage_name(stmt).unwrap_or_else(|| name.clone())
            }
            Stmt::SubDecl {
                name,
                name_expr: None,
                ..
            }
            | Stmt::ProtoDecl { name, .. } => format!("&{name}"),
            _ => return,
        };
        if !self.names.contains(&name) {
            self.names.push(name);
        }
    }
}

impl<'ast> Visit<'ast> for PatternVariables {
    /// Code of the pattern declares in a scope of its own.
    fn visit_stmts(&mut self, _body: &'ast [Stmt]) {}

    fn visit_expr(&mut self, _expr: &'ast Expr) {}

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        if let RegexNode::Extension(RegexExtension::Statement(code)) = node {
            self.add_clause(&code.body);
            return;
        }
        walk_regex_node(self, node);
    }
}

/// Whether the pattern `tree` runs code of its own.
// Cost: O(n), n = size of the tree.
fn has_code(tree: &RegexTree) -> bool {
    #[derive(Default)]
    struct Code(bool);
    impl<'ast> Visit<'ast> for Code {
        fn visit_stmts(&mut self, _body: &'ast [Stmt]) {
            self.0 = true;
        }
        fn visit_expr(&mut self, _expr: &'ast Expr) {
            self.0 = true;
        }
    }
    let mut code = Code::default();
    walk_regex_tree(&mut code, tree);
    code.0
}

impl Compiler {
    /// Push the closure of an assignment-form substitution's RHS
    /// (`s[pat] = EXPR`), which the `Subst` / `NonDestructiveSubst` op pops
    /// and calls once per match. EXPR is a thunk of the enclosing block, not
    /// a Block of its own: a placeholder or an anonymous `state` (`$++`) in
    /// it was declared in the enclosing scope when EXPR was parsed, so the
    /// closure's only parameter is the per-match `$/` (its placeholders stay
    /// the enclosing block's free variables) and, like a pointy block, it
    /// binds no `$_` of its own and is no `return` boundary.
    ///
    /// The variables the pattern `tree` declares (`s/ :my $x = 1; a/$x/`)
    /// follow as parameters of their names: each match has values of its own
    /// for them (`Interpreter::call_subst_thunk`).
    // Cost: O(n), n = size of the pattern's tree and of the thunk.
    pub(super) fn compile_subst_replacement_thunk(
        &mut self,
        thunk: Option<&Expr>,
        tree: Option<&RegexTree>,
    ) {
        let Some(expr) = thunk else {
            return;
        };
        // The pattern's code runs after the thunk captured its variables, and
        // no op of this chunk shows what it writes.
        if let Some(tree) = tree {
            for name in crate::opcode::regex_code_scalar_names(tree) {
                self.code.atomic_target_syms.insert(name);
            }
        }
        let body = vec![Stmt::Expr(expr.clone())];
        // The one parameter is the match, bound as the thunk's own `$/`: a
        // closure captures its free variables when it is built (before the
        // first match), so an enclosing `$/` read by name would be the stale
        // match that preceded the substitution.
        let mut params = vec!["/".to_string()];
        let mut declared = PatternVariables::default();
        if let Some(tree) = tree {
            walk_regex_tree(&mut declared, tree);
            params.append(&mut declared.names);
        }
        // `$x ~= "q"` in the thunk writes the pattern's own `$x`.
        let param_defs: Vec<_> = if params.len() > 1 {
            params
                .iter()
                .map(|name| super::expr_closure::raw_param(name))
                .collect()
        } else {
            Vec::new()
        };
        let mut compiled = self.compile_closure_body(&params, &param_defs, &body);
        compiled.is_pointy_block = true;
        // Code of the pattern may assign a variable of the scope, which no op
        // shows. The thunk is built before the match, so it has to share the
        // variable's cell, as a closure that hands it to an `is rw` parameter.
        let pattern_code = tree.is_some_and(has_code);
        if pattern_code {
            compiled.free_var_call_arg_syms = compiled
                .free_var_syms
                .iter()
                .copied()
                .filter(|sym| !sym.with_str(|name| matches!(name, "_" | "/" | "!" | "\u{a2}")))
                .collect();
        }
        let esc = self.escaping_position || pattern_code;
        let cc_idx = self.add_closure_code_baked(compiled, esc);
        let idx = self.code.add_stmt(Stmt::SubDecl {
            is_hidden_from_backtrace: false,
            spans: Default::default(),
            name: Symbol::intern(""),
            name_expr: None,
            params,
            param_defs,
            return_type: None,
            associativity: None,
            precedence_trait: None,
            signature_alternates: Vec::new(),
            body,
            multi: false,
            is_rw: false,
            is_raw: false,
            is_export: false,
            export_tags: Vec::new(),
            is_test_assertion: false,
            supersede: false,
            scope: crate::ast::SubScope::My,
            custom_traits: Vec::new(),
        });
        self.code.emit(OpCode::MakeAnonSubParams(
            idx,
            Some(cc_idx),
            false,
            None,
            Default::default(),
        ));
    }
}
