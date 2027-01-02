//! The RakuAST frontend (ADR-10723 Stages 0 and 3).
//!
//! Every compilation unit (the main program, every `EVAL` string, every `use`d
//! module and `require`d file) is finalized in place before it is compiled
//! ([`super::finalize`]): the typed nodes of the migrated families are lowered
//! where they stand. An eligible main program first retains a source-spelled
//! copy for `$*CU`, then drops those spellings from its executable copy.
//!
//! The coverage of the `view` and `lower` arms that the `MUTSU_RAKUAST=convert`
//! test level used to give (the whole unit converted to a `RakuAstNode` tree and
//! lowered back) is now two ratchets over the public API: `EVAL(slurp($f).AST)`
//! over every listed `t/` file (`scripts/rakuast-frontend.sh eval-check`), and the
//! `.AST` text of a pinned roast sample against rakudo's
//! (`scripts/ast-text-corpus.sh check`).
//!
//! A construct the finalizer refuses is a compile error, never a silent fallback
//! to the parser's own tree: a fallback would count a file as round-tripping when
//! it does not.

use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, VisitMut};
use crate::scope::NameScope;

/// A short name of the frontend level, part of the precompilation cache key: a
/// module cached under one level is never read under another.
// Cost: O(1).
pub fn cache_tag() -> &'static str {
    "ast"
}

/// Finish a parsed compilation unit for the compiler (ADR-15760 §2.5): its
/// typed nodes are lowered where they stand, and the
/// passes that run on a whole unit (the frame-state ops)
/// are applied. An executing unit reaches this function without spellings;
/// a retained source-syntax copy keeps them for `$*CU`.
// Cost: O(n), n = size of the unit.
pub fn finish_unit(stmts: Vec<Stmt>) -> Result<Vec<Stmt>, ParseFailure> {
    finish_unit_in(&NameScope::default(), stmts).map_err(refusal)
}

/// [`finish_unit`] for a statement of a unit whose parse is not over (a `BEGIN`
/// or a routine that parse-time code needs). The rest of the unit is not there
/// to say what it declares, but the parser has folded each math constant to
/// its value unless a declaration hides it: an `e` that is still a word is the
/// unit's own.
// Cost: O(n), n = size of the statements.
pub fn finish_parse_time_statements(stmts: Vec<Stmt>) -> Result<Vec<Stmt>, ParseFailure> {
    #[derive(Default)]
    struct Redeclared(Vec<String>);
    impl<'ast> Visit<'ast> for Redeclared {
        fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
            if kind == crate::ast_visit::NameKind::Term
                && crate::parser::names_math_constant(name)
                && !self.0.iter().any(|known| known == name)
            {
                self.0.push(name.to_string());
            }
        }
    }
    let mut redeclared = Redeclared::default();
    crate::ast_visit::walk_stmts(&mut redeclared, &stmts);
    let names = NameScope::default().with_caller_constants(redeclared.0);
    finish_unit_in(&names, stmts).map_err(refusal)
}

/// Drop source spellings and source-only empty statements from the executable
/// copy of a unit; the `$*CU` copy keeps them for its RakuAST view.
// Cost: O(n), n = statements and expressions in the unit.
pub fn strip_execution_spellings(stmts: &mut Vec<Stmt>) {
    struct SourceEmpty(bool);
    impl<'ast> Visit<'ast> for SourceEmpty {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if let Expr::Spelled(spelled) = expr {
                if matches!(
                    spelled.spelling,
                    crate::ast::spelled::Spelling::EmptyStatement
                ) {
                    self.0 = true;
                } else {
                    crate::ast_visit::walk_expr(self, expr);
                }
            }
        }
    }
    fn source_empty(expr: &Expr) -> bool {
        let mut visitor = SourceEmpty(false);
        visitor.visit_expr(expr);
        visitor.0
    }

    struct Strip;
    impl Strip {
        fn regex_value(&mut self, literal: &mut crate::ast::Literal) {
            // Regex values carry a second, shared copy of their source
            // tree. Finalization can read that copy before the reachable
            // AST tree, so both executable copies need the same stripping.
            if let Some(host) = literal.host()
                && let Some(hooks) = super::model_hooks::hooks()
                && let Some(tree) = (hooks.host_regex_tree)(host)
            {
                let mut tree = (*tree).clone();
                crate::ast_visit::walk_regex_tree_mut(self, &mut tree);
                *literal = (hooks.with_host_regex_tree)(host, tree);
            }
        }
        fn regex_lit(&mut self, lit: &mut crate::ast::regex_lit::RegexLit) {
            if let Some(tree) = lit.source_tree() {
                let mut tree = tree.clone();
                crate::ast_visit::walk_regex_tree_mut(self, &mut tree);
                *lit = lit.with_source_tree(tree);
            }
        }
    }
    impl VisitMut for Strip {
        fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
            body.retain(|stmt| !matches!(stmt, Stmt::Expr(expr) if source_empty(expr)));
            crate::ast_visit::walk_stmts_mut(self, body);
        }

        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            while matches!(expr, Expr::Spelled(_)) {
                let Expr::Spelled(spelled) = std::mem::replace(expr, Expr::Whatever) else {
                    unreachable!("matched above");
                };
                *expr = spelled.into_plain();
            }
            match expr {
                Expr::Literal(literal) => {
                    if let Some(lit) = literal.as_regex() {
                        let mut lit = lit.clone();
                        self.regex_lit(&mut lit);
                        *literal = crate::ast::Literal::regex_lit(lit);
                    } else {
                        self.regex_value(literal);
                    }
                }
                Expr::MatchRegex(value)
                | Expr::RegexLiteral { value, .. }
                | Expr::MatchRegexTree { value, .. }
                | Expr::MatchRegexDynamicAdverbs { value, .. } => self.regex_lit(value),
                _ => {}
            }
            crate::ast_visit::walk_expr_mut(self, expr);
            // `@(;)`: with its empty statements gone, the sequence is the
            // empty list, not the `Nil` of an empty block.
            if let Expr::Contextualizer { inner, .. } = expr
                && crate::parser::context_statements(inner).is_some_and(<[Stmt]>::is_empty)
            {
                **inner = Expr::ArrayLiteral(Vec::new());
            }
        }
    }
    Strip.visit_stmts_mut(stmts);
}

/// [`finish_unit`] for a declaration composed at parse time out of the unit
/// it stands in (`Interpreter::compose_parse_time_package`): the operator
/// routines the scopes around it declare are visible to its code (#20165).
// Cost: O(n + k), n = size of the declaration, k = operator routines.
pub fn finish_composed_unit(
    stmts: Vec<Stmt>,
    operators: &[String],
) -> Result<Vec<Stmt>, ParseFailure> {
    finish_unit_in(&lower_scope(operators), stmts).map_err(refusal)
}

/// A refusal of the finalization as the frontend reports it. An error that
/// already carries an exception is the unit's own compile-time failure (a
/// deferred `X::Obsolete`, which rakudo throws while compiling), not a gap in
/// the conversion, and passes through unchanged.
fn refusal(err: ParseFailure) -> ParseFailure {
    // So does one whose message names its exception: the text of a heredoc or of
    // an `s///` replacement is read here.
    let names_exception = ["X::", "Confused. "]
        .iter()
        .any(|start| err.message.starts_with(start));
    if err.exception.is_some() || names_exception {
        return err;
    }
    ParseFailure::new(format!(
        "MUTSU_RAKUAST: this compilation unit does not round-trip through RakuAST: {}",
        err.message
    ))
}

/// [`finish_unit`] in the name scope `names`: the origins come off the tree
/// in place, with no copy of it.
// Cost: O(n), n = size of the unit.
pub fn finish_unit_in(names: &NameScope, stmts: Vec<Stmt>) -> Result<Vec<Stmt>, ParseFailure> {
    let mut stmts = stmts;
    // A slang's overrides of core actions see the parsed unit before it is
    // finalized (ADR-15762 slice 3).
    super::slang_bridge::apply_action_overrides(&mut stmts)?;
    // Before the blocks' slurpies are written out: a routine ahead of a block's
    // first read takes its own.
    crate::ast::stray_placeholders::mark_outer_args(&mut stmts);
    crate::ast::block_slurpies::declare(&mut stmts);
    // The unit's own statement list has closed: its statements are finalized
    // in source order, each with the lists nested in it (ADR-15760 §7.2 (b),
    // Amendment 3). The finalization also qualifies the type names of each
    // statement (ADR-15760 §7.2 (d)).
    let mut unit = super::finalize::UnitFinalizer::begin(names, &stmts);
    for stmt in stmts.iter_mut() {
        unit.commit(stmt);
    }
    if let Err(refused) = unit.finish(&mut stmts) {
        crate::parser::unit_prefix::put(stmts, true);
        return Err(refused);
    }
    super::body_imports::declare(&mut stmts);
    crate::ast::decl_tail::split_constants(&mut stmts);
    crate::parser::forward_code_vars::hoist_nested(&mut stmts);
    crate::rakuast::pattern_declarations::lower_program(&mut stmts);
    crate::parser::later_vars::declare_early(&mut stmts);
    crate::rakuast::inline_block_var::lower_program(&mut stmts);
    crate::parser::p6_frame_state::lower_program(&mut stmts);
    crate::ast::method_sub_form::lower_program(&mut stmts);
    Ok(stmts)
}

/// [`finish_unit`] for an `EVAL` string, whose bare names may be declared
/// by the scope that called it: `names` holds those names and the operator
/// routines the calling scope makes visible. The caller keeps `stmts` to
/// report a refusal against.
// Cost: O(n), n = size of the unit.
pub fn finish_eval_unit(stmts: &[Stmt], names: NameScope) -> Result<Vec<Stmt>, ParseFailure> {
    crate::ast::stray_placeholders::refuse_stray_placeholder(stmts)?;
    finish_unit_in(&names, stmts.to_vec()).map_err(refusal)
}

/// The scope an `EVAL` string's calling scope makes: the names it declares,
/// and the operator routines it makes visible.
// Cost: O(n), n = number of caller names and operators.
pub fn eval_scope(
    world: std::sync::Arc<crate::scope::CallerWorld>,
    types: Vec<String>,
    terms: Vec<String>,
    operators: &[String],
) -> crate::scope::NameScope {
    let constants = terms
        .iter()
        .filter(|name| crate::parser::names_math_constant(name))
        .cloned()
        .collect();
    crate::scope::NameScope::default()
        .with_caller_constants(constants)
        .with_caller_names(types, terms, is_setting_term)
        .with_caller_world(world)
        .with_caller_operators(operators)
}

/// Whether `name` is a setting term (`Less`, `PromiseStatus::Kept`), which
/// keeps its setting classification even where a calling scope declares it.
// Cost: O(k), k = length of `name`.
pub fn is_setting_term(name: &str) -> bool {
    super::core_term_names::kind(name).is_some()
}

/// The scope a `Str.AST` runs in: the terms its calling scope declares, and the
/// type names that `is NAME` traits in its source may name.
// Cost: O(n), n = number of caller names.
pub fn str_ast_scope(terms: Vec<String>, trait_types: Vec<String>) -> crate::scope::NameScope {
    crate::scope::NameScope::default()
        .with_caller_names(Vec::new(), terms, |n| {
            super::core_term_names::kind(n).is_some()
        })
        .with_caller_trait_types(trait_types)
}

/// The scope a lowered `EVAL($ast)` runs in: the operator routines its calling
/// scope declares.
// Cost: O(n), n = number of operator names.
pub fn lower_scope(operators: &[String]) -> crate::scope::NameScope {
    crate::scope::NameScope::default().with_caller_operators(operators)
}
