//! Compile-time lowering of a regex literal's interpolating double-quoted
//! atoms (`/"x @a[0]"/`) to qq thunks — see [`crate::regex_qq_atoms`].

use super::*;
use crate::meta_ns::MetaNs;
use crate::value::StmtConstantExt;
use crate::value::ValueView;

/// A `"..."` atom of a pattern that is lowered to a thunk.
pub(super) struct QqAtom {
    body: String,
    /// The variables the pattern declares, and the parameters of its rule, that
    /// `body` may name: the thunk takes their values of the match in progress
    /// as parameters.
    declared: Vec<String>,
}

/// The atoms of `pattern`, the body of a rule with the parameters `params`,
/// that are lowered to thunks.
// Cost: O(n) plus the parse of the pattern's `:my` clauses, n = its length.
fn qq_atoms(pattern: &str, params: &[String]) -> Vec<QqAtom> {
    let bodies = crate::regex_qq_atoms::thunk_bodies(pattern);
    if bodies.is_empty() {
        return Vec::new();
    }
    let mut variables = super::subst_thunk::PatternVariables::default();
    for clause in crate::regex_qq_atoms::declaration_clauses(pattern) {
        if let Ok((stmts, _)) = crate::parse_dispatch::parse_fragment(&clause) {
            variables.add_clause(&stmts);
        }
    }
    bodies
        .into_iter()
        .map(|body| {
            let named =
                |name: &&String| body.contains(name.trim_start_matches(['@', '%', '&', '\\']));
            let mut declared: Vec<String> = variables.names.iter().filter(named).cloned().collect();
            for param in params {
                let param = param.trim_start_matches(':');
                // A dynamic parameter is read as any dynamic variable is.
                let lexical = param
                    .trim_start_matches(['@', '%', '&'])
                    .starts_with(|c: char| c.is_alphabetic() || c == '_' || c == '\\');
                let param = param.to_string();
                if lexical && param != "_" && named(&&param) && !declared.contains(&param) {
                    declared.push(param);
                }
            }
            QqAtom { body, declared }
        })
        .collect()
}

impl Compiler {
    /// Load a constant from the AST (an [`Expr::Literal`] or an
    /// [`Expr::Host`]): `Nil` and the two `Bool`s have their own ops, every
    /// other value goes through [`Self::compile_literal_constant`].
    #[inline(never)]
    pub(super) fn compile_constant_value(&mut self, v: &Value) {
        match v.view() {
            ValueView::Nil => {
                self.code.emit(OpCode::LoadNil);
            }
            ValueView::Bool(true) => {
                self.code.emit(OpCode::LoadTrue);
            }
            ValueView::Bool(false) => {
                self.code.emit(OpCode::LoadFalse);
            }
            _ => self.compile_literal_constant(v),
        }
    }

    /// Load a non-`Nil`/`Bool` literal. A code-bearing regex literal is a
    /// closure over the scope it is written in, so it loads through
    /// `LoadRegexClosure` instead of a plain constant — see that op's doc
    /// comment. Kept out of line: `compile_expr` recurses deeply, and every
    /// local here would otherwise widen each of its frames.
    #[inline(never)]
    pub(super) fn compile_literal_constant(&mut self, v: &Value) {
        let topic = self.regex_literal_topic_capture(v);
        self.compile_literal_constant_with_topic(v, topic);
    }

    #[inline(never)]
    pub(super) fn compile_literal_constant_with_topic(&mut self, v: &Value, topic: Option<u32>) {
        let idx = self.code.add_constant(v.clone());
        let mut captures = self.regex_literal_closure_captures(v);
        if let Some(captures) = &captures {
            self.note_regex_lexsubs(captures);
        }
        let qq_thunks = self.compile_regex_qq_thunks(v);
        if !qq_thunks.is_empty() {
            captures.get_or_insert_with(Vec::new).extend(qq_thunks);
        }
        // A regex is a code object, so every evaluation of its literal is a
        // distinct value (`===`, `.WHICH`, `set_name`): it always loads
        // through `LoadRegexClosure`, which mints a fresh payload, never as
        // the shared constant.
        let is_regex = matches!(
            v.view(),
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
        );
        if is_regex || captures.is_some() || topic.is_some() {
            self.code.emit(OpCode::LoadRegexClosure {
                const_idx: idx,
                topic,
                captures: std::sync::Arc::new(captures.unwrap_or_default()),
            });
        } else {
            self.code.emit(OpCode::LoadConst(idx));
        }
    }

    /// Compile one closure per interpolating `"..."` atom of the regex
    /// literal `v`, each into a fresh local, and return the capture entries
    /// (`MetaNs::RegexQq` key, local slot) that put them on the regex value's
    /// scope. Empty when the literal has no such atom.
    ///
    /// The body goes through the one qq-string interpolation parser
    /// (`parse_dispatch::parse_qq_interpolation`) and is compiled as an
    /// ordinary block, so its variables, subscripts, method calls and
    /// embedded blocks resolve in the literal's defining scope exactly as the
    /// same `"..."` would outside a regex.
    pub(super) fn compile_regex_qq_thunks(&mut self, v: &Value) -> Vec<(Symbol, u32)> {
        self.compile_qq_thunk_bodies(Self::regex_qq_thunk_bodies(v))
    }

    /// [`Compiler::compile_regex_qq_thunks`] for a pattern that is not a
    /// regex value: the raw source text of an `s///` / `S///` pattern.
    /// The `my regex`es of the scopes around it that it calls come with them.
    /// `None` when it has neither.
    pub(super) fn compile_pattern_qq_thunks(
        &mut self,
        pattern: &str,
    ) -> Option<std::sync::Arc<Vec<(Symbol, u32)>>> {
        let mut captures = self.compile_qq_thunk_bodies(qq_atoms(pattern, &[]));
        let rules = self.regex_rule_captures(pattern);
        self.note_regex_lexsubs(&rules);
        captures.extend(rules);
        (!captures.is_empty()).then(|| std::sync::Arc::new(captures))
    }

    fn compile_qq_thunk_bodies(&mut self, atoms: Vec<QqAtom>) -> Vec<(Symbol, u32)> {
        let mut captures = Vec::new();
        for atom in atoms {
            let Some(thunk) = Self::regex_qq_thunk_expr(&atom) else {
                continue;
            };
            let name = format!("__mutsu_regex_qq_{}", self.code.locals.len());
            let slot = self.alloc_fresh_local(&name);
            self.compile_expr(&thunk);
            self.code.emit(OpCode::SetLocal(slot));
            captures.push((MetaNs::RegexQq.key(Symbol::intern(&atom.body)), slot));
        }
        captures
    }

    /// The closure a `"..."` atom's `body` lowers to: the body read as a qq
    /// string, as a block over the topic, `$/` when it reads a numbered
    /// capture, and the variables of the pattern it names. `None` when the body interpolates nothing.
    pub(super) fn regex_qq_thunk_expr(atom: &QqAtom) -> Option<Expr> {
        let body = atom.body.as_str();
        let mut expr = crate::parse_dispatch::parse_qq_interpolation(body).ok()?;
        if matches!(expr, Expr::Literal(_)) {
            return None;
        }
        // The body is parsed here, not by the unit's parse, so no lowering
        // pass has taken the parse marks (a late-classified bareword, `{ Q }`)
        // off it: the compiler accepts none.
        crate::ast::spelled::strip_parse_marks(&mut expr);
        let positional = crate::regex_qq_atoms::body_reads_positional_capture(body);
        if !positional && atom.declared.is_empty() {
            return Some(Expr::AnonSub {
                body: vec![Stmt::Expr(expr)],
                is_rw: false,
                is_raw: false,
                is_block: true,
                doc: Default::default(),
            });
        }
        let mut params = vec!["_".to_string()];
        if positional {
            params.push("/".to_string());
        }
        params.extend(atom.declared.iter().cloned());
        // A parameter without a definition is a container, as the variables of
        // the pattern are.
        let param_defs = if atom.declared.is_empty() {
            params
                .iter()
                .map(|name| crate::ast::ParamDef::blank(name.clone()))
                .collect()
        } else {
            Vec::new()
        };
        Some(Expr::AnonSubParams {
            params,
            param_defs,
            return_type: None,
            body: vec![Stmt::Expr(expr)],
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::Block,
        })
    }

    /// The thunks of a `token`/`rule` declaration's body (the raw
    /// `Stmt::Expr(Expr::Literal(regex))` payload, ADR-0009), compiled into
    /// this frame's locals like a regex literal's: the capture entries to
    /// add to the declaration plan's `regex_captures`.
    pub(super) fn compile_token_decl_qq_thunks(
        &mut self,
        params: &[String],
        body: &[Stmt],
    ) -> Vec<(Symbol, u32)> {
        let bodies = Self::token_decl_qq_thunk_bodies(params, body);
        self.compile_qq_thunk_bodies(bodies)
    }

    /// [`Compiler::compile_token_decl_qq_thunks`] for a declaration with no
    /// frame to compile into (a class or role body): one standalone chunk per
    /// thunk, which registration runs in the declaring scope (see
    /// [`crate::opcode::CompiledTokenDeclPlan::qq_thunk_chunks`]).
    pub(super) fn token_decl_qq_thunk_chunks(
        &self,
        params: &[String],
        body: &[Stmt],
    ) -> Vec<(Symbol, crate::opcode::CompiledDeclExpr)> {
        Self::token_decl_qq_thunk_bodies(params, body)
            .into_iter()
            .filter_map(|atom| {
                let thunk = Self::regex_qq_thunk_expr(&atom)?;
                let key = MetaNs::RegexQq.key(Symbol::intern(&atom.body));
                Some((key, self.compile_decl_expr(&thunk)))
            })
            .collect()
    }

    /// The `"..."` atom bodies of a `token`/`rule` declaration's raw body.
    pub(super) fn token_decl_qq_thunk_bodies(params: &[String], body: &[Stmt]) -> Vec<QqAtom> {
        body.iter()
            .find_map(|stmt| {
                stmt.expr_constant()
                    .map(|value| Self::rule_qq_thunk_bodies(&value, params))
            })
            .unwrap_or_default()
    }

    /// The `"..."` atom bodies of regex literal `v` that
    /// [`Compiler::compile_regex_qq_thunks`] lowers.
    // Cost: O(n), n = the pattern's length.
    pub(super) fn regex_qq_thunk_bodies(v: &Value) -> Vec<QqAtom> {
        // An anonymous `token ($x) { ... }` carries its parameters.
        let params: Vec<String> = v
            .regex_signature()
            .map(|signature| signature.iter().map(|pd| pd.name.clone()).collect())
            .unwrap_or_default();
        Self::rule_qq_thunk_bodies(v, &params)
    }

    /// [`Self::regex_qq_thunk_bodies`] for the body `v` of a rule with the
    /// parameters `params`.
    // Cost: O(n), n = the pattern's length.
    fn rule_qq_thunk_bodies(v: &Value, params: &[String]) -> Vec<QqAtom> {
        let pattern = match v.view() {
            ValueView::Regex(p) => p.as_str().to_string(),
            ValueView::RegexWithAdverbs(a) => a.pattern.as_str().to_string(),
            _ => return Vec::new(),
        };
        qq_atoms(&pattern, params)
    }
}
