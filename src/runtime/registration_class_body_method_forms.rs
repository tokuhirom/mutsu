//! Named phases of `register_class_decl` (ADR-0019 D0): the importable
//! sub-forms a class method can take — the exported operator-method sub and
//! the `our method` / `my method` function-parameter shapes. Pure mechanical
//! extraction from `registration_class_decl.rs` — no behavior change.

use super::*;
use crate::ast::ParamDef;
use crate::symbol::Symbol;

pub(crate) use crate::compile_shared::method_sub_form_params;

/// The body of a method's function form: one with a named invocant
/// (`our method m($s: $x)`) binds `self` to it as well.
// Cost: O(b), b = statements of the body.
pub(super) fn method_sub_form_body(
    param_defs: &[ParamDef],
    body: &[crate::ast::Stmt],
) -> Vec<crate::ast::Stmt> {
    crate::compile_shared::body_with_self(param_defs, body).unwrap_or_else(|| body.to_vec())
}

impl Interpreter {
    /// [`method_sub_form_params`] for a method of the class `class_name`: the
    /// implicit invocant takes an object of that class only. The invocant of a
    /// `Proxy` subclass is left untyped: a check would read the proxy, which
    /// runs its `my method FETCH` again.
    // Cost: O(p + m), p = the method's parameters, m = the class's MRO.
    pub(super) fn class_method_sub_form(
        &self,
        class_name: &str,
        params: &[String],
        param_defs: &[ParamDef],
    ) -> (Vec<String>, Vec<ParamDef>) {
        let (params, mut param_defs) = method_sub_form_params(params, param_defs);
        if let Some(invocant) = param_defs.first_mut()
            && invocant.name == "self"
            && invocant.is_implicit_invocant()
            && invocant.type_constraint.is_none()
            && invocant.type_capture.is_none()
            && !self
                .types
                .class_mro(class_name)
                .contains(&crate::sym!("Proxy"))
        {
            invocant.type_constraint = Some(class_name.to_string());
            // `(A $:: $x, *%_)`: still a method's invocant to introspection.
            invocant.is_invocant = true;
        }
        (params, param_defs)
    }

    /// Register an importable *sub form* for an `is export` operator method.
    ///
    /// Raku exposes `method prefix:<~> is export` (etc.) as a sub whose invocant
    /// becomes the first positional argument and whose body re-dispatches to the
    /// method. `import ClassName` copies it into the importing package so that
    /// `~$obj` / `$obj as $x` resolve to the class's operator overload.
    pub(super) fn register_exported_operator_method_sub(
        &mut self,
        class_name: &str,
        op_name: &str,
        method_param_defs: &[ParamDef],
        tags: Vec<String>,
    ) {
        let mut sub_param_defs: Vec<ParamDef> = Vec::new();
        let mut forward_args: Vec<crate::ast::Expr> = Vec::new();
        // The invocant (`$self:`) turns into the first positional argument, typed
        // to the declaring class so dispatch only fires for that class's values.
        let rest: &[ParamDef] = if method_param_defs.first().is_some_and(|p| p.is_invocant) {
            let mut inv = method_param_defs[0].clone();
            inv.is_invocant = false;
            if inv.type_constraint.is_none() {
                inv.type_constraint = Some(class_name.to_string());
            }
            sub_param_defs.push(inv);
            &method_param_defs[1..]
        } else {
            sub_param_defs.push(ParamDef { spans: Default::default(), trait_host: Default::default(),
                implicit_invocant: true,
                does_target: Default::default(),
                elems_exposed: Default::default(),
                elems_slipped: Default::default(),
                target: Default::default(),
                type_capture: None,
                type_capture_smiley: None,
                name: "self".to_string(),
                default: None,
                multi_invocant: true,
                required: true,
                named: false,
                named_alias: false,
                slurpy: false,
                double_slurpy: false,
                onearg: false,
                sigilless: false,
                type_constraint: Some(class_name.to_string()),
                literal_value: None,
                sub_signature: None,
                where_constraint: None,
                traits: Vec::new(),
                optional_marker: false,
                outer_sub_signature: None,
                code_signature: None,
                is_invocant: false,
                shape_constraints: None,
                block_param: false,
                code: Default::default(),
                trait_args: Vec::new(),
            });
            method_param_defs
        };
        // An explicit `$self:` invocant is the sub's `$self` lexical; a
        // synthesized one is bound under the plain `self` key.
        let invocant_name = if sub_param_defs[0].declares_self_lexical() {
            crate::env::LEX_SELF.to_string()
        } else {
            sub_param_defs[0].name.clone()
        };
        // The method's named parameters become one slurpy hash on the exported
        // sub, forwarded as `|%hash`: the method rebinds and checks them, and an
        // omitted optional one stays omitted (no explicit `Any` is passed).
        let mut named_template: Option<ParamDef> = None;
        for p in rest {
            if p.named && !p.slurpy {
                named_template.get_or_insert_with(|| p.clone());
                continue;
            }
            sub_param_defs.push(p.clone());
            if p.slurpy && p.name.starts_with('%') {
                forward_args.push(crate::ast::Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    expr: Box::new(crate::ast::Expr::HashVar(p.name[1..].to_string())),
                    word: false,
                });
                continue;
            }
            if p.is_plain_capture() || p.is_capture_subsignature() {
                // A method exported as a sub must pass a captured argument
                // list through to the method proto. Expanding the capture at
                // this call preserves both positional and named arguments.
                forward_args.push(crate::ast::Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    expr: Box::new(crate::ast::Expr::BareWord(p.name.clone())),
                    word: false,
                });
            } else if !p.named && !p.slurpy {
                forward_args.push(crate::ast::Expr::Var(p.name.clone()));
            }
        }
        if let Some(mut tpl) = named_template
            && !sub_param_defs.iter().any(|p| p.slurpy && p.name.starts_with('%'))
        {
            tpl.name = "%__fwd_named".to_string();
            tpl.named = false;
            tpl.slurpy = true;
            tpl.required = false;
            tpl.type_constraint = None;
            tpl.default = None;
            tpl.where_constraint = None;
            tpl.traits.clear();
            tpl.trait_args.clear();
            tpl.code = Default::default();
            sub_param_defs.push(tpl);
            forward_args.push(crate::ast::Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr: Box::new(crate::ast::Expr::HashVar("__fwd_named".to_string())),
                word: false,
            });
        }
        // `method m($class = $?CLASS: ...) is export`: the exported sub has no
        // enclosing class to read `$?CLASS` from at call time, so the default
        // names the declaring class directly.
        for p in sub_param_defs.iter_mut() {
            if matches!(&p.default, Some(crate::ast::Expr::Var(n)) if n == "?CLASS") {
                p.default = Some(crate::ast::Expr::BareWord(class_name.to_string()));
                p.code = Default::default();
            }
        }
        let body = vec![Stmt::Expr(crate::ast::Expr::MethodCall {
            target: Box::new(crate::ast::Expr::Var(invocant_name)),
            name: Symbol::intern(op_name),
            args: forward_args,
            modifier: None,
            quoted: true, sugar: false,
        })];
        let params: Vec<String> = sub_param_defs.iter().map(|p| p.name.clone()).collect();
        let mut def = FunctionDef {
            is_cached: false,
            package: Symbol::intern(class_name),
            name: Symbol::intern(op_name),
            params: params.into(),
            param_defs: sub_param_defs.clone().into(),
            body,
            is_test_assertion: false,
            is_hidden_from_backtrace: false,
            is_implementation_detail: false,
            is_rw: false,
            is_raw: false,
            // The importable function form still reports as a Method in Raku
            // (`&greet.WHAT` is Method), even though it is stored in the
            // function registry so `import` can expose it as a callable.
            // Keeping that identity also lets a same-named plain `sub` in the
            // class body coexist with this synthetic export candidate.
            declarator: crate::ast::RoutineDeclarator::Method,
            empty_sig: false,
            is_stub: false,
            return_type: None,
            is_default: false,
            deprecated_message: None,
            op_prec: None,
            source_file: self.current_source_file(),
            source_line: None,
            decl_order: crate::runtime::resolution::next_decl_order(),
            scope_depth: 0,
            parse_order: None,
            compiled: Default::default(),
            dispatchee_host: Default::default(),
            body_fp_cache: std::sync::OnceLock::new(),
            captured_readonly_host: Default::default(),
            body_facts_cache: std::sync::OnceLock::new(),
            routine_host: Default::default(),
        };
        // The forwarding body is compiled once here, so a call of the exported
        // sub runs bytecode instead of recompiling the AST (#14572).
        let compiled = self.otf_compile_function_def_in_sets(&def, &[]);
        def.compiled = crate::ast::host_slot::HostSlot::new(std::sync::Arc::new(crate::compiled_lazy::RoutineBody::plain(
            crate::compiled_lazy::LazyFn::owned(compiled),
        )));
        // Register as a typed multi candidate under the class package, mirroring
        // the `multi sub` registration keys so `import` copies it and operator
        // dispatch type-checks the invocant.
        let is_positional = |p: &ParamDef| {
            !p.named && (!p.slurpy || p.name == "_capture") && !p.is_capture_subsignature()
        };
        let arity = sub_param_defs.iter().filter(|p| is_positional(p)).count();
        let type_sig: Vec<&str> = sub_param_defs
            .iter()
            .filter(|p| is_positional(p))
            .map(|p| p.type_constraint.as_deref().unwrap_or("Any"))
            .collect();
        let arc = std::sync::Arc::new(def);
        // A routine a cached unit deferred under the same base name (an
        // imported `multi sub bar` beside this `method bar is export`)
        // registers first, as in source order: ADR-21203 materializes before
        // a write to the family (#21652).
        self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
            crate::qualified::qualified_text(class_name, op_name),
        ));
        if type_sig.iter().any(|t| *t != "Any") {
            let typed_fq = format!(
                "{}::{}/{}:{}",
                class_name,
                op_name,
                arity,
                type_sig.join(",")
            );
            self.types.routines_mut()
                .functions_mut()
                .entry(Symbol::intern(&typed_fq))
                .or_insert_with(|| arc.clone());
        }
        let fq = format!("{}::{}/{}", class_name, op_name, arity);
        self.types.routines_mut()
            .functions_mut()
            .entry(Symbol::intern(&fq))
            .or_insert(arc);
        // `is export` reaches every package around the declaration (#24161). A
        // module being loaded gets its exports by `register_exported_sub`.
        if self.module.module_load_stack.is_empty() {
            let around = self.current_package();
            let mut inner = class_name;
            while let Some((outer, _)) = inner.rsplit_once("::") {
                let encloses = around
                    .strip_prefix(outer)
                    .is_some_and(|rest| rest.is_empty() || rest.starts_with("::"));
                if encloses {
                    self.export_nested_sub_into(outer, class_name, op_name, &tags);
                }
                inner = outer;
            }
        }
        self.register_exported_sub(class_name.to_string(), op_name.to_string(), tags);
    }
}
