//! The synthesized-callable idiom the supply machinery uses to hand a native
//! operation to code that only knows how to call a `Callable`: an empty-env
//! `SubData` whose body is a single `MethodCall` on a literal internal
//! instance (`__ScheduledTapPump`, `__SupplyCollector`,
//! `__SupplyQuitForwarder`, `__SupplyDerive`). Every delivery path — tap
//! callbacks, `done`/`quit` handlers, close callbacks — dispatches it
//! uniformly through `call_sub_value`, which is why it is a real callable
//! rather than a marker value that each path would have to special-case.

use crate::runtime::*;
use crate::symbol::Symbol;

/// The captured-env name the shim's body reads its instance from.
const SHIM_INSTANCE: &str = "native_shim_instance";

/// Build the shim: `-> |v { instance.method_name(|v) }` when `has_param`,
/// otherwise `{ instance.method_name() }`.
pub(in crate::runtime) fn native_method_shim(
    instance: Value,
    method_name: &str,
    has_param: bool,
) -> Value {
    let (params, param_defs, call_args) = if has_param {
        (
            vec!["v".to_string()],
            vec![crate::ast::ParamDef { spans: Default::default(), trait_host: Default::default(),
                implicit_invocant: Default::default(),
                does_target: Default::default(),
                elems_exposed: Default::default(),
                elems_slipped: Default::default(),
                target: Default::default(),
                type_capture: None,
                type_capture_smiley: None,
                name: "v".to_string(),
                default: None,
                multi_invocant: true,
                required: false,
                named: false,
                named_alias: false,
                slurpy: true,
                double_slurpy: false,
                onearg: false,
                sigilless: true,
                type_constraint: None,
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
            }],
            // What arrived goes on as it is, as rakudo's `-> \value`
            // forwarders pass it: a List stays a list, which a `flat` further
            // down flattens, and an item (`$(1, 2)`) stays an item. A capture
            // holds the value only; a `\v` would take the name of the variable
            // that a call further out was given.
            vec![crate::ast::Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                word: false,
                expr: Box::new(crate::ast::Expr::BareWord("v".to_string())),
            }],
        )
    } else {
        (Vec::new(), Vec::new(), Vec::new())
    };
    // The instance rides in the shim's captured env, not in the body, so the
    // body is the same for every shim of one `(method_name, has_param)` and is
    // compiled once (`synthesized_closure_code`).
    let body = vec![crate::ast::Stmt::Expr(crate::ast::Expr::MethodCall {
        target: Box::new(crate::ast::Expr::Var(SHIM_INSTANCE.to_string())),
        name: Symbol::intern(method_name),
        args: call_args,
        modifier: None,
        quoted: false, sugar: false,
    })];
    let (code, fns) = crate::runtime::synthesized_closure_code(
        &format!("shim:{method_name}:{has_param}"),
        &params,
        &param_defs,
        &body,
    );
    let mut env = Env::new();
    env.insert(SHIM_INSTANCE.to_string(), instance);
    Value::sub_value(crate::gc::Gc::new(crate::value::SubData {
        fixtures: None,
        package: crate::sym!("GLOBAL"),
        name: crate::sym!(""),
        params: std::sync::Arc::new(params),
        param_defs: std::sync::Arc::new(param_defs),
        body: std::sync::Arc::new(body),
        is_rw: false,
        is_raw: false,
        env,
        assumed_positional: Vec::new(),
        assumed_named: ValueMap::default(),
        id: crate::value::next_instance_id(),
        is_direct_code: false,
        is_rebuilt: false,
        loop_label: None,
        empty_sig: false,
        is_bare_block: true,
        compiled_code: Some(code),
        compiled_fns: Some(fns),
        compiled_routine: None,
        is_decl_expr_thunk: false,
        source_line: None,
        source_file: None,
        owned_captures: Vec::new(),
        authoritative_captures: Vec::new(),
        own_cell_captures: Vec::new(),
        upvalues: Vec::new(),
        captured_fatal_mode: false,
        param_name_syms_cache: std::sync::OnceLock::new(),
        _state_scope_guard: None,
        captured_readonly: None,
        routine_cell: Default::default(),
        routine_ctx: Default::default(),
    }))
}

/// Whether `callable` is a shim [`native_method_shim`] built for `method_name`.
// Cost: O(1).
pub(in crate::runtime) fn is_native_method_shim(callable: &Value, method_name: &str) -> bool {
    callable.as_sub().is_some_and(|data| {
        data.env.contains_key(SHIM_INSTANCE)
            && matches!(
                data.body.as_slice(),
                [crate::ast::Stmt::Expr(crate::ast::Expr::MethodCall { name, .. })]
                    if name.as_str() == method_name
            )
    })
}
