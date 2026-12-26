//! The write-through `Proxy` that `substr-rw` / `subbuf-rw` hand back outside
//! an assignment, so a bound `my $r := substr-rw($s, 1, 1); $r = "Y"` (or the
//! `subbuf-rw` counterpart on a `Buf`) splices into its source.
use super::*;
use crate::ast::{AssignOp, Expr, ParamDef, Stmt};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// Name of the hidden lexical holding the window length.
const LEN_VAR: &str = "__mutsu_sub_rw_len";
/// Name of the STORE closure's value parameter.
const STORE_VALUE_VAR: &str = "__mutsu_sub_rw_store_value";
/// Name of the hidden lexical holding the string `substr-rw` was called on.
const WHOLE_VAR: &str = "__mutsu_sub_rw_whole";
/// Name of the hidden lexical holding where the window ends in that string.
const END_VAR: &str = "__mutsu_sub_rw_end";
/// Names of the hidden lexicals holding the window start and the target value.
const START_VAR: &str = "__mutsu_sub_rw_start";
const TARGET_VAR: &str = "__mutsu_sub_rw_target";

fn plain_param(name: &str) -> ParamDef {
    ParamDef { spans: Default::default(), trait_host: Default::default(),
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: name.to_string(),
        default: None,
        multi_invocant: false,
        required: false,
        named: false,
        named_alias: false,
        slurpy: false,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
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
    }
}

impl Interpreter {
    /// Create a Proxy for `substr-rw` binding over the source variable's shared
    /// cell, which the VM hands over: FETCH returns the current window of the
    /// cell's string; STORE puts the value in the place of the window of the
    /// string `substr-rw` was called on. Like rakudo's, the window keeps its
    /// length: after `$r = "ZZ"` a later `$r = "W"` replaces both chars
    /// (#9216), and `$r` still reads as many chars as were asked for.
    // Cost: O(n), n = chars of the variable's string (the window is resolved
    // against it once).
    pub(crate) fn make_substr_rw_proxy(
        &mut self,
        cell: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let target = cell.deref_container();
        let str_len = crate::builtins::grapheme_index::with_str_index(&target, |_, idx| idx.len());
        let args = args.iter().map(Value::deref_container).collect();
        let args = self.substr_rw_positions(&target, args)?;
        let (start, end) = self.resolve_substr_rw_range(&args, str_len)?;
        // The window is as long as it was asked for, past the string's end too.
        let asked = args.get(1).and_then(|want| match want.view() {
            ValueView::Int(chars) => usize::try_from(chars).ok(),
            _ => None,
        });
        let len = (end - start).max(asked.unwrap_or(0));
        Ok(self.make_sub_rw_proxy("substr", "substr-rw", cell, start, len, Some((target, end))))
    }


    /// Create a Proxy for `subbuf-rw` binding (`my $r := $b.subbuf-rw(1, 2)`,
    /// `my $r := subbuf-rw($b, 1, 2)`). The Proxy closes over the buffer
    /// object itself, as rakudo's does over `self`: `subbuf-rw`'s STORE
    /// splices through the buffer's shared storage node, so every alias of the
    /// buffer sees it. Unlike `substr-rw`, rakudo's `subbuf-rw` Proxy keeps its
    /// original window after a STORE, and so does this one.
    // Cost: O(1) beyond resolving the window against the buffer's length.
    /// `from_coercion` is the coercion rakudo applies to `$from`: `Numeric`
    /// for the method, `Int` for the routine.
    pub(crate) fn make_subbuf_rw_proxy(
        &mut self,
        buf: Value,
        args: &[Value],
        from_coercion: &str,
    ) -> Result<Value, RuntimeError> {
        let elems = match buf.view() {
            ValueView::Instance { attributes, .. } => {
                crate::value::value_buf::buf_elems_or_empty(&attributes).len()
            }
            _ => 0,
        };
        check_subbuf_rw_from(args.first(), from_coercion)?;
        // A `Callable` end is an index into the buffer (`subbuf`'s `&End`),
        // not `substr`'s length.
        let resolved = self.resolve_subbuf_callable_args(&buf, args);
        let args = resolved.as_deref().unwrap_or(args);
        let (start, end) = self.resolve_substr_rw_range(args, elems)?;
        Ok(self.make_sub_rw_proxy(
            "subbuf",
            "subbuf-rw",
            buf,
            start,
            end - start,
            None,
        ))
    }

    /// The shared FETCH/STORE pair: FETCH is `TARGET.<read>(START, LEN)`,
    /// STORE is the `<rw>(TARGET, START, LEN) = v` lvalue assignment. With
    /// `whole`, the string `substr-rw` was called on and the window's end in it, STORE instead puts the
    /// value between what that string had before and after the window.
    ///
    /// The bodies name the target, the window start and the length as
    /// captured lexicals, never as literals, so one body per `(read_method,
    /// rw_routine)` serves every Proxy and is compiled once
    /// (`synthesized_closure_code`): neither closure runs through the
    /// tree-walk carrier. The target is the source variable's shared cell (or
    /// the buffer itself), captured, so no closure names a variable of the
    /// caller's live scope.
    fn make_sub_rw_proxy(
        &mut self,
        read_method: &str,
        rw_routine: &str,
        target: Value,
        start: usize,
        len: usize,
        whole: Option<(Value, usize)>,
    ) -> Value {
        let mut env = crate::env::Env::new();
        env.insert(LEN_VAR.to_string(), Value::int(len as i64));
        env.insert(START_VAR.to_string(), Value::int(start as i64));
        env.insert(TARGET_VAR.to_string(), target);
        let keeps_whole = whole.is_some();
        if let Some((whole, end)) = whole {
            env.insert(WHOLE_VAR.to_string(), whole);
            env.insert(END_VAR.to_string(), Value::int(end as i64));
        }
        let target_expr = || Expr::Var(TARGET_VAR.to_string());
        let window = || {
            vec![
                Expr::Var(START_VAR.to_string()),
                Expr::Var(LEN_VAR.to_string()),
            ]
        };

        let fetch_body = vec![Stmt::Expr(Expr::MethodCall {
            target: Box::new(target_expr()),
            name: Symbol::intern(read_method),
            args: window(),
            modifier: None,
            quoted: false, sugar: false,
        })];
        let fetcher = sub_rw_closure(
            &format!("sub-rw:fetch:{read_method}"),
            "__sub_rw_fetch",
            (vec!["$".to_string()], vec![plain_param("$")]),
            fetch_body,
            env.clone(),
        );

        let store_body = if keeps_whole {
            let part = |args: Vec<Expr>| Expr::MethodCall {
                target: Box::new(Expr::Var(WHOLE_VAR.to_string())),
                name: crate::sym!("substr"),
                args,
                modifier: None,
                quoted: false, sugar: false,
            };
            let infix = |left: Expr, op: TokenKind, right: Expr| Expr::Binary {
                left: Box::new(left),
                op,
                right: Box::new(right),
                form: Default::default(),
            };
            let var = |name: &str| Expr::Var(name.to_string());
            let before = part(vec![Expr::Literal(crate::ast::Literal::int(0)), var(START_VAR)]);
            let after = part(vec![var(END_VAR)]);
            vec![Stmt::Assign {
                name: TARGET_VAR.to_string(),
                expr: infix(
                    infix(before, TokenKind::Tilde, var(STORE_VALUE_VAR)),
                    TokenKind::Tilde,
                    after,
                ),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            }]
        } else {
            vec![Stmt::Expr(crate::lvalue_call::assign_named_sub(
                rw_routine.to_string(),
                [vec![target_expr()], window()].concat(),
                Expr::Var(STORE_VALUE_VAR.to_string()),
            ))]
        };
        let storer = sub_rw_closure(
            &format!("sub-rw:store:{rw_routine}"),
            "__sub_rw_store",
            (
                vec!["$".to_string(), STORE_VALUE_VAR.to_string()],
                vec![plain_param("$"), plain_param(STORE_VALUE_VAR)],
            ),
            store_body,
            env,
        );

        Value::proxy_parts(fetcher, storer, None, false)
    }

}

/// Refuse a `Callable` `subbuf-rw` start: rakudo coerces `$from` (the
/// method with `.Numeric`, the routine with `.Int`), which has no
/// candidate for one, unlike `subbuf`'s `&From` (#20726).
// Cost: O(1).
pub(crate) fn check_subbuf_rw_from(
    from: Option<&Value>,
    from_coercion: &str,
) -> Result<(), RuntimeError> {
    let Some(from) = from else {
        return Ok(());
    };
    let from = from.deref_container();
    if matches!(
        from.view(),
        ValueView::Whatever
            | ValueView::HyperWhatever
            | ValueView::Sub(_)
            | ValueView::WeakSub(_)
            | ValueView::Routine { .. }
    ) {
        return Err(crate::runtime::mu_coercion_no_match_error(
            from_coercion,
            crate::runtime::value_type_name(&from),
        ));
    }
    Ok(())
}

/// One of the Proxy's two closures: the shared compiled chunk for `key`
/// over the Proxy's own captured `env`.
// Cost: O(1) after the first request for `key`.
fn sub_rw_closure(
    key: &str,
    name: &str,
    (params, param_defs): (Vec<String>, Vec<ParamDef>),
    body: Vec<Stmt>,
    env: crate::env::Env,
) -> Value {
    let chunk = crate::runtime::synthesized_closure_code(key, &params, &param_defs, &body);
    Value::make_sub_compiled(Symbol::intern(name), params, param_defs, body, env, chunk)
}
