//! The named arguments of a rule call that no parameter takes.
//!
//! A rule is a method: every one has an implicit `*%_`, so a call may pass
//! names its signature does not declare, and its code reads them in `%_`.

use std::borrow::Cow;

use super::super::*;
use crate::ast::{ParamDef, Stmt};
use crate::value::StmtConstantExt;

/// Whether `pd` is a slurpy hash.
// Cost: O(1).
pub(in crate::runtime) fn is_slurpy_hash(pd: &ParamDef) -> bool {
    pd.slurpy && pd.name.starts_with('%')
}

/// Whether the code `text` of a rule names `%_`.
// Cost: O(s), s = the length of the text.
fn names_args_hash(text: &str) -> bool {
    text.match_indices("%_").any(|(at, name)| {
        !text[at + name.len()..].starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-'))
    })
}

/// The parameters of a rule with this `body`: a body that reads `%_` declares
/// the slurpy that is implicit in every other one.
// Cost: O(p + s), p = the parameters, s = the length of the body.
pub(in crate::runtime) fn with_args_hash(param_defs: &[ParamDef], body: &[Stmt]) -> Vec<ParamDef> {
    let mut params = param_defs.to_vec();
    let reads = body.iter().any(|stmt| {
        stmt.expr_or_return_constant()
            .is_some_and(|value| match value.view() {
                ValueView::Regex(pattern) => names_args_hash(&pattern),
                ValueView::RegexWithAdverbs(regex) => names_args_hash(&regex.pattern),
                _ => false,
            })
    });
    if reads && !params.iter().any(is_slurpy_hash) {
        params.push(crate::runtime::implicit_named_slurpy_param());
    }
    params
}

/// Whether a parameter of `param_defs` other than a slurpy takes the name `key`.
// Cost: O(p), p = the parameters.
fn is_declared(param_defs: &[ParamDef], key: &str) -> bool {
    param_defs
        .iter()
        .any(|pd| pd.named && !pd.slurpy && pd.answers_named_key(key))
}

/// `args` without the names that no parameter of a rule takes.
// Cost: O(a * p), a = the arguments, p = the parameters.
pub(in crate::runtime) fn accepted_args<'a>(param_defs: &[ParamDef], args: &'a [Value]) -> Cow<'a, [Value]> {
    let is_stray = |arg: &Value| {
        matches!(arg.view(), ValueView::Pair(key, _) if !is_declared(param_defs, key))
    };
    if param_defs.iter().any(is_slurpy_hash) || !args.iter().any(is_stray) {
        return Cow::Borrowed(args);
    }
    Cow::Owned(args.iter().filter(|arg| !is_stray(arg)).cloned().collect())
}

/// The error of a call that passes more positional `args` than a rule takes.
/// The invocant counts as an argument.
// Cost: O(a + p), a = the arguments, p = the parameters.
fn refuse_extra_positionals(
    param_defs: &[ParamDef],
    args: &[Value],
) -> Result<(), RuntimeError> {
    let passed = args
        .iter()
        .filter(|arg| !arg.unwrap_varref().is_string_pair_value())
        .count();
    let mut positional = param_defs
        .iter()
        .filter(|pd| !pd.named && !pd.is_invocant && !is_slurpy_hash(pd));
    let most = positional.clone().count();
    if passed <= most || positional.any(|pd| pd.slurpy || pd.double_slurpy) {
        return Ok(());
    }
    let least = param_defs
        .iter()
        .filter(|pd| !pd.named && !pd.is_invocant && !is_slurpy_hash(pd))
        .filter(|pd| pd.default.is_none() && !pd.optional_marker)
        .count();
    Err(RuntimeError::new(
        crate::runtime::types::arity_message::too_many_positionals(least + 1, most + 1, passed + 1),
    ))
}

impl Interpreter {
    /// Refuse a call that passes more positional `args` than the rule `def`
    /// takes. A candidate (`p:sym<a>`) is called by its `proto token p`, whose
    /// signature is the one the arguments are for.
    // Cost: O(a + p), a = the arguments, p = the parameters; a candidate looks
    // its proto up along the MRO.
    pub(in crate::runtime) fn refuse_extra_rule_positionals(
        &self,
        def: &FunctionDef,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if args.is_empty() {
            return Ok(());
        }
        let proto = def.name.as_str().split_once(":sym").and_then(|(name, _)| {
            self.proto_token_params_in_pkg(name, def.package)
        });
        refuse_extra_positionals(proto.as_deref().unwrap_or(&def.param_defs), args)
    }
}

/// What the slurpy hash of `param_defs` binds from `args`, if there is one.
// Cost: O(a * p), a = the arguments, p = the parameters.
pub(in crate::runtime) fn slurpy_hash_binding(
    param_defs: &[ParamDef],
    args: &[Value],
) -> Option<(String, Value)> {
    let slurpy = param_defs.iter().find(|pd| is_slurpy_hash(pd))?;
    let mut rest = ValueMap::default();
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view()
            && !is_declared(param_defs, key)
        {
            rest.insert(key.clone(), value.clone());
        }
    }
    Some((slurpy.name.clone(), Value::hash_bare_values(rest)))
}

/// The regex `value` of a rule with the parameters `param_defs`, matched as a
/// value (`$x ~~ &rule`): its slurpy hash, if it has one, is empty.
// Cost: O(p), p = the parameters; O(l) more with a slurpy hash, l = the
// lexicals the regex closes over.
pub(in crate::runtime) fn with_empty_slurpy_hash(param_defs: &[ParamDef], value: Value) -> Value {
    let (Some((name, empty)), ValueView::Regex(pattern)) =
        (slurpy_hash_binding(param_defs, &[]), value.view())
    else {
        return value;
    };
    let mut scope = value
        .regex_closure_scope()
        .map_or_else(ValueMap::default, |scope| ValueMap::clone(&scope));
    scope.insert(name, empty);
    Value::regex_closure(
        std::sync::Arc::new(pattern.to_string()),
        Some(std::sync::Arc::new(scope)),
        value.regex_signature(),
        None,
        value.regex_captured_topic(),
        value.regex_declared_source_arc(),
    )
}
