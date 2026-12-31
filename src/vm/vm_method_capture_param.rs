//! A trailing `|c` parameter on the method fast binder (ADR-23784 step 6).
//!
//! A method that hands its arguments on (`method new(|c) { self.bless(|c) }`)
//! took the general binder for every call. `|c` holds the arguments left over,
//! each positional or named one that is a variable as that variable's own
//! container, so `c[0] = 5` and a forward to an `is rw` parameter reach the
//! caller. That is the container transport of a sigilless `\x`
//! (`vm_method_container_params`), applied to every argument left: the gate
//! classifies them, the promotion rewrites them in place while the caller's
//! frame is current, and the binder packs what it finds into the Capture.

use super::vm_method_container_params::MethodContainerBind;
use super::*;
use crate::ast::ParamDef;

/// Whether a signature with a `|c` is one the fast binder packs: a plain `|c`
/// after ordinary positional parameters. A named or slurpy parameter beside it
/// takes arguments the Capture must leave out.
// Cost: O(p), p = parameters.
pub(super) fn capture_signature_light(params: &[ParamDef]) -> bool {
    let mut declared = params
        .iter()
        .filter(|pd| !pd.is_invocant && !(pd.slurpy && pd.name == "%_"));
    declared
        .next_back()
        .is_some_and(crate::opcode::FastParamCheck::is_plain_capture)
        && declared.all(|pd| !pd.named && !pd.is_variadic())
}

/// The Capture a `|c` binds: the arguments from `first` on, and the named ones
/// before it, in the general binder's order.
// Cost: O(a), a = arguments.
pub(super) fn method_capture_value(args: &[Value], first: usize) -> Value {
    let (before, left) = args.split_at(first.min(args.len()));
    let mut positional = Vec::with_capacity(left.len());
    let mut named = crate::value::ValueMap::default();
    for arg in left {
        let arg = arg.unwrap_varref();
        match arg.view() {
            ValueView::Pair(key, value) => {
                named.insert(key.clone(), value.clone());
            }
            _ => positional.push(arg.clone()),
        }
    }
    for arg in before {
        if let ValueView::Pair(key, value) = arg.unwrap_varref().view() {
            named.insert(key.clone(), value.clone());
        }
    }
    Value::capture(positional, named)
}

/// The arguments a `|c` takes when the positional ones from `first` on are
/// left: `(index, key of a named one, value)`.
// Cost: O(1) per argument.
fn capture_args(
    args: &[Value],
    first: usize,
) -> impl Iterator<Item = (usize, Option<String>, Value)> + '_ {
    args.iter().enumerate().filter_map(move |(idx, arg)| {
        let inner = arg.unwrap_varref();
        if inner.is_string_pair_value()
            && let ValueView::Pair(key, value) = inner.view()
        {
            return Some((idx, Some(key.to_string()), value.clone()));
        }
        (idx >= first).then(|| (idx, None, arg.clone()))
    })
}

impl Interpreter {
    /// Whether every argument the method's `|c` takes, the positional ones from
    /// `first` on and all named ones, binds on the fast path. Reads the call
    /// site's sources and the caller's slots; changes nothing.
    // Cost: O(a + p), a = arguments, p = parameters, plus O(1) env probes per
    // argument.
    pub(super) fn method_capture_args_light(
        &self,
        method_def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        args: &[Value],
        first: usize,
    ) -> bool {
        capture_signature_light(&method_def.param_defs)
            && capture_args(args, first).all(|(idx, key, value)| {
                self.capture_arg_bind(key.is_some(), idx, &value, args.len())
                    .is_some_and(|bind| {
                        !cc.uses_dispatcher || bind == MethodContainerBind::Readonly
                    })
            })
    }

    /// How argument `idx` of `count` becomes an element of a `|c`: as a
    /// sigilless parameter would bind it, except that an aggregate, a code
    /// variable or an attribute contributes its value. `None` keeps the
    /// general binder (`capture_container_impl`).
    // Cost: O(1) env probes.
    pub(super) fn capture_arg_bind(
        &self,
        named: bool,
        idx: usize,
        value: &Value,
        count: usize,
    ) -> Option<MethodContainerBind> {
        if value.is_proxy_value() {
            return None;
        }
        // A named argument out of a `|%h` or a `|c` holds what the promotion
        // finds for it (`args_with_slip_elements`).
        if named && self.named_arg_from_slip(idx) {
            return Some(MethodContainerBind::Readonly);
        }
        let sources = self
            .dispatch
            .pending_call_arg_sources_handle()
            .filter(|sources| sources.len() == count);
        let source = sources
            .as_deref()
            .and_then(|sources| sources.get(idx)?.as_deref())
            .map(|source| match source.split_once('=') {
                Some((_, variable)) if named => variable,
                _ => source,
            });
        if let Some(name) = source {
            // Every `my $` shares this name, so it does not say which one.
            if name == crate::ast::ANON_SCALAR_PARAM {
                return None;
            }
            let attribute = name.len() > 1 && name.starts_with(['!', '.']);
            if attribute || name.starts_with(['@', '%', '&']) {
                return Some(MethodContainerBind::Readonly);
            }
        }
        self.method_container_arg_classify(named, idx, value, count)
            .filter(|bind| *bind != MethodContainerBind::Proxy)
    }

    /// Rewrite the arguments an admitted call's `|c` takes in place: a caller
    /// variable becomes its shared cell. Runs while the caller's frame is
    /// current.
    // Cost: O(a), a = arguments, plus one cell promotion per variable.
    pub(super) fn promote_method_capture_args(
        &mut self,
        method_def: &crate::runtime::MethodDef,
        args: &mut [Value],
        first: usize,
    ) {
        let sources = self.dispatch.pending_call_arg_sources_handle();
        if let Some(cells) = self.args_with_slip_elements(
            &method_def.param_defs,
            args,
            sources.as_deref().map(|sources| sources.as_slice()),
        ) {
            args.clone_from_slice(&cells);
        }
        let count = args.len();
        let taken: Vec<_> = capture_args(args, first).collect();
        for (idx, key, value) in taken {
            let bind = self.capture_arg_bind(key.is_some(), idx, &value, count);
            if matches!(
                bind,
                Some(MethodContainerBind::Readonly | MethodContainerBind::Relay)
            ) {
                continue;
            }
            let promoted = self.promote_classified_container_arg(bind, key.is_some(), idx, value);
            args[idx] = match key {
                Some(key) => Value::pair(key, promoted),
                None => promoted,
            };
        }
    }
}
