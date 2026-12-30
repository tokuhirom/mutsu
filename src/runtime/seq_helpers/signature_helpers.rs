use super::super::*;
use crate::value::ValueMap;
use crate::value::ValueView;
use crate::value::signature::{SigInfo, SigParam};
use std::collections::HashMap;

impl Interpreter {

    pub(in crate::runtime) fn signature_capture_like(
        value: &Value,
    ) -> Option<(Vec<Value>, ValueMap)> {
        // A variable argument arrives wrapped in a `VarRef` (see `Value::varref`);
        // the signature is matched against the *value*, not the wrapper.
        let value = value.unwrap_varref();
        match value.view() {
            ValueView::Capture { positional, named } => {
                Some(((*positional).clone(), (*named).clone()))
            }
            ValueView::Hash(map) => Some((Vec::new(), map.map.clone())),
            ValueView::Set(items, _) => Some((
                Vec::new(),
                items
                    .iter()
                    .map(|k| (items.typed_key(k).to_string_value(), Value::TRUE))
                    .collect(),
            )),
            ValueView::Bag(items, _) => Some((
                Vec::new(),
                items
                    .iter()
                    .map(|(k, v)| {
                        (
                            items.typed_key(k).to_string_value(),
                            Value::from_bigint(v.clone()),
                        )
                    })
                    .collect(),
            )),
            ValueView::Mix(items, _) => Some((
                Vec::new(),
                items
                    .iter()
                    .map(|(k, v)| {
                        (
                            items.typed_key(k).to_string_value(),
                            crate::value::mix_weight_to_value(v.clone()),
                        )
                    })
                    .collect(),
            )),
            ValueView::Rat(n, d) | ValueView::FatRat(n, d) => {
                let mut named = ValueMap::default();
                named.insert("numerator".to_string(), Value::int(n));
                named.insert("denominator".to_string(), Value::int(d));
                Some((Vec::new(), named))
            }
            // ADR-0021: a Pair element contributes a named arg regardless of
            // flavour here — this is signature *smart-matching* against a
            // List of values (`(1, 2, :42c) ~~ :($a, $b, :$c)`), not a
            // compiled call site, so the positional (`ValuePair`) default a
            // list literal now mints must be recognized identically to the
            // named flavour.
            _ if value.as_list_items().is_some() => {
                let mut positional = Vec::new();
                let mut named = ValueMap::default();
                for item in value.as_list_items().unwrap().iter() {
                    // `($p,)` holds the container of `$p`, whatever is in it.
                    match item.deref_container().view() {
                        ValueView::Pair(k, v) => {
                            named.insert(k.clone(), v.clone());
                        }
                        ValueView::ValuePair(k, v) => {
                            named.insert(k.to_string_value(), v.clone());
                        }
                        _ => positional.push(item.clone()),
                    }
                }
                Some((positional, named))
            }
            ValueView::Pair(k, v) => {
                let mut named = ValueMap::default();
                named.insert(k.clone(), v.clone());
                Some((Vec::new(), named))
            }
            ValueView::ValuePair(k, v) => {
                let mut named = ValueMap::default();
                named.insert(k.to_string_value(), v.clone());
                Some((Vec::new(), named))
            }
            // A Buf is the list of its elements.
            ValueView::Instance { attributes, .. }
                if let Some(elems) = crate::value::value_buf::buf_elems(&attributes) =>
            {
                Some((elems, ValueMap::default()))
            }
            ValueView::Instance { attributes, .. } => {
                Some((Vec::new(), HashMap::from(&*attributes.as_map())))
            }
            ValueView::Mixin(inner, _) => Self::signature_capture_like(inner),
            _ => None,
        }
    }

    pub(in crate::runtime) fn signature_where_ok(
        &mut self,
        candidate: &Value,
        where_expr: &Expr,
    ) -> bool {
        let saved = self.env.clone();
        self.env.insert("_".to_string(), candidate.clone());
        let ok = match where_expr {
            Expr::AnonSub { body, .. } => {
                // A signature-literal matcher can use placeholder parameters in
                // its `where` block (`:($ where { !$^value.flag })`).  Ordinary
                // call binding creates those names before evaluating the
                // predicate; Signature.ACCEPTS has to provide the same binding
                // when it evaluates the block against a Capture.
                let mut placeholder_keys: Vec<String> = Vec::new();
                for placeholder in crate::ast::collect_placeholders(body)
                    .iter()
                    .chain(crate::ast::collect_where_assign_placeholders(body).iter())
                {
                    let key = placeholder
                        .trim_start_matches(|c: char| "$@%&".contains(c))
                        .to_string();
                    if !placeholder_keys.contains(&key) {
                        placeholder_keys.push(key);
                    }
                }
                for key in &placeholder_keys {
                    self.env.insert(key.clone(), candidate.clone());
                    self.lexicals.mark_readonly(key);
                }
                let result = self
                    .eval_block_value(body)
                    .map(|v| v.truthy())
                    .unwrap_or(false);
                for key in &placeholder_keys {
                    self.lexicals.unmark_readonly(key);
                }
                result
            }
            expr => self
                .eval_block_value(&[Stmt::Expr(expr.clone())])
                .map(|v| self.smart_match(candidate, &v))
                .unwrap_or(false),
        };
        self.env = saved;
        ok
    }


    pub(in crate::runtime) fn sig_param_matches_value(
        &mut self,
        candidate: &Value,
        param: &SigParam,
    ) -> bool {
        // A literal parameter (`:('greet', $name)`) constrains the VALUE, not just
        // the type the parser inferred from it. Dispatch already honours this; the
        // reflected signature has to as well, or `\('other', 'x') ~~ :('greet', $n)`
        // is True because both are `Str` (Cro's route matcher does exactly this
        // check through `$handler.signature.ACCEPTS($cap)`).
        if let Some(literal) = &param.literal_value {
            let literal = crate::ast::Literal::from(literal.clone());
            if candidate.deref_container() != literal {
                return false;
            }
        }
        if let Some(constraint) = &param.type_constraint
            && !self.type_matches_value(constraint, candidate)
        {
            return false;
        }
        // An `@`/`%` parameter carries an implicit `Positional`/`Associative`
        // check, as real binding does (`\(:to(Mu)) ~~ :(:@to!)` is False).
        if !param.slurpy {
            let implicit = match param.sigil {
                '@' => Some("Positional"),
                '%' => Some("Associative"),
                '&' => Some("Callable"),
                _ => None,
            };
            if let Some(role) = implicit
                && !self.type_matches_value(role, candidate)
            {
                return false;
            }
        }
        if let Some(where_expr) = &param.where_constraint
            && !self.signature_where_ok(candidate, where_expr)
        {
            return false;
        }
        if let Some(sub_params) = &param.sub_signature {
            let sub = SigInfo {
                params: sub_params.clone(),
                ..SigInfo::default()
            };
            let pair = pair_capture(candidate);
            if !self.signature_accepts_value(pair.as_ref().unwrap_or(candidate), &sub) {
                return false;
            }
        }
        true
    }

    /// A class may override the default `Mu.Capture` (e.g. Cro's
    /// `Cro::HTTP::Body::MultiPartFormData does Associative` with a custom
    /// `method Capture()`) to control how it destructures against a
    /// sub-signature. `signature_capture_like` is a pure `Value -> ...`
    /// function with no interpreter access, so it can only reflect an
    /// instance's raw attributes (the correct behavior for the *default*
    /// `Capture`); this runs the user override first when one exists, and
    /// falls back to the original value otherwise. The container a
    /// captured variable arrives in (`\($obj)`) is looked through.
    pub(in crate::runtime) fn coerce_via_user_capture(&mut self, value: &Value) -> Value {
        let unwrapped = value.unwrap_varref().deref_container();
        if let ValueView::Instance { class_name, .. } = unwrapped.view() {
            let class_name = class_name.resolve();
            if self.types.class_has_user_method(&class_name, "Capture")
                && let Ok(captured) =
                    self.call_method_with_values(unwrapped.clone(), "Capture", Vec::new())
            {
                return captured;
            }
        }
        unwrapped
    }

    /// `Signature.ACCEPTS(Capture)` / `Capture ~~ Signature`. A `where`
    /// clause on one param may reference a *sibling* param by name (e.g. a
    /// destructured `-> (:$x, :$y where $y > $x) {...}` block — the whole
    /// point of Cro::HTTP::Router's `request-body` Pair-signature dispatch),
    /// so every param's resolved value is bound into `self.env` under its
    /// bare name before any `where` clause runs (mirroring what real call
    /// binding already does by binding params one by one into the same
    /// env), and unwound afterward regardless of the match outcome.
    pub(in crate::runtime) fn signature_accepts_value(
        &mut self,
        left: &Value,
        signature: &SigInfo,
    ) -> bool {
        // A signature whose parameter code reads its own scope binds the
        // capture through the empty routine it was built from, so a `where`
        // clause sees that scope, never the smartmatching caller's (#18570).
        // A binding failure -- a type, arity or `where` mismatch, or a
        // clause that throws -- is a non-match.
        if let Some(binder) = &signature.binder
            && matches!(left.view(), ValueView::Capture { .. })
        {
            let args = Self::capture_to_call_args(left);
            return self.signature_binds_in_scope(binder, &args);
        }
        // A signature of a declaration takes a capture when the one signature
        // binder does, as a call of its routine would.
        if let Some(defs) = &signature.param_defs
            && matches!(left.view(), ValueView::Capture { .. })
            && !defs.iter().any(|def| def.is_invocant)
        {
            let args = Self::capture_to_call_args(left);
            return match Self::defs_for_loose_arguments(signature, defs, &args) {
                Some(defs) => self.signature_binds(&defs, &args),
                None => self.signature_binds(defs, &args),
            };
        }
        let capture_source = self.coerce_via_user_capture(left);
        let Some((positional, named)) = Self::signature_capture_like(&capture_source) else {
            return false;
        };

        let mut saved_env_entries: Vec<(String, Option<Value>)> = Vec::new();
        let mut pos_idx_prebind = 0usize;
        for param in &signature.params {
            if param.is_capture || param.slurpy || param.name.is_empty() {
                continue;
            }
            let is_named_space = param.named || param.sigil == '%';
            let value = if is_named_space {
                named.get(&param.name).cloned()
            } else {
                let v = positional.get(pos_idx_prebind).cloned();
                pos_idx_prebind += 1;
                v
            };
            if let Some(value) = value {
                saved_env_entries.push((param.name.clone(), self.env.get(&param.name).cloned()));
                self.env.insert(param.name.clone(), value);
            }
        }
        let result = self.signature_accepts_value_checked(left, &positional, &named, signature);
        for (name, saved) in saved_env_entries.into_iter().rev() {
            match saved {
                Some(value) => {
                    self.env.insert(name, value);
                }
                None => {
                    self.env.remove(&name);
                }
            }
        }
        result
    }

    /// The parameters `defs` of `signature` as a match binds `args` to them
    /// when one of these is a `Junction` or no `Any`: an untyped parameter of
    /// a signature literal or a block takes `Mu`, and a scalar parameter takes
    /// a junction whatever its type, since a call would thread over it. `None`
    /// when the arguments are ordinary ones.
    // Cost: O(a), a = the arguments, plus a copy of `defs` for a junction or a
    // `Mu` among them.
    fn defs_for_loose_arguments(
        signature: &SigInfo,
        defs: &[ParamDef],
        args: &[Value],
    ) -> Option<Vec<ParamDef>> {
        let named = |arg: &Value| match arg.view() {
            ValueView::Pair(key, value) => Some((key.clone(), value.clone())),
            _ => None,
        };
        let is_loose = |value: &Value| {
            value.passes_junction()
                || matches!(value.view(), ValueView::Package(name) if name == crate::sym!("Mu"))
        };
        let any_loose = args
            .iter()
            .any(|arg| is_loose(&named(arg).map_or_else(|| arg.clone(), |(_, value)| value)));
        if !any_loose || signature.params.len() != defs.len() {
            return None;
        }
        let mut positional = args.iter().filter(|arg| named(arg).is_none());
        let mut loose = defs.to_vec();
        for (def, param) in loose.iter_mut().zip(&signature.params) {
            let arg = if def.is_variadic() {
                break;
            } else if def.named {
                args.iter().filter_map(named).find(|(key, _)| **key == *param.name).map(|(_, v)| v)
            } else {
                positional.next().cloned()
            };
            if param.sigil != '$' || def.sub_signature.is_some() {
                continue;
            }
            let threads = arg.is_some_and(|arg| arg.passes_junction());
            if threads || def.type_constraint.is_none() && param.untyped_is_mu {
                def.type_constraint = Some("Mu".to_string());
            }
        }
        Some(loose)
    }

    fn signature_accepts_value_checked(
        &mut self,
        left: &Value,
        positional: &[Value],
        named: &ValueMap,
        signature: &SigInfo,
    ) -> bool {
        let mut pos_idx = 0usize;
        let mut consumed_named: HashSet<String> = HashSet::new();
        let has_slurpy_positional = signature
            .params
            .iter()
            .any(|p| p.slurpy && !(p.named || p.sigil == '%'));
        let has_slurpy_named = signature
            .params
            .iter()
            .any(|p| p.slurpy && (p.named || p.sigil == '%'));

        for param in &signature.params {
            // A capture parameter (`|`, `|c`) takes whatever the parameters
            // before it left, so the match is decided once they bound: the
            // ones before it still have to (`%h ~~ :(:$A!, :$B!, |)` is
            // False without a `B`, ProblemSolver's constraint selection).
            if param.is_capture {
                return true;
            }

            let is_named_space = param.named || (param.slurpy && param.sigil == '%');
            if is_named_space {
                if param.slurpy {
                    if let Some(constraint) = &param.type_constraint {
                        for (key, value) in named {
                            if consumed_named.contains(key) {
                                continue;
                            }
                            if !self.type_matches_value(constraint, value) {
                                return false;
                            }
                        }
                    }
                    consumed_named.extend(named.keys().cloned());
                    continue;
                }

                let mut candidate = named.get(&param.name).cloned();
                if candidate.is_none() {
                    candidate = self
                        .call_method_with_values(left.clone(), &param.name, Vec::new())
                        .ok();
                }
                let Some(candidate) = candidate else {
                    if sig_param_optional(param) {
                        continue;
                    }
                    return false;
                };
                consumed_named.insert(param.name.clone());
                if !self.sig_param_matches_value(&candidate, param) {
                    return false;
                }
                continue;
            }

            if param.slurpy {
                if let Some(constraint) = &param.type_constraint {
                    for value in &positional[pos_idx..] {
                        if !self.type_matches_value(constraint, value) {
                            return false;
                        }
                    }
                }
                if let Some(where_expr) = &param.where_constraint {
                    let slurpy_value = Value::real_array(positional[pos_idx..].to_vec());
                    if !self.signature_where_ok(&slurpy_value, where_expr) {
                        return false;
                    }
                }
                pos_idx = positional.len();
                continue;
            }

            let Some(candidate) = positional.get(pos_idx).cloned() else {
                if sig_param_optional(param) {
                    continue;
                }
                return false;
            };
            pos_idx += 1;
            if !self.sig_param_matches_value(&candidate, param) {
                return false;
            }
        }

        if !has_slurpy_positional && pos_idx < positional.len() {
            return false;
        }
        if !has_slurpy_named
            && named
                .keys()
                .any(|key| !consumed_named.contains(key.as_str()))
        {
            return false;
        }
        true
    }
}

/// The Capture a sub-signature destructures a `Pair` through: its `key` and
/// `value`. `None` for any other value.
// Cost: O(1).
fn pair_capture(value: &Value) -> Option<Value> {
    let held = value.unwrap_varref().deref_container();
    let (key, value) = match held.view() {
        ValueView::Pair(key, value) => (Value::str(key.clone()), value.clone()),
        ValueView::ValuePair(key, value) => (key.clone(), value.clone()),
        _ => return None,
    };
    let mut named = ValueMap::default();
    named.insert("key".to_string(), key);
    named.insert("value".to_string(), value);
    Some(Value::capture(Vec::new(), named))
}

pub(in crate::runtime) fn sig_param_optional(p: &SigParam) -> bool {
    p.has_default || p.optional_marker
}
