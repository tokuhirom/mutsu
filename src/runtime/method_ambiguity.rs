//! The ambiguity a multi-method resolution finds: recording it, and raising it
//! where the call runs.
use super::*;

impl Interpreter {
    /// Record that the last resolution found the candidates `tied`, each with
    /// its owner, equally narrow.
    // Cost: O(t log t) plus a clone of each, t = tied candidates.
    pub(super) fn note_ambiguous_methods<'a>(
        &mut self,
        tied: impl Iterator<Item = &'a (Symbol, MethodDef)>,
        mro: &[Symbol],
    ) {
        let mut tied: Vec<(Symbol, MethodDef)> = tied.cloned().collect();
        // Rakudo lists the candidates of the ancestors first.
        let depth = |owner: Symbol| mro.iter().position(|cn| *cn == owner).unwrap_or(0);
        tied.sort_by_key(|(owner, _)| std::cmp::Reverse(depth(*owner)));
        self.dispatch.dispatch_ambiguous = true;
        self.dispatch.ambiguous_candidates = tied;
    }

    /// `Err(X::Multi::Ambiguous)` when the resolution that just picked a
    /// candidate of `method` on `class_name` for `args` found two equally
    /// narrow ones (`self.dispatch.dispatch_ambiguous`, set by
    /// `pick_method_winner`), and clears the flag. Every call path that runs
    /// the candidate a resolution returned checks it, or the first-listed
    /// candidate runs silently (#18868).
    // Cost: O(1) when not ambiguous; otherwise the candidate signatures'
    // formatting, O(c * p), c = candidates, p = parameters each.
    pub(crate) fn take_dispatch_ambiguity(
        &mut self,
        class_name: &str,
        method: &str,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if !self.dispatch.dispatch_ambiguous {
            return Ok(());
        }
        self.dispatch.dispatch_ambiguous = false;
        let tied = std::mem::take(&mut self.dispatch.ambiguous_candidates);
        let listed: String = tied
            .iter()
            .map(|(owner, def)| {
                let owner = owner.resolve();
                let owner = super::methods_signature_errors::declared_class_name(&owner);
                let signature = super::class::raku_method_def_signature(def, owner);
                let line = def.compiled_code.as_ref().and_then(|code| code.source_line);
                self.ambiguous_candidate_line(&signature, def.source_file.as_deref(), line)
            })
            .collect();
        let class_name = super::methods_signature_errors::declared_class_name(class_name);
        let args = ambiguous_arguments(args);
        Err(ambiguous_call_error(
            &format!("{method}({class_name}: {args})"),
            &listed,
        ))
    }

    /// The role among `role_names` (the newest first), mixed one by one into
    /// `target`, whose `multi` candidate for `method` is the narrowest for
    /// `args`, when that is not the newest one with a candidate; `Err` for an
    /// ambiguous call. The later mixin is narrower in its invocant, so an
    /// older one that is narrower in an argument ties with it, as a parent's
    /// candidate does with a subclass's.
    // Cost: O(r) for r roles where fewer than two have the method; else O(c)
    // bindings and ranks, c = their candidates.
    pub(super) fn narrowest_mixin_layer(
        &mut self,
        target: &Value,
        mixins: &crate::value::MixinOverrides,
        role_names: &[String],
        method: &str,
        args: &[Value],
    ) -> Result<Option<String>, RuntimeError> {
        let mut layers = 0;
        for role in role_names {
            let multis = self.types.with_mixin_role_def(mixins, role, |def| {
                def.methods
                    .get(method)
                    .map(|defs| defs.iter().all(|def| def.is_multi))
            });
            match multis.flatten() {
                Some(true) => layers += 1,
                Some(false) => break,
                None => {}
            }
        }
        // The types of a parameterized role's candidates mean something only
        // while its parameters are bound.
        if layers < 2 || mixins.keys().any(|k| k.starts_with("__mutsu_role_param__")) {
            return Ok(None);
        }
        let type_name = crate::value::what_type_name(target);
        let mut owners = Vec::with_capacity(layers);
        let mut matching = Vec::new();
        let mut rivals = Vec::new();
        for role in role_names {
            let defs = self
                .types
                .with_mixin_role_def(mixins, role, |def| def.methods.get(method).cloned())
                .flatten();
            let Some(defs) = defs else { continue };
            if owners.len() == layers {
                break;
            }
            let owner = Symbol::intern(mixin_layer_name(&type_name, role));
            owners.push(owner);
            for def in defs {
                if Self::is_runtime_stub_method_def(&def) {
                    continue;
                }
                if self.method_args_match_for_invocant(role, &def, args, None, Some(target))? {
                    matching.push((owner, def));
                } else {
                    rivals.push((owner, Rival::owned(def)));
                }
            }
        }
        self.dispatch.dispatch_ambiguous = false;
        let newest = matching.first().map(|(owner, _)| *owner);
        let winner = self.pick_method_winner(&owners, args, Some(target), matching, rivals);
        self.take_dispatch_ambiguity(&type_name, method, args)?;
        let winner = winner.map(|(owner, _)| owner).filter(|owner| Some(*owner) != newest);
        Ok(role_names
            .iter()
            .find(|role| Some(Symbol::intern(mixin_layer_name(&type_name, role))) == winner)
            .cloned())
    }

    /// One candidate of an ambiguity error's listing.
    // Cost: O(n), n = the length of the line.
    pub(super) fn ambiguous_candidate_line(
        &self,
        signature: &str,
        file: Option<&str>,
        line: Option<i64>,
    ) -> String {
        let main_file = || self.env().get("?FILE").map(|v| v.to_string_value());
        let file = file
            .map(str::to_string)
            .or_else(main_file)
            .unwrap_or_else(|| "<unknown file>".to_string());
        let line = line.map_or("<unknown>".to_string(), |line| line.to_string());
        format!("\n  {signature} from {file} line {line}")
    }
}

/// The types of `args` as an ambiguity error names them: no named argument,
/// and no smiley.
// Cost: O(a), a = arguments.
pub(super) fn ambiguous_arguments(args: &[Value]) -> String {
    args.iter()
        .filter(|arg| !arg.is_string_pair_value())
        .map(super::types::diagnostic_type_name)
        .collect::<Vec<_>>()
        .join(", ")
}

/// The `X::Multi::Ambiguous` of `call` (`f(Int)`), `listed` naming the tied
/// candidates, a line each.
// Cost: O(n), n = the length of the message.
pub(super) fn ambiguous_call_error(call: &str, listed: &str) -> RuntimeError {
    let message = format!("Ambiguous call to '{call}'; these signatures all match:{listed}");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Multi::Ambiguous"),
        attrs,
    )));
    err
}

/// The name of the class that mixing in `role` made, on the way to
/// `type_name`: `Int+{A}` for the role `A` of `Int+{A}+{B}`.
// Cost: O(|type_name|).
pub(super) fn mixin_layer_name<'a>(type_name: &'a str, role: &str) -> &'a str {
    let mut end = 0;
    for layer in type_name.split_inclusive('}') {
        end += layer.len();
        let roles = layer.rsplit_once('{').map_or("", |(_, roles)| roles);
        if roles.trim_end_matches('}').split(',').any(|name| name == role) {
            return &type_name[..end];
        }
    }
    type_name
}
