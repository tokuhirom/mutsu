use super::*;

impl Interpreter {
    /// The frame's own `$/` local slot, if it has one (a `method foo($/)`
    /// parameter, a `-> $/ { }` block).
    // Cost: O(1), one symbol-keyed slot-index probe.
    pub(super) fn frame_local_match_var(&self, code: &CompiledCode) -> Option<Value> {
        code.local_slots_of(crate::symbol::wk::match_var())
            .first()
            .map(|&slot| self.locals[slot as usize].clone())
    }

    /// The `$/` visible to the executing frame: its local slot when one exists
    /// (a `method foo($/)` parameter, a `my $/`), else the env entry. This is
    /// the `$/` the `$/` variable itself reads, so every construct defined in
    /// terms of `$/` (`$<name>`, `make`) must go through here rather than read
    /// env `/` directly -- a nested regex op (`.subst`, `~~`) inside an action
    /// method rewrites env `/` to its own (possibly failed) match while the
    /// method's `$/` parameter stays intact.
    ///
    /// Cost: O(1), one symbol-keyed slot probe plus one env probe.
    pub(super) fn frame_match_topic(&self, code: &CompiledCode) -> Option<Value> {
        // By the pre-interned `$/` symbol: `make` and `$<key>` ask this once
        // per action call, and a by-name probe hashed the text twice (#19644).
        self.frame_local_match_var(code)
            .or_else(|| self.env().get_sym(crate::symbol::wk::match_var()).cloned())
            // A `$/` a block shares with its scope is a cell
            // (`env::routine_owned`); `make` works on what it holds.
            .map(|v| v.deref_container())
    }

    /// Rakudo's precondition of the `make` routine: `$/` must hold a Match,
    /// otherwise it throws `X::Make::MatchRequired` (`make "x"` outside any
    /// match, or after a failed one, leaves `$/` Nil).
    ///
    /// Cost: O(1), one [`Self::frame_match_topic`] read.
    pub(super) fn check_make_match_topic(&self, code: &CompiledCode) -> Result<(), RuntimeError> {
        let topic = self.frame_match_topic(code).unwrap_or(Value::NIL);
        Self::require_make_match_topic(topic)
    }

    /// [`Self::check_make_match_topic`] on a `$/` the caller already read.
    // Cost: O(1).
    fn require_make_match_topic(topic: Value) -> Result<(), RuntimeError> {
        if topic.is_match_instance() {
            return Ok(());
        }
        let got = crate::value::types::what_type_name(&topic);
        let msg = format!("The make function expects $/ to contain a Match, but it contains {got}");
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.clone()));
        attrs.insert("got".to_string(), topic);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(Value::make_instance(
            crate::symbol::Symbol::intern("X::Make::MatchRequired"),
            attrs,
        )));
        Err(err)
    }

    /// Run a one-argument `make EXPR` straight on the builtin when nothing
    /// shadows the routine, instead of through the generic call funnel.
    ///
    /// `make` is called once per action method of a grammar parse, and the
    /// funnel spent ~15,000 instructions per call proving it is not a user
    /// routine (the compiled-function and multi lookups, the native-function
    /// tables, the lexical `&make` probes) before its interpreter terminal
    /// reached [`Self::builtin_make`]. This lane checks the same shadowing
    /// sources once, through the generation-cached probes the dispatcher
    /// builtins use ([`Self::dispatcher_builtin_shadowed`]), then does what
    /// the terminal does: the `$/` precondition, the builtin, and the `.made`
    /// write into the frame's `$/`. `args` are normalized (`Proxy` arguments
    /// fetched), but keep their `VarRef` tags when a routine named `make`
    /// exists anywhere (`normalize_call_args_for_target`, which cannot tell
    /// one this call reaches): once the lane knows the builtin answers, the
    /// argument is unwrapped as for any builtin, or the made value would be
    /// the caller's variable instead of its value. Any other call shape — no
    /// or several positionals, a named argument — is left to the funnel,
    /// which raises the binding error.
    ///
    /// Cost: O(l + d), l = locals declared under `&make` in `code` (normally
    /// 0), d = the env scope-chain depth of the `&make` lookup; the registry
    /// probes are generation-cached.
    pub(super) fn try_make_builtin_call(
        &mut self,
        code: &CompiledCode,
        name_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [arg] = args else {
            return None;
        };
        if arg.is_string_pair_value()
            || self.dispatcher_builtin_shadowed(
                code,
                name_sym.as_str(),
                name_sym,
                crate::symbol::wk::amp_make(),
            )
        {
            return None;
        }
        let arg = Self::unwrap_var_ref_arg(arg.clone());
        Some(self.make_on_frame_match_topic(code, std::slice::from_ref(&arg)))
    }

    /// What an unshadowed `make` call does: the `$/` precondition, the
    /// builtin, and the `.made` write into the frame's `$/`, which is read
    /// once for both (`frame_match_topic`). Shared by the funnel's lane
    /// ([`Self::try_make_builtin_call`]) and a call site that remembered it
    /// (`try_native_call_site`'s `ROUTE_MAKE`).
    // Cost: O(1), one `frame_match_topic` read and one cell write.
    pub(super) fn make_on_frame_match_topic(
        &mut self,
        code: &CompiledCode,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let topic = self.frame_match_topic(code);
        Self::require_make_match_topic(topic.clone().unwrap_or(Value::NIL))?;
        let result = self.builtin_make(args)?;
        if let Some(topic) = topic {
            topic.set_match_ast_in_place(result.clone());
        }
        Ok(result)
    }

    /// Rakudo's `make` sets `$/.made`: store `value` as the `.made` of the
    /// frame's `$/` Match (found as [`Self::frame_match_topic`] finds it).
    /// The write is in place, so every holder of that Match -- the parse
    /// tree, a code block or wrapper that kept it -- sees it (#12954).
    ///
    /// Cost: O(1), one [`Self::frame_match_topic`] read and one cell write.
    pub(super) fn attach_made_to_match_topic(&mut self, code: &CompiledCode, value: Value) {
        if let Some(topic) = self.frame_match_topic(code) {
            topic.set_match_ast_in_place(value);
        }
    }
}
