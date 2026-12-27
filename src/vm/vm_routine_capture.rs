//! The env a named routine's code object (`&f`) carries.
use super::*;

impl Interpreter {
    /// The captured env for a code object built from the registered routine
    /// whose compiled body is `compiled` (`&f`, a routine escaping as a value).
    ///
    /// A compiled routine reaches this env only through
    /// `call_compiled_closure`, which installs its leaf tier as the call's
    /// capture fallback -- the same role a closure's captured env plays. So it
    /// is built by the same key filter as a closure capture
    /// ([`super::vm_register_ops::capture_keeps`]): the routine's free
    /// variables, the shadow metadata of those, and every system name. The
    /// plain user lexicals it drops are names the body provably cannot
    /// reference.
    ///
    /// Capturing the whole live env instead (`self.env().clone()`) cost nothing
    /// up front but shared the running frame's leaf tier, so the frame's next
    /// by-name write copied that whole tier: every `&f` read cost O(v), v =
    /// env entries of the current scope (#9169).
    ///
    /// Kept whole where the filter cannot be trusted: a body that can name a
    /// lexical dynamically (`EVAL`, `CALLER::`, symbolic deref -- the same
    /// `needs_reflective_capture` gate the closure capture uses), and a def
    /// with no compiled body, whose AST carrier merges the entire captured env
    /// into the call.
    // Cost: O(s + f), s = visible env names that are not plain user lexicals,
    // f = free vars of the routine (see `capture_closure_env`).
    pub(crate) fn routine_code_object_env(
        &self,
        compiled: Option<&std::sync::Arc<crate::opcode::CompiledFunction>>,
    ) -> Env {
        let Some(cf) = compiled else {
            return self.env().clone();
        };
        let cc = &cf.code;
        if crate::opcode::reflective_name_access_possible() && cc.needs_reflective_capture {
            return self.env().clone();
        }
        let free = cc.capture_free_var_set();
        let own_locals = cc.capture_local_set();
        let mut env = self.env().filtered_flat_capture(
            &|k, _v| super::vm_register_ops::capture_keeps(k, free, own_locals),
            cc.capture_probe_keys(),
        );
        self.carry_bare_callee_bindings(cc, &mut env);
        self.carry_code_object_ids(cc, &mut env);
        // A routine's `$_` is its own (fresh at each call), never the topic of
        // the frame that took the code object: a nested closure reading `$_`
        // makes `_` a free name of the routine, and capturing the declaring
        // frame's topic pinned it for every later call.
        env.remove("_");
        env
    }

    /// Copy the registration marker of every nested routine `cc` reads as
    /// `&name` into the capture `env`: which run of `my sub name` made the
    /// routine is known only while the declaring frame is live, and the
    /// `&name` read later has to be that same object (#24950).
    // Cost: O(c) name resolutions, c = the names (`code_object_names`); most
    // chunks have none.
    pub(super) fn carry_code_object_ids(&self, cc: &CompiledCode, env: &mut Env) {
        for name in cc.code_object_names() {
            let frame_lexical = cc
                .lexical_routine(*name)
                .and_then(|r| self.lexicals.frame_lexical_routines.get(&r)?.def.as_ref());
            let declared = match frame_lexical {
                Some(def) => Some((def.package, def.name)),
                None => self
                    .resolve_function(name.as_str())
                    .map(|def| (def.package, def.name)),
            };
            let Some((package, name)) = declared else {
                continue;
            };
            let id_key = crate::runtime::runtime_var_meta::callable_id_key_for_syms(package, name);
            if let Some(value) = self.env().get_sym_own_scope_first(id_key) {
                env.insert_sym(id_key, value.clone());
            }
        }
    }

    /// Under a re-entrant `EVAL`, copy the live `&name` binding and
    /// registration marker of every routine `cc` calls by bare name into
    /// `env` -- entries the whole-env capture used to carry and the key filter
    /// drops. Those are what keep an import alias callable once the EVAL's
    /// import scope is popped (the reason `capture_bare_callees` exists for
    /// closures).
    ///
    /// Unlike `capture_bare_callees` this never *builds* a code object for a
    /// callee: that would capture the callee's own callees in turn, and a
    /// mutually recursive pair (`rmtree` <-> `empty-directory` in
    /// File::Directory::Tree) never bottoms out.
    // Cost: O(r + c), r = ops of `cc` (`bare_callee_names`), c = its callees;
    // only inside an `EVAL`.
    fn carry_bare_callee_bindings(&self, cc: &CompiledCode, env: &mut Env) {
        if self.env().get_sym(crate::symbol::wk::in_eval()).is_none() {
            return;
        }
        for name in cc.bare_callee_names() {
            let code_sym = name.with_str(|name| Symbol::intern(&format!("&{name}")));
            if !env.contains_key_sym(code_sym)
                && let Some(value) = self.env().get_sym(code_sym)
            {
                env.insert_sym(code_sym, value.clone());
            }
            let resolved_name = name.resolve();
            if let Some(def) = self.resolve_function(&resolved_name) {
                let id_key = crate::runtime::runtime_var_meta::callable_id_key_for_syms(
                    def.package,
                    def.name,
                );
                if !env.contains_key_sym(id_key)
                    && let Some(value) = self.env().get_sym(id_key)
                {
                    env.insert_sym(id_key, value.clone());
                }
            }
        }
    }
}
