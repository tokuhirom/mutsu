use super::*;
use crate::symbol::Symbol;
use std::sync::Arc;

impl Interpreter {
    /// Check if any function call arguments are Junctions that need auto-threading.
    /// Returns Some(result) if auto-threading was performed, None if no auto-threading needed.
    pub(crate) fn maybe_autothread_func_call(
        &mut self,
        code: &CompiledCode,
        name: &str,
        args: &[Value],
        arg_sources: &Option<Vec<Option<String>>>,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Option<Value>, RuntimeError> {
        let call_has_named = site.arg_kinds.named;
        // Find arg indices that contain Junctions (positional or named)
        let junction_indices: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, v)| {
                // Check for junction in named arg (Pair value)
                if v.is_any_pair_value()
                    && let ValueView::Pair(_, val) = v.view()
                {
                    return unwrap_junction_value(val).is_some();
                }
                unwrap_junction_value(v).is_some()
            })
            .map(|(i, _)| i)
            .collect();

        // A wrapped routine is called through its wrappers, and each of them
        // threads by the parameters it declares.
        if junction_indices.is_empty() || self.call_enters_wrapper(name) {
            return Ok(None);
        }

        // Skip auto-threading for internal functions and junction constructors
        // of the core. A program's own `only` routine of such a name (`sub
        // one($x)`) replaces the core one, and threads like any other.
        if name.starts_with("__mutsu_")
            || Self::core_candidate_takes_junction(name)
            || (matches!(
                name,
                "any"
                    | "all"
                    | "one"
                    | "none"
                    | "so"
                    | "not"
                    | "defined"
                    | "return"
                    | "return-rw"
                    | "die"
                    | "fail"
                    | "exit"
                    | "leave"
                    | "succeed"
                    | "infix:<,>"
                    | "infix:<=>>"
                    // Its matcher decides whether a junction topic threads,
                    // and the answer is a `Bool` (`junction_topic_match`).
                    | "infix:<~~>"
                    | "infix:<!~~>"
                    // These take their operands whole and ask a junction for
                    // its own truth or definedness (#25255).
                    | "infix:<&&>"
                    | "infix:<||>"
                    | "infix:<^^>"
                    | "infix:<//>"
                    | "infix:<and>"
                    | "infix:<or>"
                    | "infix:<xor>"
                    | "infix:<?&>"
                    | "infix:<?|>"
                    | "infix:<?^>"
                    | "say"
                    | "note"
                    | "dd"
                    | "__mutsu_dd"
                    | "warn"
                    // Test functions accept Mu parameters
                    | "ok"
                    | "nok"
                    | "is"
                    | "isnt"
                    | "is-deeply"
                    | "isa-ok"
                    | "does-ok"
                    | "can-ok"
                    | "like"
                    | "unlike"
                    | "cmp-ok"
                    | "dies-ok"
                    | "lives-ok"
                    | "exits-ok"
                    | "eval-dies-ok"
                    | "eval-lives-ok"
                    | "throws-like"
                    | "subtest"
                    | "skip"
                    | "todo"
                    | "pass"
                    | "flunk"
                    | "bail-out"
                    | "done-testing"
                    | "diag"
                    | "plan"
                    | "is-deeply-junction"
                    // Collection/container functions
                    | "push"
                    | "pop"
                    | "shift"
                    | "unshift"
                    | "append"
                    | "prepend"
                    | "join"
                    | "grep"
                    | "map"
                    | "sort"
                    | "reverse"
                    | "flat"
                    | "eager"
                    | "lazy"
                    | "sink"
            ) && !(self.resolve_function(name).is_some()
                && !self.has_multi_candidates_cached(name)))
        {
            return Ok(None);
        }

        // Get param_defs if available to check which params accept Junction
        let param_defs = self.get_func_param_defs_for_autothread(name, args);

        // Without param_defs, we can't safely auto-thread
        if param_defs.is_none() {
            return Ok(None);
        }
        let pds = param_defs.unwrap();

        // Filter to only junction args whose parameter does NOT accept Junction
        let autothread_indices = self.autothread_indices_for_params(args, &junction_indices, &pds);

        if autothread_indices.is_empty() {
            return Ok(None);
        }

        // Pick the junction to thread over based on priority:
        // all/none junctions first (leftmost), then any/one (leftmost)
        let thread_idx = self.pick_autothread_junction_index(args, &autothread_indices);

        let (kind, values, is_pair) = match Self::extract_junction_from_arg(&args[thread_idx]) {
            Some((k, v, p)) => (k, v, p),
            std::option::Option::None => return Ok(None),
        };

        // Thread over the chosen junction: call the function for each eigenstate.
        // Interned once for the whole thread rather than per eigenstate, since
        // `dispatch_func_call_inner` now takes the callsite name's `Symbol`
        // as a parameter instead of re-hashing it on entry (#8690).
        let name_sym = Symbol::intern(name);
        let mut results = Vec::with_capacity(values.len());
        // An eigenstate is a value: a parameter that binds the caller's
        // variable must not reach the one that holds the junction.
        let arg_sources = &arg_sources.clone().map(|mut sources| {
            if let Some(source) = sources.get_mut(thread_idx) {
                *source = None;
            }
            sources
        });
        // Slice F (env<->locals coherence): each eigenstate call dispatches the
        // function afresh, and each dispatch *clears* `pending_rw_writeback_sources`
        // on entry, so only the final iteration's captured-outer writes would
        // survive to the call site. Accumulate the union across all iterations
        // here so the call site's `apply_pending_rw_writeback` writes every
        // captured-outer variable the threaded calls mutated (e.g. `$count++` in
        // `sub j($x) { $count++ }; j(3|4|5)`) straight through to the caller's
        // local slot, keeping it coherent without the reverse `sync_locals_from_env`
        // pull. The forward env merge already accumulates the running value in env
        // across the N calls; this just ensures the final value is pulled into the
        // caller's slot.
        let mut accumulated_writeback: std::collections::HashSet<String> =
            std::collections::HashSet::new();
        for eigenstate in values.iter() {
            let mut threaded_args = args.to_vec();
            if let Some(ref pair_key) = is_pair {
                // Replace the Pair value while keeping the key
                threaded_args[thread_idx] = Value::pair(pair_key.clone(), eigenstate.clone());
            } else {
                threaded_args[thread_idx] = eigenstate.clone();
            }

            // Recursively check for more junctions that need auto-threading
            if let Some(recursive_result) = self.maybe_autothread_func_call(
                code,
                name,
                &threaded_args,
                arg_sources,
                compiled_fns,
                site,
            )? {
                results.push(recursive_result);
            } else {
                // No more junctions to thread — actually call the function
                let call_me_override = self.get_call_me_override(name);
                let result = self.dispatch_func_call_inner(
                    code,
                    name,
                    name_sym,
                    threaded_args,
                    arg_sources.clone(),
                    call_has_named,
                    call_me_override,
                    compiled_fns,
                    None,
                    site,
                )?;
                results.push(result);
            }
            // Capture this iteration's recorded captured-outer writes before the
            // next iteration's dispatch clears the list.
            accumulated_writeback.extend(std::mem::take(
                &mut self.coherence.pending_rw_writeback_sources,
            ));
        }

        // Re-publish the accumulated sources so the call site drains them.
        self.coherence
            .pending_rw_writeback_sources
            .extend(accumulated_writeback);

        Ok(Some(Value::junction(kind, results)))
    }

    /// Whether the core candidate of operator `name` takes a junction whole
    /// (a `Mu` parameter), so that a junction argument is never threaded over
    /// the family, even when the program adds candidates of its own: the core
    /// truthiness prefixes (Red's `prefix:<!>` over its AST types left
    /// `!any()` an `any()` instead of `True`).
    // Cost: O(1).
    pub(crate) fn core_candidate_takes_junction(name: &str) -> bool {
        matches!(
            name,
            "prefix:<!>" | "prefix:<?>" | "prefix:<so>" | "prefix:<not>"
        )
    }

    /// Autothread a by-name call of a user routine family reached through a
    /// code value (a lexically imported `proto`/`multi` dispatcher, `&compare`):
    /// a Junction argument that no candidate takes as a whole is threaded, one
    /// call per eigenstate, as the `CallFunc` path does. `None` when no
    /// argument needs threading.
    // Cost: O(c * p) to decide (c = candidates of the family, p = parameters),
    // then one call per eigenstate of the threaded Junction.
    pub(crate) fn autothread_family_call_by_name(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let junction_indices: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, v)| Self::extract_junction_from_arg(v).is_some())
            .map(|(i, _)| i)
            .collect();
        if junction_indices.is_empty()
            || name.starts_with("__mutsu_")
            || Self::core_candidate_takes_junction(name)
        {
            return Ok(None);
        }
        let Some(pds) = self.get_func_param_defs_for_autothread(name, args) else {
            return Ok(None);
        };
        let indices = self.autothread_indices_for_params(args, &junction_indices, &pds);
        if indices.is_empty() {
            return Ok(None);
        }
        let idx = self.pick_autothread_junction_index(args, &indices);
        let Some((kind, values, pair_key)) = Self::extract_junction_from_arg(&args[idx]) else {
            return Ok(None);
        };
        let mut results = Vec::with_capacity(values.len());
        for eigenstate in values.iter() {
            let mut threaded = args.to_vec();
            threaded[idx] = match &pair_key {
                Some(key) => Value::pair(key.clone(), eigenstate.clone()),
                None => eigenstate.clone(),
            };
            results.push(self.call_user_family_by_name(name, threaded)?);
        }
        Ok(Some(Value::junction(kind, results)))
    }

    /// Whether a call of the routine `name` enters a wrapper that `.wrap` put
    /// around it. A bound `$!do` body, which every `is native` routine has, is
    /// the routine's own body.
    // Cost: as `wrapped_sub_for_call_mut`, plus O(c), c = wrappers.
    fn call_enters_wrapper(&mut self, name: &str) -> bool {
        let Some(wrapped) = self.wrapped_sub_for_call_mut(name) else {
            return false;
        };
        let wrapped = Interpreter::unwrap_callable_mixin(wrapped);
        let chain = match wrapped.view() {
            ValueView::Sub(data) => self.wrap_chain_of(&data),
            _ => None,
        };
        // A family without a chain of its own has a wrapped candidate.
        chain.is_none_or(|chain| {
            chain
                .iter()
                .any(|(handle, _)| *handle != crate::value::routine_cell::DO_BODY_HANDLE)
        })
    }

    /// Extract junction from an argument, handling both positional and named (Pair) args.
    /// Returns (kind, values, pair_key) where pair_key is Some(key) for Pair args.
    pub(crate) fn extract_junction_from_arg(
        val: &Value,
    ) -> Option<(crate::value::JunctionKind, Arc<Vec<Value>>, Option<String>)> {
        if let ValueView::Pair(key, inner) = val.view() {
            unwrap_junction_value(inner).map(|(k, v)| (k, v, Some(key.clone())))
        } else {
            unwrap_junction_value(val).map(|(k, v)| (k, v, None))
        }
    }

    /// Pick the junction argument to thread over, by Raku's priority: the
    /// positionals ahead of the named arguments, and among either the leftmost
    /// all/none junction, else the leftmost any/one.
    // Cost: O(n), n = entries of `indices`.
    pub(crate) fn pick_autothread_junction_index(
        &self,
        args: &[Value],
        indices: &[usize],
    ) -> usize {
        use crate::value::JunctionKind::{All, None as JNone};
        let rank = |idx: usize| {
            let (kind, _, key) = Self::extract_junction_from_arg(&args[idx])?;
            Some((key.is_some(), !matches!(kind, All | JNone)))
        };
        // `min_by_key` keeps the leftmost of equal ranks.
        indices
            .iter()
            .copied()
            .min_by_key(|&idx| rank(idx).unwrap_or((true, true)))
            .unwrap_or(0)
    }

    /// Get CALL-ME override for a function name (extracted from exec_call_func_op).
    pub(super) fn get_call_me_override(&self, name: &str) -> Option<Value> {
        self.env()
            .get(&format!("&{}", name))
            .cloned()
            .and_then(|callable| {
                let has_call_me = if let ValueView::Mixin(_, mixins) = callable.view() {
                    mixins.keys().any(|key| {
                        key.strip_prefix("__mutsu_role__")
                            .is_some_and(|rn| self.types.role_has_method(rn, "CALL-ME"))
                    })
                } else {
                    false
                };
                if has_call_me { Some(callable) } else { None }
            })
    }

    /// Check if any method call arguments are Junctions that need auto-threading.
    /// Returns Some(result) if auto-threading was performed, None otherwise.
    pub(super) fn maybe_autothread_method_args(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        // Don't auto-thread args for methods that natively handle junctions
        // or that accept Mu/Junction arguments (matchers, comparators, etc.)
        // `Junction.ACCEPTS(Mu \topic)`: a type over `Junction` takes one whole.
        if method == "ACCEPTS"
            && let ValueView::Package(name) = target.view()
            && self.type_is_over_junction(name.as_str())
        {
            return Ok(None);
        }
        let multi_accepts = method == "ACCEPTS" && self.user_multi_accepts_threads(target, args)?;
        if !multi_accepts
            && matches!(
                method,
                "Bool"
                | "so"
                | "WHAT"
                | "WHICH"
                | "^name"
                | "gist"
                | "Str"
                | "defined"
                | "THREAD"
                | "raku"
                | "return"
                // `.assuming(|args)` keeps a junction for the call it primes.
                | "assuming"
                // Methods that accept matchers/code blocks where junctions are used as values
                | "grep"
                | "first"
                | "map"
                | "sort"
                | "min"
                | "max"
                | "minmax"
                | "classify"
                | "categorize"
                | "reduce"
                | "produce"
                | "supply"
                | "unique"
                | "repeated"
                | "squish"
                | "race"
                | "hyper"
                // Collection methods that accept any value
                | "push"
                | "unshift"
                | "append"
                | "prepend"
                | "cmp"
                | "STORE"
                | "AT-POS"
                | "AT-KEY"
                | "ASSIGN-POS"
                | "ASSIGN-KEY"
                | "BIND-POS"
                | "BIND-KEY"
                | "EXISTS-POS"
                | "EXISTS-KEY"
                | "DELETE-POS"
                | "DELETE-KEY"
                // Type checks take their argument as `Mu`. (`can` takes a
                // name, so `$x.can("a" | "b")` threads, as in Rakudo.)
                | "isa"
                | "does"
                | "FALLBACK"
                // `IO::Path.dir(Mu :$test)` asks the junction about each name.
                | "dir"
                // IO and output
                | "say"
                | "print"
                | "put"
                | "note"
                | "printf"
                | "sprintf"
            )
        {
            return Ok(None);
        }

        // `Metamodel::Primitives` methods (`parameterize_type`, `is_type`, ...)
        // take their arguments as `Mu`: a Junction is an ordinary value there.
        if is_metamodel_primitives(target) {
            return Ok(None);
        }

        // Find junction arg indices (including junctions inside named Pair args)
        let junction_indices: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, v)| {
                if v.is_any_pair_value()
                    && let ValueView::Pair(_, val) = v.view()
                {
                    return unwrap_junction_value(val).is_some();
                }
                unwrap_junction_value(v).is_some()
            })
            .map(|(i, _)| i)
            .collect();

        if junction_indices.is_empty() {
            return Ok(None);
        }

        // When the receiver is a user class instance whose method we can resolve,
        // apply the same parameter rules the sub path uses: a junction bound by a
        // slurpy (`*%query`, `*@a`) or by a `Mu`/`Junction`-typed parameter is
        // passed whole, not threaded. Without this a junction NAMED argument to a
        // `method m(*%query)` called the method once per eigenstate and handed
        // back a junction of results (`XML::Element.lookfor(:class(Nil | "skip"))`
        // answered `any(elem, elem)` instead of the two matching elements).
        // A method we cannot resolve — a native method, a non-instance receiver —
        // keeps the previous "thread every junction argument" behaviour.
        //
        // `new`/`bless` are special-cased the other way (#8355): their
        // receiver is normally the TYPE OBJECT (`ValueView::Package`), which
        // the arm below never touched, so a junction named argument threaded
        // unconditionally. But rakudo's *default* constructor is not a
        // dispatch position at all -- `new`/`bless` collect their named
        // arguments straight into `*%attrinit`, so a junction there is a
        // plain VALUE to store, never an autothreading trigger. A CLASS THAT
        // DEFINES ITS OWN `new`/`bless` is an ordinary method dispatch, so it
        // still follows the ordinary per-parameter rules above (a
        // `self.bless(x => $x)` inside a custom `new` targets the type
        // object the same way the default constructor does, so the class
        // name is read off `ValueView::Package` here, not just `Instance`).
        let junction_indices = if matches!(method, "new" | "bless") {
            let class_name_sym = match target.view() {
                ValueView::Package(name) => Some(name),
                ValueView::Instance { class_name, .. } => Some(class_name),
                _ => None,
            };
            match class_name_sym {
                Some(name) => {
                    let resolved_args: Vec<Value> = args.iter().map(unwrap_junction_deep).collect();
                    match self.resolve_method_with_owner(name.as_str(), method, &resolved_args)? {
                        Some((_, def)) => self.autothread_indices_for_method_params(
                            args,
                            &junction_indices,
                            &def.param_defs,
                        ),
                        // No user `new`: the native constructor. A class whose
                        // `new` declares typed positional parameters threads
                        // like any such method; the default constructor does
                        // not (the junction is a stored value).
                        std::option::Option::None
                            if method == "new" && native_new_threads_junctions(name.as_str()) =>
                        {
                            junction_indices
                        }
                        std::option::Option::None => Vec::new(),
                    }
                }
                std::option::Option::None => junction_indices,
            }
        } else {
            // A metaobject receiver (`self.kind: |args` inside `method
            // ^parameterize`) reaches the metamethod the type declared as
            // `^kind`; its parameters decide threading like any other method's.
            if multi_accepts {
                junction_indices
            } else if let Some(indices) =
                self.how_metamethod_autothread_indices(target, method, args, &junction_indices)?
            {
                indices
            } else if let ValueView::Instance { class_name, .. } = target.view()
                && Self::is_metamodel_how(&class_name)
            {
                // A built-in metaobject's methods take their arguments as
                // `Mu` (`$j.HOW.isa($j, Junction)` is 1, not a junction).
                Vec::new()
            } else {
                // A type-object receiver (`Path::Finder.skip-dir(any(...))`) binds
                // its parameters by the same rules as an instance: a `Mu` parameter
                // takes the junction whole.
                match target.view() {
                    ValueView::Instance { class_name, .. } | ValueView::Package(class_name)
                        if let Some(pds) =
                            self.proto_method_with_body_params(class_name.as_str(), method) =>
                    {
                        // A `proto method` with a body binds its own signature
                        // first: a `|capture` proto takes the junction whole,
                        // runs its body, and its `{*}` threads (LibTmux's
                        // `proto method command(|operation)` refuses a
                        // Junction before dispatch).
                        self.autothread_indices_for_method_params(args, &junction_indices, &pds)
                    }
                    ValueView::Instance { class_name, .. } | ValueView::Package(class_name) => {
                        let resolved_args: Vec<Value> =
                            args.iter().map(unwrap_junction_deep).collect();
                        // A private call (`self!m($j)`) carries the `!` in its name:
                        // its candidates are the private methods, which the public
                        // lookup never finds, so it would thread every junction even
                        // when the parameter is `Mu` (#15842).
                        let resolved = if method.starts_with('!') {
                            self.resolve_private_method_for_vm_sym(
                                class_name,
                                Symbol::intern(method),
                                &resolved_args,
                            )?
                            .map(|(owner, def)| (owner, (*def).clone()))
                        } else {
                            self.resolve_method_with_owner(
                                class_name.as_str(),
                                method,
                                &resolved_args,
                            )?
                        };
                        // A wrapped method binds its arguments to the outermost
                        // wrapper's signature first: a `|capture` wrapper takes a
                        // junction whole and its `callsame` threads it later.
                        let wrapper = match &resolved {
                            Some((owner, def)) if !method.starts_with('!') => self
                                .method_call_outermost_wrapper(
                                    class_name.as_str(),
                                    method,
                                    owner.as_str(),
                                    def,
                                ),
                            _ => None,
                        };
                        let wrapper_params = wrapper.as_ref().and_then(|w| match w.view() {
                            ValueView::Sub(data) => Some(data.param_defs.clone()),
                            _ => None,
                        });
                        match resolved {
                            Some(_) if let Some(pds) = wrapper_params => {
                                // The wrapper receives `[invocant, ...args]`.
                                let mut call_args = Vec::with_capacity(args.len() + 1);
                                call_args.push(target.clone());
                                call_args.extend(args.iter().cloned());
                                let shifted: Vec<usize> =
                                    junction_indices.iter().map(|i| i + 1).collect();
                                self.autothread_indices_for_params(&call_args, &shifted, &pds)
                                    .into_iter()
                                    .filter_map(|i| i.checked_sub(1))
                                    .collect()
                            }
                            Some((_, def)) => {
                                let mut indices = self.autothread_indices_for_method_params(
                                    args,
                                    &junction_indices,
                                    &def.param_defs,
                                );
                                if def.is_multi {
                                    self.retain_indices_no_candidate_takes_whole(
                                        class_name.as_str(),
                                        method,
                                        args,
                                        &mut indices,
                                    );
                                }
                                indices
                            }
                            // No candidate binds the eigenstates; one may
                            // bind the junction (`multi method m(Junction $j)`
                            // alone).
                            std::option::Option::None => {
                                let mut indices = junction_indices;
                                self.retain_indices_no_candidate_takes_whole(
                                    class_name.as_str(),
                                    method,
                                    args,
                                    &mut indices,
                                );
                                indices
                            }
                        }
                    }
                    // A role-mixed value (`$v but role { multi method m(Junction $j) }`)
                    // binds by the candidates its composed roles declare, as
                    // a class instance binds by its class's.
                    ValueView::Mixin(_, mixins) => {
                        let roles: Vec<String> = mixins
                            .keys()
                            .filter_map(|k| k.strip_prefix("__mutsu_role__"))
                            .map(str::to_string)
                            .collect();
                        let mut indices = junction_indices;
                        self.retain_indices_no_owner_candidate_takes_whole(
                            &roles,
                            method,
                            args,
                            &mut indices,
                        );
                        indices
                    }
                    _ => junction_indices,
                }
            }
        };
        if junction_indices.is_empty() {
            return Ok(None);
        }

        // Pick the junction to thread over based on priority
        let thread_idx = self.pick_autothread_junction_index(args, &junction_indices);

        let (kind, values, is_pair) = match Self::extract_junction_from_arg(&args[thread_idx]) {
            Some((k, v, p)) => (k, v, p),
            std::option::Option::None => return Ok(None),
        };

        // Get instance identity for refreshing target after each call
        let target_identity = match target.view() {
            ValueView::Instance { class_name, id, .. } => Some((class_name.resolve(), id)),
            _ => None,
        };

        // Thread over the chosen junction
        let mut results = Vec::with_capacity(values.len());
        let mut current_target = target.clone();
        for eigenstate in values.iter() {
            let mut threaded_args = args.to_vec();
            if let Some(ref pair_key) = is_pair {
                threaded_args[thread_idx] = Value::pair(pair_key.clone(), eigenstate.clone());
            } else {
                threaded_args[thread_idx] = eigenstate.clone();
            }

            // Recursively check for more junctions
            if let Some(recursive_result) =
                self.maybe_autothread_method_args(&current_target, method, &threaded_args)?
            {
                results.push(recursive_result);
            } else {
                // No more junctions — actually call the method
                let r = if let Some(nr) =
                    self.try_native_method(&current_target, Symbol::intern(method), &threaded_args)
                {
                    nr?
                } else {
                    self.try_compiled_method_or_interpret(
                        current_target.clone(),
                        method,
                        threaded_args,
                    )?
                };
                results.push(r);
            }

            // Mark env as dirty so subsequent reads see updated values

            // Refresh the target from the environment to pick up attribute mutations
            if let Some((ref cn, id)) = target_identity
                && let Some(refreshed) = self.find_instance_in_env(cn, id)
            {
                current_target = refreshed;
            }
        }

        Ok(Some(Value::junction(kind, results)))
    }

    /// A Junction argument is dispatched whole when ANY candidate of a multi
    /// method takes it as `Mu`/`Junction` at that position (rakudo tries the
    /// candidates with the Junction as it is and threads it only when none
    /// accepts): drop those indices from `indices`. The candidate chosen by the
    /// eigenstate (an `Any` one) must not decide for the others (#15842,
    /// Data::Dump::Tree's `multi method get_header (Junction $j)`).
    // Cost: O(c * p), c = candidates in the MRO, p = their parameters.
    pub(super) fn retain_indices_no_candidate_takes_whole(
        &mut self,
        class_name: &str,
        method: &str,
        args: &[Value],
        indices: &mut Vec<usize>,
    ) {
        if indices.is_empty() {
            return;
        }
        let owners: Vec<String> = self
            .types
            .class_mro(class_name)
            .iter()
            .map(|cn| cn.resolve())
            .collect();
        self.retain_indices_no_owner_candidate_takes_whole(&owners, method, args, indices);
    }

    /// [`Self::retain_indices_no_candidate_takes_whole`] over an explicit list
    /// of method owners (a class's MRO, or the roles a mixin composes).
    /// Cost: O(o * c * p), o = owners, c = candidates, p = parameters.
    fn retain_indices_no_owner_candidate_takes_whole(
        &mut self,
        owners: &[String],
        method: &str,
        args: &[Value],
        indices: &mut Vec<usize>,
    ) {
        if indices.is_empty() {
            return;
        }
        let bare = method.strip_prefix('!').unwrap_or(method);
        let mut overloads = Vec::new();
        for cn in owners {
            if let Some(found) = self
                .types
                .registry()
                .get_method_overloads_with_role_fallback(cn.as_str(), bare)
            {
                overloads.extend(found.iter().cloned());
            }
        }
        let is_private = method.starts_with('!');
        // Only a candidate that can bind this many positionals takes the
        // Junction whole: `multi method m(Int $x)` says nothing about the
        // second argument of `$o.m("a" | "b", "c" & "d")`, which the
        // `(Str, Str)` candidate threads.
        let positional_args = args.iter().filter(|a| !a.is_string_pair_value()).count();
        let mut keep = Vec::with_capacity(indices.len());
        for &idx in indices.iter() {
            let whole = overloads.iter().any(|def| {
                def.is_private == is_private
                    && candidate_binds_positional_count(&def.param_defs, positional_args)
                    && self
                        .autothread_indices_for_method_params(args, &[idx], &def.param_defs)
                        .is_empty()
            });
            if !whole {
                keep.push(idx);
            }
        }
        *indices = keep;
    }

    /// Whether the proto parameter at positional `idx` is declared `Mu` /
    /// `Junction` (or a smiley of them): the proto itself binds the Junction
    /// whole, so `{*}` must not thread it. A slurpy or absent parameter says
    /// nothing.
    // Cost: O(p), p = parameters of the proto.
    pub(crate) fn proto_param_takes_junction_whole(
        pds: &[crate::ast::ParamDef],
        idx: usize,
    ) -> bool {
        pds.iter()
            .filter(|pd| !pd.named && !pd.is_invocant)
            .nth(idx)
            .is_some_and(|pd| {
                !(pd.slurpy || pd.onearg || pd.double_slurpy)
                    && pd.type_constraint.as_deref().is_some_and(|tc| {
                        let nominal = crate::runtime::types::strip_type_smiley(nominal_type(tc)).0;
                        matches!(nominal, "Mu" | "Junction")
                    })
            })
    }

    /// Rakudo quirk: a class that declares `multi method ACCEPTS` without a
    /// `proto` of its own gets a dispatcher that autothreads a Junction
    /// argument even when the candidate binds it as `Mu` (a plain `method
    /// ACCEPTS(Mu \\K)` or an explicit proto does not). `Kind`'s `Refine`
    /// relies on it (`$junction := self.ACCEPTS: $junction` is a Junction of
    /// subs). Measured with `raku`; no other method name behaves so.
    // Cost: O(m), m = methods of the receiver's class chain.
    fn user_multi_accepts_threads(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let class_name = match target.view() {
            ValueView::Instance { class_name, .. } | ValueView::Package(class_name) => {
                class_name.resolve()
            }
            _ => return Ok(false),
        };
        if !self.has_user_method(&class_name, "ACCEPTS")
            || self.lookup_proto_method(&class_name, "ACCEPTS").is_some()
        {
            return Ok(false);
        }
        // A candidate for a `Junction` takes it whole.
        let whole = self.resolve_method_with_owner(&class_name, "ACCEPTS", args)?;
        if whole.is_some_and(|(_, def)| {
            def.param_defs.iter().any(|pd| {
                pd.type_constraint
                    .as_deref()
                    .is_some_and(|tc| self.type_is_over_junction(tc))
            })
        }) {
            return Ok(false);
        }
        let resolved_args: Vec<Value> = args.iter().map(unwrap_junction_deep).collect();
        Ok(self
            .resolve_method_with_owner(&class_name, "ACCEPTS", &resolved_args)?
            .is_some_and(|(_, def)| def.is_multi))
    }

    /// The junction arguments that autothread when `target` is a metaobject
    /// receiving a metamethod the type declared itself (`^kind` reached as
    /// `self.kind: ...`), decided by that metamethod's own parameters (a
    /// `Mu` parameter or a capture takes the junction whole). `None` when
    /// `target` is not such a call.
    // Cost: O(p), p = parameters of the metamethod.
    pub(crate) fn how_metamethod_autothread_indices(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
        junction_indices: &[usize],
    ) -> Result<Option<Vec<usize>>, RuntimeError> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return Ok(None);
        };
        if !Self::is_metamodel_how(&class_name) || method.starts_with('^') {
            return Ok(None);
        }
        // A metamethod's first argument is the type object it describes
        // (`$obj.^kind(..)` is `$obj.HOW.kind($obj, ..)`).
        let Some(ValueView::Package(owner)) = args.first().map(Value::view) else {
            return Ok(None);
        };
        let owner = owner.resolve();
        let meta_name = format!("^{method}");
        if !self.has_user_method(&owner, &meta_name) {
            return Ok(None);
        }
        let resolved_args: Vec<Value> = args.iter().map(unwrap_junction_deep).collect();
        let Some((_, def)) = self.resolve_method_with_owner(&owner, &meta_name, &resolved_args)?
        else {
            return Ok(None);
        };
        Ok(Some(self.autothread_indices_for_method_params(
            args,
            junction_indices,
            &def.param_defs,
        )))
    }

    /// Find an instance in the environment by class name and id.
    /// Used to refresh a target after mutation during auto-threading.
    fn find_instance_in_env(&self, class_name: &str, id: u64) -> Option<Value> {
        for v in self.env().values() {
            if let ValueView::Instance {
                class_name: cn,
                id: vid,
                ..
            } = v.view()
                && cn.as_str() == class_name
                && vid == id
            {
                return Some(v.clone());
            }
        }
        None
    }

    /// [`Self::autothread_indices_for_params`] for a method called with `args`
    /// that leave the invocant out: a declared invocant (`method m(K $s: $x)`,
    /// `method m(K: $x)`) is no position an argument binds to.
    // Cost: O(j * p), j = junction arguments, p = parameters.
    pub(crate) fn autothread_indices_for_method_params(
        &mut self,
        args: &[Value],
        junction_indices: &[usize],
        pds: &[crate::ast::ParamDef],
    ) -> Vec<usize> {
        match pds.split_first() {
            Some((first, rest)) if first.is_invocant => {
                self.autothread_indices_for_params(args, junction_indices, rest)
            }
            _ => self.autothread_indices_for_params(args, junction_indices, pds),
        }
    }

    /// Try to get param_defs for a function to determine which params accept Junction.
    /// Narrow `junction_indices` to the arguments whose *parameter* does not
    /// accept a `Junction` — the ones Raku actually auto-threads over. A
    /// parameter typed `Mu`/`Junction` (or a subset resolving to one) binds the
    /// junction whole, and so does any slurpy: `*@a` / `+@a` / `**@a` collect
    /// positionals as raw values, and a slurpy hash (`*%h`, `+%h`, the implicit
    /// `%_`) collects named arguments the same way. Shared by the sub and the
    /// method call paths so both obey one rule.
    pub(crate) fn autothread_indices_for_params(
        &mut self,
        args: &[Value],
        junction_indices: &[usize],
        pds: &[crate::ast::ParamDef],
    ) -> Vec<usize> {
        let accepts_junction = |me: &Self, pd: &crate::ast::ParamDef| -> bool {
            let Some(tc) = &pd.type_constraint else {
                // No type constraint means default Any — needs auto-threading.
                return false;
            };
            // For coercion types like `Bool(Mu)`, the nominal type is the inner
            // type (Mu here) — autothreading is based on the nominal. A subset
            // whose ultimate base type is Mu/Junction passes the junction
            // through to its where-clause check as well.
            let nominal = crate::runtime::types::strip_type_smiley(nominal_type(tc.as_str())).0;
            if matches!(nominal, "Mu" | "Junction") {
                return true;
            }
            matches!(
                me.types.resolve_subset_base_type(nominal).as_str(),
                "Mu" | "Junction"
            )
        };
        let mut out = Vec::new();
        for &idx in junction_indices {
            // A named arg (Pair) — find the matching named param.
            if let ValueView::Pair(key, _) = args[idx].view() {
                // An alias (`:socket-name(:$socket)`) is passed by any name
                // of its chain.
                if let Some(pd) = pds.iter().find(|pd| {
                    pd.named
                        && !pd.slurpy
                        && !pd.double_slurpy
                        && (pd.name == *key
                            || crate::value::signature::collect_named_names(pd, &pd.name, false)
                                .iter()
                                .any(|n| n == key))
                }) {
                    if !accepts_junction(self, pd) {
                        out.push(idx);
                    }
                    continue;
                }
                // No explicit named param matched. A slurpy hash (`*%h`, the
                // implicit `%_`, `+%h`) captures the named argument as a raw
                // value, so a Junction is stored as-is rather than threaded.
                // A slurpy hash is a slurpy param whose sigil is `%` (a slurpy
                // `*@a` only collects positionals, not named args).
                // A capture (`|c`, slurpy and sigilless) takes it whole too.
                let has_slurpy_hash = pds.iter().any(|pd| {
                    ((pd.slurpy || pd.double_slurpy || pd.onearg) && pd.name.starts_with('%'))
                        || (pd.slurpy && pd.sigilless)
                });
                if !has_slurpy_hash {
                    out.push(idx); // No slurpy hash to collect it — auto-thread
                }
                continue;
            }

            // Positional arg — find the corresponding positional param.
            let positional_pds: Vec<&crate::ast::ParamDef> =
                pds.iter().filter(|pd| !pd.named).collect();
            // A positional past the last declared one is collected by a slurpy
            // if there is one, and is an arity error otherwise; either way it is
            // not threaded.
            let position = args[..idx]
                .iter()
                .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                .count();
            if let Some(pd) = positional_pds.get(position)
                && !(pd.slurpy || pd.onearg || pd.double_slurpy)
                && !accepts_junction(self, pd)
            {
                out.push(idx);
            }
        }
        out
    }

    pub(crate) fn get_func_param_defs_for_autothread(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Vec<crate::ast::ParamDef>> {
        // A `proto` with a body binds its own signature first: a `|capture`
        // proto takes the Junction whole and its `{*}` threads.
        if let Some(proto) = self.resolve_proto_function_shared(name)
            && Interpreter::proto_has_own_body(&proto)
        {
            return Some(proto.param_defs.as_ref().clone());
        }
        // A candidate that takes the Junction whole (`Junction $j`, `Mu $x`) wins
        // over threading, whatever the other candidates declare: rakudo tries the
        // Junction as it is first and threads only when nothing accepts it.
        // Resolve with the real arguments first so that candidate is the one whose
        // parameters decide.
        if let Some(def) = loan_env!(self, resolve_function_with_types(name, args))
            .ok()
            .flatten()
        {
            let junction_indices: Vec<usize> = args
                .iter()
                .enumerate()
                .filter(|(_, v)| unwrap_junction_value(v).is_some())
                .map(|(i, _)| i)
                .collect();
            if self
                .autothread_indices_for_params(args, &junction_indices, &def.param_defs)
                .len()
                < junction_indices.len()
            {
                return Some(def.param_defs.as_ref().clone());
            }
        }
        // Replace junction args with non-junction placeholder values for type resolution
        let resolved_args: Vec<Value> = args.iter().map(unwrap_junction_deep).collect();
        if let Some(def) = loan_env!(self, resolve_function_with_types(name, &resolved_args))
            .ok()
            .flatten()
        {
            return Some(def.param_defs.as_ref().clone());
        }
        // Native operators (infix:<eq>, prefix:<!>, etc.) are not in the function
        // registry but never accept Mu or Junction — synthesize Any-typed param defs
        // so Junction args autothread through them (e.g. `&CALLER::LEXICAL::("infix:<eq>")`
        // called from Test.rakumod's `cmp-ok` with a Junction expected value).
        // A core routine none of whose candidates takes a Junction whole
        // (`abs`, `chr`, `uc`) threads the same way (#18098).
        // So does a multi none of whose candidates takes the first value:
        // rakudo calls it for each value and reports that value's failure.
        let threads_all = super::vm_core_routine_autothread::core_routine_threads_junctions(name)
            || self.has_multi_candidates_cached(name);
        if threads_all
            || ((name.starts_with("infix:<")
                || name.starts_with("prefix:<")
                || name.starts_with("postfix:<"))
                && name.ends_with('>'))
        {
            let n = if threads_all {
                args.len()
            } else if name.starts_with("prefix:<") || name.starts_with("postfix:<") {
                1usize
            } else {
                2usize
            };
            let pd = crate::ast::ParamDef {
                multi_invocant: false,
                ..crate::ast::ParamDef::blank(String::new())
            };
            return Some(vec![pd; n]);
        }
        None
    }
}

/// Extract the NOMINAL type from a type constraint string.
///
/// Raku coercion types like `Bool(Mu)` mean "accept Mu (the nominal type) and
/// coerce it to Bool". For autothreading purposes, only the nominal type matters:
/// a `Bool(Mu)` parameter accepts Mu (which includes Junction), so no threading.
///
/// Examples:
///   `"Bool(Mu)"` → `"Mu"` (nominal = Mu, accepts Junction)
///   `"Str(Any)"` → `"Any"` (nominal = Any, does thread)
///   `"Bool"`     → `"Bool"` (no coercion)
fn nominal_type(type_constraint: &str) -> &str {
    // `CoerceTo(NominalType)` — extract the inner type
    crate::type_smiley::split_coercion(type_constraint)
        .map_or(type_constraint, |(_, source)| source)
}

/// Unwrap a Junction value (possibly through Scalar wrapper).
pub(super) fn unwrap_junction_value(
    val: &Value,
) -> Option<(crate::value::JunctionKind, Arc<Vec<Value>>)> {
    // A variable argument (`g($x)` with `Mu $x`) arrives wrapped in a
    // varref carrying the variable's declared type; the Junction is its
    // value (#13148).
    if let Some((_, inner, _)) = val.as_varref() {
        return unwrap_junction_value(inner);
    }
    // A variable passed by name arrives as its container.
    if val.is_container_ref() {
        return unwrap_junction_value(&val.deref_container());
    }
    // Tag-probed: a leaf or a lazy Match (whose `view()` would
    // materialize it) is no Junction.
    if !(val.is_junction_value() || val.is_scalar_item_value()) {
        return None;
    }
    match val.view() {
        ValueView::Junction { kind, values } => Some((kind, values.clone())),
        ValueView::Scalar(inner) => {
            if let ValueView::Junction { kind, values } = inner.view() {
                Some((kind, values.clone()))
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Whether `arg`, positional or a named argument's Pair, is a Junction:
/// `Interpreter::extract_junction_from_arg(arg).is_some()` without cloning the
/// eigenstates.
// Cost: O(1).
pub(super) fn arg_is_junction(arg: &Value) -> bool {
    // A chain of wrappers around one value, at most a few deep.
    fn holds(v: &Value) -> bool {
        if v.is_junction_value() {
            return true;
        }
        if v.is_container_ref() {
            return holds(&v.deref_container());
        }
        v.is_scalar_item_value()
            && matches!(v.view(), ValueView::Scalar(inner) if inner.is_junction_value())
    }
    // Tags first: a `view()` of a lazy Match, the argument of every block of a
    // substitution, would build it.
    let arg = arg.unwrap_varref();
    if arg.is_any_pair_value() {
        return matches!(arg.view(), ValueView::Pair(_, value) if holds(value.unwrap_varref()));
    }
    holds(arg)
}

/// Whether `arg` is a Junction, or a `Proxy`, whose FETCH may answer one: a
/// call with such an argument is threaded by the slow dispatch, which reads the
/// `Proxy` first.
// Cost: O(1).
pub(super) fn arg_may_thread(arg: &Value) -> bool {
    arg_is_junction(arg) || super::vm_call_helpers::bound_proxy(arg).is_some()
}

/// Whether a candidate with parameters `pds` accepts `n` positional
/// arguments (its invocant aside): at least its required positionals, and
/// at most its positionals unless a slurpy or capture takes the rest.
// Cost: O(p), p = parameters.
fn candidate_binds_positional_count(pds: &[crate::ast::ParamDef], n: usize) -> bool {
    let params: Vec<&crate::ast::ParamDef> = pds
        .iter()
        .filter(|pd| !pd.is_invocant && !pd.implicit_invocant)
        .collect();
    let positional = params.iter().filter(|pd| !pd.named && !pd.is_variadic());
    let count = positional.clone().count();
    let required = positional
        .filter(|pd| !(pd.optional_marker || pd.default.is_some()))
        .count();
    let takes_rest = params.iter().any(|pd| {
        !pd.named
            && ((pd.slurpy && !pd.name.starts_with('%'))
                || pd.double_slurpy
                || pd.onearg
                || pd.name.starts_with('|'))
    });
    n >= required && (takes_rest || n <= count)
}

/// Whether `target` is the `Metamodel::Primitives` type object, whose
/// methods never autothread a Junction argument.
// Cost: O(1).
pub(crate) fn is_metamodel_primitives(target: &Value) -> bool {
    target.is_package_value()
        && matches!(target.view(), ValueView::Package(name) if name == crate::sym!("Metamodel::Primitives"))
}

/// Recursively unwrap a Junction to get a non-junction eigenstate.
fn unwrap_junction_deep(val: &Value) -> Value {
    // A variable argument arrives wrapped in a varref (#13148).
    if let Some((_, inner, _)) = val.as_varref()
        && unwrap_junction_value(inner).is_some()
    {
        return unwrap_junction_deep(inner);
    }
    // A variable passed by name arrives as its container.
    if val.is_container_ref() {
        let held = val.deref_container();
        if unwrap_junction_value(&held).is_some() {
            return unwrap_junction_deep(&held);
        }
    }
    match val.view() {
        ValueView::Junction { values, .. } => {
            if let Some(first) = values.first() {
                unwrap_junction_deep(first)
            } else {
                Value::NIL
            }
        }
        ValueView::Scalar(inner) if matches!(inner.view(), ValueView::Junction { .. }) => {
            unwrap_junction_deep(inner)
        }
        ValueView::Pair(key, val) => {
            let inner = unwrap_junction_deep(val);
            if std::ptr::eq(val, &inner) {
                return val.clone();
            }
            Value::pair(key.clone(), inner)
        }
        _ => val.clone(),
    }
}

/// Core classes whose `new` is a method with typed (not `Mu` / slurpy)
/// parameters, so a Junction argument autothreads it: `Date.new(2022, 1|2, 5)`
/// is `any(Date.new(2022,1,5), Date.new(2022,2,5))`, as on rakudo. The
/// collection and default constructors (`Set.new(1|2)`, `Array.new`, ...)
/// are not listed: they store the Junction.
// Cost: O(1).
fn native_new_threads_junctions(class: &str) -> bool {
    matches!(
        class,
        "Date" | "DateTime" | "Rat" | "FatRat" | "Complex" | "Version" | "Duration" | "Num" | "Int"
    )
}
