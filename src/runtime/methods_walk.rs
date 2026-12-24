//! Implementation of `Mu.WALK(method-name, :roles, :super, :submethod, :name, :omit)`.
//!
//! WALK walks the receiver's class hierarchy (and optionally its composed roles)
//! looking up *own* candidates of the named method on each level. It returns a
//! callable: invoking it with `()` produces a list of the results of calling
//! each found method on the original invocant.
//!
//! Reference: <https://docs.raku.org/type/Any#method_WALK>
//!
//! Supported options for now:
//! - `:name<methodname>` — the method name (also accepted as the first
//!   positional argument)
//! - `:roles` — also include each composed role in BFS order
//! - `:super` — include parent classes (default)
//! - `:method` / `:submethod` — currently both are looked up via the same
//!   per-class method table; this is enough for what roast tests exercise.
//!
//! A runtime mixin (`$obj but Role`) is also a valid receiver: the mixed-in
//! role's own methods are visited FIRST, ahead of the base class chain (real
//! raku puts the mixin's anonymous pun class first in `.^mro`), regardless of
//! whether `:roles` was passed -- `:roles` only controls whether *statically
//! composed* (`class C does Role {}`) roles are additionally walked.
//!
//! The implementation pre-evaluates each method call eagerly when WALK is
//! invoked, then returns a no-arg `Sub` whose body returns the resulting
//! list literal. This keeps the result trivially callable as `WALK(...)()`
//! without needing a bespoke runtime callable kind.

use super::*;
use crate::ast::{Expr, Stmt};
use crate::env::Env;
use crate::symbol::Symbol;
use crate::value::Value;
use std::collections::HashSet;

impl Interpreter {

    pub(crate) fn try_walk_method(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        // Handle WALK on instances, type objects backed by a class def, or a
        // runtime mixin (`but`) layered on either. `mixin_role_names` collects
        // the role(s) mixed onto `target`: real raku puts a mixin's own pun
        // class FIRST in `.^mro` (`(Sub.new but R1).^mro` is `(Sub+{R1}) Sub
        // ... Any Mu`), so those roles' own candidates must be visited before
        // the base class chain below -- the same fix ADR-0019 E7 step 6 made
        // for `.^methods()`. See `todo/deep/adr0019-e5-e7-entry-routing.md`
        // "E7 step 7".
        let (receiver_class_name, mixin_role_names): (String, Vec<String>) = match target.view() {
            ValueView::Instance { class_name, .. } | ValueView::Package(class_name) => {
                self.types.mixin_class_walk_receiver(class_name.resolve())
            }
            ValueView::Mixin(_, mixins) => {
                let roles: Vec<String> = mixins
                    .keys()
                    .filter_map(|k| k.strip_prefix("__mutsu_role__").map(String::from))
                    .collect();
                (self.mop_receiver_owner(target), roles)
            }
            // A plain value (`1.WALK("Str")`): its built-in type's levels.
            _ => (self.mop_receiver_owner(target), Vec::new()),
        };
        if mixin_role_names.is_empty()
            && matches!(target.view(), ValueView::Package(_))
            && !self.types.registry().classes.contains_key(&receiver_class_name)
        {
            // A built-in type (e.g. `Grammar`) has no user `class_def`, but WALK
            // must still find its native methods. Resolve the method name from a
            // small table of WALKable built-in methods and return a single
            // candidate so `Grammar.WALK(:name<parse>)` yields a `.name`-able
            // candidate.
            return Ok(self.try_walk_builtin_type(target, &receiver_class_name, args));
        }

        // Parse arguments.
        let mut method_name: Option<String> = None;
        let mut want_roles = false;
        let mut want_methods = true;
        let mut want_submethods = true;
        let mut order = WalkOrder::Canonical; // default ordering
        let mut omit_cb: Option<Value> = None;
        let mut include_cb: Option<Value> = None;
        for arg in args {
            let named: Option<(String, &Value)> = match arg.view() {
                ValueView::Pair(k, v) => Some((k.clone(), v)),
                ValueView::ValuePair(k, v) => Some((k.to_string_value(), v)),
                _ => {
                    if method_name.is_none() {
                        method_name = Some(arg.to_string_value());
                    }
                    None
                }
            };
            if let Some((key, v)) = named {
                match key.as_str() {
                    "name" => method_name = Some(v.to_string_value()),
                    "roles" => want_roles = v.truthy(),
                    "omit" => omit_cb = Some(v.clone()),
                    "include" => include_cb = Some(v.clone()),
                    "methods" => want_methods = v.truthy(),
                    "submethods" => want_submethods = v.truthy(),
                    _ => {
                        // `:canonical`/`:super`/`:breadth`/`:ascendant`/`:descendant`
                        // /`:preorder`/`:postorder` select the ordering.
                        // `:method`/`:submethod` accepted; handled elsewhere or defaulted.
                        if let Some(o) = WalkOrder::from_adverb(&key)
                            && v.truthy()
                        {
                            order = o;
                        }
                    }
                }
            }
        }
        let Some(method_name) = method_name else {
            return Ok(None);
        };

        // Build the walk order: any runtime-mixed-in roles' OWN candidates come
        // first, UNCONDITIONALLY -- `:roles` only affects statically-composed
        // roles' submethods further down (they are visited via the class
        // chain already; see `build_walk_targets`'s own doc). A mixin role is
        // never composed into any class's method table, so its regular
        // methods are only reachable here. Then the class hierarchy, in the
        // requested order, optionally including composed roles.
        let mut walk_targets: Vec<(WalkKind, String)> = mixin_role_names
            .iter()
            .map(|r| (WalkKind::MixinRole, r.clone()))
            .collect();
        walk_targets.extend(self.build_walk_targets(&receiver_class_name, order, want_roles));

        // ADR-0019 Phase E box E7 step 7: shadow-check the CLASS-kind portion
        // of the default (`:canonical`) chain above (`build_walk_targets` /
        // ultimately `class_mro_readonly`) against the E4 resolver's own
        // canonical chain for the same receiver (`dispatch_owner_chain`,
        // TypeId-based). Scoped to `:canonical` only -- WALK's other
        // orderings are legitimate non-MRO traversals, not restatements of
        // MRO. `MUTSU_VM_STATS`-gated, zero behavior change.
        if matches!(order, WalkOrder::Canonical) && crate::vm::vm_stats::enabled() {
            let real_names: Vec<&str> = walk_targets
                .iter()
                .filter(|(k, _)| matches!(k, WalkKind::Class))
                .map(|(_, o)| o.as_str())
                .filter(|n| !matches!(*n, "Any" | "Mu" | "Cool"))
                .collect();
            let shadow_chain = self.dispatch_owner_chain(target);
            let shadow_names: Vec<&str> = shadow_chain
                .iter()
                .map(|t| t.as_str())
                .filter(|n| !matches!(*n, "Any" | "Mu" | "Cool"))
                .collect();
            let matched = real_names == shadow_names;
            crate::vm::vm_stats::record_walk_shadow_check(matched, || {
                format!("class={receiver_class_name} real={real_names:?} shadow={shadow_names:?}")
            });
        }

        // For each (kind, owner-name) that has an "own" candidate for the named
        // method, build a candidate closure `-> $inst, *@a { $inst.OWNER::name(|@a) }`.
        // Reusing qualified method-call dispatch (which already handles
        // submethods) means `$cand($instance)` and the batch-invoke share one
        // code path.
        let mut candidates: Vec<Value> = Vec::new();
        let mut matched: Vec<(WalkKind, String)> = Vec::new();
        for (kind, owner) in &walk_targets {
            let declared = match self.types.lookup_own_walk_method(
                kind,
                owner,
                &receiver_class_name,
                &method_name,
            ) {
                Some(m) => if m.is_submethod { want_submethods } else { want_methods },
                None => want_methods && self.walks_native_method(kind, owner, &method_name),
            };
            if declared
            {
                // `:include(&cb)` / `:omit(&cb)` filter by calling the callback
                // with the OWNER type object: keep the candidate only when
                // include (if given) returns truthy AND omit (if given) does not.
                if include_cb.is_some() || omit_cb.is_some() {
                    let owner_type = Value::package(Symbol::intern(owner));
                    if let Some(inc) = &include_cb {
                        let keep = self
                            .call_sub_value(inc.clone(), vec![owner_type.clone()])?
                            .truthy();
                        if !keep {
                            continue;
                        }
                    }
                    if let Some(om) = &omit_cb {
                        let drop = self
                            .call_sub_value(om.clone(), vec![owner_type.clone()])?
                            .truthy();
                        if drop {
                            continue;
                        }
                    }
                }
                candidates.push(make_walk_candidate(owner, &method_name));
                matched.push((kind.clone(), owner.clone()));
            }
        }

        Ok(Some(self.make_walk_list(
            candidates,
            target.clone(),
            &receiver_class_name,
            &method_name,
            &matched,
        )))
    }

    /// Whether `owner` is a built-in class whose own `method_name` a walk over
    /// a user class reaches (`Grammar.parse` below a user grammar).
    // Cost: O(1) expected.
    fn walks_native_method(&self, kind: &WalkKind, owner: &str, method_name: &str) -> bool {
        matches!(kind, WalkKind::Class)
            && !self.types.registry().classes.contains_key(owner)
            && (builtin_type_has_method(owner, method_name)
                || crate::builtins::method_introspection::native_method_row_exists(
                    owner,
                    method_name,
                ))
    }

    /// WALK over a built-in type that has no user `class_def`. Built-in types
    /// dispatch their methods natively (not through a `ClassDef.methods` table),
    /// so we consult a small table of well-known WALKable built-in methods. If
    /// the named method is one of them, return a `WalkList` with a single
    /// candidate named after the method; otherwise `None` (so dispatch reports
    /// "no such method").
    fn try_walk_builtin_type(
        &self,
        target: &Value,
        type_name: &str,
        args: &[Value],
    ) -> Option<Value> {
        // Parse the method name (named `:name<...>` or first positional).
        let mut method_name: Option<String> = None;
        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k == "name" => method_name = Some(v.to_string_value()),
                ValueView::ValuePair(k, v) if k.to_string_value() == "name" => {
                    method_name = Some(v.to_string_value())
                }
                ValueView::Pair(..) | ValueView::ValuePair(..) => {}
                _ if method_name.is_none() => method_name = Some(arg.to_string_value()),
                _ => {}
            }
        }
        let method_name = method_name?;
        if !builtin_type_has_method(type_name, &method_name) {
            return None;
        }
        let candidate = make_walk_candidate(type_name, &method_name);
        Some(self.make_walk_list(
            vec![candidate],
            target.clone(),
            type_name,
            &method_name,
            &[(WalkKind::Class, type_name.to_string())],
        ))
    }


    /// Construct a `WalkList` instance. Stored as a built-in `WalkList` class
    /// instance so it can be both list-iterated (its candidate closures, for
    /// `my @cands = $x.WALK(...)`) and invoked (`()`/`.invoke`). The matched
    /// targets (`kind|owner` pairs) plus the receiver class and method name are
    /// stored so the invoke path can resolve and call each method DIRECTLY —
    /// which is correct for role submethods, where a qualified-call closure would
    /// not resolve.
    fn make_walk_list(
        &self,
        candidates: Vec<Value>,
        invocant: Value,
        receiver_class: &str,
        method_name: &str,
        matched: &[(WalkKind, String)],
    ) -> Value {
        let targets: Vec<Value> = matched
            .iter()
            .map(|(kind, owner)| {
                let tag = match kind {
                    WalkKind::Class => "C",
                    WalkKind::Role => "R",
                    WalkKind::MixinRole => "M",
                };
                Value::str(format!("{tag}|{owner}"))
            })
            .collect();
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("candidates".to_string(), Value::real_array(candidates));
        attrs.insert("invocant".to_string(), invocant);
        attrs.insert("reversed".to_string(), Value::FALSE);
        attrs.insert("quiet".to_string(), Value::FALSE);
        attrs.insert("targets".to_string(), Value::real_array(targets));
        attrs.insert(
            "receiver_class".to_string(),
            Value::str(receiver_class.to_string()),
        );
        attrs.insert(
            "method_name".to_string(),
            Value::str(method_name.to_string()),
        );
        Value::make_instance(crate::sym!("WalkList"), attrs)
    }

    /// Invoke a WalkList: resolve and call each matched method DIRECTLY on the
    /// original invocant (correct for both class methods/submethods and role
    /// submethods), forwarding `args`. In quiet mode a thrown exception becomes a
    /// `Failure` in that slot. Slips are returned as-is.
    pub(crate) fn walk_list_invoke_direct(
        &mut self,
        walk_list: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Instance { attributes, .. } = walk_list.view() else {
            return Ok(Value::real_array(Vec::new()));
        };
        let (targets, invocant, receiver_class, method_name, reversed, quiet) = {
            let map = attributes.as_map();
            let targets: Vec<String> = match map.get("targets").map(Value::view) {
                Some(ValueView::Array(items, ..)) => {
                    items.iter().map(|v| v.to_string_value()).collect()
                }
                _ => Vec::new(),
            };
            let invocant = map.get("invocant").cloned().unwrap_or(Value::NIL);
            let receiver_class = map
                .get("receiver_class")
                .map(|v| v.to_string_value())
                .unwrap_or_default();
            let method_name = map
                .get("method_name")
                .map(|v| v.to_string_value())
                .unwrap_or_default();
            let reversed = matches!(
                map.get("reversed").map(Value::view),
                Some(ValueView::Bool(true))
            );
            let quiet = matches!(
                map.get("quiet").map(Value::view),
                Some(ValueView::Bool(true))
            );
            (
                targets,
                invocant,
                receiver_class,
                method_name,
                reversed,
                quiet,
            )
        };
        // Unwrap a `Mixin` invocant (`Sub.new but R1`) to the inner instance's
        // shared attribute cell, matching the general `does`-mixin unwrap
        // (`Self::self_instance_attrs`, `vm_var_assign_computed_attr.rs`) --
        // without it, a mixin's OWN (base-class) method candidates ran with an
        // empty attribute map.
        let attributes_map = Self::self_instance_attrs(&invocant)
            .map(|a| a.to_map())
            .unwrap_or_default();
        let mut order: Vec<String> = targets;
        if reversed {
            order.reverse();
        }
        // Rakudo invokes WALK candidates LAZILY: return a lazy list whose Nth pull
        // invokes the Nth MRO-level candidate (so `for WALK("foo")() { ... }` calls
        // exactly one method per iteration). `force_walk_pending` does the per-pull
        // call — nothing is invoked here.
        let mut ll = crate::value::LazyList::new_cached(Vec::new());
        ll.walk_pending = Some(std::sync::Mutex::new(crate::value::WalkPendingState {
            receiver_class,
            method_name,
            targets: order,
            args,
            invocant,
            attributes: attributes_map,
            quiet,
            idx: 0,
        }));
        Ok(Value::lazy_list(crate::gc::Gc::new(ll)))
    }

    /// Pull up to `needed` elements of a lazy `WALK(method)()` list by invoking
    /// the next MRO-level candidate(s) on demand (one method call per element).
    pub(crate) fn force_walk_pending(
        &mut self,
        list: &crate::value::LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        // Snapshot the immutable state + current index, releasing the lock before
        // any re-entrant method call (`run_resolved_method` needs `&mut self`).
        let (receiver_class, method_name, targets, args, invocant, attributes, quiet, mut idx) = {
            let st = list.walk_pending.as_ref().unwrap().lock().unwrap();
            (
                st.receiver_class.clone(),
                st.method_name.clone(),
                st.targets.clone(),
                st.args.clone(),
                st.invocant.clone(),
                st.attributes.clone(),
                st.quiet,
                st.idx,
            )
        };
        let mut produced: Vec<Value> = {
            let cache = list.cache.lock().unwrap();
            cache.as_ref().cloned().unwrap_or_default()
        };
        while produced.len() < needed && idx < targets.len() {
            let tag = targets[idx].clone();
            idx += 1;
            let (kind, owner) = match tag.split_once('|') {
                Some(("C", o)) => (WalkKind::Class, o.to_string()),
                Some(("R", o)) => (WalkKind::Role, o.to_string()),
                Some(("M", o)) => (WalkKind::MixinRole, o.to_string()),
                _ => continue,
            };
            let Some(method_def) =
                self.types.lookup_own_walk_method(&kind, &owner, &receiver_class, &method_name)
            else {
                // A built-in level's own method (`Grammar.parse`).
                if self.walks_native_method(&kind, &owner, &method_name) {
                    let qualified = crate::qualified::qualified_text(&owner, &method_name);
                    match self.call_method_with_values(
                        invocant.clone(),
                        qualified.as_str(),
                        args.clone(),
                    ) {
                        Ok(v) => produced.push(v),
                        Err(e) if quiet => produced.push(self.fail_error_to_failure_value(&e)),
                        Err(e) => return Err(e),
                    }
                }
                continue;
            };
            match self.run_resolved_method_compiled_or_treewalk(
                &receiver_class,
                &owner,
                &method_name,
                method_def,
                attributes.clone(),
                args.clone(),
                Some(invocant.clone()),
            ) {
                Ok((v, _)) => produced.push(v),
                Err(e) if quiet => produced.push(self.fail_error_to_failure_value(&e)),
                Err(e) => return Err(e),
            }
        }
        list.walk_pending.as_ref().unwrap().lock().unwrap().idx = idx;
        *list.cache.lock().unwrap() = Some(produced.clone());
        Ok(if produced.len() >= needed {
            produced[..needed].to_vec()
        } else {
            produced
        })
    }

    /// Return a copy of a `WalkList` instance with one boolean flag set. For
    /// `reversed` the flag is toggled relative to the current value so chained
    /// `.reverse` calls compose correctly.
    pub(crate) fn walk_list_with_flag(walk_list: &Value, flag: &str, value: bool) -> Value {
        let ValueView::Instance { attributes, .. } = walk_list.view() else {
            return walk_list.clone();
        };
        let mut attrs = attributes.to_map();
        let new_val = if flag == "reversed" {
            !matches!(
                attrs.get("reversed").map(Value::view),
                Some(ValueView::Bool(true))
            )
        } else {
            value
        };
        attrs.insert(flag.to_string(), Value::truth(new_val));
        Value::make_instance(crate::sym!("WalkList"), attrs)
    }

    fn build_walk_targets(
        &self,
        class_name: &str,
        order: WalkOrder,
        want_roles: bool,
    ) -> Vec<(WalkKind, String)> {
        let mut out: Vec<(WalkKind, String)> = Vec::new();
        let mut visited_classes: HashSet<String> = HashSet::new();
        let mut visited_roles: HashSet<String> = HashSet::new();

        // Walk classes in the requested order. For each class, add the class
        // itself and (if `:roles`) BFS over its composed roles.
        let class_chain: Vec<String> = self.walk_class_order(class_name, order);

        // Every class ends in the levels each value has, which a walk from the
        // top starts with; `:super` walks the written parents only.
        let base_levels = || {
            self.types
                .class_mro_readonly(class_name)
                .unwrap_or_else(|| vec!["Any".to_string(), "Mu".to_string()])
                .into_iter()
                .filter(|n| matches!(n.as_str(), "Any" | "Mu" | "Cool"))
                .map(|n| (WalkKind::Class, n))
        };
        if matches!(order, WalkOrder::Descendant) {
            out.extend(base_levels().rev());
        }

        for cn in &class_chain {
            if cn == "Mu" || cn == "Any" || cn == "Cool" {
                continue;
            }
            if visited_classes.insert(cn.clone()) {
                out.push((WalkKind::Class, cn.clone()));
            }
            if !want_roles {
                continue;
            }
            // BFS over composed roles for this class.
            let initial: Vec<String> = self
                .types.registry()
                .class_composed_roles
                .get(cn)
                .cloned()
                .unwrap_or_default();
            let mut queue: std::collections::VecDeque<String> = initial.into_iter().collect();
            while let Some(role_name) = queue.pop_front() {
                let base = role_name
                    .split_once('[')
                    .map(|(b, _)| b.to_string())
                    .unwrap_or(role_name.clone());
                if !visited_roles.insert(base.clone()) {
                    continue;
                }
                out.push((WalkKind::Role, base.clone()));
                if let Some(parents) = self.types.registry().role_parents.get(&base) {
                    for p in parents {
                        let p_base = p
                            .split_once('[')
                            .map(|(b, _)| b.to_string())
                            .unwrap_or(p.clone());
                        if !visited_roles.contains(&p_base) {
                            queue.push_back(p_base);
                        }
                    }
                }
            }
        }
        if !matches!(order, WalkOrder::Descendant | WalkOrder::Super) {
            out.extend(base_levels());
        }
        out
    }

    /// Compute the ordered list of class names to walk for the requested
    /// ordering. All walks dedup keeping the FIRST occurrence. `Any`/`Mu`/`Cool`
    /// are excluded. Reverse-engineered from S12-introspection/walk.t:
    /// for `E is C is D`, `C is A is B`, `D is A` the receiver `E` yields
    /// canonical=ECDAB, super=CD, breadth=ECDAB, ascendant/preorder=ECABD,
    /// descendant=ABCDE.
    fn walk_class_order(&self, receiver: &str, ordering: WalkOrder) -> Vec<String> {
        let exclude = |n: &str| matches!(n, "Any" | "Mu" | "Cool");
        match ordering {
            WalkOrder::Canonical => self
                .types.class_mro_readonly(receiver)
                .unwrap_or_else(|| vec![receiver.to_string()])
                .into_iter()
                .filter(|n| !exclude(n))
                .collect(),
            WalkOrder::Super => self.types.walk_direct_parents(receiver),
            WalkOrder::Breadth => {
                let mut out = Vec::new();
                let mut seen = HashSet::new();
                let mut queue: std::collections::VecDeque<String> =
                    std::collections::VecDeque::new();
                queue.push_back(receiver.to_string());
                while let Some(c) = queue.pop_front() {
                    if exclude(&c) || !seen.insert(c.clone()) {
                        continue;
                    }
                    out.push(c.clone());
                    for p in self.types.walk_direct_parents(&c) {
                        queue.push_back(p);
                    }
                }
                out
            }
            WalkOrder::Ascendant => {
                // DFS preorder, dedup keeping first.
                let mut out = Vec::new();
                let mut seen = HashSet::new();
                self.walk_preorder(receiver, &mut out, &mut seen);
                out
            }
            WalkOrder::Descendant => {
                // DFS postorder, dedup keeping first.
                let mut out = Vec::new();
                let mut seen = HashSet::new();
                self.walk_postorder(receiver, &mut out, &mut seen);
                out
            }
        }
    }

    fn walk_preorder(&self, class_name: &str, out: &mut Vec<String>, seen: &mut HashSet<String>) {
        if matches!(class_name, "Any" | "Mu" | "Cool") {
            return;
        }
        if seen.insert(class_name.to_string()) {
            out.push(class_name.to_string());
        }
        for p in self.types.walk_direct_parents(class_name) {
            self.walk_preorder(&p, out, seen);
        }
    }

    fn walk_postorder(&self, class_name: &str, out: &mut Vec<String>, seen: &mut HashSet<String>) {
        if matches!(class_name, "Any" | "Mu" | "Cool") {
            return;
        }
        for p in self.types.walk_direct_parents(class_name) {
            self.walk_postorder(&p, out, seen);
        }
        if seen.insert(class_name.to_string()) {
            out.push(class_name.to_string());
        }
    }

}

/// Build a candidate closure that invokes `owner::method_name` on its first
/// argument, forwarding any additional arguments: `-> $inst, *@a { $inst.OWNER::name(|@a) }`.
fn make_walk_candidate(owner: &str, method_name: &str) -> Value {
    let qualified =
        Symbol::intern(crate::qualified::qualified_text(owner, method_name).as_str());
    let body = vec![Stmt::Expr(Expr::MethodCall {
        target: Box::new(Expr::Var("__walk_inst".to_string())),
        name: qualified,
        args: vec![Expr::Unary {
            op: crate::token_kind::TokenKind::Pipe,
            expr: Box::new(Expr::ArrayVar("__walk_args".to_string())), word: false,
        }],
        modifier: None,
        quoted: false, sugar: false,
    })];
    let inst_param = walk_param("__walk_inst", false);
    let slurpy_param = walk_param("@__walk_args", true);
    Value::make_sub(
        crate::sym!(""),
        // Each candidate behaves like the named method: `.name` returns the
        // method name (e.g. `Grammar.WALK(:name<parse>)` → candidate `.name`
        // is `parse`).
        Symbol::intern(method_name),
        vec!["__walk_inst".to_string(), "@__walk_args".to_string()],
        vec![inst_param, slurpy_param],
        body,
        false,
        Env::new(),
    )
}

/// Whether a built-in type (one with no user `class_def`) responds to a method
/// that WALK should surface. Built-in methods are dispatched natively in mutsu,
/// so there is no `ClassDef.methods` table to consult; this records the
/// well-known WALKable methods per built-in type.
fn builtin_type_has_method(type_name: &str, method: &str) -> bool {
    type_name == "Grammar" && super::GrammarParse::of(method).is_some()
}

/// Build a minimal `ParamDef` for a WALK candidate closure: a single positional
/// `$name`, or a slurpy `*@name` when `slurpy` is true.
fn walk_param(name: &str, slurpy: bool) -> crate::ast::ParamDef {
    crate::ast::ParamDef { spans: Default::default(), trait_host: Default::default(),
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: name.to_string(),
        default: None,
        multi_invocant: true,
        required: false,
        named: false,
        named_alias: false,
        slurpy,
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

#[derive(Debug, Clone, PartialEq, Eq)]
enum WalkKind {
    Class,
    /// A statically-composed role's own SUBMETHOD (regular methods of a
    /// composed role are already visited via the class chain).
    Role,
    /// A role mixed onto the receiver at runtime (`but`/`does`). Unlike a
    /// composed role, none of its methods are copied into any class's method
    /// table, so every one of its own (non-private) methods -- not just
    /// submethods -- is visited here.
    MixinRole,
}

/// Traversal ordering for `WALK`. `:preorder` is an alias for `:ascendant`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum WalkOrder {
    Canonical,
    Super,
    Breadth,
    Ascendant,
    Descendant,
}

impl WalkOrder {
    fn from_adverb(name: &str) -> Option<WalkOrder> {
        match name {
            "canonical" => Some(WalkOrder::Canonical),
            "super" => Some(WalkOrder::Super),
            "breadth" => Some(WalkOrder::Breadth),
            "ascendant" | "preorder" => Some(WalkOrder::Ascendant),
            "descendant" | "postorder" => Some(WalkOrder::Descendant),
            _ => None,
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// The receiver class and mixed-in roles of an object reblessed into a
    /// mixin type (`$obj does R`, `$obj but R`: `C+{R}`, stacked
    /// `C+{A}+{B}`), as WALK sees a mixin: the roles, latest first, then the
    /// base class chain. Any other class is its own receiver with no roles.
    // Cost: O(l * r), l = stacked mixin levels, r = roles per level.
    pub(crate) fn mixin_class_walk_receiver(&self, class_name: String) -> (String, Vec<String>) {
        let mut base = class_name;
        let mut roles = Vec::new();
        while let Some(recipe) = self.published_mixins.lookup(&base) {
            roles.extend(recipe.roles);
            base = recipe.base;
        }
        (base, roles)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Read-only variant of class_mro for use from non-mut helpers.
    fn class_mro_readonly(&self, class_name: &str) -> Option<Vec<String>> {
        self.registry()
            .class_mro_readonly(class_name)
            .map(|mro| mro.iter().map(|s| s.resolve()).collect())
    }

    /// Direct (declared) parent classes of `class_name`, in declaration order,
    /// restricted to user/builtin class definitions and excluding the implicit
    /// `Any`/`Mu`/`Cool` roots (which never carry WALKable methods here).
    fn walk_direct_parents(&self, class_name: &str) -> Vec<String> {
        let registry = self.registry();
        let Some(def) = registry.classes.get(class_name) else {
            return Vec::new();
        };
        def.parents
            .iter()
            .filter(|p| !matches!(p.as_str(), "Any" | "Mu" | "Cool"))
            .filter(|p| registry.classes.contains_key(p))
            .cloned()
            .collect()
    }

    /// Look up the "own" MethodDef for `method_name` on the given class or role.
    /// "Own" means defined directly on that level (not inherited from a parent).
    fn lookup_own_walk_method(
        &self,
        kind: &WalkKind,
        owner: &str,
        receiver_class: &str,
        method_name: &str,
    ) -> Option<MethodDef> {
        match kind {
            WalkKind::Class => {
                // For the receiver's own class, "own" is any candidate stored
                // on the class with role_origin == None.
                let registry = self.registry();
                let overloads = registry.user_method_overloads(owner, method_name)?;
                if owner == receiver_class {
                    overloads
                        .iter()
                        .find(|m| m.role_origin.is_none() && !m.is_private)
                        .cloned()
                } else {
                    // Submethods are not inherited (often flagged `is_my` so normal
                    // dispatch skips them on subclasses), but WALK explicitly visits
                    // each level's OWN submethods, so they must not be filtered here.
                    overloads
                        .iter()
                        .find(|m| {
                            m.role_origin.is_none() && !m.is_private && (!m.is_my || m.is_submethod)
                        })
                        .cloned()
                }
            }
            WalkKind::Role => {
                // Only role SUBMETHODS are WALKed: regular role methods are
                // composed into the consuming class's method table and are
                // already visited via the class chain, so including them again
                // as role candidates would duplicate them ("WALK doesn't use
                // methods in roles"). Submethods are not composed, so look them
                // up on the role's own method table.
                if let Some(role_def) = self.registry().roles.get(owner)
                    && let Some(overloads) = role_def.methods.get(method_name)
                    && let Some(m) = overloads.iter().find(|m| !m.is_private && m.is_submethod)
                {
                    return Some(m.clone());
                }
                // Fall back to a submethod composed into the receiver's class
                // table whose role origin matches this role.
                let registry = self.registry();
                let overloads = registry.user_method_overloads(receiver_class, method_name)?;
                overloads
                    .iter()
                    .find(|m| {
                        let from_role = m.original_role.as_deref().or(m.role_origin.as_deref());
                        from_role == Some(owner) && !m.is_private && m.is_submethod
                    })
                    .cloned()
            }
            WalkKind::MixinRole => {
                // A role mixed onto the receiver at runtime (`but`/`does`) is
                // never composed into any class's method table -- unlike
                // `WalkKind::Role` above, its own REGULAR methods (not just
                // submethods) are only reachable through the role's own
                // table, so any non-private "own" candidate counts.
                let registry = self.registry();
                let role_def = registry.roles.get(owner)?;
                let overloads = role_def.methods.get(method_name)?;
                overloads.iter().find(|m| !m.is_private).cloned()
            }
        }
    }
}
