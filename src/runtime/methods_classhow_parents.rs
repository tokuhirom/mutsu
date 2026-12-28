use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    pub(crate) fn dispatch_classhow_parents(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let has_flag = |name: &str| -> bool {
            args[1..]
                .iter()
                .any(|a| matches!(a.view(), ValueView::Pair(k, v) if k == name && v.truthy()))
        };
        let local = has_flag("local");
        let all = has_flag("all");
        let tree = has_flag("tree");
        let class_name = match args[0].view() {
            ValueView::RakuAst(node) => node.class.printed_name().to_string(),
            _ => self.mop_receiver_owner(&args[0]),
        };
        if tree {
            // `.^parents(:tree)` returns the parent tree. A single direct parent
            // yields that parent's subtree directly (`[X, [Any, [Mu]]]`); multiple
            // direct parents yield a List of subtrees
            // (`([P1, ...], [P2, ...])`). `:all` does not change the tree.
            let parents = if let Some(header) = self.types.open_header(&class_name) {
                header.parents.clone()
            } else if crate::runtime::methods_classhow_mro::is_role_mixed_type(&args[0]) {
                vec![class_name.clone()]
            } else {
                self.types.tree_effective_parents(&class_name)
            };
            let subtrees: Vec<Value> = parents.iter().map(|p| self.parent_node_tree(p)).collect();
            return Ok(match subtrees.len() {
                1 => subtrees.into_iter().next().unwrap(),
                _ => Value::array(subtrees),
            });
        }
        let header = self.types.open_header(&class_name);
        if local && let Some(header) = header {
            return Ok(Value::array(header.parents.iter()
                .map(|p| Value::package(Symbol::intern(p))).collect()));
        }
        let mro = match header {
            Some(header) => self.types.header_mro(header)?,
            None => self.classhow_mro_names_without_does_roles(&args[0]),
        };
        let parents: Vec<Value> = if local {
            // `:local` returns the immediately-declared parent class(es), with
            // composed roles excluded. A user class carries its explicit parents
            // in the registry (handles multiple inheritance); a class with no
            // explicit superclass — or a built-in type — falls back to the first
            // non-role entry of the MRO (`Any` for a bare class, `Cool` for Int).
            let registered: Vec<String> = self
                .types.registry()
                .classes
                .get(&class_name)
                .map(|cd| cd.parents.clone())
                .unwrap_or_default()
                .into_iter()
                .filter(|p| !self.types.parent_is_role(p))
                .collect();
            let locals = if crate::runtime::methods_classhow_mro::is_role_mixed_type(&args[0]) {
                vec![class_name.clone()]
            } else if registered.is_empty() {
                mro.iter()
                    .skip(1)
                    .find(|p| *p != &class_name && !self.types.parent_is_role(p))
                    .cloned()
                    .into_iter()
                    .collect()
            } else {
                registered
            };
            locals
                .into_iter()
                .map(|p| Value::package(Symbol::intern(&p)))
                .collect()
        } else if all {
            // `:all` is the whole MRO, which has no composed (`does`) role;
            // a role taken as a parent (`is R`) is in it.
            mro.into_iter()
                .skip(1)
                .map(|p| Value::package(Symbol::intern(&p)))
                .collect()
        } else {
            // The default form is the MRO without Cool/Any/Mu.
            mro.into_iter()
                .skip(1)
                .filter(|p| p != "Any" && p != "Mu" && p != "Cool")
                .map(|p| Value::package(Symbol::intern(&p)))
                .collect()
        };
        // `.^parents` returns a List in raku (`.WHAT` is `(List)`, gists `(...)`),
        // not an Array — matching `.^roles`/`.^mro`, which already build a List.
        Ok(Value::array(parents))
    }



    /// The subtree for a single node: `[node]` for a leaf (`Mu`), `[node, sub]`
    /// for one parent, and `[node, (sub1, sub2, ...)]` (children in a List) for
    /// multiple parents — matching Rakudo's `.^parents(:tree)` shape.
    fn parent_node_tree(&self, class_name: &str) -> Value {
        let node = Value::package(Symbol::intern(class_name));
        let parents = self.types.tree_effective_parents(class_name);
        if parents.is_empty() {
            return Value::real_array(vec![node]);
        }
        let children: Vec<Value> = parents.iter().map(|p| self.parent_node_tree(p)).collect();
        let entry = if children.len() == 1 {
            vec![node, children.into_iter().next().unwrap()]
        } else {
            vec![node, Value::array(children)]
        };
        Value::real_array(entry)
    }

    /// Whether the registered class `class_name` composes `role` (transitively,
    /// including roles reached through composed roles). The role name is matched
    /// on its base (parameterization stripped), so `Hash[Int]` matches `Hash`.
    pub(crate) fn class_does_role(&self, class_name: &str, role: &str) -> bool {
        if class_name == role {
            return true;
        }
        // A built-in type's roles are catalog data (ADR-0051: one ancestry
        // oracle), e.g. `Distribution::Path` does `Distribution` and
        // `Promise` does `Awaitable` without either being an MRO ancestor.
        if crate::builtin_types::catalog::builtin_type_has_role(class_name, role) {
            return true;
        }
        // The walk below reads the registry only, so its answer holds until the
        // registry is next written; this sits on the method-call path (the
        // `Sequence` delegate asks it three times per call). Names are looked
        // up first (a name seen before costs no intern call, which the
        // `named_call_intern_budget` test counts per Test assertion); a name no
        // symbol exists for yet is interned once, so its later asks are hits.
        let class_sym = Symbol::lookup(class_name).unwrap_or_else(|| Symbol::intern(class_name));
        let role_sym = Symbol::lookup(role).unwrap_or_else(|| Symbol::intern(role));
        let generation = self.types.registry_write_generation();
        let key = (class_sym, role_sym);
        {
            let mut memo = self.types.class_does_role_memo.borrow_mut();
            if memo.generation != Some(generation) {
                memo.answers.clear();
                memo.generation = Some(generation);
            } else if let Some(hit) = memo.answers.get(&key) {
                debug_assert_eq!(
                    *hit,
                    self.class_does_role_uncached(class_name, role),
                    "stale class_does_role for {class_name} / {role}"
                );
                return *hit;
            }
        }
        let answer = self.class_does_role_uncached(class_name, role);
        if self.types.registry_write_generation() == generation {
            self.types
                .class_does_role_memo
                .borrow_mut()
                .answers
                .insert(key, answer);
        }
        answer
    }

    // Cost: O(c * r), c = classes in the MRO, r = roles composed per class.
    fn class_does_role_uncached(&self, class_name: &str, role: &str) -> bool {
        self.collect_roles_for_class(class_name, false, false, false)
            .iter()
            .any(|r| r.split_once('[').map(|(b, _)| b).unwrap_or(r) == role)
    }

    pub(crate) fn dispatch_classhow_roles(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Detect whether the invocant is an instance (Mixin or Instance) vs a
        // type object (Package). For punned role instances, the role itself
        // should be included in the result.
        // A RakuAST type object or node answers rakudo's measured roles.
        let rakuast_class = match args[0].view() {
            ValueView::RakuAst(node) => Some(node.class.printed_name().to_string()),
            ValueView::Package(name) => Some(name.resolve()),
            _ => None,
        };
        if args.len() == 1
            && let Some(roles) = rakuast_class.and_then(|c| crate::rakuast::type_object_roles(&c))
        {
            return Ok(Value::array(
                roles
                    .into_iter()
                    .map(|r| Value::package(Symbol::intern(r)))
                    .collect(),
            ));
        }
        let is_instance = matches!(
            args[0].view(),
            ValueView::Instance { .. } | ValueView::Mixin(_, _)
        );
        let class_name = match args[0].view() {
            ValueView::Mixin(inner, _) => match inner.as_ref().view() {
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => self.dispatch_owner_name(&args[0]).to_string(),
            },
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => crate::value::parametric_role_display_name(base_name.as_str(), type_args),
            _ => self.mop_receiver_owner(&args[0]),
        };
        let local = args[1..]
            .iter()
            .any(|a| matches!(a.view(), ValueView::Pair(k, v) if k == "local" && v.truthy()));
        let non_transitive = args[1..]
            .iter()
            .any(|a| matches!(a.view(), ValueView::Pair(k, v) if k == "transitive" && !v.truthy()));
        if !is_instance && let Some(header) = self.types.open_header(&class_name) {
            let mut seen = HashSet::new();
            let mut inherited = Vec::new();
            if !local {
                for parent in self.types.header_mro(header)?.into_iter().skip(1) {
                    for role in self.collect_roles_for_class(&parent, true, non_transitive, false) {
                        if seen.insert(role.clone()) {
                            inherited.push(Value::package(Symbol::intern(&role)));
                        }
                    }
                }
            }
            return Ok(Value::array(inherited));
        }
        let typed = super::methods_introspect::embedded_container_type_name(&args[0]);
        let typed = typed.as_deref().unwrap_or(&class_name);
        let mut roles = match typed_container_roles(typed, local, non_transitive, is_instance) {
            Some(roles) => roles,
            None => {
                // An object reblessed into a mixin type (`$o does A`: `C+{A}`)
                // lists its mixed-in roles, most recent first, ahead of the
                // base class's own, without deduping them (#17890), as the
                // `but` wrapper below does.
                let (root, mut mixed) = if local || non_transitive {
                    (class_name.clone(), Vec::new())
                } else {
                    let mut root = class_name.clone();
                    let mut mixed = Vec::new();
                    while let Some(mut recipe) = self.types.published_mixins.lookup(&root) {
                        recipe.roles.reverse();
                        self.push_mixed_in_roles(recipe.roles, &[], false, &mut mixed);
                        root = recipe.base;
                    }
                    (root, mixed)
                };
                let mut base = self.collect_roles_for_class(&root, local, non_transitive, is_instance);
                mixed.append(&mut base);
                mixed
            }
        };
        // A `but`-mixed value's own roles come FIRST, most-recently-applied
        // first, ahead of whatever the base type composes:
        // `((1 but A) but B).^roles` is `(B, A, Real, Numeric)`. They were
        // missing entirely — `.^roles` answered for the base type alone and
        // never looked at the `__mutsu_role__{name}` markers, even though
        // `.^name`, `.does` and `~~` all read them. raku does NOT dedupe
        // (`(C.new but A).^roles` where `class C does A` is `(A, A)`), so
        // neither does this.
        // A role mixed in again is a layer of its own (#20004): the outer
        // layer's roles come first.
        let mut mixed_arguments = self.types.mixed_in_role_arguments(&class_name);
        if let ValueView::Mixin(..) = args[0].view() {
            let (_, layers) = crate::value::peel_mixins(&args[0]);
            for mixins in &layers {
                mixed_arguments.extend(crate::value::types::mixin_role_values(mixins));
            }
            let mut mixed: Vec<String> = Vec::new();
            for mixins in layers.iter().rev() {
                let direct = crate::value::types::mixin_roles_applied_last_first(mixins, &class_name);
                let keys = super::methods_mixin_dispatch::mixin_roles_newest_first(mixins);
                self.push_mixed_in_roles(direct, &keys, local || non_transitive, &mut mixed);
            }
            mixed.append(&mut roles);
            roles = mixed;
        }
        // The class itself, its ancestors, and the roles in the list: each
        // recorded the arguments it passes on.
        let has_arguments = roles.iter().any(|role| role.contains('['));
        let mro = if has_arguments { self.types.roles_walk_mro(&class_name) } else { [].into() };
        let composers: Vec<&str> = std::iter::once(class_name.as_str())
            .chain(mro.iter().map(|class| class.as_str()))
            .chain(roles.iter().map(|role| role.as_str()).filter(|_| has_arguments))
            .collect();
        Ok(Value::array(
            roles
                .iter()
                .map(|r| match mixed_arguments.iter().find(|(name, _)| name == r) {
                    Some((_, args)) => {
                        let base = r.split(['[', '\0']).next().unwrap_or(r);
                        Value::parametric_role(Symbol::intern(base), args.clone())
                    }
                    None => self.types.composed_role_value(&composers, r),
                })
                .collect(),
        ))
    }

    fn collect_roles_for_class(
        &self,
        class_name: &str,
        local_only: bool,
        non_transitive: bool,
        is_instance: bool,
    ) -> Vec<String> {
        // If the target is a role, return its role_parents. Role identity
        // takes priority over a same-named `ClassDef` shadow (mirrors the
        // `.HOW.^name` precedence in `methods_introspect.rs`): the only
        // dual-registered names today are the ADR-0029 `X::` marker roles
        // (`X::Comp`, `X::Syntax`), whose `ClassDef` exists purely so
        // `register_x`'s parent-walk MRO synthesis can resolve them as a
        // `parent` (see exception-class-hierarchy-is-mostly-unregistered (#7545)
        // R4) -- in real rakudo neither is a class, so `.^roles` called on
        // the name itself must use role semantics
        // (`X::Syntax.^roles` -> `(X::Comp)`, not `()`).
        // For instances (punned roles), include the role itself in the list.
        // `Blob` and `Buf` are represented by native ClassDefs as well as
        // native roles. Keep their class-side composed-role metadata as the
        // source for `.^roles`; treating those dual names as bare roles would
        // incorrectly turn `Buf.^roles(:!transitive)` from `Blob[T]` into the
        // full role-parent closure.
        let role_base = class_name
            .split_once('[')
            .map(|(b, _)| b)
            .filter(|b| !is_instance
                    && !self.types.registry().classes.contains_key(class_name)
                    && self.types.registry().role_type_params.contains_key(*b))
            .unwrap_or(class_name);
        let is_role = self.types.is_role(role_base)
            || (crate::runtime::types::is_builtin_role_name(class_name)
                && !self.types.registry().classes.contains_key(class_name));
        if is_role {
            let mut result = Vec::new();
            // For instances of punned roles, include the role itself first
            if is_instance {
                result.push(class_name.to_string());
            }
            if non_transitive {
                if !is_instance {
                    result.extend(self.types.specialize_role_parents(class_name, self.types.role_only_parents_of(role_base)));
                }
                return result;
            }
            let parents = self.types.specialize_role_parents(class_name, self.types.role_only_parents_of(role_base));
            let mut seen: std::collections::HashSet<String> = result.iter().cloned().collect();
            for p in &parents {
                if seen.insert(p.clone()) {
                    result.push(p.clone());
                }
            }
            for p in &parents {
                self.collect_transitive_roles(p, &mut result, &mut seen);
            }
            return result;
        }

        let mut result = Vec::new();
        let mut seen = std::collections::HashSet::new();
        if non_transitive {
            // The DIRECT compositions, walked up the MRO: an inherited
            // composition is still one of this class's roles, so
            // `class L is Int {}; L.^roles(:!transitive)` is `Real` -- Int's
            // direct role -- rather than nothing (measured against raku).
            let mro = self.types.roles_walk_mro(class_name);
            // The NEAREST contributor wins and the walk stops: a class that
            // composes nothing of its own reports its ancestor's direct roles
            // (`class L is Int {}` is `Real`), but one that composes something
            // reports only its own -- `Buf`, whose MRO carries `Blob`, is
            // `Blob[T]`, not `Blob[T], Positional[T], Stringy`.
            for cn in mro.iter().map(|s| s.as_str()) {
                if cn == "Any" || cn == "Mu" {
                    continue;
                }
                let direct = self.direct_composed_roles(cn);
                if direct.is_empty() {
                    continue;
                }
                for r in direct {
                    if seen.insert(r.clone()) {
                        result.push(r);
                    }
                }
                break;
            }
            return result;
        }
        if local_only {
            let roles = self
                .types.registry()
                .class_composed_roles
                .get(class_name)
                .cloned()
                .filter(|roles| !roles.is_empty())
                .unwrap_or_else(|| self.catalog_roles(class_name));
            if !roles.is_empty() {
                for r in roles {
                    if seen.insert(r.clone()) {
                        result.push(r);
                    }
                }
            }
        } else {
            let mro = self.types.roles_walk_mro(class_name);
            for cn in mro.iter().map(|s| s.as_str()) {
                if cn == "Any" || cn == "Mu" {
                    continue;
                }
                // Clone out before the recursive call so no registry read guard is
                // held across `collect_transitive_roles` (avoids a same-thread
                // recursive read lock).
                let roles = self
                    .types.registry()
                    .class_composed_roles
                    .get(cn)
                    .cloned()
                    .filter(|roles| !roles.is_empty())
                    .unwrap_or_else(|| self.catalog_roles(cn));
                if !roles.is_empty() {
                    for r in &roles {
                        if seen.insert(r.clone()) {
                            result.push(r.clone());
                        }
                        self.collect_transitive_roles(r, &mut result, &mut seen);
                    }
                }
            }
        }
        result
    }

    /// The roles `class_name` composes DIRECTLY, as opposed to the flattened
    /// closure `class_composed_roles` holds.
    ///
    /// A recorded list (`class_direct_composed_roles`) wins: the built-ins seed
    /// one because their closure cannot be un-flattened by walking
    /// `role_parents` -- a parametric role like `Rational[Int,Int]` has no
    /// registered parents unless the prelude declaring it was injected, so
    /// `Rat`'s direct list kept `Real`. Otherwise directness is derived, by
    /// dropping every entry reachable from another entry's own `does`.
    fn direct_composed_roles(&self, class_name: &str) -> Vec<String> {
        if let Some(direct) = self.types.registry().class_direct_composed_roles.get(class_name)
            && !direct.is_empty()
        {
            return direct.clone();
        }
        let Some(all) = self
            .types.registry()
            .class_composed_roles
            .get(class_name)
            .cloned()
        else {
            return self.catalog_roles(class_name);
        };
        if all.is_empty() {
            return self.catalog_roles(class_name);
        }
        let mut transitive = std::collections::HashSet::new();
        for r in &all {
            let base = r.split_once('[').map(|(b, _)| b).unwrap_or(r.as_str());
            for p in self.types.registry().role_parents_of(base) {
                transitive.insert(p.clone());
                self.collect_transitive_set(&p, &mut transitive);
            }
        }
        all.into_iter()
            .filter(|r| !transitive.contains(r))
            .collect()
    }

    pub(super) fn catalog_roles(&self, class_name: &str) -> Vec<String> {
        let base = class_name
            .split_once('[')
            .map(|(base, _)| base)
            .unwrap_or(class_name);
        // `Callable` is composed by `Code` alone: `Sub` and the rest of the
        // family reach it through their MRO (`Sub.^roles(:local)` is empty).
        // Rakudo's classes the catalog has no row, or no roles, for.
        match base {
            "Supply" => return vec!["Awaitable".to_string()],
            "IO::Path" | "IO::Special" => return vec!["IO".to_string()],
            "ThreadPoolScheduler" | "CurrentThreadScheduler" => {
                return vec!["Scheduler".to_string()];
            }
            "Uni" => return vec!["Stringy".to_string(), "Positional[uint32]".to_string()],
            _ => {}
        }
        if !matches!(
            base,
            "Duration" | "Instant" | "SetHash" | "BagHash" | "MixHash" | "Stash"
                | "Promise" | "Channel" | "Date" | "DateTime" | "IO::Path::Parts" | "Code"
        ) {
            return Vec::new();
        }
        crate::builtin_types::catalog::builtin_type_info(base)
            .map(|info| info.roles.iter().map(|role| (*role).to_string()).collect())
            .unwrap_or_default()
    }


    /// Collect all transitively reachable roles into a set (for filtering).
    fn collect_transitive_set(
        &self,
        role_name: &str,
        result: &mut std::collections::HashSet<String>,
    ) {
        let base = role_name
            .split_once('[')
            .map(|(b, _)| b)
            .unwrap_or(role_name);
        for p in self.types.registry().role_parents_of(base) {
            if result.insert(p.clone()) {
                self.collect_transitive_set(&p, result);
            }
        }
    }



    /// Adds the roles `direct` of one mixin to `roles`, each followed by the
    /// roles it does unless `direct_only`. `keys` are the names the registry
    /// has for those in `direct` that are written as the program names them.
    // Cost: O(r + d * k), r = the roles reachable from `direct`, d and k = the
    // lengths of `direct` and `keys`.
    fn push_mixed_in_roles(
        &self,
        direct: Vec<String>,
        keys: &[String],
        direct_only: bool,
        roles: &mut Vec<String>,
    ) {
        if direct_only {
            roles.extend(direct);
            return;
        }
        for role in direct {
            let mut seen = std::collections::HashSet::from([role.clone()]);
            let key = keys.iter().find(|key| {
                key.contains('\0') && crate::value::user_facing_type_name(key) == role.as_str()
            });
            let key = key.unwrap_or(&role).clone();
            roles.push(role);
            self.collect_transitive_roles(&key, roles, &mut seen);
        }
    }

    fn collect_transitive_roles(
        &self,
        role_name: &str,
        result: &mut Vec<String>,
        seen: &mut std::collections::HashSet<String>,
    ) {
        let base = role_name
            .split_once('[')
            .map(|(b, _)| b)
            .unwrap_or(role_name);
        for p in self.types.specialize_role_parents(role_name, self.types.role_only_parents_of(base)) {
            let p = super::composed_role_values::with_joined_arguments(&p);
            if seen.insert(p.clone()) {
                result.push(p.clone());
                self.collect_transitive_roles(&p, result, seen);
            }
        }
    }
}

/// The roles rakudo reports for a parameterized container type object:
/// `Array[Int].^roles` is `(Array::Typed[Int] Positional[Int] Positional
/// Iterable)` and `Hash[Str, Int]` is `(Hash::Object[Str,Int,Str]
/// Associative[Str] Associative Iterable)`. `:!transitive` drops the
/// parameterized `Positional[T]` / `Associative[V]` level; a one-argument
/// `Hash[V]` keys on `Str(Any)` and is `Hash::Typed`. `None` for any other name.
// Cost: O(n), n = chars of the type name.
fn typed_container_roles(
    class_name: &str,
    local: bool,
    non_transitive: bool,
    is_instance: bool,
) -> Option<Vec<String>> {
    let (base, rest) = class_name.split_once('[')?;
    let inner = rest.strip_suffix(']')?;
    let mut args = Vec::new();
    let (mut start, mut depth) = (0, 0usize);
    for (i, b) in inner.bytes().enumerate() {
        match b {
            b'[' => depth += 1,
            b']' => depth = depth.saturating_sub(1),
            b',' if depth == 0 => {
                args.push(inner[start..i].trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    args.push(inner[start..].trim());
    // `Blob[T]` / `Buf[T]` (measured from rakudo): the curried role first,
    // then the signedness role the element type selects, and for the
    // transitive list the `Positional[T]`/`Stringy` the group composes.
    if let ("Blob" | "Buf", [t]) = (base, args.as_slice()) {
        let sign = if t.starts_with('u') { "Unsigned" } else { "Signed" };
        let blob = format!("{sign}Blob[{t}]");
        let positional = [format!("Positional[{t}]"), "Stringy".to_string()];
        if !is_instance {
            // The type object does not list itself or the instance-only
            // repeats; `:!transitive` only narrows `Buf`'s list.
            let mut roles = Vec::new();
            if base == "Buf" {
                roles.extend([format!("Buf::{sign}Buf[{t}]"), format!("Blob[{t}]")]);
                if non_transitive {
                    return Some(roles);
                }
            }
            roles.extend([blob]);
            roles.extend(positional);
            return Some(roles);
        }
        let mut roles = vec![format!("{base}[{t}]")];
        if base == "Buf" {
            let buf = format!("Buf::{sign}Buf[{t}]");
            if non_transitive {
                roles.extend([blob, buf]);
            } else {
                roles.extend([buf.clone(), format!("Blob[{t}]"), blob.clone()]);
                roles.extend(positional);
                roles.extend([blob, buf]);
            }
        } else if non_transitive {
            roles.push(blob);
        } else {
            roles.push(blob.clone());
            roles.extend(positional);
            roles.push(blob);
        }
        return Some(roles);
    }
    let (typed, parameterized, bare) = match (base, args.as_slice()) {
        ("Array", [t]) => (
            format!("Array::Typed[{t}]"),
            vec![format!("Positional[{t}]")],
            "Positional",
        ),
        ("Hash", [v]) => (
            format!("Hash::Typed[{v},Str(Any),{v}]"),
            vec![format!("Associative[{v}]")],
            "Associative",
        ),
        ("Hash", [v, "Str(Any)", d]) => (
            format!("Hash::Typed[{v},Str(Any),{d}]"),
            vec![format!("Associative[{v}]")],
            "Associative",
        ),
        ("Hash", [v, k, rest @ ..]) if rest.len() < 2 => (
            format!("Hash::Object[{v},{k},{}]", rest.first().unwrap_or(v)),
            vec![format!("Associative[{v}]"), format!("Associative[{v},{k}]")],
            "Associative",
        ),
        _ => return None,
    };
    let mut roles = vec![typed];
    if local || !non_transitive {
        roles.extend(parameterized);
    }
    // The parent `Array` or `Hash` does these.
    if !local {
        roles.extend([bare.to_string(), "Iterable".to_string()]);
    }
    Some(roles)
}

impl crate::runtime::type_state::TypeState {
    /// Whether `name` names a role (parameterization stripped), so it should be
    /// excluded from a class's parent list — `.^parents` reports parent classes
    /// only, never composed roles.
    fn parent_is_role(&self, name: &str) -> bool {
        let base = name.split_once('[').map(|(b, _)| b).unwrap_or(name);
        // The core `Grammar` every grammar inherits stays a class parent beside a
        // user role group of the same name (`role Grammar[...]`, #16888).
        if base == "Grammar" && !name.contains('[') {
            return false;
        }
        self.is_role_type_name(base)
    }

    /// The direct parents used to build a `:tree`, filling in the implicit
    /// `Any`/`Mu` chain. A base class (no explicit parent) inherits `Any`;
    /// `Any` inherits `Mu`; `Mu` is the root (no parents). Composed roles are
    /// excluded — only parent classes participate in the tree.
    fn tree_effective_parents(&self, class_name: &str) -> Vec<String> {
        if let Some(parent) = crate::rakuast::type_object_direct_parent(class_name) {
            return vec![parent];
        }
        let registered: Vec<String> = self
            .registry()
            .classes
            .get(class_name)
            .map(|cd| cd.parents.clone())
            .unwrap_or_default()
            .into_iter()
            .filter(|p| !self.parent_is_role(p))
            .collect();
        if !registered.is_empty() {
            return registered;
        }
        match class_name {
            "Mu" => Vec::new(),
            "Any" => vec!["Mu".to_string()],
            // A built-in type's parent is the next class of its MRO
            // (`Int` is `Cool`, `Array` is `List`).
            _ => {
                let mro = crate::builtin_types::catalog::builtin_type_info(class_name)
                    .map_or(&[][..], |info| info.mro);
                let parent = mro
                    .iter()
                    .skip_while(|name| **name != class_name)
                    .nth(1)
                    .copied();
                vec![parent.unwrap_or("Any").to_string()]
            }
        }
    }

    /// The MRO `.^roles` walks for `class_name`: the registered class's, or
    /// for an unregistered member of the `Code` family (`Sub`, `Block`,
    /// `Method`, ...) the catalog's, which reaches `Code` and its `Callable`
    /// (#20032); else the name alone.
    // Cost: O(m), m = MRO length.
    fn roles_walk_mro(&self, class_name: &str) -> Vec<crate::symbol::Symbol> {
        if let Some(cd) = self.registry().classes.get(class_name)
            && !cd.mro.is_empty()
        {
            return cd.mro.to_vec();
        }
        if let Some(info) = crate::builtin_types::catalog::builtin_type_info(class_name)
            && info.mro.contains(&"Code")
        {
            return info
                .mro
                .iter()
                .map(|name| crate::symbol::Symbol::intern(name))
                .collect();
        }
        vec![crate::symbol::Symbol::intern(class_name)]
    }

    /// The parents of a role that are themselves roles. A role's `is P` (P a
    /// class) shares `role_parents` with its `does` parents, but a class is
    /// not a role and must not be listed by `.^roles`.
    // Cost: O(p), p = the role's parents, two hash lookups each.
    /// Substitute a parametric role's type parameters in the names of its
    /// composed roles: `R[Str]` of `role R[::T] does Positional[T]` composes
    /// `Positional[Str]`, not the declaration's `Positional[T]`.
    // Cost: O(p * n), p = the parents, n = chars of a parent name.
    fn specialize_role_parents(&self, role_name: &str, parents: Vec<String>) -> Vec<String> {
        let Some((base, rest)) = role_name.split_once('[') else {
            return parents;
        };
        let Some(inner) = rest.strip_suffix(']') else {
            return parents;
        };
        let Some(params) = self.registry().role_type_params.get(base).cloned() else {
            return parents;
        };
        let mut args: Vec<&str> = Vec::new();
        let (mut start, mut depth) = (0, 0usize);
        for (i, b) in inner.bytes().enumerate() {
            match b {
                b'[' => depth += 1,
                b']' => depth = depth.saturating_sub(1),
                b',' if depth == 0 => {
                    args.push(inner[start..i].trim());
                    start = i + 1;
                }
                _ => {}
            }
        }
        args.push(inner[start..].trim());
        if params.is_empty() || params.len() != args.len() {
            return parents;
        }
        parents
            .into_iter()
            .map(|parent| {
                let mut out = String::with_capacity(parent.len());
                let mut word = String::new();
                let flush = |word: &mut String, out: &mut String| {
                    if let Some(i) = params.iter().position(|p| p == word) {
                        // `P[$n]` passes the parameter `$n` on, sigil and all.
                        if out.ends_with(['$', '@', '%', '&']) {
                            out.pop();
                        }
                        out.push_str(args[i]);
                    } else {
                        out.push_str(word);
                    }
                    word.clear();
                };
                for c in parent.chars() {
                    if c.is_alphanumeric() || c == '_' || c == '-' {
                        word.push(c);
                    } else {
                        flush(&mut word, &mut out);
                        out.push(c);
                    }
                }
                flush(&mut word, &mut out);
                out
            })
            .collect()
    }

    fn role_only_parents_of(&self, role_name: &str) -> Vec<String> {
        let reg = self.registry();
        let mut parents = reg.role_parents_of(role_name);
        parents.retain(|p| {
            let base = p.split_once('[').map(|(b, _)| b).unwrap_or(p.as_str());
            reg.roles.contains_key(base)
                || crate::runtime::types::is_builtin_role_name(base)
                || !reg.classes.contains_key(base)
        });
        parents
    }
}
