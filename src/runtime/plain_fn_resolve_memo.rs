//! Memo for the argument-independent tail of
//! [`Interpreter::resolve_function_with_types`]: a bare name that resolves to
//! a plain (non-`multi`) routine.
//!
//! When no `multi` candidate is in scope for a bare name, the resolver answers
//! with the compunit-private routine of the running unit, or else with the
//! first package in the search chain whose exact `Pkg::name` key is
//! registered. Neither step looks at the arguments. What they do read is the
//! functions map (named by `fn_resolve_gen`), the proto table (whose own
//! generation is part of the key), the current package and the innermost
//! frame's lexical package (both part of the key), and the running compunit
//! (`current_unit`, part of the key).
//!
//! Both [`Interpreter::func_multi_dispatch_type_cacheable`] and the VM's
//! `fn_resolve_cache` withhold themselves from exactly these names -- the
//! first because a plain sub has no arity-keyed candidate to gather, the
//! second for a compunit-private name -- so before this memo a routine that
//! could not take a light call path paid the whole walk up to three times per
//! call ([#9081](https://github.com/tokuhirom/mutsu/issues/9081)): once in
//! `find_compiled_function_memo`, once in `user_function_matches_call`, and
//! once more to fetch the def it was going to compile.
//!
//! ## What is (and is not) recorded
//!
//! - A compunit-private routine from `current_unit` is always recorded.
//!   [`Interpreter::unit_private_routine`] falls back to the unit of the
//!   executing *frame* when `current_unit` has no such routine; that answer
//!   is recorded under the executing units the key carries for exactly this
//!   kind of name.
//! - A compunit-scoped name carries the executing units in its key, so the
//!   frame-dependent fallback and a package-searched routine are recorded for
//!   it too. A package-searched one is recorded only when its visibility does
//!   not rest on the frame env or a block-scoped import
//!   ([`Interpreter::module_routine_visible_statically`]).
//! - Negative answers are never recorded; the multi walk after the plain
//!   lookup needs the arguments.
//!
//! Every write that could change an answer moves one of the key's
//! components: registering, removing or secluding a routine writes the
//! functions map (new `fn_resolve_gen`), a `proto` bumps the proto
//! generation, and `invalidate_fn_resolution` -- the one announcement that can
//! leave the map's version where it was (`wrap`) -- empties the memo outright.

use super::*;

/// `(name, current unit, current package, innermost lexical package, proto
/// generation, executing units)`, tagged per entry with `fn_resolve_gen`.
///
/// The executing units -- [`Interpreter::executing_unit_sym`] and its
/// module-load variant -- are recorded only for a compunit-scoped name
/// ([`Interpreter::is_unit_scoped_routine_sym`]), the one kind whose answer
/// can also depend on the frame that runs the call: the unit-private
/// fallback and the merge check of an exported routine both read them. With
/// them in the key, such a name is memoized like any other (ADR-12529
/// phase 2); without them it never was, and a module's own routines paid the
/// whole resolution walk on every call.
pub(crate) type PlainFnResolveKey = (
    Symbol,
    Symbol,
    Symbol,
    Option<Symbol>,
    u64,
    Option<(Symbol, Symbol)>,
);

impl Interpreter {
    /// The key this call would be memoized under, or `None` when the name can
    /// never be answered from the memo.
    ///
    /// A qualified name takes its own branch of the resolver, and a name with
    /// an empty-signature `proto` is rejected by an arity check that must keep
    /// running on every call, so neither is memoized.
    pub(crate) fn plain_fn_resolve_key(&self, name: &str) -> Option<PlainFnResolveKey> {
        // `lookup`, not `intern`: every name that was ever registered is
        // interned, so a name that is not has nothing to answer.
        let name_sym = Symbol::lookup(name)?;
        if crate::qualified::is_qualified(name_sym) {
            return None;
        }
        // An imported operator's visibility depends on the executing frame,
        // not only on `current_unit` (#9944).
        if self.operator_has_import_scope(name) {
            return None;
        }
        if !self.dispatch.empty_sig_proto_names.is_empty()
            && self.dispatch.empty_sig_proto_names.contains(&name_sym)
        {
            return None;
        }
        let executing_units = self.is_unit_scoped_routine_sym(name_sym).then(|| {
            (
                self.executing_unit_sym(),
                self.executing_unit_sym_for_module_load(),
            )
        });
        Some((
            name_sym,
            self.current_unit,
            self.current_package_sym(),
            self.routine_stack()
                .last()
                .and_then(|frame| frame.lexical_package),
            self.routines().proto_generation(),
            executing_units,
        ))
    }

    pub(crate) fn plain_fn_resolve_memo_get(
        &self,
        key: &PlainFnResolveKey,
    ) -> Option<Arc<FunctionDef>> {
        self.caches
            .plain_fn_resolve_memo
            .get(self.caches.fn_resolve_gen, key)
            .cloned()
    }

    pub(crate) fn plain_fn_resolve_memo_insert(
        &mut self,
        key: PlainFnResolveKey,
        def: &Arc<FunctionDef>,
    ) {
        let generation = self.caches.fn_resolve_gen;
        self.caches
            .plain_fn_resolve_memo
            .insert(generation, key, def.clone());
    }

    /// The routine `name` of the executing package, when a compunit-private
    /// routine of the same name would otherwise answer the bare name first.
    ///
    /// A routine a package declares is a lexical of a scope inside the
    /// compunit's, so it wins: a parametric role's composition secludes its
    /// body `sub q` as compunit-private, and another role's method calling
    /// its own `q()` (or reading `&q`) must still reach that role's (#19979).
    /// A punned role's method runs under `GLOBAL`, so the executing routine's
    /// own packages are asked as well as the current one. The routine must be
    /// of the same compunit as the private one it would hide.
    // Cost: O(1) when nothing of that name is compunit-private; otherwise up
    // to three registry probes.
    pub(crate) fn own_package_routine_over_unit_private(
        &self,
        name: &str,
        name_sym: Symbol,
    ) -> Option<Arc<FunctionDef>> {
        let private = self
            .current_unit_private_routine(name)
            .or_else(|| self.unit_private_routine(name))?;
        // Only a routine of the same compunit is an inner scope of it: the
        // current package can still be a caller's when a routine of another
        // compunit runs (a module's export called from a second module).
        let private_unit = self.unit_of_source(private.source_file.as_deref());
        let frame = self.routine_stack.last();
        // A frame's lexical package counts only when it is the package of a
        // `unit` compunit. A plain module file names its frames after the
        // module (`module_source_packages`) though its routines live in
        // GLOBAL, and a class named like the module registers its body's
        // lexical subs under that same name: IConv's `class IConv { sub
        // iconv(5 args) }` answered the file-scope `iconv` call (#21827).
        let unit_package = frame.and_then(|f| f.lexical_package).filter(|package| {
            self.module.world.unit_module_packages.read().get(&private_unit) == Some(package)
        });
        let packages = [
            Some(self.current_package_sym()),
            unit_package,
            frame.map(|f| f.package),
        ];
        packages
            .into_iter()
            .flatten()
            .filter(|package| !crate::qualified::is_global_package(*package))
            .find_map(|package| {
                self.routines()
                    .functions
                    .get(&crate::qualified::qualified(package, name_sym))
                    .filter(|def| self.unit_of_source(def.source_file.as_deref()) == private_unit)
                    .cloned()
            })
    }

    /// The compunit-private routine `name` of `current_unit` (or of an `EVAL`
    /// parent of it) -- the frame-independent first half of
    /// [`Self::unit_private_routine`].
    pub(crate) fn current_unit_private_routine(&self, name: &str) -> Option<Arc<FunctionDef>> {
        if self.module.world.unit_private_names.read().is_empty() {
            return None;
        }
        let name_sym = Symbol::lookup(name)?;
        if !self.module.world.unit_private_names.read().contains(&name_sym)
            || self.imported_in_open_unit_scope(name_sym)
        {
            return None;
        }
        self.unit_private_routine_from(self.current_unit, name_sym)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn resolve(i: &mut Interpreter, name: &str) -> Option<Arc<FunctionDef>> {
        i.resolve_function_with_types(name, &[Value::int(1)])
            .expect("a plain routine resolves without a dispatch error")
    }

    /// A resolution of a plain sub is memoized, and a later write to the
    /// functions map retires it rather than letting it be served under the
    /// new generation.
    #[test]
    fn plain_sub_resolution_is_memoized_per_generation() {
        let mut i = Interpreter::new();
        i.run("sub plain(Int:D $x) { 1 }\n")
            .expect("setup program runs");
        let first = resolve(&mut i, "plain").expect("plain resolves");
        let key = i.plain_fn_resolve_key("plain").expect("keyable name");
        let memo = i.plain_fn_resolve_memo_get(&key).expect("memoized");
        assert!(Arc::ptr_eq(&first, &memo));

        let before = i.caches.fn_resolve_gen;
        i.run("sub another-one() { 2 }\n")
            .expect("second registration runs");
        assert_ne!(
            i.caches.fn_resolve_gen, before,
            "a registration moves the generation"
        );
        assert!(
            i.plain_fn_resolve_memo_get(&key).is_none(),
            "the old answer is not served under the new generation"
        );
        let again = resolve(&mut i, "plain").expect("plain still resolves");
        assert_eq!(first.body_fingerprint(), again.body_fingerprint());
    }

    /// A name with `multi` candidates never enters the memo: its winner
    /// depends on the arguments.
    #[test]
    fn multi_names_are_not_memoized() {
        let mut i = Interpreter::new();
        i.run("multi sub m(Int $x) { 1 }\nmulti sub m(Str $x) { 2 }\n")
            .expect("setup program runs");
        let _ = resolve(&mut i, "m");
        let key = i.plain_fn_resolve_key("m").expect("keyable name");
        assert!(i.plain_fn_resolve_memo_get(&key).is_none());
    }
}
