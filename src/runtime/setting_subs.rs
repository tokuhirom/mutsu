//! Setting routines whose rakudo body is a method call or a builtin over its
//! parameters, as compiled `Sub`s (ADR-20164).
//!
//! Each row is the rakudo setting's declaration of the routine. The first time
//! a program takes `&NAME` as a value, the row is compiled through the
//! ordinary compiler into a `Sub`, which is kept for the interpreter's life.
//! That `Sub` has rakudo's signature, so it binds and refutes as rakudo's
//! does, and its body is bytecode. A direct `NAME(x)` call never needs it:
//! the compiler lowers it to `x.NAME` (`compiler/mop_macro_call.rs`).

use super::*;

/// The setting routines this module compiles, with the source of each: rakudo's
/// declaration, as an anonymous sub of the routine's name.
const SETTING_SUBS: &[(&str, &str)] = &[
    ("WHAT", "anon sub WHAT(Mu \\x) { x.WHAT }"),
    ("HOW", "anon sub HOW(Mu \\x) { x.HOW }"),
    ("WHO", "anon sub WHO(Mu \\x) { x.WHO }"),
    ("WHICH", "anon sub WHICH(Mu \\x) { x.WHICH }"),
    ("WHERE", "anon sub WHERE(Mu \\x) { x.WHERE }"),
    ("DEFINITE", "anon sub DEFINITE(Mu \\x) { x.DEFINITE }"),
    ("REPR", "anon sub REPR(Mu \\x) { x.REPR }"),
    // The atomics and `cas` (maintainer decision on #20164): one sub each,
    // whose `is rw` target binds the caller's container and whose body is the
    // builtin call of the same name (an anonymous sub does not bind its own
    // name, so the call is the builtin). rakudo declares each as a proto with
    // candidates; that shape follows #20221 (docs/rakudo-divergences.md).
    (
        "atomic-fetch",
        "anon sub atomic-fetch($source is rw) { atomic-fetch($source) }",
    ),
    (
        "atomic-assign",
        "anon sub atomic-assign($target is rw, \\value) { atomic-assign($target, value) }",
    ),
    (
        "atomic-fetch-inc",
        "anon sub atomic-fetch-inc($target is rw) { atomic-fetch-inc($target) }",
    ),
    (
        "atomic-fetch-dec",
        "anon sub atomic-fetch-dec($target is rw) { atomic-fetch-dec($target) }",
    ),
    (
        "atomic-inc-fetch",
        "anon sub atomic-inc-fetch($target is rw) { atomic-inc-fetch($target) }",
    ),
    (
        "atomic-dec-fetch",
        "anon sub atomic-dec-fetch($target is rw) { atomic-dec-fetch($target) }",
    ),
    (
        "atomic-fetch-add",
        "anon sub atomic-fetch-add($target is rw, $add) { atomic-fetch-add($target, $add) }",
    ),
    (
        "atomic-fetch-sub",
        "anon sub atomic-fetch-sub($target is rw, $add) { atomic-fetch-sub($target, $add) }",
    ),
    (
        "atomic-add-fetch",
        "anon sub atomic-add-fetch($target is rw, $add) { atomic-add-fetch($target, $add) }",
    ),
    (
        "atomic-sub-fetch",
        "anon sub atomic-sub-fetch($target is rw, $add) { atomic-sub-fetch($target, $add) }",
    ),
    (
        "cas",
        "anon sub cas($target is rw, |rest) { \
         rest.elems == 1 ?? cas($target, rest[0]) \
         !! rest.elems == 2 ?? cas($target, rest[0], rest[1]) \
         !! die \"Too {rest.elems ?? 'many' !! 'few'} positionals passed; \
         expected 2 or 3 arguments but got {rest.elems + 1}\" }",
    ),
    ("full-barrier", "anon sub full-barrier() { full-barrier() }"),
    // `EVAL` evaluates in its CALLER's lexical scope unless given a
    // `:context`, as rakudo's does, so `my &e = &EVAL; e('$x')` sees the
    // calling frame's `$x`. The signature is rakudo's. `EVALFILE` waits for
    // #20221: rakudo's is a proto (`($, *%)`), which a row cannot declare yet.
    (
        "EVAL",
        r#"anon sub EVAL($code is copy where Blob|Cool|Callable,
            Str(Any) :$lang is copy = "Raku", PseudoStash :context($ctx),
            Str(Any) :$filename = Str, Bool(Any) :$check, *%_) {
            my %named = %_;
            %named<lang> = $lang;
            %named<filename> = $filename with $filename;
            %named<check> = $check with $check;
            EVAL $code, :context($ctx // CALLER::), |%named
        }"#,
    ),
];

/// The source of the setting routine `name`, when it is one of [`SETTING_SUBS`].
// Cost: O(s), s = rows (a handful).
pub(crate) fn setting_sub_source(name: &str) -> Option<&'static str> {
    SETTING_SUBS
        .iter()
        .find(|(row, _)| *row == name)
        .map(|(_, source)| *source)
}

/// The names of the setting routines this module compiles.
// Cost: O(1).
pub(crate) fn setting_sub_names() -> impl Iterator<Item = &'static str> {
    SETTING_SUBS.iter().map(|(name, _)| *name)
}

impl Interpreter {
    /// `&NAME` of a setting routine in [`SETTING_SUBS`]: its compiled `Sub`,
    /// compiled on first use. `None` when `name` is no such routine.
    // Cost: O(1) after the first call for `name`; that call parses and compiles
    // a one-line sub.
    pub(crate) fn setting_sub(&mut self, name: &str) -> Option<Result<Value, RuntimeError>> {
        let source = setting_sub_source(name)?;
        if let Some(sub) = self.caches.setting_subs.get(name) {
            return Some(Ok(sub.clone()));
        }
        Some(self.eval_code_string(source).inspect(|sub| {
            self.caches
                .setting_subs
                .insert(name.to_string(), sub.clone());
        }))
    }

    /// The compiled `Sub` of setting routine `name`, when an earlier
    /// [`Self::setting_sub`] compiled it. Resolution that cannot compile
    /// (`resolve_code_var` holds `&self`) hands out a by-name handle
    /// otherwise, whose call compiles it.
    // Cost: O(1).
    pub(crate) fn compiled_setting_sub(&self, name: &str) -> Option<Value> {
        self.caches.setting_subs.get(name).cloned()
    }

    /// Compile setting routine `name` ahead of resolving `&name`, so the
    /// resolution hands out the `Sub` itself. Called where a `&name` is
    /// read with the interpreter mutable (`GetCodeVar`).
    // Cost: O(1) for a name that is no setting routine (first byte and a
    // short scan) or one already compiled; else as [`Self::setting_sub`].
    pub(crate) fn warm_setting_sub(&mut self, name: &str) -> Result<(), RuntimeError> {
        if !name.starts_with(['W', 'H', 'D', 'R', 'E', 'a', 'c', 'f'])
            || self.caches.setting_subs.contains_key(name)
        {
            return Ok(());
        }
        match self.setting_sub(name) {
            Some(result) => result.map(|_| ()),
            None => Ok(()),
        }
    }

    /// `target`, or the compiled `Sub` when `target` is a by-name handle of a
    /// setting routine in [`SETTING_SUBS`] (the `&name` value resolution hands
    /// out when it cannot compile).
    // Cost: O(1) for any other value; else as [`Self::setting_sub`].
    pub(crate) fn setting_sub_of_handle(&mut self, target: Value) -> Result<Value, RuntimeError> {
        let ValueView::Routine { package, name, .. } = target.view() else {
            return Ok(target);
        };
        if package != crate::symbol::wk::global_package() {
            return Ok(target);
        }
        let name = name.resolve();
        match self.setting_sub(&name) {
            Some(sub) => sub,
            None => Ok(target),
        }
    }

    /// What `&name` means where it is called by name (`&cas(...)`): the
    /// setting routine's compiled `Sub`, or a routine of the name the
    /// program declares. `None` when `name` is no setting routine.
    // Cost: O(s) to recognise the name, s = rows; then as
    // [`Self::warm_setting_sub`] and one `&name` resolution.
    pub(crate) fn setting_sub_code_var(
        &mut self,
        name: &str,
    ) -> Result<Option<Value>, RuntimeError> {
        if setting_sub_source(name).is_none() {
            return Ok(None);
        }
        self.warm_setting_sub(name)?;
        Ok(Some(self.resolve_code_var(name)))
    }
}
