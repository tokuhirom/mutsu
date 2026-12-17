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
    // The atomics, `cas` and `full-barrier` are rakudo's protos with their
    // candidates (`core.c/atomicops.rakumod`), whose bodies are the `nqp::`
    // atomic ops (#20221). The block declares the family lexically and
    // answers its dispatcher.
    (
        "atomic-fetch",
        r#"{
            my proto sub atomic-fetch($, *%) {*}
            my multi sub atomic-fetch($source is rw) { nqp::atomicload($source) }
            my multi sub atomic-fetch(atomicint $source is rw) {
                nqp::atomicload_i($source)
            }
            &atomic-fetch
        }()"#,
    ),
    (
        "atomic-assign",
        r#"{
            my proto sub atomic-assign($, $, *%) {*}
            my multi sub atomic-assign($target is rw, \value) {
                nqp::atomicstore($target, value)
            }
            my multi sub atomic-assign(atomicint $target is rw, int $value) {
                nqp::atomicstore_i($target, $value)
            }
            my multi sub atomic-assign(atomicint $target is rw, Int:D $value) {
                nqp::atomicstore_i($target, $value)
            }
            my multi sub atomic-assign(atomicint $target is rw, $value) {
                nqp::atomicstore_i($target, $value.Int)
            }
            &atomic-assign
        }()"#,
    ),
    (
        "atomic-fetch-inc",
        r#"{
            my proto sub atomic-fetch-inc($, *%) {*}
            my multi sub atomic-fetch-inc(atomicint $target is rw --> atomicint) {
                nqp::atomicinc_i($target)
            }
            &atomic-fetch-inc
        }()"#,
    ),
    (
        "atomic-fetch-dec",
        r#"{
            my proto sub atomic-fetch-dec($, *%) {*}
            my multi sub atomic-fetch-dec(atomicint $target is rw --> atomicint) {
                nqp::atomicdec_i($target)
            }
            &atomic-fetch-dec
        }()"#,
    ),
    (
        "atomic-inc-fetch",
        r#"{
            my proto sub atomic-inc-fetch($, *%) {*}
            my multi sub atomic-inc-fetch(atomicint $target is rw --> atomicint) {
                nqp::add_i(nqp::atomicinc_i($target), 1)
            }
            &atomic-inc-fetch
        }()"#,
    ),
    (
        "atomic-dec-fetch",
        r#"{
            my proto sub atomic-dec-fetch($, *%) {*}
            my multi sub atomic-dec-fetch(atomicint $target is rw --> atomicint) {
                nqp::sub_i(nqp::atomicdec_i($target), 1)
            }
            &atomic-dec-fetch
        }()"#,
    ),
    (
        "atomic-fetch-add",
        r#"{
            my proto sub atomic-fetch-add($, $, *%) {*}
            my multi sub atomic-fetch-add(atomicint $target is rw, int $add --> atomicint) {
                nqp::atomicadd_i($target, $add)
            }
            my multi sub atomic-fetch-add(atomicint $target is rw, Int:D $add --> atomicint) {
                nqp::atomicadd_i($target, $add)
            }
            my multi sub atomic-fetch-add(atomicint $target is rw, $add --> atomicint) {
                nqp::atomicadd_i($target, $add.Int)
            }
            &atomic-fetch-add
        }()"#,
    ),
    (
        "atomic-fetch-sub",
        r#"{
            my proto sub atomic-fetch-sub($, $, *%) {*}
            my multi sub atomic-fetch-sub(atomicint $target is rw, int $add --> atomicint) {
                nqp::atomicadd_i($target, nqp::neg_i($add))
            }
            my multi sub atomic-fetch-sub(atomicint $target is rw, Int:D $add --> atomicint) {
                nqp::atomicadd_i($target, nqp::neg_i($add))
            }
            my multi sub atomic-fetch-sub(atomicint $target is rw, $add --> atomicint) {
                nqp::atomicadd_i($target, nqp::neg_i($add.Int))
            }
            &atomic-fetch-sub
        }()"#,
    ),
    (
        "atomic-add-fetch",
        r#"{
            my proto sub atomic-add-fetch($, $, *%) {*}
            my multi sub atomic-add-fetch(atomicint $target is rw, int $add --> atomicint) {
                nqp::add_i(nqp::atomicadd_i($target, $add), $add)
            }
            my multi sub atomic-add-fetch(atomicint $target is rw, Int:D $add --> atomicint) {
                nqp::add_i(nqp::atomicadd_i($target, $add), $add)
            }
            my multi sub atomic-add-fetch(atomicint $target is rw, $add --> atomicint) {
                my int $add-int = $add.Int;
                nqp::add_i(nqp::atomicadd_i($target, $add-int), $add-int)
            }
            &atomic-add-fetch
        }()"#,
    ),
    (
        "atomic-sub-fetch",
        r#"{
            my proto sub atomic-sub-fetch($, $, *%) {*}
            my multi sub atomic-sub-fetch(atomicint $target is rw, int $add --> atomicint) {
                nqp::sub_i(nqp::atomicadd_i($target, nqp::neg_i($add)), $add)
            }
            my multi sub atomic-sub-fetch(atomicint $target is rw, Int:D $add --> atomicint) {
                nqp::sub_i(nqp::atomicadd_i($target, nqp::neg_i($add)), $add)
            }
            my multi sub atomic-sub-fetch(atomicint $target is rw, $add --> atomicint) {
                my int $add-int = $add.Int;
                nqp::sub_i(nqp::atomicadd_i($target, nqp::neg_i($add-int)), $add-int)
            }
            &atomic-sub-fetch
        }()"#,
    ),
    (
        "cas",
        r#"{
            my proto sub cas(Mu $, Mu $, Mu $?, *%) {*}
            my multi sub cas(Mu $target is rw, Mu \expected, Mu \value) {
                nqp::cas($target, expected, value)
            }
            my multi sub cas(Mu $target is rw, &code) {
                my $current := nqp::atomicload($target);
                loop {
                    my $updated := code($current);
                    my $seen := nqp::cas($target, $current, $updated);
                    return $updated if nqp::eqaddr($seen, $current);
                    $current := $seen;
                }
            }
            my multi sub cas(atomicint $target is rw, int $expected, int $value) {
                nqp::cas_i($target, $expected, $value)
            }
            my multi sub cas(atomicint $target is rw, Int:D $expected, Int:D $value) {
                nqp::cas_i($target, $expected, $value)
            }
            my multi sub cas(atomicint $target is rw, $expected, $value) {
                nqp::cas_i($target, $expected.Int, $value.Int)
            }
            my multi sub cas(atomicint $target is rw, &code) {
                my int $current = nqp::atomicload_i($target);
                loop {
                    my int $updated = code($current);
                    my int $seen = nqp::cas_i($target, $current, $updated);
                    return $updated if $seen == $current;
                    $current = $seen;
                }
            }
            &cas
        }()"#,
    ),
    (
        "full-barrier",
        r#"{
            my proto sub full-barrier(*%) {*}
            my multi sub full-barrier(--> Nil) { nqp::barrierfull() }
            &full-barrier
        }()"#,
    ),
    // `EVALFILE` reads the file and evaluates it in its CALLER's scope.
    (
        "EVALFILE",
        r#"{
            my proto sub EVALFILE($, *%) {*}
            my multi sub EVALFILE($filename, :$lang = "Raku", :$check) {
                EVAL $filename.IO.slurp, :$lang, :$check, :context(CALLER::)
            }
            &EVALFILE
        }()"#,
    ),
    // The control-flow routines whose work is dynamic: each acts on the
    // innermost supply, frame, match or dispatch of its caller, so an
    // anonymous sub calling the builtin of the same name behaves as rakudo's
    // routine does when taken as `&name` (#20164). `samewith`, `nextsame` and
    // `nextwith` act on the caller's own routine, so they are not rows.
    ("emit", "anon sub emit(Mu \\value --> Nil) { emit value }"),
    (
        "callframe",
        "anon sub callframe(Int:D $level = 0) { callframe($level + 1) }",
    ),
    (
        "make",
        "anon sub make(Mu \\made) { CALLER::<$/>.make(made) }",
    ),
    ("callsame", "anon sub callsame() { callsame }"),
    ("callwith", "anon sub callwith(|c) { callwith(|c) }"),
    ("nextcallee", "anon sub nextcallee() { nextcallee }"),
    ("lastcall", "anon sub lastcall(--> Bool::True) { lastcall }"),
    // `take`, `take-rw`, `succeed` and `done` are rakudo's protos
    // (`core.c/control.rakumod`). Their candidates reach the builtin through
    // closures made in an outer block, where the name is not yet the lexical
    // proto declared in the inner one; `nqp::p6argvmarray` reads a `|`
    // candidate's positionals (#20164).
    (
        "take",
        r#"{
            my &take-it = anon sub (\value) { take value };
            {
                my proto sub take(|) {*}
                my multi sub take() { die "take without parameters doesn't make sense" }
                my multi sub take(\value) { take-it(value) }
                my multi sub take(|) {
                    my \args = nqp::p6argvmarray();
                    take-it(args.elems == 1 ?? args[0] !! args.List)
                }
                &take
            }()
        }()"#,
    ),
    (
        "take-rw",
        r#"{
            my &take-it = anon sub (\value) { take-rw value };
            {
                my proto sub take-rw(|) {*}
                my multi sub take-rw() { die "take-rw without parameters doesn't make sense" }
                my multi sub take-rw(\value) { take-it(value) }
                my multi sub take-rw(|) {
                    my \args = nqp::p6argvmarray();
                    take-it(args.elems == 1 ?? args[0] !! args.List)
                }
                &take-rw
            }()
        }()"#,
    ),
    (
        "succeed",
        r#"{
            my &succeed-it = anon sub (\value) { succeed value };
            {
                my proto sub succeed(|) {*}
                my multi sub succeed(--> Nil) { succeed-it(Nil) }
                my multi sub succeed(\x --> Nil) { succeed-it(x) }
                my multi sub succeed(| --> Nil) { succeed-it(nqp::p6argvmarray().List) }
                &succeed
            }()
        }()"#,
    ),
    (
        "done",
        r#"{
            my &done-it = anon sub () { done };
            my &emit-it = anon sub (\value) { emit value };
            {
                my proto sub done(|) {*}
                my multi sub done(--> Nil) { done-it() }
                my multi sub done(Mu \value --> Nil) { emit-it(value); done-it() }
                &done
            }()
        }()"#,
    ),
    // `EVAL` evaluates in its CALLER's lexical scope unless given a
    // `:context`, as rakudo's does, so `my &e = &EVAL; e('$x')` sees the
    // calling frame's `$x`. The signature is rakudo's.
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
        // The row's own `&NAME` names its lexical proto: while the row
        // compiles, `NAME` is no setting routine.
        if !self.caches.setting_subs_compiling.insert(name.to_string()) {
            return None;
        }
        let compiled = self.eval_code_string(source);
        self.caches.setting_subs_compiling.remove(name);
        Some(compiled.inspect(|sub| {
            self.caches
                .setting_subs
                .insert(name.to_string(), sub.clone());
        }))
    }

    /// Compile setting routine `name` ahead of resolving `&name`, so the
    /// resolution hands out the `Sub` itself. Called where a `&name` is
    /// read with the interpreter mutable (`GetCodeVar`).
    // Cost: O(1) for a name that is no setting routine (first byte and a
    // short scan) or one already compiled; else as [`Self::setting_sub`].
    pub(crate) fn warm_setting_sub(&mut self, name: &str) -> Result<(), RuntimeError> {
        if !name.starts_with([
            'W', 'H', 'D', 'R', 'E', 'a', 'c', 'd', 'e', 'f', 'l', 'm', 'n', 's', 't',
        ]) || self.caches.setting_subs.contains_key(name)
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

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// The compiled `Sub` of setting routine `name`, when an earlier
    /// [`Interpreter::setting_sub`] compiled it. Resolution that cannot compile
    /// (`resolve_code_var` holds `&self`) hands out a by-name handle
    /// otherwise, whose call compiles it.
    // Cost: O(1).
    pub(crate) fn compiled_setting_sub(&self, name: &str) -> Option<Value> {
        self.setting_subs.get(name).cloned()
    }
}
