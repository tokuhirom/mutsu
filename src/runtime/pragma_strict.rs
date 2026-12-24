//! The lexical `strict` pragma's mark, and what `no strict` makes of an
//! undeclared variable.
//!
//! Under `no strict` an undeclared `$x` / `@x` / `%x` is the current
//! package's `our` variable (`$OUR::x`): rakudo auto-declares it where it is
//! first used, and every other undeclared use of the same name in that
//! package aliases the same variable. mutsu stores such a write under the
//! bare env key and persists it in `our_vars`; the env key is block-scoped,
//! so a read after the block that made the write has to reach the package
//! store instead (#10622).
//!
//! `strict_mode` is the run-time switch the undeclared-write check reads
//! first: it is off unless a `use strict` ran, so it cannot tell an explicit
//! `no strict` apart, nor whose scope the `use strict` was in. The `no strict` is recorded lexically in the env as
//! well (`__mutsu_pragma::strict`, as `MONKEY-SEE-NO-EVAL` is), and only a
//! scope under that mark falls back to the package store, as only one under
//! a `use strict` mark refuses.

use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueView;

const PRAGMA: &str = "strict";

/// The env key of the `strict` pragma mark, built once: `env_is_no_strict`
/// runs on every variable read that misses the other stores, and interning
/// `PRAGMA` there cost a string hash each time (~160 Ir; ~1,600 interns per
/// AttrX::Mooish iteration, #15688).
// Cost: O(1) after the first call.
fn pragma_key() -> Symbol {
    static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
    *KEY.get_or_init(|| MetaNs::Pragma.key_for_str(PRAGMA))
}

impl Interpreter {
    /// Record `use strict` (`on`) / `no strict` in this scope.
    // Cost: O(1) expected, one env insert.
    pub(crate) fn mark_strict_pragma(&mut self, on: bool) {
        self.env_mut().insert_sym(
            pragma_key(),
            if on { Value::TRUE } else { Value::FALSE },
        );
    }

    /// Put `mark` in this scope as the `strict` pragma's mark (`None`
    /// removes it), giving back the mark it replaces: a parse-time `BEGIN`
    /// runs under the unit's `no strict` before that statement has run
    /// (#21249).
    // Cost: O(1) expected, one env insert or removal.
    pub(crate) fn swap_strict_pragma_mark(&mut self, mark: Option<Value>) -> Option<Value> {
        match mark {
            Some(mark) => self.env_mut().insert_sym(pragma_key(), mark),
            None => self.env_mut().remove_sym(pragma_key()),
        }
    }

    /// The package variable an undeclared `name` stands for under `no
    /// strict`, read on a miss of every other store. `None` when the scope is
    /// not under an explicit `no strict`, when `name` is not a plain
    /// unqualified `$`/`@`/`%` variable (bare scalars carry no sigil), or when
    /// nothing has been stored in it.
    // Cost: O(1) expected: one env probe, then the name check (O(1) per
    // symbol) and one `our_vars` probe.
    pub(crate) fn no_strict_package_var(&self, name: &str, sym: Symbol) -> Option<Value> {
        if Self::env_is_no_strict(self.env()) && is_auto_declarable_name(name, sym) {
            self.get_our_var(name)
        } else {
            None
        }
    }

    /// Whether `env` is under an explicit `no strict`.
    // Cost: O(1) expected, one env probe.
    pub(crate) fn env_is_no_strict(env: &crate::env::Env) -> bool {
        matches!(
            env.get_sym(pragma_key()).map(Value::view),
            Some(ValueView::Bool(false))
        )
    }

    /// Whether the running code is under an explicit `use strict`. The
    /// `strict_mode` switch only says that one ran; the mark in the env says
    /// for which scopes.
    // Cost: O(1) expected: one env probe, and none before a `use strict` ran.
    pub(crate) fn under_use_strict(&self) -> bool {
        self.module.strict_mode
            && matches!(
                self.env().get_sym(pragma_key()).map(Value::view),
                Some(ValueView::Bool(true))
            )
    }

    /// Whether `key` is the env key of the `strict` pragma's mark.
    // Cost: O(1).
    pub(crate) fn is_strict_pragma_mark(key: Symbol) -> bool {
        key == pragma_key()
    }

    /// Keep a variable a block auto-declared under `no strict` in the package
    /// store when the block's env scope ends. Most writes already put it there
    /// (`SetGlobal` persists every by-name store), but an autovivifying
    /// element store (`%h<k> = v` on an undeclared `%h`) creates the container
    /// in the env only. Returns whether `key` names such a variable (the
    /// caller then keeps its env binding too).
    // Cost: O(1) for the name check plus one `our_vars` insert.
    pub(crate) fn persist_no_strict_package_var(&mut self, key: Symbol, value: &Value) -> bool {
        let name = key.resolve();
        if !is_auto_declarable_name(&name, key) {
            return false;
        }
        self.set_our_var(name, value.clone());
        true
    }

    /// The value a read of an undeclared `@x` / `%x` yields: `empty`, which
    /// under `no strict` is also auto-declared as the package variable, in
    /// the env and in the package store. A method that mutates it in place
    /// (`@x.push(3)`, `%y<a>.push(1)`) then mutates the variable rather than
    /// a temporary nobody keeps (#20717).
    // Cost: O(1) expected: one env probe, the name check, and at most one env
    // and one `our_vars` insert.
    pub(crate) fn no_strict_autovivify(&mut self, name: &str, sym: Symbol, empty: Value) -> Value {
        if Self::env_is_no_strict(self.env()) && is_auto_declarable_name(name, sym) {
            self.env_mut().insert_sym(sym, empty.clone());
            self.set_our_var(name.to_string(), empty.clone());
        }
        empty
    }


}

/// Whether `name` (the compiler's name) is a variable `no strict`
/// auto-declares when nothing declares it (see
/// [`is_auto_declarable_name`]).
// Cost: O(n), n = length of `name`, for its interning.
pub(crate) fn is_no_strict_auto_name(name: &str) -> bool {
    is_auto_declarable_name(name, Symbol::intern(name))
}

/// A user variable name `no strict` auto-declares: an identifier, after an
/// optional `@`/`%` sigil, with no twigil, no package qualifier, and not a
/// compiler-internal `__` temporary or the topic.
// Cost: O(1): a few leading-byte checks and a memoized symbol flag.
fn is_auto_declarable_name(name: &str, sym: Symbol) -> bool {
    let bare = name.strip_prefix(['@', '%']).unwrap_or(name);
    bare.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
        && bare != "_"
        && !bare.starts_with("__")
        && !crate::qualified::is_qualified(sym)
}
