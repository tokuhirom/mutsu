//! `:sigspace`'s `<.ws>` (`RegexAtom::WsRule`) calls the grammar's own `ws`.
//!
//! A `rule` gets its significant whitespace as textual `<.ws>` calls, which
//! dispatch like any subrule, so a grammar that declares its own `ws` (a
//! `token ws`, or a `method ws` that skips comments) is honoured there. An
//! inline `:s` / `:sigspace` in a `token` or `regex` compiles to the compact
//! `WsRule` atom instead, and that atom only ever ran the built-in
//! `<!ww> \s*` (RDF::Turtle's `regex TOP {:s ...}` never skipped a `#`
//! comment). In rakudo both forms are the same `<.ws>` method call, so the
//! atom now delegates to the subrule path whenever the grammar overrides `ws`.

use std::cell::{Cell, RefCell};

use super::super::*;
use rustc_hash::FxHashMap;

thread_local! {
    /// Per registry write generation: which packages see a user `ws`.
    static WS_OVERRIDE_MEMO: RefCell<(u64, FxHashMap<Symbol, WsOverride>)> =
        RefCell::new((0, FxHashMap::default()));
    /// The `<.ws>` subrule atom the override runs through, built once.
    static WS_SUBRULE_ATOM: RegexAtom = RegexAtom::Named(".ws".into());
    /// Set while a user `ws` runs: a `:s` inside that `ws` uses the built-in
    /// whitespace rather than recursing into itself.
    static IN_USER_WS: Cell<bool> = const { Cell::new(false) };
}

/// What a grammar's `ws` is, as `:sigspace` sees it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum WsOverride {
    /// No user `ws`: the built-in `<!ww> \s*`.
    Builtin,
    /// A `method ws` of the grammar or a composed role.
    Method,
    /// A `token`/`regex`/`rule ws`.
    Rule,
}

impl Interpreter {
    /// Whether `pkg` (or an ancestor) declares its own `ws` token or method.
    // Cost: O(1) on a memo hit; a miss is O(d), d = MRO depth.
    fn grammar_ws_override(&mut self, pkg: Symbol) -> WsOverride {
        let generation = self.types.registry_write_generation();
        let cached = WS_OVERRIDE_MEMO.with(|memo| {
            let mut memo = memo.borrow_mut();
            if memo.0 != generation {
                memo.0 = generation;
                memo.1.clear();
                None
            } else {
                memo.1.get(&pkg).copied()
            }
        });
        if let Some(answer) = cached {
            return answer;
        }
        let ws = Symbol::intern("ws");
        let answer = if !self.resolve_token_patterns_static_in_pkg("ws", pkg).is_empty() {
            WsOverride::Rule
        } else if self.grammar_has_user_method_memo(pkg, ws) {
            WsOverride::Method
        } else {
            WsOverride::Builtin
        };
        if self.types.registry_write_generation() == generation {
            WS_OVERRIDE_MEMO.with(|memo| {
                memo.borrow_mut().1.insert(pkg, answer);
            });
        }
        answer
    }

    /// Where `:sigspace`'s `<.ws>` ends at `pos` when the grammar `pkg`
    /// declares its own `ws`: `Some(end)` from that rule (`Some(None)` when it
    /// fails), `None` when the built-in whitespace applies.
    // Cost: O(1) when no user `ws` applies; otherwise one subrule call.
    pub(super) fn user_sigspace_ws_end(
        &mut self,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> Option<Option<usize>> {
        if pkg.is_empty() || IN_USER_WS.with(Cell::get) {
            return None;
        }
        let kind = self.grammar_ws_override(pkg);
        if kind == WsOverride::Builtin {
            return None;
        }
        IN_USER_WS.with(|flag| flag.set(true));
        let end = if kind == WsOverride::Method {
            let cursor = self.new_grammar_cursor(chars, pos, pkg);
            self.regex_grammar_method_end("ws", chars, pos, pkg, &[], cursor)
                .map(|(end, _)| end)
        } else {
            WS_SUBRULE_ATOM.with(|atom| self.regex_match_atom_in_pkg(atom, chars, pos, pkg, false))
        };
        IN_USER_WS.with(|flag| flag.set(false));
        Some(end)
    }
}
