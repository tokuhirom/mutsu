//! The dispatcher of a rule invocation: what a `callsame` / `callwith` in the
//! code of a rule goes on to (#25591).
//!
//! A `token` is a method of its grammar, so the code in it redispatches to the
//! rule or method it overrides, on the cursor the rule was called on. The
//! dispatcher belongs to the invocation, not to one block of it: a second
//! `callsame`, in another block or in the same one, finds it used up.
//!
//! The compiled engine keeps one per frame of a rule whose code names a
//! redispatcher ([`redispatches`]) and lends it to each op that runs code.

use super::super::*;
use crate::runtime::{MethodDispatchFrame, NativeBase};

/// A rule invocation's dispatcher.
pub(super) enum RuleDispatch {
    /// No code of the rule ran yet: the arguments the rule was called with.
    Called(Vec<Value>),
    /// The candidates left.
    Open(Box<MethodDispatchFrame>),
    /// The rule overrides nothing, or is no grammar's.
    None,
}

/// The dispatchers of the rule invocations of one run whose code may
/// redispatch, innermost last. They are kept beside the frame arena, so that
/// the frames of all other rules do not pay for them.
#[derive(Default)]
pub(super) struct RuleDispatches(Vec<(Option<u32>, RuleDispatch)>);

impl RuleDispatches {
    /// The rule running in `frame` (`None`: the run's own pattern) was called
    /// with `args`. What a frame given up before left under that number goes.
    // Cost: O(1) amortized.
    #[cold]
    pub(super) fn enter(&mut self, frame: Option<u32>, args: Vec<Value>) {
        while self.0.last().is_some_and(|(held, _)| *held >= frame) {
            self.0.pop();
        }
        self.0.push((frame, RuleDispatch::Called(args)));
    }

    /// The dispatcher of the rule running in `frame`, when it has one.
    // Cost: O(d), d = the redispatching rules entered after it.
    #[cold]
    pub(super) fn of(&mut self, frame: Option<u32>) -> Option<&mut RuleDispatch> {
        let at = self.0.iter().rposition(|(held, _)| *held == frame)?;
        Some(&mut self.0[at].1)
    }
}

/// The rule whose code is about to run.
pub(super) struct RunningRule<'a> {
    /// The name it was called by.
    pub(super) name: Option<Symbol>,
    /// A proto candidate's `:sym<…>`.
    pub(super) sym: Option<&'a str>,
    /// The package declaring it.
    pub(super) owner: Option<Symbol>,
    /// The grammar being matched.
    pub(super) grammar: Symbol,
    /// Where it was entered.
    pub(super) entry: usize,
}

/// Whether the source `code` may name a redispatcher.
// Cost: O(n), n = the code's length.
fn names_redispatcher(code: &str) -> bool {
    ["callsame", "callwith", "nextsame", "nextwith", "nextcallee", "lastcall"]
        .iter()
        .any(|word| code.contains(word))
}

/// Whether code among `atoms` may redispatch.
// Cost: O(a + n), a = the atoms, n = the length of their code.
pub(super) fn redispatches(atoms: &[RegexAtom]) -> bool {
    atoms.iter().any(|atom| match atom {
        RegexAtom::CodeAssertion { code, .. } => names_redispatcher(code),
        RegexAtom::VarDecl { code } => names_redispatcher(code),
        RegexAtom::CodeInterp { code, .. } => names_redispatcher(code),
        RegexAtom::ClosureInterpolation { code, .. } => names_redispatcher(code),
        RegexAtom::Named(name) => name.spec().arg_exprs.iter().any(|arg| names_redispatcher(arg)),
        _ => false,
    })
}

impl Interpreter {
    /// Lend the dispatcher in `slot` to the code of `rule` that the next op
    /// runs; [`Self::reclaim_rule_dispatch`] takes it back.
    // Cost: O(1); the first time for an invocation also O(d), d = MRO depth,
    // and a cursor.
    #[cold]
    pub(super) fn lend_rule_dispatch(
        &mut self,
        slot: Option<&mut RuleDispatch>,
        rule: RunningRule<'_>,
        chars: &[char],
    ) {
        let Some(slot) = slot else { return };
        self.regex_state.rule_dispatch = match std::mem::replace(slot, RuleDispatch::None) {
            RuleDispatch::Called(args) => self.open_rule_dispatch(rule, args, chars).map(Box::new),
            RuleDispatch::Open(frame) => Some(frame),
            RuleDispatch::None => None,
        };
    }

    /// Put the dispatcher the op was lent back into `slot`.
    // Cost: O(1).
    #[cold]
    pub(super) fn reclaim_rule_dispatch(&mut self, slot: Option<&mut RuleDispatch>) {
        if let Some(slot) = slot
            && let Some(frame) = self.regex_state.rule_dispatch.take()
        {
            *slot = RuleDispatch::Open(frame);
        }
    }

    /// The dispatcher of `rule`, called with `args`.
    // Cost: O(d), d = MRO depth, plus a cursor.
    fn open_rule_dispatch(
        &mut self,
        rule: RunningRule<'_>,
        args: Vec<Value>,
        chars: &[char],
    ) -> Option<MethodDispatchFrame> {
        // A start rule named with its scope (`H::a`) is that scope's.
        let called = rule.name?;
        let name = crate::qualified::last_segment(called);
        let name = match rule.sym {
            Some(sym) => format!("{name}:sym<{sym}>"),
            None => name.to_string(),
        };
        let owner = rule.owner.unwrap_or(rule.grammar);
        if !self.class_is_grammar(rule.grammar.as_str()) {
            return None;
        }
        let base = self.behind_rule(rule.grammar, owner, &name)?;
        let invocant = self.new_grammar_cursor(chars, rule.entry, rule.grammar);
        let mut frame = crate::runtime::method_dispatch_frame::empty_method_dispatch_frame(
            rule.grammar.as_str(),
            invocant,
            args,
            0,
        );
        frame.remaining.push(crate::runtime::DeferralEntry::Native { name, base });
        Some(frame)
    }

    /// What the rule `name` that `owner` declares overrides in `grammar`: the
    /// nearest rule or method behind it, or the built-in rule of that name.
    /// That one goes on to whatever is behind itself.
    // Cost: O(d), d = MRO depth.
    fn behind_rule(&self, grammar: Symbol, owner: Symbol, name: &str) -> Option<NativeBase> {
        let name_sym = Symbol::intern(name);
        let mro = self.types.mro_readonly(grammar.as_str());
        let behind = mro
            .iter()
            .skip_while(|scope| scope.as_str() != owner.as_str())
            .skip(1)
            .map(|scope| Symbol::intern(scope));
        for scope in behind {
            if self.types.scope_has_rule(scope, name_sym) {
                return Some(NativeBase::InheritedRule(scope));
            }
            if self.types.scope_has_public_method(scope, name_sym, true) {
                return Some(NativeBase::InheritedMethod(scope));
            }
        }
        super::regex_builtin_rule::is_builtin_rule_name(name).then_some(NativeBase::GrammarRule)
    }

    /// Run `f`, code of a rule, as a method call: with the rule's dispatcher
    /// when the engine lent one, else with none.
    // Cost: O(1) plus `f`.
    pub(super) fn in_rule_code<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let Some(mut frame) = self.regex_state.rule_dispatch.take() else {
            return self.in_method_call(f);
        };
        self.in_method_call(|interp| {
            frame.dispatch_token = interp.dispatch.next_dispatch_token();
            let depth = interp.dispatch.method_dispatch_stack.len();
            interp.dispatch.method_dispatch_stack.push(*frame);
            let result = f(interp);
            interp.dispatch.method_dispatch_stack.truncate(depth + 1);
            interp.regex_state.rule_dispatch =
                interp.dispatch.method_dispatch_stack.pop().map(Box::new);
            result
        })
    }
}
