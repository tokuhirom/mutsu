//! The grammar cursor a rule invocation owns (#9803).
//!
//! In Rakudo a regex runs on a *cursor*, and a grammar's cursor IS an instance
//! of the grammar: `$!attr` inside a method a rule calls (`<.acc>`) is an
//! attribute of the cursor of the rule invocation making the call, and when the
//! rule returns that cursor becomes the rule's Match. So
//!
//! ```raku
//! grammar G { has $.inv; token TOP { <t> }; token t { a <.acc> }
//!             method acc { $!inv = True; self } }
//! say G.parse("a")<t>.inv;   # True
//! say G.parse("a").inv;      # (Any): TOP's own cursor was never written
//! ```
//!
//! A cursor is minted without BUILD (`nqp::create`), so a declared attribute no
//! method wrote is its uninitialised value and a `= default` is not applied.
//!
//! The compiled engine models the invocation as a `Frame` (ADR-0135 D3) and owns
//! the instance there: [`Interpreter::rx_cursor_of`] creates it the first time
//! a call in that frame runs a grammar method, hands it to that call as the
//! method's invocant, and the frame's return files the
//! instance on the callee's capture node, whose Match materializes its
//! attributes (`match_lazy`). An invocation that never calls a method never
//! creates one.

use std::cell::RefCell;

use super::super::*;
use super::regex_helpers::NamedRegexLookupSpec;

impl Interpreter {
    /// Does `<spec>` called from `pkg` name a plain grammar METHOD (not a
    /// token/regex/rule)? Only plain, argument-less identifier subrules count,
    /// dispatched against a real grammar package: `<::>` indirection, char-class
    /// specs and builtin assertions are handled elsewhere. The name must be a
    /// user method of this grammar's MRO or a composed role (not an
    /// inherited Cursor/Grammar builtin, which the normal subrule/builtin paths already
    /// cover).
    // Cost: O(1) expected on a memo hit; a miss costs O(d), d = grammar MRO
    // depth, plus O(len) for a method, len = the subrule name.
    pub(super) fn subrule_names_user_method(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
    ) -> bool {
        // `<.H::a>`: the method of a grammar this one inherits.
        if !spec.token_lookup
            && !pkg.is_empty()
            && let Some((qualifier, name)) = crate::qualified::split_qualified(spec.lookup_sym)
        {
            return self
                .types
                .mro_readonly(pkg.as_str())
                .iter()
                .any(|scope| scope.as_str() == qualifier.as_str())
                && self.grammar_has_user_method_memo(qualifier, name);
        }
        !spec.token_lookup
            && !pkg.is_empty()
            && self.grammar_has_user_method_memo(pkg, spec.lookup_sym)
            && !spec.lookup_name.is_empty()
            && !crate::qualified::is_qualified(spec.lookup_sym)
            && (spec
                .lookup_name
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
                || crate::regex_named_lookup::sym_long_name(&spec.lookup_name).is_some())
    }

    /// A fresh cursor of grammar `pkg` at `pos` of `chars`: an INSTANCE of the
    /// grammar carrying the cursor state (`orig`/`from`/`pos`/`to`), not the bare
    /// type object. Raku hands a method the in-progress cursor, which is what
    /// makes the documented `method mark(--> ::?CLASS:D) { $!invalid = True; self }`
    /// idiom work: a type object made every attribute touch die with "Cannot look
    /// up attributes in a G type object", and returning `self` (a type object)
    /// read as "no match". Method resolution still finds the grammar's own method
    /// because the instance's class IS the grammar.
    ///
    /// The instance is a `CREATE`: every declared attribute is present in its
    /// uninitialised state, with no `= default` and no BUILD, as `nqp::create`
    /// mints a cursor. The slots have to exist for a method's `$!attr = ...` to
    /// persist, since the write-back only updates keys already on the instance.
    // Cost: O(a), a = the grammar's attributes (`create_instance`), plus O(1) when
    // a subject is published (`orig` shares its payload) or O(n), n = chars of
    // the subject, to build it.
    pub(in crate::runtime) fn new_grammar_cursor(&mut self, chars: &[char], pos: usize, pkg: Symbol) -> Value {
        let cursor = self.create_instance(pkg);
        let orig = match super::regex_helpers::current_match_target() {
            // Only when `chars` IS the published subject's own buffer: a nested
            // match on another subject must not lend its text.
            Some(target) if std::ptr::eq(target.chars().as_ptr(), chars.as_ptr()) => {
                Value::str_arc(std::sync::Arc::clone(target.text()))
            }
            _ => Value::str(chars.iter().collect::<String>()),
        };
        if let ValueView::Instance { attributes, .. } = cursor.view() {
            attributes.insert(crate::value::match_view::LIVE_CURSOR_MARKER, Value::TRUE);
            // What the methods of `Match` ask: a cursor is one.
            attributes.insert(crate::value::match_view::CURSOR_MATCH_MARKER, Value::TRUE);
            attributes.insert("orig", orig);
            attributes.insert("from", Value::int(pos as i64));
            attributes.insert("pos", Value::int(pos as i64));
            attributes.insert("to", Value::int(pos as i64));
        }
        cursor
    }

    /// Open the scope in which code of a rule of `pkg` sees `rule_self` as its
    /// `self`, to be closed by `end_scoped_fixtures`. Only a grammar's rule
    /// whose code `needs_self` has one (`None` otherwise): elsewhere the regex
    /// sees the `self` around it.
    // Cost: O(1), plus `new_grammar_cursor`'s when a cursor is needed.
    pub(in crate::runtime) fn enter_rule_self(
        &mut self,
        needs_self: bool,
        rule_self: RuleSelf,
        chars: &[char],
        pkg: Symbol,
    ) -> Option<usize> {
        if !needs_self || !self.class_is_grammar(pkg.as_str()) {
            return None;
        }
        let invocant = match rule_self {
            RuleSelf::Start(invocant) => invocant,
            RuleSelf::EnteredAt { from, pos } => {
                let cursor = self.new_grammar_cursor(chars, pos, pkg);
                if from != pos
                    && let ValueView::Instance { attributes, .. } = cursor.view()
                {
                    attributes.insert("from", Value::int(from as i64));
                }
                cursor
            }
        };
        Some(self.begin_scoped_invocant(invocant))
    }

    /// Run `f`, which runs `code` of a rule of `pkg` at `pos`, with the
    /// published `self` bound ([`Self::enter_rule_self`]).
    // Cost: O(c), c = the code's length, when nothing reads `self`; else
    // `new_grammar_cursor`'s.
    pub(in crate::runtime) fn with_rule_self<R>(
        &mut self,
        code: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let rule_self = self
            .regex_state
            .take_rule_self()
            .unwrap_or(RuleSelf::EnteredAt { from: pos, pos });
        let needs_self = super::regex_code_atom::code_needs_self(code);
        let mark = self.enter_rule_self(needs_self, rule_self, chars, pkg);
        let result = f(self);
        if let Some(mark) = mark {
            self.end_scoped_fixtures(mark);
        }
        result
    }

    /// The cursor `slot` (the calling rule invocation's) holds, created on the
    /// first request: an instance of grammar `pkg` at `pos`.
    // Cost: O(1) once created; the first request is `new_grammar_cursor`'s.
    pub(super) fn rx_cursor_of(
        &mut self,
        slot: &RefCell<Option<Value>>,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> Value {
        if let Some(cursor) = slot.borrow().as_ref() {
            return cursor.clone();
        }
        let cursor = self.new_grammar_cursor(chars, pos, pkg);
        *slot.borrow_mut() = Some(cursor.clone());
        cursor
    }
}

/// The invocant `.parse` hands its start rule (#10848). Rakudo calls the
/// start rule on `self.new` — a BUILT instance, with `= default` values,
/// BUILD and TWEAK applied (even `G.new(n => 7).parse` sees the default) —
/// while every subrule runs on a cursor minted without BUILD. So `self` in a
/// code block of the start rule's own body reads the grammar's defaults, and a
/// code block of any subrule reads uninitialised attributes.
///
/// The parse arms the invocant; the first engine run of the start rule's
/// pattern takes it for that run (the compiled engine's root frame) and puts it
/// back when the run ends, so a nested run —
/// a subrule, or another regex the code calls — never sees it.
#[derive(Default)]
pub(crate) struct StartRuleInvocant {
    /// Armed by `.parse`, not yet taken by a run.
    armed: Option<StartRule>,
    /// Published by the compiled engine for one op that runs code of a rule
    /// (a block, a `:my` clause, an interpolation, a call's arguments): the
    /// `self` that code sees. `None` outside such an op.
    rule_self: Option<RuleSelf>,
}

/// The start rule of a parse, for the run of its own pattern.
pub(crate) struct StartRule {
    /// The `self` of its code.
    pub(crate) invocant: Value,
    pub(crate) name: Symbol,
    /// The package its code runs in (`rule_code_package`).
    pub(crate) code_package: Symbol,
    /// The arguments it was called with.
    pub(crate) args: Vec<Value>,
}

/// The `self` of the code in a rule's body.
pub(crate) enum RuleSelf {
    /// The invocant `.parse` built for its start rule.
    Start(Value),
    /// The cursor the rule was called on: it stands at `pos`, where the rule
    /// was entered, and belongs to the calling rule, which began at `from`.
    EnteredAt { from: usize, pos: usize },
}

/// Where a rule is entered, for the initializers of its `:my $*x`
/// declarations: they run before its body does, and see its `self`.
pub(crate) struct RuleEntry<'a> {
    pub(crate) rule_self: RuleSelf,
    pub(crate) chars: &'a [char],
    pub(crate) pkg: Symbol,
}

impl<'a> RuleEntry<'a> {
    /// A rule of `pkg` called at `pos` of `chars`.
    // Cost: O(1).
    pub(crate) fn cursor((chars, pos, pkg): (&'a [char], usize, Symbol)) -> Self {
        RuleEntry {
            rule_self: RuleSelf::EnteredAt { from: pos, pos },
            chars,
            pkg,
        }
    }
}

impl Interpreter {

    /// The built invocant `.parse` hands the start rule of grammar `pkg`
    /// (`pkg.new`), positioned at `pos` of `text` as rakudo's is: its cursor
    /// attributes stay at the start position for the whole parse.
    // Cost: one default construction of `pkg` (its BUILD/TWEAK runs), plus
    // O(n), n = chars of `text`, to share the subject.
    pub(crate) fn build_start_rule_invocant(
        &mut self,
        receiver: Option<&Value>,
        pkg: Symbol,
        text: &str,
        pos: usize,
    ) -> Result<Value, RuntimeError> {
        // `self.new` of a parse called on an instance runs on that instance.
        let invocant = match receiver {
            Some(r) if matches!(r.view(), ValueView::Instance { .. }) => {
                // With no user `new` anywhere in the MRO (and no replaced
                // BUILDPLAN), `self.new` on an instance is `Mu.new`, whose
                // `bless` builds a fresh object of the invocant's class -- the
                // same object the native default constructor builds for the
                // type-object form below. Only a user `new` can tell the two
                // invocants apart, so only then does it take the general call.
                let class = match r.view() {
                    ValueView::Instance { class_name, .. } => class_name,
                    _ => pkg,
                };
                let native = !self.types.buildplan_replaced_in_mro(class)
                    && self.native_ctor_plan(class).eligible;
                match native
                    .then(|| self.try_native_default_construct(class, &[]))
                    .flatten()
                {
                    Some(built) => built?,
                    None => self.try_compiled_method_or_interpret(r.clone(), "new", Vec::new())?,
                }
            }
            // `G.new` built as a call site builds it: the native default
            // constructor when the grammar's plan admits it (no user `new`,
            // BUILD or TWEAK in the way), the general `dispatch_new` otherwise.
            _ => match self.try_native_default_construct(pkg, &[]) {
                Some(built) => built?,
                None => self.dispatch_new(Value::package(pkg), Vec::new())?,
            },
        };
        if let ValueView::Instance { attributes, .. } = invocant.view() {
            attributes.insert("orig", Value::str(text.to_string()));
            attributes.insert("from", Value::int(pos as i64));
            attributes.insert("pos", Value::int(pos as i64));
            attributes.insert("to", Value::int(pos as i64));
        }
        Ok(invocant)
    }




}

impl crate::runtime::regex_grammar_state::RegexGrammarState {
    /// Arm `start` as the start rule of the parse in progress, handing
    /// back what was armed before (a parse inside a code block nests).
    // Cost: O(1).
    pub(crate) fn arm_start_rule(&mut self, start: Option<StartRule>) -> Option<StartRule> {
        std::mem::replace(&mut self.start_invocant.armed, start)
    }

    /// The code of the armed start rule's next candidate runs in `package`.
    // Cost: O(1).
    pub(crate) fn set_start_rule_package(&mut self, package: Symbol) {
        if let Some(start) = &mut self.start_invocant.armed {
            start.code_package = package;
        }
    }

    // Cost: O(1).
    pub(super) fn restore_rx_start_rule(&mut self, start: Option<StartRule>) {
        if start.is_some() {
            self.start_invocant.armed = start;
        }
    }

    /// Publish the `self` the code of the op about to run sees.
    // Cost: O(1).
    pub(super) fn publish_rule_self(&mut self, rule_self: RuleSelf) {
        self.start_invocant.rule_self = Some(rule_self);
    }

    /// The published `self` ([`Self::publish_rule_self`]), taken: it never
    /// outlives its op.
    // Cost: O(1).
    pub(super) fn take_rule_self(&mut self) -> Option<RuleSelf> {
        self.start_invocant.rule_self.take()
    }

    /// Take the armed start rule for a compiled run's root frame; hand it back
    /// with [`Self::restore_rx_start_rule`] when the run ends.
    // Cost: O(1).
    pub(super) fn take_rx_start_rule(&mut self) -> Option<StartRule> {
        self.start_invocant.armed.take()
    }
}
