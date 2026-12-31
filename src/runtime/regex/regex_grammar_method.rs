//! A `<name>` call that resolves to a plain grammar METHOD, not a rule.
//!
//! `rule TOP { <.panic> }` where `method panic { die ... }` is defined calls
//! the method on the in-progress cursor and reads one end from what it returns.
//! The call answers at most one end and never resumes, so the compiled engine
//! calls [`Interpreter::regex_grammar_method_end`] directly, as a leaf, with the
//! cursor of the frame making the call (ADR-0135 §8, Slice E, eighteenth part).

use super::super::*;
use std::sync::RwLock;
use std::sync::atomic::{AtomicBool, Ordering};

/// Whether a rule named like a core method was ever registered: the one test
/// a method call pays in a program without such a rule.
static ANY_CORE_NAMED_RULE: AtomicBool = AtomicBool::new(false);

/// The names of the registered rules that a class every match inherits from
/// also has as a method (`token one`, `token first`). Names only join it.
static CORE_NAMED_RULES: RwLock<Vec<Symbol>> = RwLock::new(Vec::new());

/// Note the registration of the rule `name`. A candidate `term:sym<x>` counts
/// under the name it is called by, `term`.
// Cost: O(1) row lookups; O(n) once per new core name, n = the names held.
pub(in crate::runtime) fn note_rule_name(name: &str) {
    let name = Symbol::intern(name.split(':').next().unwrap_or(name));
    let core = ["Match", "Capture", "Cool", "Any", "Mu"]
        .iter()
        .any(|owner| crate::builtins::method_table::owner_declares(owner, name));
    if !core {
        return;
    }
    let mut names = CORE_NAMED_RULES
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if !names.contains(&name) {
        names.push(name);
    }
    ANY_CORE_NAMED_RULE.store(true, Ordering::Release);
}

/// Whether some registered rule has the core method name `method`.
// Cost: O(1) without such a rule; otherwise O(n), n = the names held.
#[inline]
pub(crate) fn is_core_named_rule(method: Symbol) -> bool {
    ANY_CORE_NAMED_RULE.load(Ordering::Acquire)
        && CORE_NAMED_RULES
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .contains(&method)
}

impl Interpreter {
    /// Whether the class of the grammar instance `target` has a rule `method`,
    /// which then takes the call from the core method of that name: the rule
    /// is a method of the grammar, the core one is inherited.
    // Cost: O(1) unless a rule has a core method's name; then one memoized
    // rule resolution.
    pub(crate) fn rule_shadows_core_method(&self, target: &Value, method: Symbol) -> bool {
        is_core_named_rule(method)
            && target
                .match_lazy_class_sym()
                .or_else(|| target.plain_instance_class())
                .is_some_and(|class| {
                    self.resolve_token_defs(crate::qualified::qualified(class, method).as_str())
                        .is_some_and(|defs| !defs.is_empty())
                })
    }

    /// Invoke a token or rule as a method on a grammar instance. A live
    /// cursor supplies its subject and position. A fresh instance starts on
    /// an empty subject. A type object has no position, and an object that is
    /// no `Match` is no cursor: an error either way.
    // Cost: O(a + s), a = arguments, s = bytes of the cursor's subject,
    // plus token resolution and the subparse.
    pub(crate) fn call_grammar_token_as_method(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(class_name) = target
            .match_lazy_class_sym()
            .or_else(|| target.plain_instance_class())
            .or_else(|| match target.view() {
                ValueView::Package(name) => Some(name),
                _ => None,
            })
        else {
            return Ok(None);
        };
        if let Some(result) = self.call_grammar_rule_of(target, class_name, class_name, method, args)? {
            return Ok(Some(result));
        }
        // `self.alpha`: the built-in rules are methods of every cursor.
        if args.is_empty() && super::regex_builtin_rule::is_builtin_rule_name(method.as_str()) {
            return Ok(self.grammar_builtin_rule_on_cursor(target, method.as_str()));
        }
        Ok(None)
    }

    /// [`Self::call_grammar_token_as_method`] for the rule `method` that
    /// `scope`, a grammar or role in the MRO of the target's `class_name`, has
    /// or inherits. The rule calls its own subrules through `class_name`.
    // Cost: as `call_grammar_token_as_method`.
    pub(crate) fn call_grammar_rule_of(
        &mut self,
        target: &Value,
        class_name: Symbol,
        scope: Symbol,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let qualified = crate::qualified::qualified(scope, method);
        let rule = if scope == class_name { method } else { qualified };
        let Some(defs) = self
            .resolve_token_defs(qualified.as_str())
            .filter(|defs| !defs.is_empty())
        else {
            return Ok(None);
        };
        let cursor_position = crate::runtime::regex::regex_cursor::cursor_call_position(target)
            .or_else(|| crate::runtime::regex::regex_cursor::subrule_invocant_position(target));
        let (required, most) = super::regex_cursor::regex_parameter_counts(&defs);
        let given = args.iter().filter(|arg| !arg.is_string_pair_value()).count();
        if given < required
            || most.is_some_and(|most| given > most)
            || cursor_position.is_none() && !self.type_matches_value("Match", target)
        {
            let mut call = vec![target.clone()];
            call.extend_from_slice(args);
            return Err(
                crate::runtime::refused_argument::regex_with_parameters_called_directly(
                    &call, required, most,
                ),
            );
        }
        if matches!(target.view(), ValueView::Package(_)) {
            return Err(RuntimeError::attributes_of_type_object(class_name.as_str()));
        }
        let subject = match &cursor_position {
            Some((orig, _, _)) => Value::str(orig.clone()),
            None => Value::str_from(""),
        };
        let mut call_args = vec![subject, Value::pair("rule".into(), Value::str_from(rule.as_str()))];
        if !args.is_empty() {
            call_args.push(Value::pair("args".into(), Value::array(args.to_vec())));
        }
        let result = match cursor_position {
            Some((_, pos, anchored)) => self.dispatch_package_parse_at_cp(
                class_name.as_str(),
                crate::runtime::GrammarParse::Subparse,
                &call_args,
                pos,
                anchored,
            )?,
            None => self.dispatch_package_parse(
                class_name.as_str(),
                crate::runtime::GrammarParse::Subparse,
                &call_args,
            )?,
        };
        // A method-shaped start rule returning this cursor fires the token's
        // action under the token name.
        if let (Some(from), Some(to)) = (result.match_from(), result.match_to())
            && let (Ok(from), Ok(to)) = (usize::try_from(from), usize::try_from(to))
        {
            super::regex_token_method::record_token_delegate(method.as_str(), from, to);
        }
        Ok(Some(result))
    }


    /// Call the grammar method `name` of `pkg` on `invocant` (the cursor of the
    /// rule invocation making the call) at `pos` of `chars`, with `args`. The
    /// end it answers with any Match it returned, or `None` for no match.
    ///
    /// The method's exception (`die` inside it) does not read as a silent
    /// non-match: the first one raised in the match is kept in
    /// `PENDING_REGEX_ERROR`, which the parse driver rethrows, and once one is
    /// pending no later call runs its method (a `||` branch the engine still
    /// tries, see `eval_regex_inline_code`).
    // Cost: the method's own run, plus O(1) to read its answer.
    pub(super) fn regex_grammar_method_end(
        &mut self,
        name: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        args: &[Value],
        invocant: Value,
    ) -> Option<(usize, Option<Value>)> {
        // The failure-position probe of a failed `.parse` re-walks the start
        // rule purely to measure it (ADR-0009): it must not run user code a
        // second time (#11608: an overridden `method ws` saw every position
        // twice). Without running the method its extent is unknown, so the
        // probe treats the call as no match; the probe's answer is only a
        // diagnostic position.
        if super::regex_helpers::CODE_ATOMS_INERT.with(std::cell::Cell::get) {
            return None;
        }
        if crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow().is_some()) {
            return None;
        }
        self.grammar_method_call(name, chars, pos, pkg, args, invocant)
    }

    /// [`Self::regex_grammar_method_end`]'s run of the method.
    // Cost: the method's own run, plus O(n) to compare the target with the
    // `orig` of a Match of another grammar it returned, n = target length.
    fn grammar_method_call(
        &mut self,
        name: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        args: &[Value],
        invocant: Value,
    ) -> Option<(usize, Option<Value>)> {
        // The invocant is an INSTANCE of the grammar carrying the cursor state
        // (`from`/`pos`/`to`/`orig`), not the bare type object: raku hands such a
        // method the in-progress cursor, which is what makes the documented
        // `method mark(--> ::?CLASS:D) { $!invalid = True; self }` idiom work.
        // It is the calling rule invocation's own cursor (Rakudo's cursor is the
        // grammar instance), so the method's attribute writes land on it and
        // travel onto the rule's Match (#9803). Its position moves to this
        // call; its `from` stays where the calling rule began.
        if let ValueView::Instance { attributes, .. } = invocant.view() {
            attributes.insert("pos", Value::int(pos as i64));
            attributes.insert("to", Value::int(pos as i64));
        }
        // Run the method in the grammar's package over an isolated copy of the
        // env (`run_regex_sub_call_here`: only dynamic-variable writes reach
        // the caller).
        let called = self.run_regex_sub_call_here(Some(pkg), |interp| {
            interp.call_method_with_values(invocant, name, args.to_vec())
        });
        let v = match called {
            Ok(v) => v,
            Err(e) => {
                // The FIRST exception is the one the parse dies with: a later
                // `||` branch (`'%' <.panic: "a"> || <.panic: "b">`) must not
                // replace it.
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                    slot.borrow_mut().get_or_insert(e);
                });
                return None;
            }
        };
        // A returned grammar INVOCANT (typically `self`) reports an ABSOLUTE
        // position in `pos`, so the parse resumes there — the idiomatic
        // `{ …; self }` is a zero-width success at `pos`.
        //
        // The class-name test alone is not enough: a grammar's parse cursors
        // report the grammar's own class too (raku: `Grammar` IS a `Match`
        // subclass), so a method that returns a real sub-match
        // (`return self.subparse(...)`, `$str ~~ /re/`) would be misread as a
        // zero-width `self` and swallow its extent. A Match carries its own
        // from/to and belongs to the extent branch below; only a non-Match
        // instance of the grammar is the invocant.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = v.view()
            && class_name == pkg
            && (!v.is_match_instance() || v.is_bare_cursor())
        {
            // A negative `pos` is a failed cursor (what `callsame` into a
            // built-in rule answers when it does not match), not a zero-width
            // success.
            let end = match attributes.as_map().get(crate::sym!("pos")).and_then(|p| p.as_int()) {
                Some(p) if p < 0 => return None,
                Some(p) => p as usize,
                None => pos,
            };
            return (end <= chars.len()).then_some((end, None));
        }
        // A defined Match/Cursor return advances the parse by its extent.
        // (Match goes through the seam; a non-Match cursor-like instance with a
        // `to` attribute also counts.) Anything else — undefined, not a cursor —
        // is no match.
        let to = v
            .match_to()
            .or_else(|| {
                if let ValueView::Instance { attributes, .. } = v.view() {
                    attributes.as_map().get(crate::sym!("to")).and_then(|t| t.as_int())
                } else {
                    None
                }
            })
            .filter(|&t| t >= 0)?;
        // A grammar cursor (what `self.tok` returns) reports an ABSOLUTE `to`,
        // and so does a Match over the same target, whatever grammar made it
        // (`OtherGrammar.subparse(self.orig, :pos(self.pos))`, a slang's
        // `FOREIGN-LANG`, ADR-17741); a Match over some other string (a
        // substring of the target) keeps the relative reading.
        let is_cursor = matches!(
            v.view(),
            ValueView::Instance { class_name, .. } if class_name == pkg
        ) || v
            .match_orig()
            .is_some_and(|orig| orig.to_string_value().chars().eq(chars.iter().copied()));
        let end = if is_cursor {
            to as usize
        } else {
            pos + to as usize
        };
        (end <= chars.len()).then(|| (end, v.is_match_instance().then_some(v)))
    }
}

/// Capture the Match returned by a plain grammar method. A method
/// delegating to its own rule still files the rule's captures so its
/// action fires under the delegated rule name (#17179).
// Cost: O(1) apart from looking up the delegated rule's saved captures.
pub(super) fn grammar_method_captures(
    pos: usize,
    end: usize,
    returned_match: Option<Value>,
) -> RegexCaptures {
    let ast = returned_match.as_ref().and_then(Value::match_ast);
    if let Some(rule) = super::regex_token_method::last_token_delegate_for(pos, end) {
        let mut inner =
            super::regex_token_method::take_delegate_caps(&rule, pos, end).unwrap_or_default();
        if ast.is_some() {
            inner.ast = ast;
        }
        inner.set_action_name(Some(Symbol::intern(&rule)));
        return inner;
    }

    // A separate match returned by the method has its own capture tree
    // and actions. The empty name suppresses the caller's method action.
    let mut inner = RegexCaptures {
        ast,
        ..RegexCaptures::default()
    };
    inner.set_action_name(Some(crate::sym!("")));
    if returned_match.is_some() {
        inner.rare_mut().returned_match = returned_match;
    }
    inner
}
