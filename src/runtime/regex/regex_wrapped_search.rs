//! The searches that run below the wrappers of a `.wrap`ped regex.
//!
//! Rakudo's string methods call the regex as a routine for the first match and
//! go on from the cursor it answered. mutsu's search for themselves, so here
//! the whole search is what the innermost `callsame` runs (#24271): a code
//! block of the pattern runs no more often than without a wrapper. A pattern
//! that interpolates a wrapped regex calls it at each position it is tried at
//! ([`Interpreter::interpolated_regex_value`]).

use std::cell::RefCell;
use std::rc::Rc;

use super::super::*;
use super::regex_cursor::{CURSOR_NOT_STARTED, make_cursor_value};
use super::regex_helpers::CODE_ATOMS_INERT;
use super::regex_token_method::{token_wrap_cursor, token_wrap_result_or_failure};
use super::regex_wrapped_match::NEVER;

/// The env entry of the synthetic terminal that holds the place of its search.
const WRAPPED_SEARCH: &str = "__mutsu_token_method_wrapper_search";

/// What the innermost `callsame` runs for [`Interpreter::through_regex_wrappers`]:
/// it answers the first match, or `Nil`.
type WrappedSearch = Rc<dyn Fn(&mut Interpreter) -> Result<Value, RuntimeError>>;

thread_local! {
    /// The searches whose wrappers are running, innermost last.
    static WRAPPED_SEARCHES: RefCell<Vec<WrappedSearch>> = const { RefCell::new(Vec::new()) };
}

/// A cursor on `text` that has not started: its match scans.
// Cost: O(n), n = chars of `text`.
fn token_wrap_unstarted_cursor(text: &str) -> Value {
    make_cursor_value("Match", text, CURSOR_NOT_STARTED, 0, false)
}

/// `arg` with the wrapped regex `routine` in it (`wrapped_regex_in`) replaced.
// Cost: O(e), e = elements of a list.
fn with_first_regex_replaced(arg: &Value, routine: &Value, regex: Value) -> Value {
    match arg.view() {
        ValueView::Array(items, _) => {
            let mut items = items.to_vec();
            for item in items.iter_mut() {
                if item.clone().without_regex_roles().same_binding(routine) {
                    *item = regex;
                    break;
                }
            }
            Value::array(items)
        }
        _ => regex,
    }
}

impl Interpreter {
    /// Run `search` below the wrappers of the named regex `routine`: rakudo's
    /// string methods call the regex as a routine for the first match and go on
    /// from the cursor it answered, so its wrappers run once per method call,
    /// whatever the number of matches. `search` answers what the method needs
    /// and the first match, which `callsame` answers; `pos` is where it starts.
    /// `None` when the wrappers refuse the match.
    // Cost: the wrappers and the search.
    pub(in crate::runtime) fn through_regex_wrappers<T: 'static>(
        &mut self,
        subject: &Value,
        routine: &Value,
        pos: usize,
        search: impl Fn(&mut Self) -> Result<(T, Value), RuntimeError> + 'static,
    ) -> Result<Option<T>, RuntimeError> {
        let Some((package, name, chain)) = self.regex_value_wrap_chain(routine) else {
            return Ok(Some(search(self)?.0));
        };
        let found: Rc<RefCell<Option<T>>> = Rc::default();
        let search = Rc::new(search);
        let depth = WRAPPED_SEARCHES.with(|running| {
            let (found, search) = (Rc::clone(&found), Rc::clone(&search));
            let mut running = running.borrow_mut();
            running.push(Rc::new(move |me: &mut Self| {
                let (answer, first) = search(me)?;
                *found.borrow_mut() = Some(answer);
                Ok(first)
            }));
            running.len()
        });
        let text = self.regex_match_text(subject);
        let mut terminal = crate::env::Env::new();
        terminal.insert(WRAPPED_SEARCH.to_string(), Value::int(depth as i64 - 1));
        // The arguments of the method are not the wrapper's: its cursor must
        // not be written back to them.
        let sources = self.dispatch.take_pending_call_arg_sources();
        let cursor = vec![token_wrap_cursor(&text, pos)];
        let answer = self.run_token_wrap_chain(package, &name, cursor, &chain, terminal);
        self.dispatch.set_pending_call_arg_sources(sources);
        WRAPPED_SEARCHES.with(|running| running.borrow_mut().truncate(depth - 1));
        if !self.eval_truthy_result(&answer?)? {
            return Ok(None);
        }
        let found = found.borrow_mut().take();
        Ok(Some(match found {
            Some(found) => found,
            // The wrappers made a match without the regex.
            None => search(self)?.0,
        }))
    }

    /// What the innermost `callsame` of [`Self::through_regex_wrappers`]
    /// answers: the first match, or a failed cursor. `None` when `env` is not
    /// that of its terminal.
    // Cost: O(1), or the search.
    pub(in crate::runtime) fn run_wrapped_search_terminal(
        &mut self,
        env: &crate::env::Env,
        cursor: Option<&Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let at = env.get(WRAPPED_SEARCH)?.as_int()? as usize;
        let search = WRAPPED_SEARCHES.with(|running| running.borrow().get(at).cloned())?;
        Some(search(self).map(|first| token_wrap_result_or_failure("Match", cursor, first)))
    }

    /// `$subject.method(|$args)` for `.match` with adverbs, `.comb`, `.split`
    /// and `.contains` when the pattern argument is a wrapped regex: the whole
    /// call on the plain regex, below the wrappers
    /// ([`Self::through_regex_wrappers`]). `None` when it is not wrapped.
    // Cost: O(1) while no routine of the program is wrapped; else a registry
    // probe per regex argument, plus the wrappers and the method call; one
    // more match for a method that does not set `$/`.
    pub(in crate::runtime) fn method_through_regex_wrappers(
        &mut self,
        subject: &Value,
        method: &'static str,
        args: &[Value],
        pos: usize,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        let at = args
            .iter()
            .position(|arg| !matches!(arg.view(), ValueView::Pair(..)))?;
        let routine = self.wrapped_regex_in(&args[at])?;
        let with = |regex: Value| {
            let mut args = args.to_vec();
            args[at] = with_first_regex_replaced(&args[at], &routine, regex);
            args
        };
        let plain = self.regex_below_wrappers(&routine);
        let refused = with(Value::regex(NEVER.to_string()));
        let args = with(plain.clone());
        let invocant = subject.clone();
        let done = self.through_regex_wrappers(subject, &routine, pos, move |me| {
            let result = me.call_method_with_values(invocant.clone(), method, args.clone())?;
            if method != "match" {
                // The code blocks of the pattern ran in the call.
                let text = me.regex_match_text(&invocant);
                let cursor = token_wrap_unstarted_cursor(&text);
                let inert = CODE_ATOMS_INERT.with(|flag| flag.replace(true));
                let first = me.run_wrapped_regex_terminal(&plain, Some(&cursor));
                CODE_ATOMS_INERT.with(|flag| flag.set(inert));
                return Ok(((result, None), first));
            }
            let slash = me
                .env
                .get_sym(crate::symbol::wk::match_var())
                .cloned()
                .map_or(Value::NIL, Value::into_deref);
            let first = match slash.as_list_items() {
                Some(matches) => matches.first().cloned().unwrap_or(Value::NIL),
                None => slash,
            };
            Ok(((result, Some(me.save_match_state())), first))
        });
        Some(done.and_then(|done| match done {
            Some((result, state)) => {
                if let Some(state) = state {
                    self.restore_match_state(state);
                }
                Ok(result)
            }
            None => self.call_method_with_values(subject.clone(), method, refused),
        }))
    }

    /// The wrapped regex `arg` is, or the first one of a list of splitters.
    // Cost: O(e) registry probes, e = elements of a list.
    pub(in crate::runtime) fn wrapped_regex_in(&self, arg: &Value) -> Option<Value> {
        if let ValueView::Array(items, _) = arg.view() {
            return items.iter().find_map(|item| self.wrapped_regex_in(item));
        }
        let regex = arg.clone().without_regex_roles();
        self.regex_value_is_wrapped(&regex).then_some(regex)
    }

    /// The regex without its wrappers: the `Regex` value a named regex refers
    /// to, or a new code object of an anonymous one.
    // Cost: O(1), or as `regex_routine_as_regex_value` for a reference that
    // captured no value.
    pub(in crate::runtime) fn regex_below_wrappers(&self, routine: &Value) -> Value {
        match routine.view() {
            ValueView::Routine {
                captured_regex: Some(regex),
                ..
            } => (**regex).clone(),
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
                routine.fresh_regex_code_object()
            }
            _ => self.regex_routine_as_regex_value(routine.clone()),
        }
    }

    /// The `Regex` value `$x`, `<$x>` or an array element interpolates into a
    /// pattern for `value`. A wrapped named regex is a call of itself, which
    /// runs the wrappers at each position it is tried at, as `<&g>` does.
    // Cost: O(1) more than `regex_routine_as_regex_value` while no routine of
    // the program is wrapped; else a registry probe.
    pub(in crate::runtime) fn interpolated_regex_value(&self, value: Value) -> Value {
        let value = super::regex_object_text::noted_object(value, false);
        self.regex_value_called_as(value, "__mutsu_wrapped_regex")
    }

    /// [`Self::interpolated_regex_value`] of what an assertion (`<$x>`) reads.
    // Cost: as `interpolated_regex_value`.
    pub(in crate::runtime) fn asserted_regex_value(&self, value: Value) -> Value {
        let value = super::regex_object_text::noted_object(value, true);
        self.regex_value_called_as(value, "__mutsu_wrapped_regex")
    }

    /// [`Self::interpolated_regex_value`] of an element of an interpolated
    /// array: a wrapped regex there is called only where it can start
    /// (`listed_regex_cannot_start`).
    // Cost: as `interpolated_regex_value`.
    pub(in crate::runtime) fn listed_regex_value(&self, value: Value) -> Value {
        let value = super::regex_object_text::noted_object(value, false);
        self.regex_value_called_as(value, super::regex_code_interp::LISTED_REGEX)
    }

    /// The `Regex` value for `value`, a wrapped one as a call of the routine
    /// bound to `&name`.
    // Cost: as `interpolated_regex_value`.
    fn regex_value_called_as(&self, value: Value, name: &str) -> Value {
        let value = value.without_regex_roles();
        if self.regex_value_is_wrapped(&value) {
            let mut scope = crate::value::ValueMap::default();
            scope.insert(format!("&{name}"), value);
            return Value::regex_closure(
                std::sync::Arc::new(format!("<.&{name}>")),
                Some(std::sync::Arc::new(scope)),
                None,
                None,
                None,
                None,
            );
        }
        self.regex_routine_as_regex_value(value)
    }

    /// The matches of `.subst`'s pattern `pat` in `subject`, found by `scan`
    /// below the wrappers of the named regex `routine` it came from. The
    /// replacement runs after them, in the caller's frame, as a block of it
    /// reads `$/`.
    // Cost: the wrappers and the scan.
    pub(in crate::runtime) fn subst_through_wrappers(
        &mut self,
        subject: &Value,
        routine: &Value,
        pos: usize,
        pat: &str,
        scan: impl Fn(&mut Self, &str, &str) -> Option<Vec<RegexCaptures>> + 'static,
    ) -> Result<Option<Vec<RegexCaptures>>, RuntimeError> {
        let text = subject.to_string_value();
        let pat = pat.to_string();
        let found = self.through_regex_wrappers(subject, routine, pos, move |me| {
            let found = scan(me, &pat, &text);
            let first = found.as_ref().and_then(|found| found.first()).map(|first| {
                Value::make_match_object_full_visible(
                    first.from as i64,
                    first.to as i64,
                    &first.positional,
                    &first.named,
                    first.target_or_new(&text),
                )
            });
            Ok((found, first.unwrap_or(Value::NIL)))
        })?;
        Ok(found.flatten())
    }
}
