//! `$x ~~ &g` and `$x.match(&g)` of a named regex that carries a `.wrap`
//! chain (#24241).
//!
//! Rakudo calls the regex as a routine on a fresh cursor, so its wrappers run
//! like any other routine's. mutsu matches the pattern of the code object
//! directly. Here the outermost wrapper is called with a cursor at the start
//! of the subject; the terminal its `callsame` reaches is the ordinary match,
//! which scans the subject, with the wrap check switched off for that one
//! call. What the wrapper returns is the result of the match. The string
//! methods that take a regex go the same way (`through_regex_wrappers`).

use std::cell::{Cell, RefCell};
use std::rc::Rc;

use super::super::*;
use super::regex_helpers::CODE_ATOMS_INERT;
use super::regex_token_method::{
    TokenWrapTerminal, failed_cursor_as_nil, token_wrap_cursor, token_wrap_package,
};

thread_local! {
    /// Set by the terminal just before it re-enters the match, and consumed by
    /// the first wrap check that match makes.
    static MATCH_WRAP_BYPASS: Cell<bool> = const { Cell::new(false) };
}

/// What the innermost `callsame` runs for [`Interpreter::through_regex_wrappers`]:
/// it answers the first match, or `Nil`.
type WrappedSearch = Rc<dyn Fn(&mut Interpreter) -> Result<Value, RuntimeError>>;

thread_local! {
    /// The searches whose wrappers are running, innermost last.
    static WRAPPED_SEARCHES: RefCell<Vec<WrappedSearch>> = const { RefCell::new(Vec::new()) };
}

/// The package and the name a regex is called under by its wrappers.
// Cost: O(1).
fn regex_routine_name(regex: &Value) -> Option<(Symbol, Symbol)> {
    match regex.view() {
        ValueView::Routine {
            package,
            name,
            is_regex: true,
            ..
        } => Some((package, name)),
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
            Some((crate::sym!("Regex"), crate::sym!("")))
        }
        _ => None,
    }
}

/// `arg` with the wrapped regex `routine` in it (`wrapped_regex_in`) replaced.
// Cost: O(e), e = elements of a list.
fn with_first_regex_replaced(arg: &Value, routine: &Value, regex: Value) -> Value {
    match arg.view() {
        ValueView::Array(items, _) => {
            let mut items = items.to_vec();
            for item in items.iter_mut() {
                let held = match item.view() {
                    ValueView::ValuePair(key, _) => key.clone(),
                    _ => item.clone(),
                };
                if held.without_regex_roles().same_binding(routine) {
                    *item = with_first_regex_replaced(item, routine, regex);
                    break;
                }
            }
            Value::array(items)
        }
        ValueView::ValuePair(key, value) => Value::value_pair(
            with_first_regex_replaced(key, routine, regex),
            value.clone(),
        ),
        _ => regex,
    }
}

impl Interpreter {
    /// Match `subject` against the wrapped regex `regex` through its wrappers.
    /// Leaves `$/` as the match does and answers the Match, or `Nil`. `None`
    /// when `regex` has no wrapper, or is being matched by its own terminal.
    // Cost: O(1) while no routine of the program is wrapped; else a registry
    // probe, plus the wrappers and the match.
    pub(in crate::runtime) fn match_through_wrappers(
        &mut self,
        subject: &Value,
        regex: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.has_any_wrap_chains() || MATCH_WRAP_BYPASS.with(|flag| flag.replace(false)) {
            return None;
        }
        let (package, name) = regex_routine_name(regex)?;
        let chain = self.regex_wrap_chain(regex)?;
        let text = self.regex_match_text(subject);
        let called = self.call_wrapped_token_method_with_terminal(
            package,
            name.as_str(),
            vec![token_wrap_cursor(&text, 0)],
            &chain,
            TokenWrapTerminal::Match { subject, regex },
        );
        Some(called.map(|answer| {
            let answer = failed_cursor_as_nil(answer);
            if answer.is_match_instance() {
                self.env.assign_match_var(answer.clone());
                answer
            } else {
                self.clear_match_state();
                Value::NIL
            }
        }))
    }

    /// The terminal of a wrapped match: the ordinary match of `subject`,
    /// without a second look at the wrappers.
    // Cost: as the match.
    pub(in crate::runtime) fn run_wrapped_match_terminal(
        &mut self,
        subject: &Value,
        regex: &Value,
    ) -> Result<Value, RuntimeError> {
        MATCH_WRAP_BYPASS.with(|flag| flag.set(true));
        let mut err = None;
        let matched = self.smart_match_into(subject, regex, &mut err);
        // A match that failed before its wrap check must not leave the flag
        // for an unrelated later one.
        MATCH_WRAP_BYPASS.with(|flag| flag.set(false));
        if let Some(err) = err {
            return Err(err);
        }
        if !matched {
            return Ok(Value::NIL);
        }
        Ok(self
            .env
            .get_sym(crate::symbol::wk::match_var())
            .cloned()
            .map_or(Value::NIL, Value::into_deref))
    }

    /// The wrappers of a regex: a named one (`&g`) or an anonymous one
    /// (`my $r = /…/`).
    // Cost: one registry probe for a regex, O(1) for any other value.
    pub(in crate::runtime) fn regex_wrap_chain(&self, regex: &Value) -> Option<Vec<(u64, Value)>> {
        let (package, name) = regex_routine_name(regex)?;
        let key = token_wrap_package(regex, package.as_str());
        self.types
            .get_method_wrap_chain(&key, name.as_str(), 0)
            .filter(|chain| !chain.is_empty())
    }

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
        let (Some((package, name)), Some(chain)) =
            (regex_routine_name(routine), self.regex_wrap_chain(routine))
        else {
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
        let answer = self.call_wrapped_token_method_with_terminal(
            package,
            name.as_str(),
            vec![token_wrap_cursor(&text, pos)],
            &chain,
            TokenWrapTerminal::Search(depth - 1),
        );
        WRAPPED_SEARCHES.with(|running| running.borrow_mut().truncate(depth - 1));
        if !failed_cursor_as_nil(answer?).is_match_instance() {
            return Ok(None);
        }
        let found = found.borrow_mut().take();
        Ok(Some(match found {
            Some(found) => found,
            // The wrappers made a match without the regex.
            None => search(self)?.0,
        }))
    }

    /// The terminal of [`Self::through_regex_wrappers`].
    // Cost: as the search.
    pub(in crate::runtime) fn run_wrapped_search_terminal(
        &mut self,
        at: usize,
    ) -> Result<Value, RuntimeError> {
        let search = WRAPPED_SEARCHES.with(|running| running.borrow().get(at).cloned());
        search.map_or(Ok(Value::NIL), |search| search(self))
    }

    /// `$subject.method(|$args)` when a pattern argument is a wrapped named
    /// regex: the whole method call on the plain regex, below the wrappers
    /// ([`Self::through_regex_wrappers`]), so a code block of the pattern runs
    /// no more often than without a wrapper. `None` when no argument is a
    /// wrapped regex.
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
        let (at, routine) = self.wrapped_regex_argument(method, args)?;
        let with = |regex: Value| {
            let mut args = args.to_vec();
            args[at] = with_first_regex_replaced(&args[at], &routine, regex);
            args
        };
        let plain = self.regex_below_wrappers(&routine);
        let refused = with(Value::regex("<!>".to_string()));
        let args = with(plain.clone());
        let (invocant, pattern) = (subject.clone(), plain);
        let called = if method == "trans" {
            // The replacement of a pair may be a block that reads `$/`, so the
            // call itself runs in the caller's frame.
            self.through_regex_wrappers(subject, &routine, pos, move |me| {
                Ok(((), me.run_wrapped_match_terminal(&invocant, &pattern)?))
            })
            .and_then(|matched| {
                let args = if matched.is_some() { args } else { refused };
                self.call_method_with_values(subject.clone(), method, args)
            })
        } else {
            self.through_regex_wrappers(subject, &routine, pos, move |me| {
                let result = me.call_method_with_values(invocant.clone(), method, args.clone())?;
                if method != "match" {
                    // The code blocks of the pattern ran in the call.
                    let inert = CODE_ATOMS_INERT.with(|flag| flag.replace(true));
                    let first = me.run_wrapped_match_terminal(&invocant, &pattern);
                    CODE_ATOMS_INERT.with(|flag| flag.set(inert));
                    return Ok(((result, None), first?));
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
            })
            .and_then(|done| match done {
                Some((result, state)) => {
                    if let Some(state) = state {
                        self.restore_match_state(state);
                    }
                    Ok(result)
                }
                None => self.call_method_with_values(subject.clone(), method, refused),
            })
        };
        Some(called)
    }

    /// The first of `args` that holds a wrapped named regex, with that regex.
    // Cost: O(1) while no routine of the program is wrapped; else a registry
    // probe per regex argument.
    pub(in crate::runtime) fn wrapped_regex_argument(
        &self,
        method: &str,
        args: &[Value],
    ) -> Option<(usize, Value)> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        args.iter()
            .enumerate()
            .filter(|(_, arg)| !matches!(arg.view(), ValueView::Pair(..)))
            // Every pair of `.trans` has a pattern; another method has one.
            .take(if method == "trans" { args.len() } else { 1 })
            .find_map(|(at, arg)| Some((at, self.wrapped_regex_in(arg)?)))
    }

    /// The regex without its wrappers: the `Regex` value a named regex refers
    /// to, or a new code object of an anonymous one.
    // Cost: O(1), or as `regex_routine_as_regex_value` for a reference that
    // captured no value.
    fn regex_below_wrappers(&self, routine: &Value) -> Value {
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

    /// The wrapped named regex `arg` holds: itself, an element of a list of
    /// splitters, or the left side of a `.trans` pair.
    // Cost: O(e) registry probes, e = elements of a list.
    fn wrapped_regex_in(&self, arg: &Value) -> Option<Value> {
        match arg.view() {
            ValueView::Array(items, _) => items.iter().find_map(|item| self.wrapped_regex_in(item)),
            ValueView::ValuePair(key, _) => self.wrapped_regex_in(key),
            ValueView::Routine { is_regex: true, .. }
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs(_)
            | ValueView::Mixin(..) => {
                let regex = arg.clone().without_regex_roles();
                self.regex_wrap_chain(&regex).is_some().then_some(regex)
            }
            _ => None,
        }
    }

    /// The `Regex` value `$x`, `<$x>` or an array element interpolates into a
    /// pattern for `value`. A wrapped named regex is a call of itself, which
    /// runs the wrappers at each position it is tried at, as `<&g>` does.
    // Cost: O(1) more than `regex_routine_as_regex_value` while no routine of
    // the program is wrapped; else a registry probe.
    pub(in crate::runtime) fn interpolated_regex_value(&self, value: Value) -> Value {
        let value = value.without_regex_roles();
        if self.types.has_any_wrap_chains() && self.regex_wrap_chain(&value).is_some() {
            let mut scope = crate::value::ValueMap::default();
            scope.insert("&__mutsu_wrapped_regex".to_string(), value);
            return Value::regex_closure(
                std::sync::Arc::new("<.&__mutsu_wrapped_regex>".to_string()),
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
                Value::make_match_object_full(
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

    /// Whether `regex` has wrappers.
    // Cost: O(1) while no routine of the program is wrapped; else a registry
    // probe.
    pub(crate) fn is_wrapped_regex(&self, regex: &Value) -> bool {
        self.types.has_any_wrap_chains() && self.regex_wrap_chain(regex).is_some()
    }
}
