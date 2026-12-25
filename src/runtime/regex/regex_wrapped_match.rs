//! Matching with a `.wrap`ped regex VALUE: `$str ~~ &g`, `.match(&g)`,
//! `.subst($rx, ...)` after `&g.wrap(...)` / `$rx.wrap(...)`.
//!
//! In rakudo each of these calls the regex, a routine, once with a cursor
//! that has not started matching, so the wrapper runs once with that cursor
//! as its only argument and its `callsame` scans for the first match. The
//! further matches of a `:g` operation resume the cursor below the wrapper.
//! A literal `<g>` in a pattern reaches the chain through
//! `regex_token_method` instead.

use super::super::*;
use crate::runtime::code_do_attr::DO_BODY_HANDLE;
use super::regex_cursor::{CURSOR_NOT_STARTED, cursor_failure, make_cursor_value};

/// The env entry of the synthetic terminal that holds the wrapped regex.
const WRAPPED_VALUE: &str = "__mutsu_token_method_wrapper_value";

/// The package and the name of a wrapped regex, and its wrappers by handle.
type RegexWrapChain = (Symbol, String, Vec<(u64, Value)>);

/// A regex that matches nowhere: what a matching method goes on with after a
/// wrapper answered that nothing matched.
const NEVER: &str = "<!>";

/// The `(package, name)` a wrap chain of the regex literal `value` is filed
/// under. A literal has no name; its payload's address identifies it, and the
/// chain holds the literal ([`Interpreter::wrap_regex_literal`]), so the address
/// is not used again.
// Cost: O(1), one formatted key.
pub(crate) fn regex_literal_wrap_key(value: &Value) -> Option<(&'static str, String)> {
    use crate::value::signature::RegexSignatureKey as Key;
    let address = match value.regex_signature_cache_key()? {
        Key::Plain(payload) => std::sync::Arc::as_ptr(&payload) as usize,
        Key::Adverbs(payload) => std::sync::Arc::as_ptr(&payload) as usize,
        Key::Closure(payload) => std::sync::Arc::as_ptr(&payload) as usize,
    };
    Some(("Regex", format!("/{address:x}/")))
}

impl Interpreter {
    /// `wrap`, `unwrap` and `is-wrapped` of a regex literal's value. The chain
    /// holds the literal itself as its innermost entry, under the handle of a
    /// routine's own body.
    // Cost: O(w), w = wrappers of the literal.
    pub(crate) fn wrap_regex_literal(
        &mut self,
        target: &Value,
        op: CodeOp,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (package, name) = regex_literal_wrap_key(target)?;
        if op == CodeOp::Wrap
            && !args.is_empty()
            && self.types.get_method_wrap_chain(package, &name, 0).is_none()
        {
            self.types
                .registry_mut()
                .bind_method_do_body(None, package, &name, 0, target.clone());
        }
        self.routine_handle_wrap(target, &name, package, op, args, true)
    }

    /// Forget the wrappers of the regex `name`, whose declaration is about to
    /// be registered: each run of a block makes a new `my regex g`, which is
    /// not the `&g` that an earlier run, or another block, wrapped.
    // Cost: O(1) while no routine of this name is wrapped; else O(c), c =
    // entries of the chain.
    pub(crate) fn drop_wrappers_of_redeclared_regex(&mut self, name: &str) {
        if self.types.registry().method_name_ever_wrapped(name) {
            let package = self.current_package();
            self.types.registry_mut().take_method_wrappers(&package, name);
        }
    }

    /// The package, name and wrappers of the regex `value`, when it is
    /// wrapped.
    // Cost: O(1) while no routine is wrapped; else one formatted key and one
    // registry probe.
    fn regex_value_wrap_chain(&self, value: &Value) -> Option<RegexWrapChain> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        let (package, key, name) = match value.view() {
            ValueView::Routine {
                is_regex: true,
                name,
                package,
                ..
            } => (
                package,
                super::regex_token_method::token_wrap_package(value, package.as_str()),
                name.resolve(),
            ),
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
                let (package, name) = regex_literal_wrap_key(value)?;
                (Symbol::intern(package), package.to_string(), name)
            }
            _ => return None,
        };
        let mut chain = self.types.get_method_wrap_chain(&key, &name, 0)?;
        chain.retain(|(handle, _)| *handle != DO_BODY_HANDLE);
        (!chain.is_empty()).then_some((package, name, chain))
    }

    /// Whether the regex `value` has a wrapper.
    // Cost: as `regex_value_wrap_chain`.
    pub(crate) fn regex_value_is_wrapped(&self, value: &Value) -> bool {
        self.regex_value_wrap_chain(value).is_some()
    }

    /// Call the wrappers of the regex `value` on `text`: the first match, or
    /// what else the outermost wrapper answers. `None` when `value` is not
    /// wrapped.
    // Cost: O(1) while no routine is wrapped; else the wrappers' bodies, O(n)
    // to hand them the n-char subject, and the match their `callsame` runs.
    pub(in crate::runtime) fn match_wrapped_regex(
        &mut self,
        value: &Value,
        text: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        let (package, name, chain) = self.regex_value_wrap_chain(value)?;
        let cursor = make_cursor_value("Match", text, CURSOR_NOT_STARTED, 0, false);
        let mut terminal = crate::env::Env::new();
        terminal.insert(WRAPPED_VALUE.to_string(), value.clone());
        // The arguments of the operation (`.match($r)`) are not the wrapper's:
        // its cursor must not be written back to `$r`.
        let sources = self.dispatch.take_pending_call_arg_sources();
        let answer = self.run_token_wrap_chain(package, &name, vec![cursor], &chain, terminal);
        self.dispatch.set_pending_call_arg_sources(sources);
        Some(answer)
    }

    /// The text a regex match reads from `subject`, when some routine is
    /// wrapped at all; `None` spares a program without wrappers the text.
    // Cost: O(1) while no routine is wrapped; else O(n), n = chars.
    pub(in crate::runtime) fn regex_match_text_if_wrapped(
        &mut self,
        subject: &Value,
    ) -> Option<String> {
        self.types
            .has_any_wrap_chains()
            .then(|| self.regex_match_text(subject))
    }

    /// Set the match variables from what the wrappers of a regex answered,
    /// and answer it: the Match, or `Nil` for a failed one.
    // Cost: O(c), c = captures of the match.
    pub(in crate::runtime) fn publish_wrapped_match(&mut self, found: Value) -> Value {
        self.reset_capture_env_vars();
        if found.is_match_instance() && found.truthy() {
            self.publish_match_object(&found);
            return found;
        }
        self.env.assign_match_var(Value::NIL);
        Value::NIL
    }

    /// The operand a matching method goes on with for the regex `value`: a
    /// wrapped one runs its wrappers first, and one whose wrappers find no
    /// match is replaced by a regex that matches nowhere. Any other value is
    /// returned as it is.
    ///
    /// The method then searches for itself, so a code block of the pattern
    /// runs again for the match the wrappers already found.
    // Cost: O(1) while no routine is wrapped; else `match_wrapped_regex`.
    pub(in crate::runtime) fn regex_operand_after_wrappers(
        &mut self,
        value: Value,
        text: &str,
    ) -> Result<Value, RuntimeError> {
        match self.match_wrapped_regex(&value, text) {
            None => Ok(value),
            Some(answer) => Ok(if self.eval_truthy_result(&answer?)? {
                value
            } else {
                Value::regex(NEVER.to_string())
            }),
        }
    }

    /// The arguments of `.subst`, `.comb`, `.split` or `.contains` with a
    /// wrapped regex matcher put through [`Self::regex_operand_after_wrappers`];
    /// `None` when they stay as they are.
    // Cost: O(1) while no routine is wrapped; else O(a + n), a = arguments,
    // n = chars of the invocant, plus the wrappers' bodies.
    pub(in crate::runtime) fn args_after_regex_wrappers(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if !self.types.has_any_wrap_chains() {
            return Ok(None);
        }
        let Some(at) = args
            .iter()
            .position(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        else {
            return Ok(None);
        };
        if self.regex_value_wrap_chain(&args[at]).is_none() {
            return Ok(None);
        }
        let mut args = args.to_vec();
        args[at] =
            self.regex_operand_after_wrappers(args[at].clone(), &target.to_string_value())?;
        Ok(Some(args))
    }

    /// The wrapped regex a synthetic terminal stands for.
    // Cost: O(1).
    pub(in crate::runtime) fn wrapped_regex_of_terminal(env: &crate::env::Env) -> Option<Value> {
        env.get(WRAPPED_VALUE).cloned()
    }

    /// What the innermost `callsame` of a wrapped regex value does: match
    /// `regex` at `cursor`, or from it on when it has not started.
    // Cost: the match, plus O(n) to copy the n-char subject.
    pub(in crate::runtime) fn run_wrapped_regex_terminal(
        &mut self,
        regex: &Value,
        cursor: Option<&Value>,
    ) -> Value {
        let Some((orig, start, anchored)) =
            cursor.and_then(super::regex_cursor::cursor_call_position)
        else {
            return Value::NIL;
        };
        // The routine's captured regex carries the scope its code blocks read.
        let value = match regex.view() {
            ValueView::Routine {
                captured_regex: Some(captured),
                ..
            } => (**captured).clone(),
            _ => self.regex_routine_as_regex_value(regex.clone()),
        };
        let pattern = match value.view() {
            ValueView::Regex(pattern) => pattern.to_string(),
            ValueView::RegexWithAdverbs(adverbs) => adverbs.pattern.to_string(),
            _ => return cursor_failure("Match", &orig, start),
        };
        let scope = self.install_regex_closure_scope(&value);
        let answer = self.run_regex_at_cursor(&pattern, &orig, start, anchored, "Match");
        self.uninstall_regex_closure_scope(scope);
        answer
    }
}
