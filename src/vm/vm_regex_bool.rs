//! `Regex.Bool`: boolifying a regex value matches it against a topic.
//!
//! Rakudo's `Regex.Bool` matches against the `$_` of the scope the regex
//! literal was written in, not the caller's: `my &f = { /foo/ }; so f("foo")`
//! is `True`, because the block's `$_` (bound to the argument) is the regex's
//! lexical topic. A literal whose value escapes carries that `$_`'s container
//! (`RegexClosure::topic`, filled by `OpCode::LoadRegexClosure` through
//! [`Interpreter::topic_container_cell`]), so a later assignment to it is seen
//! and a rebind (a `for` loop, a routine's own `$_`) is not; any other regex
//! falls back to the `$_` visible where it is boolified. A regex declared with
//! `token`, `regex` or `rule` has no topic and is always `False`.
//!
//! Every boolification site — `?$re` / `if $re` (`eval_truthy`), and the
//! `Regex.Bool` method row (`method_table::instances::regex_bool`) that
//! `$re.Bool` / `$re.so` reach — goes through
//! [`Interpreter::regex_bool`], so they cannot disagree about which topic wins.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// Whether `val` is a regex value whose truthiness is a match against a
    /// topic (a regex literal, an adverbed one, or a `regex`/`token` routine).
    pub(crate) fn is_boolifying_regex(val: &Value) -> bool {
        matches!(
            val.view(),
            ValueView::Regex(_)
                | ValueView::RegexWithAdverbs { .. }
                | ValueView::Routine { is_regex: true, .. }
        )
    }

    /// Whether `val` was declared with `token`, `regex` or `rule`, named or
    /// not. Such a regex has no topic: rakudo's `Regex.Bool` is `False` for it.
    // Cost: O(1).
    fn is_declared_regex(val: &Value) -> bool {
        matches!(val.view(), ValueView::Routine { is_regex: true, .. })
            || val
                .regex_source_tree()
                .is_some_and(|tree| tree.declaration_kind.is_some())
    }

    /// What `.match` of `subject` searches: the text of a list, a range, a hash,
    /// a set or a pair, whatever is mixed into it. `m//` and the truth of a regex
    /// are such a `.match`, where `~~ / /` asks the elements. Any other value is
    /// answered as it is.
    // Cost: O(1) for a value without elements, else as `~$subject`.
    pub(super) fn text_searched_by_match(&mut self, subject: Value) -> Result<Value, RuntimeError> {
        let held = subject.descalarize();
        let elements = match held.view() {
            ValueView::Mixin(inner, _) => crate::builtins::formats_elements(inner),
            _ => crate::builtins::formats_elements(held),
        };
        if !elements {
            return Ok(subject);
        }
        self.stack.push(subject);
        self.exec_str_coerce_op(None)?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }

    /// Boolify a regex value (see the module doc). `quiet` coerces an
    /// undefined *implicit* topic silently, as a bare `/regex/` does (see
    /// `quiet_topic_for_regex_match`).
    // Cost: O(m), m = one regex match against the topic.
    pub(crate) fn regex_bool(&mut self, regex: &Value, quiet: bool) -> Result<bool, RuntimeError> {
        if Self::is_declared_regex(regex) {
            return Ok(false);
        }
        let topic = regex
            .regex_captured_topic()
            .or_else(|| self.env().get("_").cloned())
            .map(|t| t.deref_container())
            .unwrap_or(Value::NIL);
        if quiet && self.implicit_topic_is_undefined(&topic) {
            return Ok(false);
        }
        let topic = if quiet {
            self.quiet_topic_for_regex_match(topic)
        } else {
            topic
        };
        let topic = self.text_searched_by_match(topic)?;
        self.vm_try_smart_match(&topic, regex)
    }

    /// The current frame's `$_` container, for a regex literal to capture
    /// (`OpCode::LoadRegexClosure`). The first capture boxes the env-held `$_`
    /// into a shared `ContainerRef` cell and rebinds `_` to it, so a later
    /// assignment (`$_ = "foo"`, which writes through the cell) is seen by the
    /// regex, while a `for`/`given`/routine topic *binding* (`SetTopic`, a new
    /// frame) installs a different value and leaves the captured cell alone --
    /// Rakudo's container-not-value topic capture (issue #9396).
    // Cost: O(1), one env probe plus at most one cell allocation.
    pub(crate) fn topic_container_cell(&mut self) -> Value {
        let cur = self.env().get("_").cloned();
        if let Some(cell) = cur.as_ref().filter(|v| v.is_container_ref()) {
            return cell.clone();
        }
        let cell = cur
            .unwrap_or_else(|| Value::package(crate::sym!("Any")))
            .into_container_ref();
        self.env_mut().insert("_".to_string(), cell.clone());
        cell
    }

    /// Hand `val`, which a call left in the `$_` it was passed, on to what the
    /// topic aliases, as an assignment to `$_` in the running body does.
    // Cost: O(1) env/slot writes.
    pub(super) fn publish_topic_write(&mut self, val: &Value) {
        // An element bound by value may have an assignment noted already, which
        // this one replaces.
        if self.topic_state.given_topic_depth > 0 || self.topic_state.topic_element.is_some() {
            self.note_rw_map_topic(val);
        }
        let code = self.current_code as *const crate::opcode::CompiledCode;
        if !code.is_null() {
            // SAFETY: `current_code` is the address of the live frame's
            // `CompiledCode` (see `running_code`), which outlives this call.
            self.write_topic_to_source_var(unsafe { &*code }, val);
        }
    }

    /// Record an assignment to `$_` for the map rw writeback. A `$_` that a
    /// body bound to something else is no element any more.
    // Cost: O(1).
    pub(crate) fn note_rw_map_topic(&mut self, val: &Value) {
        if self.topic_state.given_topic_rebound || self.topic_state.element_rebound {
            return;
        }
        self.env_mut()
            .insert("__mutsu_rw_map_topic__".to_string(), val.clone());
    }

    /// The live write-back of an assignment to `$_` into the scalar variable a
    /// `given $x` / `with $x` topic aliases (`topic_source_var`).
    // Cost: O(1) env/slot writes.
    pub(crate) fn write_topic_to_source_var(
        &mut self,
        code: &crate::opcode::CompiledCode,
        val: &Value,
    ) {
        if crate::vm::vm_core_helpers::is_topic_ro_assignment(val) {
            return;
        }
        let Some(source_name) = self.topic_state.topic_source_var.clone() else {
            return;
        };
        // A sigiled "$h" tag is the deref'd-container source (`for @$h`): the
        // per-element loop writeback owns it; the whole-topic scalar write
        // would pollute a "$h" env key.
        if source_name.starts_with('@')
            || source_name.starts_with('%')
            || source_name.starts_with('$')
        {
            return;
        }
        self.set_env_with_main_alias(&source_name, val.clone());
        self.update_local_if_exists(code, &source_name, val);
        // An attribute topic (`with $!result { .PQclear; $_ = Nil }` --
        // DBDish::Pg's StatementHandle.finish) must reach self's attribute
        // cell, not just the env mirror: the stale cell otherwise keeps the
        // freed C pointer and the next finish double-frees it (SEGV).
        if Self::attr_twigil_base(&source_name).is_some()
            && !Self::is_non_mirrorable_attr_value(val)
        {
            self.write_self_attr_cell(&source_name, val.clone());
        }
    }
}
