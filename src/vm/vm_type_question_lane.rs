//! `.isa(T)` and `.does(T)` on an instance of a user class or on a class.
//!
//! Both are methods of `Mu`, so the generic path declines the call in every
//! built-in cascade before the row answers (30,000 to 80,000 instructions).
//! For a type object `T` the answer is a function of the two types and the
//! registry. The row (`Mu.isa`, `Mu.does`) records it
//! ([`Interpreter::note_type_answer`]), and the lane replays it: a recorded
//! pair is also the proof that nothing before the row took the call. What
//! the pair does not hold is kept out: a class with an `isa` or `does` of its
//! own, a user metaclass, and a subset as `T`, whose `where` reads the value.
//!
//! The answers are dropped with the other method caches when any method table
//! changes, which every declaration and composition of a type does.

use super::*;

/// The most answers kept: a program that makes types without end keeps the
/// generic path for the later ones.
const MAX_TYPE_ANSWERS: usize = 4096;

/// The class of the receiver, and whether it is an instance; `None` for a
/// receiver that is neither.
// Cost: O(1).
fn receiver_class(target: &Value) -> Option<(Symbol, bool)> {
    match target.plain_instance_class() {
        Some(class) => Some((class, true)),
        None => match target.view() {
            ValueView::Package(class) => Some((class, false)),
            _ => None,
        },
    }
}

impl Interpreter {
    /// Record that the `Mu` row of `method` (`isa` or `does`) answered
    /// `answer` for `target` and the type `asked`.
    // Cost: O(1) amortized (memoized class probes).
    pub(crate) fn note_type_answer(
        &mut self,
        method: Symbol,
        target: &Value,
        asked: &Value,
        answer: bool,
    ) {
        let Some(asked) = asked.package_symbol() else {
            return;
        };
        let Some((class, instance)) = receiver_class(target) else {
            return;
        };
        {
            let registry = self.types.registry();
            if !registry.classes.contains_key(class.as_str())
                || registry.class_has_custom_how(class.as_str())
                || registry.subsets.contains_key(asked.as_str())
            {
                return;
            }
        }
        if self.types.find_method_for(target)
            || crate::builtins::native_base::has_collection_payload(target)
            || crate::builtins::native_base::redirect(target, method.as_str()).is_some()
            || self.has_user_method_sym(class.as_str(), method)
        {
            return;
        }
        self.refresh_method_caches_for_generation();
        if self.caches.type_answers.len() < MAX_TYPE_ANSWERS {
            self.caches
                .type_answers
                .insert((method, class, instance, asked), answer);
        }
    }

    /// Answer `.isa(T)` or `.does(T)` from the recorded answers, popping the
    /// receiver and the argument. `None` leaves the stack untouched and the
    /// call to the generic path.
    // Cost: O(1).
    pub(super) fn try_type_question_lane(
        &mut self,
        method: Symbol,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 1
            || !(method == crate::sym!("isa") || method == crate::sym!("does"))
            || modifier_idx.is_some()
            || quoted
            || self.caches.type_answers.is_empty()
            || self.accessor_ref().get()
        {
            return None;
        }
        let base = self.stack.len().checked_sub(2)?;
        let (class, instance) = receiver_class(self.stack.get(base)?)?;
        let asked = self.stack.last()?.package_symbol()?;
        self.refresh_method_caches_for_generation();
        let answer = *self
            .caches
            .type_answers
            .get(&(method, class, instance, asked))?;
        if self
            .types
            .registry()
            .method_name_ever_wrapped(method.as_str())
        {
            return None;
        }
        self.stack.truncate(base);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "type-question-lane");
        Some(Ok(Value::truth(answer)))
    }
}
