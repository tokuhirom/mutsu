//! An instance of a class derived from `Failure` (#20062).
//!
//! `class F is Failure {}` inherits `Failure.new($exception)`, which rakudo
//! implements with `nqp::create(self)` and sets the Failure's state on: the
//! result is an `F`, and no BUILD, TWEAK or attribute default of `F` runs
//! (named arguments are ignored). An explicit `F.bless(:exception(...))` goes
//! through the general construction instead, which seeds the Failure's state
//! here, as it seeds an `Int` or `Promise` subclass's payload.

use super::*;
use crate::value::AttrMap;

impl Interpreter {
    /// Whether `Failure.new` constructs `class`: `Failure`, or a class derived
    /// from it that declares no `new` of its own.
    // Cost: O(1) amortized (the memoized user-method probe).
    pub(crate) fn failure_new_applies(&mut self, class: Symbol) -> bool {
        crate::value::failure_class::is_failure_class(class)
            && (class == crate::sym!("Failure")
                || !self.has_user_method_of(class, crate::sym!("new")))
    }

    /// `Failure.new(|args)` invoked on `class`: the Failure state built from
    /// `args`, on an instance of `class`.
    // Cost: as `build_native_failure_value`, plus O(a) to retag, a = the
    // Failure's attributes.
    pub(crate) fn build_native_failure_of(
        &mut self,
        class: Symbol,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let failure = self.build_native_failure_value(args)?;
        if class == crate::sym!("Failure") {
            return Ok(failure);
        }
        let ValueView::Instance { attributes, .. } = failure.view() else {
            return Ok(failure);
        };
        Ok(Value::make_instance(class, attributes.to_map()))
    }

    /// Seed the `Failure` state of an instance of a class derived from
    /// `Failure`: the exception (from the positional argument, as
    /// `Failure.new` takes it, unless a named `exception` already set it), the
    /// `handled` flag and the backtrace of where it was created.
    // Cost: O(m) to find `Failure` in the MRO, m = classes in it, plus
    // `build_native_failure_value` (O(s) for the creation backtrace).
    pub(crate) fn seed_failure_payload(
        &mut self,
        attrs: &mut AttrMap,
        class_mro: &[Symbol],
        positional_args: &[Value],
    ) -> Result<(), RuntimeError> {
        if !class_mro
            .iter()
            .any(|class| *class == crate::sym!("Failure"))
        {
            return Ok(());
        }
        let seed_args = match attrs
            .get("exception")
            .map(Value::deref_container)
            .filter(|exception| !exception.is_nil())
        {
            Some(exception) => vec![exception],
            None => positional_args
                .iter()
                .map(Value::deref_container)
                .collect(),
        };
        let failure = self.build_native_failure_value(&seed_args)?;
        if let ValueView::Instance { attributes, .. } = failure.view() {
            for (key, value) in attributes.to_map().iter() {
                if *key != crate::sym!("exception") && attrs.contains_key(key) {
                    continue;
                }
                attrs.insert(key, value.clone());
            }
        }
        Ok(())
    }
}
