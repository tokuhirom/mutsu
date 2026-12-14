//! Closing out a routine call against its `--> T` return spec: a definite
//! return (`--> 42`) yields its value, any other spec checks the result
//! (`enforce_return_type_constraint_memo`).

use super::*;

impl Interpreter {
    /// A routine's result checked against its `return_spec`, or handed on
    /// unchanged (an explicit `return`'s value unwrapped) when it has none.
    // Cost: O(1), plus the return-type check.
    pub(crate) fn finalize_return_with_spec(
        &mut self,
        result: Result<Value, RuntimeError>,
        return_spec: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        self.finalize_return_with_spec_memo(result, return_spec, None)
    }

    /// [`Self::finalize_return_with_spec`] for a spec the routine's cache
    /// resolved (ADR-21102): `memo` is the instance memo's type key computed
    /// in the routine's scope, and the spec needs no second capture
    /// resolution.
    pub(crate) fn finalize_return_with_spec_memo(
        &mut self,
        result: Result<Value, RuntimeError>,
        return_spec: Option<&str>,
        memo: Option<Option<(crate::symbol::Symbol, bool)>>,
    ) -> Result<Value, RuntimeError> {
        let Some(spec) = return_spec else {
            return match result {
                Ok(v) => Ok(v),
                Err(e) if e.return_value.is_some() => Ok(e.return_value.unwrap()),
                Err(e) => Err(e),
            };
        };
        let definite = self.is_definite_return_spec(spec);
        self.finalize_return_with_known_spec(result, spec, definite, memo)
    }

    /// [`Self::finalize_return_with_spec_memo`] with the definiteness a
    /// routine's return-spec cache already holds (`Some`), or probed here
    /// (`None`, an uncached spec).
    // Cost: as `finalize_return_with_spec_memo`.
    pub(crate) fn finalize_return_resolved(
        &mut self,
        result: Result<Value, RuntimeError>,
        spec: &str,
        memo: Option<Option<(crate::symbol::Symbol, bool)>>,
        definite: Option<bool>,
    ) -> Result<Value, RuntimeError> {
        match definite {
            Some(definite) => self.finalize_return_with_known_spec(result, spec, definite, memo),
            None => self.finalize_return_with_spec_memo(result, Some(spec), memo),
        }
    }

    /// [`Self::finalize_return_with_spec_memo`] for a spec whose
    /// definiteness (`is_definite_return_spec`) the caller already knows: a
    /// routine's per-generation return-spec cache holds it (ADR-21102).
    // Cost: as `finalize_return_with_spec_memo`, less the definiteness probe.
    pub(crate) fn finalize_return_with_known_spec(
        &mut self,
        result: Result<Value, RuntimeError>,
        spec: &str,
        definite: bool,
        memo: Option<Option<(crate::symbol::Symbol, bool)>>,
    ) -> Result<Value, RuntimeError> {
        if !definite {
            let value = match result {
                Ok(v) => v,
                Err(e) if e.return_value.is_some() => e.return_value.unwrap(),
                Err(e) => return Err(e),
            };
            return self.enforce_return_type_constraint_memo(spec, value, memo);
        }

        match result {
            Ok(v) => {
                self.sink_for_definite_return(&v)?;
                self.evaluate_definite_return_value(spec)
            }
            Err(e) if e.return_value.is_some() => {
                let origin = e.return_origin();
                let from_method = origin == crate::value::ReturnOrigin::Method;
                let explicit = e.return_value.unwrap();
                // Only the routine's own bare `return` yields the definite
                // value; a nested one is the `return` sub returning `Nil`
                // (#20539).
                if explicit.is_nil() {
                    if origin == crate::value::ReturnOrigin::Nested {
                        return Ok(explicit);
                    }
                    return self.evaluate_definite_return_value(spec);
                }
                // `27.return` checks the pinned value; a `return 27` that got
                // past the compile-time check (it sits in a nested block)
                // returns its own argument, as rakudo's `return` sub does.
                if from_method {
                    return Err(self.malformed_return_value_error(&explicit, spec));
                }
                Ok(explicit)
            }
            Err(e) => Err(e),
        }
    }
}
