//! The end of a method call whose name has user candidates, none of which
//! accepts the call.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Answer a call of `method_name` that no visible user candidate of
    /// `class_name` accepts: the built-in candidate of the same name when the
    /// class inherits one, else `X::Multi::NoMatch`.
    // Cost: O(m) to look for a built-in, m = the class's MRO length, plus its
    // call; O(c) more to list the candidates, c = the class's candidates.
    pub(crate) fn user_multi_no_match(
        &mut self,
        receiver_class_name: &str,
        method_name: &str,
        args: Vec<Value>,
        inv_value: Value,
        boundary_owner: Option<Symbol>,
    ) -> Result<Value, RuntimeError> {
        // A `.wrap` around the dispatcher runs before a candidate is looked
        // for; its `callsame` comes back here for the error.
        if let Some(chain) = self.dispatcher_wrap_chain(receiver_class_name, method_name) {
            return self.run_dispatcher_wrap_chain(receiver_class_name, method_name, &args, &inv_value, &chain);
        }
        // The user candidates of a `multi method` (or an `augment`ed one) join
        // the candidates the receiver inherits from a built-in `proto`
        // (`Any.map`, `Any.elems`, `Mu.say`): a call none of the user's
        // accepts reaches the built-in one, as in Rakudo
        // (`class D { multi method elems(Int $x) }; D.new.elems` is 1).
        // The row table has no signatures, so "the built-in is a multi" is
        // approximated by "the receiver's MRO has a built-in of that name".
        // TODO: rank the built-in's candidates with the user's (#12751).
        // A type object reaches the built-in too when the user's candidates
        // are all `:D` (`multi method Bool(::?CLASS:D:)` on `C.Bool` is
        // `Mu.Bool`, False).
        // `Mu.perl` is `self.raku`, which asks `perl` again: rakudo never
        // returns from it.
        if method_name != "perl"
            && !matches!(inv_value.view(), ValueView::Mixin(..))
            && !self.dispatch.native_base_bypass_hit(&inv_value, Symbol::intern(method_name))
            && self
                .lookup_proto_method(receiver_class_name, method_name)
                .is_none()
        {
            let mro = self.types.class_mro(receiver_class_name);
            if crate::runtime::resolution_method_rank::builtin_method_level(&mro, method_name).is_some() {
                return self.run_core_type_builtin(inv_value, method_name, args);
            }
        }
        let sigs = self.format_method_candidate_signatures(
            receiver_class_name,
            method_name,
            boundary_owner,
        );
        if let Some(error) = self.mutable_method_no_match(
            &inv_value,
            receiver_class_name,
            method_name,
            &args,
            boundary_owner,
        ) {
            return Err(error);
        }
        if let Some(error) = self.valued_method_no_match(&inv_value, method_name, &args, &sigs) {
            return Err(error);
        }
        let profile = self.format_call_arg_profile(&args);
        let concrete = !matches!(inv_value.view(), ValueView::Package(_));
        // A qualified call (`$b.A::m`) looks in `A`; the error names `$b`'s type.
        let invocant_class = match inv_value.view() {
            ValueView::Package(name) | ValueView::Instance { class_name: name, .. } => Some(name),
            _ => None,
        };
        let receiver_class_name =
            invocant_class.as_ref().map_or(receiver_class_name, |name| name.as_str());
        Err(
            super::methods_signature_errors::make_multi_no_match_error_detailed(
                method_name,
                receiver_class_name,
                concrete,
                &profile,
                &sigs,
            ),
        )
    }
}
