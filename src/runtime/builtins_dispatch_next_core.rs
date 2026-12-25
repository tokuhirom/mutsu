//! The builtin method as the final candidate of a deferral chain that starts
//! in a method `augment`ed onto a core type (#10198).
//!
//! When such a method (`augment class Str { multi method FatRat(Str:D:) {
//! nextsame } }`, `augment class Array { method sort(|c) { callsame } }`)
//! defers and the user candidates are exhausted, the builtin of the receiver's
//! type is the next and last candidate, as the setting's own method is in
//! Rakudo's MRO. The frame builder appends it as `DeferralEntry::Native`
//! (ADR-11276 slice 4); the builtin runs with the augmentation hidden from the
//! override gate so the deferral cannot re-enter it.
use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Whether `invocant` is a native core-type value on which user code
    /// declared (`augment`ed) a method `name`: the registry question the
    /// native fast paths ask before they decline in favor of the user method.
    // Cost: O(1) memoized registry probe.
    pub(super) fn core_type_receiver_has_user_override(
        &mut self,
        invocant: &Value,
        name: &str,
    ) -> bool {
        if invocant.is_lazy_match_value()
            || matches!(
                invocant.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..) | ValueView::Package(_)
            )
        {
            return false;
        }
        self.native_lever_a_user_override_sym(invocant, Symbol::intern(name))
    }

    /// Run the builtin `name` of a core-type receiver with the augmentation
    /// hidden from the override gate for exactly this receiver and method, so
    /// neither the pure native probe nor the interpreter's builtin dispatch
    /// re-enters it.
    pub(super) fn run_core_type_builtin(
        &mut self,
        invocant: Value,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let method_sym = Symbol::intern(name);
        let type_name = crate::runtime::utils::value_type_name(&invocant);
        let saved = self.dispatch.native_base_bypass.replace((
            type_name.as_ptr() as usize,
            method_sym,
            invocant.nanbox_bits(),
        ));
        // An `is Array` instance answers on its storage.
        let native = if self.delegates_to_array_storage(&invocant, name) {
            None
        } else {
            self.try_native_method(&invocant, method_sym, &args)
        };
        let result = match native {
            Some(result) => result,
            // A builtin that needs the interpreter (`sort` with a comparator).
            None => self.call_method_with_values(invocant, name, args),
        };
        self.dispatch.native_base_bypass = saved;
        result
    }

    /// The same handle as an instance of the built-in handle class its user
    /// class derives from (the same cell), or `None` when it is no such handle.
    /// A handle's row checks the class of its invocant and prints on the handle
    /// it is given, so it cannot take the user's instance.
    // Cost: O(m), m = MRO depth.
    pub(super) fn handle_subclass_base_view(
        &mut self,
        invocant: &Value,
    ) -> Option<Value> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = invocant.view()
        else {
            return None;
        };
        let mro = self.types.class_mro(class_name.as_str());
        let handle_class = *mro.iter().find(|class| {
            super::builtins_dispatch_next::is_native_io_handle_class(class.as_str())
        })?;
        let id = attributes.instance_id();
        Some(Value::instance_sharing_cell(&attributes, handle_class, id))
    }

    /// Run the row the nearest built-in ancestor of an instance of a user
    /// class declares for `name`: a by-name call on the instance would find the
    /// user's method again (#23749). `None` for any other receiver, or when no
    /// ancestor has a row for the call.
    // Cost: O(m + a), m = MRO depth, a = attributes (the handler works on a copy of
    // the map), plus the handler's own cost.
    pub(super) fn builtin_ancestor_row(
        &mut self,
        invocant: &Value,
        receiver_class: &str,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = invocant.view() else {
            return None;
        };
        // `open` answers its invocant, so it keeps the user's class.
        if name != "open"
            && let Some(plain) = self.handle_subclass_base_view(invocant)
        {
            return Some(self.call_method_with_values(plain, name, args.to_vec()));
        }
        // These classes' handlers work on the attributes, whatever the
        // instance's class is.
        if self.is_native_method(receiver_class, name) {
            return Some(
                match self.call_native_instance_method_mut_in_place(
                    &attributes,
                    receiver_class,
                    name,
                    args.to_vec(),
                ) {
                    Err(err) if err.message.starts_with("No native mutable method") => self
                        .call_native_instance_method(
                            receiver_class,
                            &attributes.as_map(),
                            name,
                            args.to_vec(),
                        ),
                    result => result,
                },
            );
        }
        // The rows of `Int`, `Str`, ... read the value the instance carries, not
        // the instance (`run_core_type_builtin`).
        if crate::builtins::native_base::redirect(invocant, name).is_some() {
            return None;
        }
        let mro = self.types.class_mro(receiver_class);
        let level = super::resolution_method_rank::builtin_method_level(&mro, name)?;
        let owner = mro[level];
        crate::builtins::method_table::invoke_owner(self, &[owner.as_str()], name, args, || {
            invocant.clone()
        })
    }

    /// When a grammar's own `method ws` (or `alpha`, `ident`, ...) defers with
    /// `callsame`/`nextsame` and the user candidates are exhausted, the
    /// built-in rule is the next candidate, exactly as `Match`'s method is in
    /// Rakudo's MRO: it runs at the invocant cursor's position and answers the
    /// advanced (or failed) cursor. `None` when the receiver is no grammar
    /// cursor or the method is no built-in rule.
    // Cost: O(k) for the rule's k consumed chars plus O(a) to copy the
    // cursor's a attributes (see `grammar_builtin_rule_on_cursor`).
    pub(super) fn native_grammar_builtin_rule_base(
        &mut self,
        invocant: &Value,
        name: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        self.grammar_builtin_rule_on_cursor(invocant, name).map(Ok)
    }
}
