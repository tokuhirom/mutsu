//! `.wrap` on a method of a built-in class.
//!
//! `$*OUT.^find_method('print').wrap: method (|c) { ... }` is the classic
//! output-capture idiom (Terminal::MultiProgress's test helper). The wrap lands
//! on the `("IO::Handle", "print")` method entry's cell (ADR-21055 M1), much
//! like a wrap of a user method. A built-in method has no `MethodDef`, though,
//! so the user-method entry sites never see the chain. The native dispatch
//! doors call [`Interpreter::try_builtin_method_wrap`] instead. It runs the
//! chain as a dispatcher wrap does (`runtime::dispatcher_wrap`): the innermost
//! `callsame` re-dispatches the method by name with this chain bypassed, which
//! reaches the native implementation.

use super::*;

/// Set once a method named `Str` is wrapped. The probes that let a pure
/// renderer write a list have no interpreter to ask.
static STR_WRAPPED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Whether a method named `Str` was ever wrapped in this process.
// Cost: O(1), one relaxed load.
pub(crate) fn str_is_wrapped() -> bool {
    STR_WRAPPED.load(std::sync::atomic::Ordering::Relaxed)
}

/// Records that `method` was wrapped.
// Cost: O(1).
pub(crate) fn note_wrapped_method(method: &str) {
    if method == "Str" {
        STR_WRAPPED.store(true, std::sync::atomic::Ordering::Relaxed);
    }
}

/// Whether the built-in `gist` of `value` is its `Str`, so that a wrapper of
/// `Str` shows in it.
// Cost: O(1).
fn gist_calls_str(value: &Value) -> bool {
    match value.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::Num(_)
        | ValueView::Complex(..) => true,
        ValueView::Instance { class_name, .. } => crate::sym_in!(class_name, "Date" | "DateTime"),
        _ => false,
    }
}

impl Interpreter {
    /// Run `method` on `invocant`, an instance of the built-in class
    /// `class_name`, through its `.wrap` chain, if it has one. `None` when the
    /// method is not wrapped, or when this is the chain's own terminal
    /// re-dispatch.
    ///
    // Cost: O(1) when nothing in the program is wrapped; otherwise O(1) to find
    // the chain, plus the wrappers' own calls.
    pub(crate) fn try_builtin_method_wrap(
        &mut self,
        class_name: &str,
        invocant: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let chain = self.builtin_method_wrap_chain(class_name, method)?;
        Some(self.run_builtin_method_wrap(class_name, invocant, method, args, &chain))
    }

    /// [`Self::try_builtin_method_wrap`] for any call target: the class is the
    /// instance's class, the type a type object names, or the built-in type of
    /// a plain value. A class with a
    /// user method of that name is left to the user-method wrap sites.
    ///
    // Cost: O(1) once `has_any_wrap_chains()` holds; the caller checks it.
    pub(crate) fn try_builtin_value_method_wrap(
        &mut self,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let Some((class_name, chain)) = self.builtin_value_wrap_chain(target, method_sym) else {
            if method_sym == crate::symbol::wk::gist()
                && args.is_empty()
                && str_is_wrapped()
                && gist_calls_str(target)
            {
                return self.try_builtin_value_method_wrap(target, crate::sym!("Str"), args);
            }
            // The gist of a list holds the ones of its elements, which the
            // pure renderer reads without a call.
            return (method_sym == crate::symbol::wk::gist()
                && args.is_empty()
                && self.gist_is_wrapped())
            .then(|| self.collection_gist_with_dispatch(target))
            .flatten();
        };
        let method = method_sym.resolve();
        Some(self.run_builtin_method_wrap(&class_name, target, &method, args, &chain))
    }

    /// Whether any `gist` of the program was ever wrapped, so that a renderer
    /// has to ask for the one of each value.
    // Cost: O(1).
    pub(crate) fn gist_is_wrapped(&self) -> bool {
        str_is_wrapped() || self.types.registry().method_name_ever_wrapped("gist")
    }

    /// What the wrapped built-in `method` (`gist`, `Str`) answers for `value`,
    /// for the routines that print it. `None` when it is not wrapped.
    // Cost: O(1) while no method of the name is wrapped; otherwise as
    // [`Self::try_builtin_value_method_wrap`].
    pub(crate) fn wrapped_rendering(
        &mut self,
        value: &Value,
        method_sym: Symbol,
    ) -> Option<Result<String, RuntimeError>> {
        let wrapped = if method_sym == crate::symbol::wk::gist() {
            self.gist_is_wrapped()
        } else {
            self.types
                .registry()
                .method_name_ever_wrapped(method_sym.as_str())
        };
        if !wrapped {
            return None;
        }
        let answer = self.try_builtin_value_method_wrap(value, method_sym, &[])?;
        Some(answer.map(|text| text.to_string_value()))
    }

    /// What a wrapped built-in `gist` answers for an element of a list whose
    /// gist is being rendered. `None` when the element's is not wrapped.
    // Cost: O(1) while no `gist` is wrapped; otherwise one wrapper lookup, plus
    // the wrappers' own calls.
    pub(crate) fn wrapped_element_gist(
        &mut self,
        element: &Value,
    ) -> Option<Result<String, RuntimeError>> {
        let gist = crate::symbol::wk::gist();
        let element = element.deref_container();
        let Some((class_name, chain)) = self.builtin_value_wrap_chain(&element, gist) else {
            // The bypass of a running wrapper is for the outermost list only.
            self.dispatch
                .dispatcher_wrap_bypass
                .take_if(|(method, ..)| method == "gist");
            return (str_is_wrapped() && gist_calls_str(&element))
                .then(|| self.wrapped_rendering(&element, crate::sym!("Str")))
                .flatten();
        };
        let answer = self.run_builtin_method_wrap(&class_name, &element, "gist", &[], &chain);
        Some(answer.map(|text| text.to_string_value()))
    }

    /// The class and `.wrap` chain [`Self::try_builtin_value_method_wrap`]
    /// would run for `target.method`, without running it.
    ///
    // Cost: O(1) while no method of this name is wrapped; otherwise the
    // MRO probe of `builtin_method_wrap_chain`.
    pub(crate) fn builtin_value_wrap_chain(
        &mut self,
        target: &Value,
        method_sym: Symbol,
    ) -> Option<(String, Vec<(u64, Value)>)> {
        // No method of this name was ever wrapped: nothing to find, and no
        // class name to render for the probe.
        if !self.types.registry().method_name_ever_wrapped(method_sym.as_str()) {
            return None;
        }
        let class_name: String = match target.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            // A class method called on the type object (`DateTime.now`,
            // `Date.today`) is wrapped under the type's own name (#13626).
            ValueView::Package(name) => name.resolve(),
            ValueView::Enum { enum_type, .. } => enum_type.resolve(),
            _ => crate::runtime::utils::value_type_name(target).to_string(),
        };
        // User methods and generated accessors are wrapped at their own
        // dispatch sites. A user class can still inherit a native method
        // such as Mu.clone, whose wrap chain belongs to the native owner.
        // Asked before the chain probe: a wrapped user method's own chain is
        // also what that probe finds first, and cloning it only to drop it
        // cost every call of a wrapped method two chain walks (#12875).
        let user_class = self.types.has_class(&class_name)
            && crate::builtin_types::catalog::builtin_type_info(&class_name).is_none();
        if (user_class
            && self
                .resolve_user_method_or_accessor_sym(&class_name, method_sym)
                .is_some())
            || (!user_class && self.has_user_method_sym(&class_name, method_sym))
        {
            return None;
        }
        let chain = self.builtin_method_wrap_chain(&class_name, method_sym.as_str())?;
        Some((class_name, chain))
    }

    /// Whether the outermost wrapper of `chain` binds its first parameter
    /// `is rw` / `is raw`, so the caller's container is worth handing over.
    ///
    // Cost: O(1).
    pub(crate) fn wrap_chain_binds_rw_invocant(chain: &[(u64, Value)]) -> bool {
        let Some((_, wrapper)) = chain.last() else {
            return false;
        };
        let ValueView::Sub(data) = wrapper.view() else {
            return false;
        };
        data.param_defs.first().is_some_and(|pd| {
            pd.traits
                .iter()
                .any(|t| matches!(t.as_str(), "rw" | "raw" | "is rw" | "is raw"))
        })
    }

    /// The `.wrap` chain of `method` on the built-in class `class_name`, if any.
    /// `None` too inside the chain's own terminal re-dispatch.
    ///
    // Cost: O(d * m), d = user class MRO depth, m = catalog ancestor depth,
    // when a native ancestor is wrapped.
    pub(crate) fn builtin_method_wrap_chain(
        &self,
        class_name: &str,
        method: &str,
    ) -> Option<Vec<(u64, Value)>> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        if let Some((name, frames, routines)) = &self.dispatch.dispatcher_wrap_bypass
            && name == method
            && *frames == self.call_frames.len()
            && *routines == self.routine_stack_len()
        {
            return None;
        }
        let registry = self.types.registry();
        if !registry.method_name_ever_wrapped(method)
            || self.types.no_wrap_owner_reaches_builtin(class_name)
        {
            return None;
        }
        registry
            .builtin_method_wrap_chain_along_mro(class_name, method)
            .or_else(|| {
                self.types.builtin_method_ancestors(class_name)
                    .iter()
                    .filter(|owner| {
                        !crate::runtime::registry_method_wraps::has_own_gist(
                            class_name, owner, method,
                        )
                    })
                    .find_map(|owner| registry.method_wrap_chain(owner, method, 0))
            })
            .or_else(|| {
                // An enum has a copy of its own of the methods of the role
                // `Enumeration` (`native_enum_method_object`).
                registry
                    .enum_types
                    .contains_key(class_name)
                    .then(|| registry.method_wrap_chain(class_name, method, 0))
                    .flatten()
            })
    }



    /// Call `chain`'s outermost wrapper with `[invocant, ...args]`, the rest of
    /// the chain and the native method queued behind it.
    ///
    // Cost: O(w), w = wrappers in the chain, plus their own calls.
    pub(crate) fn run_builtin_method_wrap(
        &mut self,
        class_name: &str,
        invocant: &Value,
        method: &str,
        args: &[Value],
        chain: &[(u64, Value)],
    ) -> Result<Value, RuntimeError> {
        self.run_builtin_method_wrap_in(class_name, invocant, None, method, args, chain)
    }

    /// [`Self::run_builtin_method_wrap`] with the caller's container for the
    /// invocant (`invocant_cell`, a `ContainerRef`): the wrapper's first
    /// argument and the `callsame` context hold the container, so a wrapper
    /// whose invocant is `is rw` writes through to the caller's variable and
    /// `callsame` re-dispatches on the updated value.
    ///
    // Cost: O(w), w = wrappers in the chain, plus their own calls.
    pub(crate) fn run_builtin_method_wrap_in(
        &mut self,
        class_name: &str,
        invocant: &Value,
        invocant_cell: Option<&Value>,
        method: &str,
        args: &[Value],
        chain: &[(u64, Value)],
    ) -> Result<Value, RuntimeError> {
        let invocant = invocant_cell.unwrap_or(invocant);
        let outermost = chain
            .last()
            .map(|(_, wrapper)| wrapper.clone())
            .unwrap_or(Value::NIL);
        self.push_method_samewith_context(class_name, method, args, Some(invocant.clone()));
        self.dispatch.push_dispatcher_wrap_frame(class_name, method, args, invocant.clone(), chain);
        let mut call_args = Vec::with_capacity(args.len() + 1);
        call_args.push(invocant.clone());
        call_args.extend(args.iter().cloned());
        self.dispatch.shift_arg_sources_for_wrap_invocant();
        let result = self.call_sub_value(outermost, call_args);
        self.dispatch.pop_method_samewith_context();
        self.dispatch.method_dispatch_stack.pop();
        result
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether some method `.wrap` chain in the program could run for a call
    /// on `receiver`. The method-table lanes decline then, since a wrapped
    /// method must run its wrapper and not the row. A built-in receiver is
    /// out of reach of every chain whose owner is a user class
    /// ([`Self::no_wrap_owner_reaches_builtin`]); otherwise this is
    /// `has_any_wrap_chains()`. Before this, a program that wrapped any user
    /// method (every Method::Protected `is protected`) took every built-in
    /// method call off the lanes (#12875).
    // Cost: O(1) while nothing is wrapped; otherwise O(w), w = classes that
    // ever owned a wrap chain.
    pub(crate) fn wrap_chains_may_reach(&self, receiver: &Value) -> bool {
        if !self.has_any_wrap_chains() {
            return false;
        }
        let class_name: &str = match receiver.view() {
            ValueView::Instance { class_name, .. } => class_name.as_str(),
            ValueView::Package(name) => name.as_str(),
            ValueView::Mixin(..) | ValueView::VarRef { .. } | ValueView::ContainerRef(_) => {
                return true;
            }
            _ => crate::runtime::utils::value_type_name(receiver),
        };
        !self.no_wrap_owner_reaches_builtin(class_name)
    }

    /// Whether no class that owns a wrap chain can be `class_name` or one of
    /// its ancestors: `class_name` is a built-in (catalog) type the program
    /// did not redeclare, and every owner is a class the program declared
    /// under a name the catalog does not use. A built-in type never inherits
    /// from a user class, so the MRO probes would all miss (#12875).
    // Cost: O(w), w = classes that ever owned a wrap chain.
    fn no_wrap_owner_reaches_builtin(&self, class_name: &str) -> bool {
        use crate::builtin_types::catalog::builtin_type_info;
        let user_declared = &self.user_declared_classes;
        builtin_type_info(class_name).is_some()
            && !user_declared.contains(class_name)
            && self
                .registry()
                .method_wrap_owners
                .iter()
                .all(|owner| user_declared.contains(owner) && builtin_type_info(owner).is_none())
    }
}
