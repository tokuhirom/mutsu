//! A user `method ^find_method` intercepts every method call on its type.
//!
//! Rakudo resolves `$obj.foo(...)` by asking the receiver's metaobject:
//! `$obj.HOW.find_method($obj, 'foo')`, and invokes whatever Callable comes
//! back with the invocant and the arguments. A class that declares `method
//! ^find_method(Mu \type, Str:D $name)` adds that method to its own
//! metaclass, so *its* `find_method` answers -- for every name, including the
//! ones the class (or `Mu`) does declare. Object::Trampoline builds a lazy
//! proxy on exactly this: every call is routed to one proto handler.
//!
//! Metamethod calls (`.^name`) go to the metaobject and private calls
//! (`self!priv`) to `find_private_method`, not through
//! `find_method`, and the MOP macros (`.WHAT`, `.HOW`, `.VAR`, ...) never
//! consult method lookup at all; those keep their ordinary path.

use super::*;
use std::sync::atomic::{AtomicBool, Ordering};

/// Whether any registered type declares a `^find_method` metamethod. Set-only
/// and process-global: the gate runs on every method call, and an over-set
/// only makes the (correct) per-class probe run. A call lane asks
/// [`TypeState::find_method_for`] or [`TypeState::find_method_on`] of its own
/// receiver, never this flag, so one such class leaves the calls of every
/// other class on the lanes (ADR-23783 D1).
///
/// [`TypeState::find_method_for`]: crate::runtime::type_state::TypeState::find_method_for
/// [`TypeState::find_method_on`]: crate::runtime::type_state::TypeState::find_method_on
static ANY_USER_FIND_METHOD: AtomicBool = AtomicBool::new(false);

/// The metamethod name a user `method ^find_method` is registered under.
pub(crate) const USER_FIND_METHOD: &str = "^find_method";

/// Raise the flag. Called by the registry's method-table writers when a
/// `^find_method` row is installed.
pub(crate) fn note_user_find_method() {
    ANY_USER_FIND_METHOD.store(true, Ordering::Relaxed);
    crate::spec_gate::note_change();
}

/// Whether any type declares `^find_method` (the cheap pre-gate; see
/// [`ANY_USER_FIND_METHOD`]).
#[inline]
fn any_user_find_method() -> bool {
    ANY_USER_FIND_METHOD.load(Ordering::Relaxed)
}

/// A metamethod or private call, or a package-qualified call (`$obj.Foo::bar`,
/// and the `Class::name` form a Method object's `CALL-ME` re-dispatches
/// through), which names its candidate explicitly and does not ask the
/// receiver's `find_method`. The other MOP macros never get here (the plain
/// call is `OpCode::MopMacro`, ADR-22082), but `.VAR` of a variable still
/// reaches the by-name entry so the variable's descriptor answers it; it is a
/// macro in Rakudo and never asks `find_method` (an `nqp::iscont(SELF)` in a
/// `^find_method` handler would recurse otherwise).
fn bypasses_method_lookup(method: &str) -> bool {
    method.starts_with(['^', '!'])
        || method == "VAR"
        || crate::qualified::is_qualified(Symbol::intern(method))
}

impl Interpreter {
    /// Route `target.method(|args)` through the receiver's user
    /// `^find_method` when it has one: [`Self::user_find_method_lookup`],
    /// then [`Self::invoke_user_found_method`]. `None` when the receiver's
    /// type declares no `^find_method` (the ordinary dispatch then runs).
    // Cost: as `user_find_method_lookup`, plus the Callable it returns.
    pub(crate) fn try_user_find_method_dispatch(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let found = match self.user_find_method_lookup(target, method)? {
            Ok(found) => found,
            Err(e) => return Some(Err(e)),
        };
        Some(self.invoke_user_found_method(found, target, args))
    }

    /// What the receiver's user `^find_method` answers for `method`: the
    /// metamethod called with the receiver and the name. `None` when the
    /// receiver's type declares no `^find_method`, or `method` never goes
    /// through method lookup.
    // Cost: O(1) when no type declares `^find_method` (one atomic load);
    // otherwise O(1) amortized for the memoized `(class, ^find_method)` probe
    // plus the user metamethod.
    pub(crate) fn user_find_method_lookup(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !any_user_find_method() || bypasses_method_lookup(method) {
            return None;
        }
        let target = target.descalarize();
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return None,
        };
        if !self.has_user_method_sym(class.as_str(), Symbol::intern(USER_FIND_METHOD)) {
            return self.user_how_find_method_lookup(class.as_str(), method);
        }
        // The call's argument sources and the caller's containers belong to
        // the FOUND method's parameters; the metamethod binds its own
        // arguments first and would consume them.
        let sources = self.dispatch.call_arg_sources.take();
        // The metamethod path expects the type argument prepended (see the
        // `^`-method branch of `call_method_with_values`); like Rakudo, the
        // receiver itself is passed as `type`.
        let found = self.call_method_with_values(
            target.clone(),
            USER_FIND_METHOD,
            vec![target.clone(), Value::str(method.to_string())],
        );
        self.dispatch.set_pending_call_arg_sources_shared(sources);
        Some(found)
    }

    /// What the user HOW of `class` (an `EXPORTHOW` / `HOW.new_type` metaclass
    /// whose class overrides `find_method`) answers for `method`:
    /// `HOW.find_method(type, name)`. `None` -- ordinary dispatch -- when the class
    /// has no such HOW, `method` is construction/introspection that never goes
    /// through the hook here, or the HOW found no Callable.
    // Cost: O(1) hash probe without such a HOW; otherwise the override's own cost.
    fn user_how_find_method_lookup(
        &mut self,
        class: &str,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if matches!(
            method,
            "new" | "bless" | "CREATE" | "BUILDALL" | "BUILD" | "TWEAK" | "DESTROY" | "find_method"
                | "can" | "isa" | "does" | "ACCEPTS" | "Str" | "Stringy" | "gist" | "raku"
                | "say" | "print" | "put" | "note" | "WHICH"
        ) {
            return None;
        }
        let how = self.types.registry().class_find_method_how.get(class).cloned()?;
        let found = self.call_method_with_values(
            how,
            "find_method",
            vec![Value::package(Symbol::intern(class)), Value::str(method.to_string())],
        );
        match found {
            Ok(callable)
                if !matches!(
                    callable.view(),
                    ValueView::Routine { .. } | ValueView::Sub(_) | ValueView::WeakSub(_)
                ) =>
            {
                None
            }
            other => Some(other),
        }
    }

    /// Whether `value`'s type declares a user `^find_method`, which answers
    /// every method name, `sink` included.
    // Cost: O(1) when no type declares `^find_method` (one atomic load);
    // otherwise the memoized `(class, ^find_method)` probe.
    pub(crate) fn user_find_method_declares(&mut self, value: &Value) -> bool {
        if !any_user_find_method() {
            return false;
        }
        let ValueView::Instance { class_name, .. } = value.descalarize().view() else {
            return false;
        };
        self.has_user_method_sym(class_name.as_str(), Symbol::intern(USER_FIND_METHOD))
    }

    /// The string a user `^find_method` answers for the stringifier `method`
    /// (`Str`, `Stringy`, `gist`) on `value`, for the string contexts that
    /// coerce without a method-call opcode (`~`, interpolation, `join`, a
    /// list's `.Str`). `None` when `value`'s type declares no `^find_method`.
    // Cost: as `try_user_find_method_dispatch`.
    pub(crate) fn user_find_method_stringify(
        &mut self,
        value: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        self.try_user_find_method_dispatch(value, method, &[])
            .map(|r| r.map(|v| Value::str(v.to_string_value())))
    }

    /// Invoke the Callable a user `^find_method` answered, as the method:
    /// the receiver first, then the call's arguments.
    // Cost: O(a) plus the callee, a = arguments.
    pub(crate) fn invoke_user_found_method(
        &mut self,
        found: Value,
        target: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut call_args = Vec::with_capacity(args.len() + 1);
        call_args.push(target.descalarize().clone());
        call_args.extend_from_slice(args);
        // The sources name the call's arguments; a plain Callable is invoked
        // with the receiver first, whose slot has no source. A looked-up Method
        // object dispatches by name and takes them as they are.
        if !matches!(found.view(), ValueView::Instance { .. })
            && let Some(names) = self.dispatch.call_arg_sources.take()
            && names.len() == args.len()
        {
            let mut with_invocant = Vec::with_capacity(names.len() + 1);
            with_invocant.push(None);
            with_invocant.extend(names.iter().cloned());
            self.dispatch.call_arg_sources = Some(std::sync::Arc::new(with_invocant));
        }
        self.vm_call_on_value(found, call_args, None)
    }

}

/// The answers of [`crate::runtime::type_state::TypeState::find_method_on`]
/// for one method generation.
#[derive(Default)]
pub(crate) struct FindMethodMemo {
    generation: u64,
    answers: rustc_hash::FxHashMap<Symbol, bool>,
}

impl crate::runtime::type_state::TypeState {
    /// Whether a user `^find_method` answers the method calls on a receiver of
    /// class `class`: the class or an ancestor declares one, or the class's
    /// user HOW does. The same question [`Interpreter::user_find_method_lookup`]
    /// asks before it calls the metamethod.
    // Cost: O(1) while no type declares one (one atomic load), and for an
    // answer memoized under the current method generation; O(d) otherwise,
    // d = the MRO.
    #[inline]
    pub(crate) fn find_method_on(&self, class: Symbol) -> bool {
        any_user_find_method() && self.find_method_on_memoized(class)
    }

    // Cost: as `find_method_on`.
    #[inline(never)]
    fn find_method_on_memoized(&self, class: Symbol) -> bool {
        let generation = self.registry().method_generation;
        let mut memo = self.find_method_memo.borrow_mut();
        if memo.generation != generation {
            memo.generation = generation;
            memo.answers.clear();
        }
        *memo.answers.entry(class).or_insert_with(|| {
            let mro = self.mro_syms_readonly(class.as_str());
            let find_method = Symbol::intern(USER_FIND_METHOD);
            let registry = self.registry();
            registry.class_find_method_how.contains_key(class.as_str())
                || mro.iter().chain([&class]).any(|&owner| {
                    registry
                        .user_method_public_presence(owner, find_method)
                        .is_some()
                })
        })
    }

    /// [`Self::find_method_on`] for the receiver `receiver`. Only an object or
    /// a type object asks its class; a core value (`Str`, `Int`, `Array`, ...)
    /// is never intercepted.
    // Cost: as `find_method_on`.
    #[inline]
    pub(crate) fn find_method_for(&self, receiver: &Value) -> bool {
        any_user_find_method() && self.find_method_for_receiver(receiver)
    }

    // Cost: as `find_method_on`.
    #[inline(never)]
    fn find_method_for_receiver(&self, receiver: &Value) -> bool {
        match receiver.descalarize().view() {
            ValueView::Instance { class_name, .. } => self.find_method_on_memoized(class_name),
            ValueView::Package(class) => self.find_method_on_memoized(class),
            // The object is behind it: leave the call to the path that looks.
            ValueView::VarRef { .. } | ValueView::ContainerRef(_) => true,
            _ => false,
        }
    }

    /// The `(owner, name)` of a Method object a `^find_method` answered with
    /// (`.^lookup`'s shape: the proto Object::Trampoline hands back), when
    /// one of its candidates binds the invocant raw -- so the caller's
    /// container must arrive for it (ADR-0067 slice 3b).
    // Cost: O(c), c = candidates of the method.
    pub(crate) fn found_method_raw_invocant_name(&self, found: &Value) -> Option<String> {
        let ValueView::Instance { attributes, .. } = found.view() else {
            return None;
        };
        let attrs = attributes.as_map();
        let name = attrs.get("__mutsu_lookup_method")?.as_str()?.to_string();
        let owner = attrs.get("__mutsu_lookup_class")?.as_str()?.to_string();
        self.registry()
            .user_method_overloads(&owner, &name)?
            .iter()
            .any(crate::runtime::raw_invocant::method_def_has_raw_invocant)
            .then_some(name)
    }
}
