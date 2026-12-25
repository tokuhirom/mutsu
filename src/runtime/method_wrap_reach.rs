//! Which calls a method `.wrap` can reach (ADR-23783 D2).
//!
//! A chain lives on the cell of the method it was put on. A call lane that
//! skips the general path, which runs the chains, has to know that the method
//! it is about to run carries none. It used to ask whether *any* method, or
//! any method *of that name*, was ever wrapped, so one `.wrap` in one class
//! took the calls of every other class off the lanes for good. Here the
//! question is the call's own: does a method `name` that a receiver of class
//! `class` can reach hold a wrapper now?

use super::registry::{MethodEntryKey, Registry};
use super::*;

/// The answers of [`crate::runtime::type_state::TypeState::method_wrapped_on`]
/// for one method generation: every chain edit, and every change of a method
/// table, moves it.
#[derive(Default)]
pub(crate) struct MethodWrapMemo {
    generation: u64,
    answers: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
}

impl Registry {
    /// Whether a method `method` of the type `owner` itself holds a wrapper:
    /// one of its candidates (a class's or a role's), its multi dispatcher, or
    /// a method with no declaration (a built-in's, an accessor).
    // Cost: O(c) expected, c = candidates.
    fn owner_method_wrapped(&self, owner: Symbol, method: Symbol) -> bool {
        let wrapped = |defs: &[MethodDef]| defs.iter().any(|def| def.routine_cell.has_wrappers());
        self.user_method_overloads(owner.as_str(), method.as_str())
            .is_some_and(|defs| wrapped(&defs))
            || self
                .roles
                .get(owner.as_str())
                .and_then(|role| role.methods.get(method.as_str()))
                .is_some_and(|defs| wrapped(defs))
            || self
                .method_entries
                .get(&MethodEntryKey { owner, name: method })
                .is_some_and(|entry| {
                    [&entry.dispatcher_wraps, &entry.builtin_wraps]
                        .into_iter()
                        .flatten()
                        .any(|cell| cell.has_wrappers())
                })
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether a call of `method` on a receiver of class `class` may have to
    /// run a wrapper: a type of the class's MRO, or a role one of them
    /// composes, has a method of that name with a wrapper on it.
    // Cost: O(1) while no method of this name was wrapped, and for an answer
    // memoized under the current method generation; O(d) probes otherwise,
    // d = the MRO and the roles composed into it.
    #[inline]
    pub(crate) fn method_wrapped_on(&self, class: Symbol, method: Symbol) -> bool {
        let generation = {
            let registry = self.registry();
            if !registry.method_sym_ever_wrapped(method) {
                return false;
            }
            registry.method_generation
        };
        self.method_wrapped_on_memoized(class, method, generation)
    }

    /// [`Self::method_wrapped_on`] for a construction phase's method (`BUILD`,
    /// `TWEAK`), named by its text.
    // Cost: O(1) while no method was wrapped, else one intern more.
    #[inline]
    pub(crate) fn phase_method_wrapped(&self, class: Symbol, method: &str) -> bool {
        self.has_any_wrap_chains() && self.method_wrapped_on(class, Symbol::intern(method))
    }

    // Cost: as `method_wrapped_on`.
    #[inline(never)]
    fn method_wrapped_on_memoized(&self, class: Symbol, method: Symbol, generation: u64) -> bool {
        let mut memo = self.method_wrap_memo.borrow_mut();
        if memo.generation != generation {
            memo.generation = generation;
            memo.answers.clear();
        }
        *memo
            .answers
            .entry((class, method))
            .or_insert_with(|| self.find_method_wrapped_on(class, method))
    }

    // Cost: O(d) probes, d = the MRO and the roles composed into it.
    fn find_method_wrapped_on(&self, class: Symbol, method: Symbol) -> bool {
        let name = class.as_str();
        let builtin_mro = crate::builtin_types::catalog::builtin_type_mro_strs(name);
        let mro = self.mro_syms_readonly(name);
        let registry = self.registry();
        if builtin_mro.is_none()
            && !registry.classes.contains_key(name)
            && !registry.roles.contains_key(name)
        {
            // A type this table does not know: leave the call to the path that
            // resolves it.
            return true;
        }
        let owner_wrapped = |owner: Symbol| {
            registry.owner_method_wrapped(owner, method)
                // `R[Int]`'s methods are also reached under `R`.
                || owner
                    .as_str()
                    .split_once('[')
                    .is_some_and(|(base, _)| registry.owner_method_wrapped(Symbol::intern(base), method))
        };
        mro.iter().any(|&owner| {
            owner_wrapped(owner)
                || registry
                    .class_composed_roles
                    .get(owner.as_str())
                    .is_some_and(|roles| roles.iter().any(|role| owner_wrapped(Symbol::intern(role))))
        }) || builtin_mro
            .is_some_and(|mro| mro.iter().any(|owner| owner_wrapped(Symbol::intern(owner))))
    }

    /// [`Self::method_wrapped_on`] for the receiver `receiver`. A receiver
    /// whose class a lane cannot name (a mixin, a container) answers for every
    /// method of the name.
    // Cost: as `method_wrapped_on`, plus one intern for a built-in value once
    // a method of the name was wrapped.
    pub(crate) fn method_wrapped_for(&self, receiver: &Value, method: Symbol) -> bool {
        if !self.registry().method_sym_ever_wrapped(method) {
            return false;
        }
        match receiver.view() {
            ValueView::Instance { class_name, .. } => self.method_wrapped_on(class_name, method),
            ValueView::Package(class) => self.method_wrapped_on(class, method),
            ValueView::Mixin(..) | ValueView::VarRef { .. } | ValueView::ContainerRef(_) => true,
            _ => self.method_wrapped_on(
                Symbol::intern(crate::runtime::utils::value_type_name(receiver)),
                method,
            ),
        }
    }
}
