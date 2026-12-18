//! What a smartmatch against a type object asks of the type's name.
//!
//! Every `$x ~~ T` with a type-object matcher asks two questions of `T`
//! before the type check itself: is `T` a native type (`int`, `num64`,
//! `str`, a `native` declaration such as `size_t`), which accepts only
//! itself, and is `T` a user `subset`, whose `where` clause runs user code
//! and so takes the uncached path. Each was a string-keyed registry probe
//! on every match, and `direct_native_lhs_match` ran twice per match:
//! `@v.all ~~ Numeric` over three elements paid six of them
//! (Math::DistanceFunctionish's `args-check`, on every distance call of
//! Find-clusters).
//!
//! Both answers read only the type's name and the registry's `native` and
//! `subset` tables, so they are memoized per type symbol, valid for the
//! registry decl generation they were computed under.

use super::Interpreter;
use crate::symbol::Symbol;

/// What a smartmatch reads of a type object's name.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct TypeProbe {
    /// A native type: `int`/`uint`/sized ints, `num`/`num32`/`num64`,
    /// `str`, or a `native` declaration.
    pub(crate) native: bool,
    /// A user `subset` (its `where` runs user code).
    pub(crate) user_subset: bool,
}

/// The memo: the registry decl generation it is valid for, and the answers.
pub(crate) type TypeProbeMemo = (u64, rustc_hash::FxHashMap<Symbol, TypeProbe>);

impl Interpreter {
    /// [`TypeProbe`] for the type object named `type_name`.
    // Cost: O(1) expected on a memo hit; a miss is O(n), n = chars of the
    // name (two registry probes of its smiley-stripped base).
    pub(crate) fn smartmatch_type_probe(&self, type_name: Symbol) -> TypeProbe {
        let generation = self.types.registry_decl_generation();
        {
            let memo = self.caches.smartmatch_type_probe.borrow();
            if memo.0 == generation
                && let Some(probe) = memo.1.get(&type_name)
            {
                return *probe;
            }
        }
        let (base, _) = crate::runtime::types::strip_type_smiley(type_name.as_str());
        let probe = TypeProbe {
            native: crate::runtime::native_types::is_native_int_type(base)
                || matches!(base, "num" | "num32" | "num64" | "str")
                || self.types.registry().native_decls.contains_key(base),
            user_subset: self.types.constraint_is_user_subset(type_name.as_str()),
        };
        let mut memo = self.caches.smartmatch_type_probe.borrow_mut();
        if memo.0 != generation {
            memo.0 = generation;
            memo.1.clear();
        }
        memo.1.insert(type_name, probe);
        probe
    }
}
