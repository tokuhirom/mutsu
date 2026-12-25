//! A negative filter for relative compound type names (#18274).
//!
//! `resolve_relative_compound_type(name)` asks, for every package enclosing
//! the running code, whether `Pkg::name` is a registered type. That walk is
//! asked on every type-check memo hit whose type name is package-qualified
//! (`Metamodel::GenericHOW`, `Metamodel::ClassHOW`): about four running
//! package candidates times their nesting depth, a registry read and four
//! hash probes each, all missing for a core name.
//!
//! `Pkg::name` can be an exact key of a type table only if that key ends in
//! `::name`. So the set of every proper `::`-suffix of every key of the four
//! tables `has_type_direct` asks (classes, roles, enums, subsets) answers
//! "the walk cannot succeed" with one probe. The set is rebuilt when any of
//! the tables' key generations moves; a value-only update keeps it.
//!
//! Loading modules registers types and asks a few names in between, and a set
//! built for those few cost far more than the walks it spared (~1M
//! instructions per build, 21 builds for 144 questions in a program that uses
//! `NativeCall`, #23856). So the first [`WALKS_BEFORE_INDEX`] questions about
//! one state of the tables are left to the walk.

use super::*;

/// How many questions about one state of the type tables go to the walk
/// before the set is built: about what building it costs.
const WALKS_BEFORE_INDEX: u32 = 64;

/// The suffix set (`None` until enough questions were asked) and the `(classes, roles, enum_types, subsets)` key
/// generations it was built from.
pub(crate) struct CompoundSuffixes {
    generations: (u64, u64, u64, u64),
    asked: u32,
    suffixes: Option<rustc_hash::FxHashSet<Box<str>>>,
}

impl Interpreter {
    /// Whether some registered type name could be `<package>::name`: `false`
    /// means no `Pkg::name` is a key of the class, role, enum or subset
    /// table, for any `Pkg`. A parameterized spelling (`R[Int]`) is answered
    /// `true`, because `has_type_direct` also matches its base, and so are the
    /// first questions after a key change (see the module text).
    // Cost: O(1) expected; the 65th question after a key change builds the
    // set, O(t * s), t = registered types, s = their `::` segments.
    pub(crate) fn registered_type_suffix_possible(&self, name: &str) -> bool {
        if name.contains('[') {
            return true;
        }
        let reg = self.types.registry();
        let generations = (
            reg.classes.key_generation(),
            reg.roles.key_generation(),
            reg.enum_types.key_generation(),
            reg.subsets.key_generation(),
        );
        let mut cache = self.caches.compound_type_suffixes.borrow_mut();
        if cache.as_ref().is_none_or(|c| c.generations != generations) {
            *cache = Some(CompoundSuffixes {
                generations,
                asked: 0,
                suffixes: None,
            });
        }
        let Some(index) = cache.as_mut() else {
            return true;
        };
        if index.suffixes.is_none() && index.asked < WALKS_BEFORE_INDEX {
            index.asked += 1;
            return true;
        }
        let suffixes = index.suffixes.get_or_insert_with(|| {
            let mut suffixes = rustc_hash::FxHashSet::default();
            let keys = reg
                .classes
                .keys()
                .chain(reg.roles.keys())
                .chain(reg.enum_types.keys())
                .chain(reg.subsets.keys());
            for key in keys {
                // Each enclosing package of the key (`A::B` and `A` for
                // `A::B::C`) leaves the suffix after it.
                let key = key.as_str();
                for pkg in crate::qualified::package_ancestors(crate::symbol::Symbol::intern(key))
                    .skip(1)
                {
                    if let Some(rest) = key.get(pkg.as_str().len() + 2..) {
                        suffixes.insert(Box::<str>::from(rest));
                    }
                }
            }
            suffixes
        });
        suffixes.contains(name)
    }
}
