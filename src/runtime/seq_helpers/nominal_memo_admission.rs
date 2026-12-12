//! The scope-independent half of the instance type-check memo's admission
//! (`type_accepts_memo.rs`), remembered per type name for one registry write
//! generation.
//!
//! Whether a type name may key the memo has two halves. One reads only the
//! registry and the static core tables: the name has no smiley, it is a
//! registered class or role, a core role or catalog class, or a core
//! metamodel name, and it is no subset and no enum. The other reads the
//! running scope: no type capture, package alias or term re-binds the name
//! here. The first half was recomputed on every check (five string-keyed
//! registry probes); it is answered here from a table that is dropped
//! whenever the registry's write generation moves. The scope half still runs
//! on every check, with the name's symbol at hand so it interns nothing.

use super::super::*;

pub(crate) use crate::runtime::resolution_caches::{NominalAdmission, NominalAdmissionEntry};

impl Interpreter {
    /// The admission of the spelling `ty` (see the module docs) and its base
    /// name. With `allow_definite`, a `:D` smiley is admitted and stripped
    /// from the base.
    // Cost: O(1) expected on a hit; on a miss O(n) in the name's length plus
    // up to six registry probes and one intern.
    pub(super) fn nominal_type_admission(
        &mut self,
        ty: Symbol,
        allow_definite: bool,
    ) -> NominalAdmissionEntry {
        let generation = self.registry_write_generation();
        let memo = &mut self.caches.nominal_type_admission;
        if memo.0 != generation {
            memo.1.clear();
            memo.0 = generation;
        }
        if let Some(&hit) = memo.1.get(&(ty, allow_definite)) {
            return hit;
        }
        let entry = self.nominal_type_admission_uncached(ty.as_str(), allow_definite);
        let memo = &mut self.caches.nominal_type_admission;
        if memo.1.len() >= NOMINAL_ADMISSION_CAP {
            memo.1.clear();
        }
        memo.1.insert((ty, allow_definite), entry);
        entry
    }

    // Cost: O(n) in the name's length plus up to six registry probes.
    fn nominal_type_admission_uncached(
        &self,
        ty: &str,
        allow_definite: bool,
    ) -> NominalAdmissionEntry {
        let base = match ty.strip_suffix(":D") {
            Some(base) if allow_definite => base,
            _ => ty,
        };
        let refused = (NominalAdmission::Refused, Symbol::intern(base));
        // A smiley (`R:D`) keeps the full check.
        if base.is_empty() || base.ends_with(":D") || base.ends_with(":U") || base.ends_with(":_")
        {
            return refused;
        }
        let registry = self.registry();
        // A parameterization (`R[Int]`) keeps the full check, unless the name
        // is itself a registered class: the class a parameterized role puns
        // into (`R\0default[Any]`, what `::?CLASS` names in its methods),
        // which is as nominal as any other class.
        if base.contains('[') && !registry.classes.contains_key(base) {
            return refused;
        }
        if registry.subsets.contains_key(base) || registry.enum_types.contains_key(base) {
            return refused;
        }
        let admission =
            if registry.classes.contains_key(base) || registry.roles.contains_key(base) {
                NominalAdmission::Registered
            } else if Self::memo_core_nominal_type(base) {
                NominalAdmission::Core
            } else {
                NominalAdmission::Refused
            };
        (admission, Symbol::intern(base))
    }

    /// Whether the admitted type name `base` means that very type here: no
    /// type capture or package alias resolves it, and the name is bound in
    /// scope to nothing but its own type object (a lexical type declaration
    /// binds its name to its type object; a constant or term of the name
    /// shadows it). `registered` says the registry holds a class or role
    /// under exactly `base`, which spares the resolution its own probe.
    // Cost: one capture lookup and one scope lookup of the name.
    pub(super) fn admitted_type_names_itself(
        &self,
        base: &str,
        base_sym: Symbol,
        registered: bool,
    ) -> bool {
        if self
            .try_resolved_type_capture_name_known(base, registered)
            .is_some()
        {
            return false;
        }
        match self.type_name_binding_sym(base, base_sym) {
            None => true,
            Some(bound) => matches!(bound.view(), ValueView::Package(p) if p == base_sym),
        }
    }
}

/// The most spellings the admission table holds before it starts over.
const NOMINAL_ADMISSION_CAP: usize = 4096;
