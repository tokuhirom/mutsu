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
    pub(crate) fn nominal_type_admission(
        &mut self,
        ty: Symbol,
        allow_definite: bool,
    ) -> NominalAdmissionEntry {
        let generation = self.types.registry_write_generation();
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
        let registry = self.types.registry();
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
            } else if crate::runtime::seq_helpers::type_accepts_memo::memo_core_nominal_type(base) {
                NominalAdmission::Core
            } else {
                NominalAdmission::Refused
            };
        (admission, Symbol::intern(base))
    }

    /// Whether `ty` means the core type of that name in the running scope: no
    /// class, role, subset or enum was declared under it, and nothing in
    /// scope rebinds it.
    // Cost: O(1) expected: one admission-table probe and one scope lookup.
    pub(crate) fn core_type_names_itself(&mut self, ty: Symbol) -> bool {
        self.nominal_type_admission(ty, false).0 == NominalAdmission::Core
            && self.admitted_type_names_itself(ty.as_str(), ty, false)
    }

    /// Whether the admitted type name `base` means that very type here: no
    /// type capture or package alias resolves it, and the name is bound in
    /// scope to nothing but its own type object (a lexical type declaration
    /// binds its name to its type object; a constant or term of the name
    /// shadows it). `registered` says the registry holds a class or role
    /// under exactly `base`, which spares the resolution its own probe.
    // Cost: one capture lookup and one scope lookup of the name.
    pub(crate) fn admitted_type_names_itself(
        &self,
        base: &str,
        base_sym: Symbol,
        registered: bool,
    ) -> bool {
        if !self.registered_qualified_name_unresolvable(base, base_sym, registered)
            && self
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

impl Interpreter {
    /// The type half of the instance type-check memo's key for the spelling
    /// `ty`, a parameterization `Base[A, B, ...]` of plain type names, against
    /// an instance (not a mixin) whose class decides its checks; `None` when
    /// the full check must run. The class of such an instance fixes its whole
    /// composition, role type arguments included, so the answer reads only
    /// that class, the registry and the type each name of the spelling means
    /// here. Each name must mean one nominal type
    /// ([`Self::nominal_type_admission`]): itself, or the type an import, a
    /// package alias or a type capture binds it to in the running scope. The
    /// key spells every name as that type, so two scopes that bind a short
    /// name differently never share an answer. A nested parameterization, a
    /// smiley or a value argument (`R[1]`, `R["x"]`) keeps the full check.
    /// `NativeCall`'s `--> CArray[Str]` return type is checked this way on
    /// every call (#21074).
    // Cost: O(n) in the spelling's length, plus per name one admission lookup
    // (O(1) expected) and one scope check; one intern for the key when a name
    // resolves to another type.
    pub(super) fn parameterized_memo_type_key(&mut self, ty: Symbol) -> Option<Symbol> {
        let text = ty.as_str();
        let (base, args) = text.strip_suffix(']')?.split_once('[')?;
        // Identifier segments joined by double colons; a single colon is a
        // smiley (`R:D`) and keeps the full check.
        let plain = |name: &str| {
            let bytes = name.as_bytes();
            let mut i = 0;
            let mut segment_start = true;
            while i < bytes.len() {
                match bytes[i] {
                    b':' => {
                        if segment_start || bytes.get(i + 1) != Some(&b':') {
                            return false;
                        }
                        i += 2;
                        segment_start = true;
                        continue;
                    }
                    b if b.is_ascii_alphanumeric() || b == b'_' || b == b'-' => {
                        if segment_start && b.is_ascii_digit() {
                            return false;
                        }
                        segment_start = false;
                    }
                    _ => return false,
                }
                i += 1;
            }
            !segment_start
        };
        let names = || std::iter::once(base).chain(args.split(',').map(str::trim));
        if !names().all(plain) {
            return None;
        }
        let mut canonical: Vec<Symbol> = Vec::new();
        let mut renamed = false;
        for name in names() {
            let meant = self.nominal_meaning(name)?;
            renamed |= meant.as_str() != name;
            canonical.push(meant);
        }
        if !renamed {
            return Some(ty);
        }
        let mut key = canonical[0].as_str().to_string();
        key.push('[');
        for (i, arg) in canonical[1..].iter().enumerate() {
            if i > 0 {
                key.push(',');
            }
            key.push_str(arg.as_str());
        }
        key.push(']');
        Some(Symbol::intern(&key))
    }

    /// The nominal type the plain type name `name` means in the running
    /// scope, for [`Self::parameterized_memo_type_key`]: the name itself, or
    /// what a type capture, package alias or scope binding resolves it to,
    /// when that type in turn names itself.
    // Cost: one admission lookup (O(1) expected) and one scope check, twice
    // when the name resolves to another type.
    fn nominal_meaning(&mut self, name: &str) -> Option<Symbol> {
        if let Some(sym) = self.self_naming_nominal(name) {
            return Some(sym);
        }
        let resolved = match self.try_resolved_type_capture_name_known(name, false) {
            Some(resolved) => Symbol::intern(&resolved),
            None => match self.type_name_binding_sym(name, Symbol::intern(name))?.view() {
                ValueView::Package(p) => p,
                _ => return None,
            },
        };
        if resolved.as_str() == name {
            return None;
        }
        self.self_naming_nominal(resolved.as_str())
    }

    /// `name`'s symbol when it is admitted as a nominal type and names
    /// itself in the running scope.
    // Cost: one admission lookup (O(1) expected) and one scope check.
    fn self_naming_nominal(&mut self, name: &str) -> Option<Symbol> {
        let (admission, base_sym) = self.nominal_type_admission(Symbol::intern(name), false);
        (admission != NominalAdmission::Refused
            && self.admitted_type_names_itself(
                base_sym.as_str(),
                base_sym,
                admission == NominalAdmission::Registered,
            ))
        .then_some(base_sym)
    }
}

/// The most spellings the admission table holds before it starts over.
const NOMINAL_ADMISSION_CAP: usize = 4096;

impl Interpreter {
    /// Whether `base`, a registered package-qualified type name
    /// (`ML::TriesWithFrequencies::Trieish`), is one that
    /// `try_resolved_type_capture_name_known` answers `None` for without
    /// asking: such a name is no alias (package aliases and module constants
    /// are short names) and no parameterization, so only a bound `::T`
    /// capture named by the whole name or by its first segment, or a lexical
    /// package of that segment's name, could rename it. A class's methods check against their own qualified role names on
    /// every call; the full resolution scanned the name three times for it.
    // Cost: O(1) for the symbol's flag, plus O(n) in the name's length for
    // the capture filter once any capture was bound.
    fn registered_qualified_name_unresolvable(
        &self,
        base: &str,
        base_sym: Symbol,
        registered: bool,
    ) -> bool {
        if !registered || !crate::qualified::is_qualified(base_sym) || base.starts_with(':') {
            return false;
        }
        if base.contains(['[', '(']) {
            return false;
        }
        // A `my package ML` in scope takes the name over (#24689).
        if crate::qualified::outermost_package(base_sym).is_some_and(crate::symbol::may_bind_foreign)
        {
            return false;
        }
        if !crate::runtime::types::any_type_capture_seen() {
            return true;
        }
        let head = base.split_once(':').map_or(base, |(head, _)| head);
        !self.has_type_capture_binding(base) && !self.has_type_capture_binding(head)
    }
}
