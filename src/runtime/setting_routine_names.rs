//! The routine names of the setting, as `CORE::` lists them and the "Did you
//! mean" walk reaches them (#20079).
//!
//! Rakudo's setting declares its routines lexically, so `CORE::.keys` holds
//! each as `&name`. mutsu provides its built-in routines from several tables
//! (`BUILTIN_FUNCTION_NAMES`, the core code-ref functions, the routines the
//! undeclared-routine check knows). [`core_routine_names`] is their one
//! union, read by `CORE::`, `SETTING::` and the suggestion walk, so the three
//! always agree.

/// Whether `name` is spelled as an operator (`infix:<+>`).
// Cost: O(|name|).
pub(crate) fn is_operator_name(name: &str) -> bool {
    name.contains(":<") || name.contains(":«")
}

/// The routines of rakudo's setting that mutsu provides under that name:
/// rakudo's core sub names (`rakudo_core_sub_names`, generated
/// from its candidate snapshot), filtered through what the undeclared-routine
/// check knows as a core routine, and rakudo's operators.
// Cost: O(n) once per process, n = rakudo's core sub names.
fn provided_setting_routines() -> impl Iterator<Item = &'static str> {
    let names = &crate::builtins::rakudo_core_sub_names::CORE_SUB_NAMES;
    (0..names.len())
        .map(move |i| names.get(i))
        .filter(|name| {
            is_operator_name(name)
                || crate::runtime::undeclared_routines::is_core_routine_name(name)
        })
}

/// Whether [`core_routine_names`] lists `name`, bar the few routines written
/// in Raku (`setting_subs`).
// Cost: O(log n), n = rakudo's core sub names.
pub(crate) fn is_setting_routine(name: &str) -> bool {
    crate::builtin_functions::is_builtin_function(name)
        || (is_operator_name(name) || crate::runtime::undeclared_routines::is_core_routine_name(name))
            && crate::builtins::rakudo_core_sub_names::CORE_SUB_NAMES
                .binary_search(name)
                .is_ok()
}

/// Every routine name the setting holds, without its `&` sigil: mutsu's
/// built-in routine tables and rakudo's setting routines mutsu provides,
/// deduplicated, internal `__` helpers left out. A caller still resolves
/// each to its value; one that does not resolve is not listed.
// Cost: O(1) after the first call; that call is O(b + n), b = mutsu's
// built-in routine names, n = rakudo's core sub names.
pub(crate) fn core_routine_names() -> &'static [&'static str] {
    static NAMES: std::sync::OnceLock<Vec<&'static str>> = std::sync::OnceLock::new();
    NAMES.get_or_init(|| {
        let mut seen = rustc_hash::FxHashSet::default();
        crate::builtin_functions::BUILTIN_FUNCTION_NAMES
            .iter()
            .copied()
            .chain(crate::runtime::builtins::core_code_ref_function_names().iter().copied())
            .chain(crate::runtime::setting_subs::setting_sub_names())
            .chain(provided_setting_routines())
            .filter(|name| !name.is_empty() && !name.starts_with("__"))
            .filter(|name| seen.insert(*name))
            .collect()
    })
}
