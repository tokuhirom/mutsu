//! `MUTSU_TRACE=scan` reports of the routine names the static export scan of a
//! `use`d module supplies that the module the parse loaded does not report,
//! and of the type names the scan and the loaded module disagree on:
//! the measurement ADR-17558 plan A reads before a compiling parse stops
//! scanning module sources (#17558, "A.1"). A parse that loads nothing (an
//! analysis parse) and the parse that only rebuilds a unit's tree for `$*CU`
//! (`slang_replay::replaying`) report nothing.

/// Report, under `MUTSU_TRACE=scan`, each of `scanned` (the routine names the
/// scan imported for a `use` of `module`) that the loaded unit's facts for
/// that `use` (its tags, its parse site) do not name.
// Cost: O(1) unless tracing; O(s + e) then, s = `scanned`, e = loaded exports.
pub(in crate::parser) fn trace_scan_gap(
    module: &str,
    import_tags: Option<&[String]>,
    site: u32,
    scanned: &[String],
) {
    if !crate::trace::is_enabled("scan") || crate::slang_replay::replaying() {
        return;
    }
    let Some(facts) = crate::compile_time_loader::loaded_facts(module, import_tags, site) else {
        return;
    };
    let loaded: std::collections::HashSet<String> = facts
        .exports
        .into_iter()
        .map(|export| export.name)
        .collect();
    for name in scanned.iter().filter(|name| !loaded.contains(*name)) {
        crate::trace::trace_log!("scan", "scan-only export of {module}: {name}");
    }
    // The types: both directions, since a type the scan misses (one a
    // module's run-time code created) is as much a gap as one it invents.
    let scanned_types: std::collections::HashSet<String> =
        super::module_exports::module_declared_types(module)
            .into_iter()
            .collect();
    let loaded_types: std::collections::HashSet<&String> = facts.types.iter().collect();
    let mut scan_only: Vec<&String> = scanned_types
        .iter()
        .filter(|name| !loaded_types.contains(name))
        .collect();
    scan_only.sort();
    for name in scan_only {
        crate::trace::trace_log!("scan", "scan-only type of {module}: {name}");
    }
    for name in facts
        .types
        .iter()
        .filter(|name| !scanned_types.contains(*name))
    {
        crate::trace::trace_log!("scan", "load-only type of {module}: {name}");
    }
    // The variables and constants, in both directions too.
    let requested = import_tags.unwrap_or(&[]);
    let scanned_vars: Vec<String> =
        super::module_exports::exported_vars::scanned_exported_vars(module)
            .map(|vars| {
                vars.iter()
                    .filter(|var| import_tags.is_none() || var.imported_by(requested))
                    .map(|var| var.export_key())
                    // A constant's term key (`\K`) is the constant `K`.
                    .map(|key| key.strip_prefix('\\').map(str::to_string).unwrap_or(key))
                    .collect()
            })
            .unwrap_or_default();
    for name in scanned_vars
        .iter()
        .filter(|name| !facts.vars.contains(*name))
    {
        crate::trace::trace_log!("scan", "scan-only var of {module}: {name}");
    }
    for name in facts
        .vars
        .iter()
        .filter(|name| !scanned_vars.contains(*name))
    {
        crate::trace::trace_log!("scan", "load-only var of {module}: {name}");
    }
}
