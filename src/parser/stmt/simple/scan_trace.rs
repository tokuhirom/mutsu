//! `MUTSU_TRACE=scan` reports of the routine names the static export scan of a
//! `use`d module supplies that the module the parse loaded does not report:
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
}
