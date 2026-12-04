//! The `no precompilation` pragma, read straight from a module's source text.

/// Whether a module's source opts out of precompilation with a
/// `no precompilation` pragma line. The parse-time module scan and the
/// run-time module loader both honour it.
// Cost: O(n), n = bytes of `code`; one substring search when the
// directive is absent (the common case), a line scan only when present.
pub(crate) fn source_has_no_precompilation(code: &str) -> bool {
    if !code.contains("no precompilation") {
        return false;
    }
    code.lines().any(|line| {
        let trimmed = line.trim();
        trimmed == "no precompilation;"
            || trimmed == "no precompilation"
            || trimmed.starts_with("no precompilation;")
            || trimmed.starts_with("no precompilation ")
    })
}
