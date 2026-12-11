//! Per-thread flags of the parse-time loader's hook runs, and the parse's
//! reserved installation stamp of a declaration.

thread_local! {
    /// Set when a `sub EXPORT` hook running with no in-position `use` (a
    /// preload, a parse-time load) asked `$*R` to attach a phaser to its
    /// importing scope, which only the run at the `use`'s import performs
    /// (`runtime::attach_target`): the parse-time run cannot stand in for it
    /// (`record_parse_time_hook_result`).
    static HOOK_REACHED_IMPORTER: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Set while `Str.AST` parses: the tree is compiled again by the `EVAL`
    /// that runs it, whose own `use`s run their hooks then, as on rakudo, so
    /// a hook run of the `.AST` parse keeps nothing for an import.
    static PARSE_FOR_AST: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The installation stamp the parse reserved for a candidate of the program's
/// top level, among its declaration's traits
/// (`compile_time_loader::PARSE_DECL_ORDER_TRAIT`, ADR-17558 slice 5b).
// Cost: O(t), t = the declaration's traits.
pub(crate) fn parse_decl_order(custom_traits: &[(String, Option<crate::opcode::DeclTraitArg>)]) -> Option<u64> {
    custom_traits.iter().find_map(|(t, arg)| {
        (t == crate::compile_time_loader::PARSE_DECL_ORDER_TRAIT)
            .then(|| arg.as_ref()?.literal()?.as_int())
            .flatten()
            .and_then(|order| u64::try_from(order).ok())
    })
}

/// The stamp the parse reserved for a nested scope's `multi` candidate
/// (`compile_time_loader::PARSE_SCOPE_ORDER_TRAIT`, #21049); `None` when it
/// stamped none.
// Cost: O(t), t = the declaration's traits.
pub(crate) fn parse_scope_order(custom_traits: &[(String, Option<crate::opcode::DeclTraitArg>)]) -> Option<u64> {
    custom_traits.iter().find_map(|(t, arg)| {
        (t == crate::compile_time_loader::PARSE_SCOPE_ORDER_TRAIT)
            .then(|| arg.as_ref()?.literal()?.as_int())
            .flatten()
            .and_then(|order| u64::try_from(order).ok())
    })
}

/// How deep the scope declaring a `multi` candidate is nested, as the parse
/// stamped it among the declaration's traits
/// (`compile_time_loader::PARSE_SCOPE_DEPTH_TRAIT`); 0 when it stamped none.
// Cost: O(t), t = the declaration's traits.
pub(crate) fn parse_scope_depth(custom_traits: &[(String, Option<crate::opcode::DeclTraitArg>)]) -> u32 {
    custom_traits
        .iter()
        .find_map(|(t, arg)| {
            (t == crate::compile_time_loader::PARSE_SCOPE_DEPTH_TRAIT)
                .then(|| arg.as_ref()?.literal()?.as_int())
                .flatten()
                .and_then(|depth| u32::try_from(depth).ok())
        })
        .unwrap_or(0)
}

/// Run `parse`, a `Str.AST` parse, with [`PARSE_FOR_AST`] set.
// Cost: O(1) besides `parse`.
pub(crate) fn parsing_for_ast<T>(parse: impl FnOnce() -> T) -> T {
    let saved = PARSE_FOR_AST.with(|flag| flag.replace(true));
    let result = parse();
    PARSE_FOR_AST.with(|flag| flag.set(saved));
    result
}

/// Whether the parse in progress is a `Str.AST` parse.
// Cost: O(1).
pub(crate) fn parse_is_for_ast() -> bool {
    PARSE_FOR_AST.with(std::cell::Cell::get)
}

/// Note that the running hook reached its importing unit (see
/// `HOOK_REACHED_IMPORTER`).
// Cost: O(1).
pub(crate) fn note_hook_reached_importer() {
    HOOK_REACHED_IMPORTER.with(|flag| flag.set(true));
}

/// Whether a hook reached its importing unit since the last call, clearing it.
// Cost: O(1).
pub(crate) fn take_hook_reached_importer() -> bool {
    HOOK_REACHED_IMPORTER.with(|flag| flag.replace(false))
}
