//! The marks a lexical import set's id is built from, and the reader of its
//! sections. The compiler writes the ids and the runtime reads them, so they
//! live below both (ADR-22524 D3).

use std::collections::HashSet;

use crate::symbol::Symbol;

/// Separates a lexical import set id's import list from the multi families
/// the importing block declares itself (`Compiler::with_block_multis`).
pub const BLOCK_MULTIS_MARK: &str = "\u{1}multis:";

/// Separates a lexical import set id's import list from the user operator
/// families (not built-in operators) the importing block extends with a
/// `multi` of its own (`Compiler::with_block_multis`): the import keeps the
/// registry path for those rather than binding them in the set (#8751).
pub const BLOCK_OPS_MARK: &str = "\u{1}ops:";

/// Leads a lexical import chain that is only the fallback for a bareword call
/// written above the unit's top-level `use` (see
/// `Compiler::late_import_chain_idx`): the sets after it answer the call only
/// when the name means nothing else at run time.
pub const LATE_IMPORT_MARK: &str = "\u{1}late-import";

/// Separates a lexical import set id's import list from the variables the
/// compiler declares in the importing block for it
/// (`Compiler::bind_block_imported_vars`): the import writes no env alias
/// for those.
pub const BLOCK_VARS_MARK: &str = "\u{1}vars:";

/// Separates a lexical import set id's import list from the earlier `use`s of
/// the same block that may import a routine of the same name
/// (`Compiler::with_earlier_uses`): a multi family both modules export is one
/// family there, so the set is another one than the same `use` fills alone.
pub const AFTER_USES_MARK: &str = "\u{1}after:";

/// Marks the id of a lexical import set an `EVAL`'d unit's top-level `use`
/// fills (`Compiler::enter_eval_unit_lexical_uses`). Each `EVAL` is a
/// compilation of its own, so such a `use` is never replayed
/// (`lexical_import_replay`): its module's `sub EXPORT` runs every time.
pub const EVAL_UNIT_MARK: &str = "\u{1}eval";

/// Marks the id of a lexical import set a module unit's top-level `use`
/// fills (`Compiler::defer_unit_lexical_use_sets`). The variables, constants
/// and types it lists are pad bindings of the module's mainline: the load
/// moves them into the module's compunit lexicals
/// (`ModuleState::module_unit_bound_imports`). A module's mainline runs
/// once, so such a set is never replayed either.
pub const MODULE_UNIT_MARK: &str = "\u{1}module";

/// The names listed after `mark` in the set id `id`, up to the next mark.
// Cost: O(n), n = length of `id`.
pub fn id_section(id: &str, mark: &str) -> HashSet<Symbol> {
    id.split_once(mark)
        .map(|(_, rest)| {
            rest.split('\u{1}')
                .next()
                .unwrap_or_default()
                .split(',')
                .filter(|name| !name.is_empty())
                .map(Symbol::intern)
                .collect()
        })
        .unwrap_or_default()
}
