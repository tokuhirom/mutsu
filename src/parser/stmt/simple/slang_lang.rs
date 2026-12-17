//! `$?LANG` as a language a later compilation unit can be parsed in (#17087).
//!
//! A REPL session hands a unit's language on to the next unit the way rakudo's
//! `REPL` and Jupyter::Kernel do:
//!
//! ```raku
//! $lang := $?LANG;                                   # in the unit that ran `use Slang::X`
//! $compiler.parsegrammar($lang.slang_grammar('MAIN'));
//! $compiler.eval($next-line, :outer_ctx($ctx));      # parsed with Slang::X active
//! ```
//!
//! mutsu's grammar is not an object, and a slang is a set of parser modes and
//! productions its `use` installed (ADR-0026). What the language of a point in
//! the unit *is*, then, is the list of slang activations in force there: the
//! `use`d module and its literal arguments, in order. `$?LANG` carries that
//! list (it is folded to the language object of the place it is written, as
//! `$?LINE` is folded to its line), the grammar handle
//! `slang_grammar` answers carries it on, and `Perl6::Compiler.eval` seeds
//! the next unit's parse with it, which activates each slang again before the
//! unit's first statement. Re-activating a slang installs its grammar; it
//! imports nothing, as setting `parsegrammar` imports nothing in rakudo.

pub(crate) use crate::slang_link::{COMP_LANG_CLASS, LANG_ACTIVATIONS_ATTR, SlangUseSpec};
use std::cell::RefCell;

thread_local! {
    /// The slangs the next unit parse starts with, consumed by that parse.
    static SLANG_PRESEED: RefCell<Vec<SlangUseSpec>> = const { RefCell::new(Vec::new()) };
}

/// Seed the slangs the next unit parse starts with; an empty list clears a
/// seed no parse consumed.
// Cost: O(1).
pub(crate) fn set_slang_preseed(activations: Vec<SlangUseSpec>) {
    SLANG_PRESEED.with(|p| *p.borrow_mut() = activations);
}

/// Activate the seeded slangs for the unit whose parse just started.
// Cost: one slang activation per seeded slang.
pub(in crate::parser) fn apply_slang_preseed() -> Result<(), String> {
    let seed = SLANG_PRESEED.with(|p| std::mem::take(&mut *p.borrow_mut()));
    for (module, args) in seed {
        super::slang_use::activate_slang_module(&module, args, None)?;
    }
    Ok(())
}

/// `$?LANG` where the parser is, when a slang is active there: the language
/// object carrying that slang list, which the host makes. `None` is the stock
/// language, which the compiler builds from the plain variable.
// Cost: O(a), a = slang activations in force.
pub(in crate::parser) fn comp_lang_value() -> Option<crate::ast::HostValue> {
    let activations = super::slang_hooks::slang_activations();
    if activations.is_empty() {
        return None;
    }
    crate::ast::host_factory::comp_lang(&activations)
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&SLANG_PRESEED, Vec::new());
}
