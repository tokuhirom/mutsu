//! What `mutsu` installs into the syntax side (ADR-21905 D6): the runtime
//! services the parser calls through [`crate::parse_hooks`].

use crate::ast::compile_error::CompileError;

static PARSE_HOOKS: crate::parse_hooks::ParseHooks = crate::parse_hooks::ParseHooks {
    validate_regex: |pattern| {
        crate::regex_syntax::parse::regex_parse::validate_regex_structurally(pattern)
            .map_err(Into::into)
    },
    note_source: crate::opcode::note_dispatcher_mention,
    enter_parse_region: || Box::new(crate::profile::enter(crate::profile::Region::Parse)),
    queue_parse_sorry: |error: &CompileError, source, at| {
        crate::unit_diagnostics::add_parse_sorry(
            &crate::value::Value::from_compile_error(error),
            source,
            at,
        )
    },
};

/// Install everything the syntax side asks the runtime.
// Cost: O(1).
pub(crate) fn install() {
    crate::parse_hooks::install(&PARSE_HOOKS);
}
