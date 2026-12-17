//! What `mutsu` installs into the syntax side (ADR-21905 D6): the runtime
//! services the parser calls through [`crate::parse_hooks`].

use crate::ast::compile_error::CompileError;
use crate::ast::{HostValue, ParamDef};
use crate::parse_hooks::LabelSite;
use crate::symbol::Symbol;
use crate::value::{HostValueExt, Value};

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
    make_signature: |params: &[ParamDef], return_type| {
        let sig_info = crate::value::signature::param_defs_to_sig_info(params, return_type);
        HostValue::new(crate::value::signature::make_signature_value(sig_info, None))
    },
    make_text_signature: |text| {
        let mut attrs = std::collections::HashMap::new();
        for key in ["raku", "perl", "gist"] {
            attrs.insert(key.to_string(), Value::str_from(text));
        }
        HostValue::new(Value::make_instance(Symbol::intern("Signature"), attrs))
    },
    make_label: |site: &LabelSite<'_>| {
        HostValue::new(crate::value::label::make_label(
            site.name,
            site.file,
            site.line,
            site.prematch,
            site.postmatch,
        ))
    },
    compile_error_value: |error| HostValue::new(Value::from_compile_error(error)),
    cache_version: crate::precomp::interpreter_version,
};

/// Install everything the syntax side asks the runtime.
// Cost: O(1).
pub(crate) fn install() {
    crate::parse_hooks::install(&PARSE_HOOKS);
}
