//! What `mutsu` installs into the syntax side (ADR-21905 D6): the runtime
//! services the parser calls through [`crate::parse_hooks`].

use crate::ast::compile_error::CompileError;
use crate::ast::{HostValue, ParamDef};
use crate::parse_hooks::{LabelSite, SignatureParam, SignatureSource};
use crate::value::{HostValueExt, Value, ValueView};

static PARSE_HOOKS: crate::parse_hooks::ParseHooks = crate::parse_hooks::ParseHooks {
    validate_regex: |pattern| {
        crate::regex_syntax::parse::regex_parse::validate_regex_structurally(pattern)
            .map_err(Into::into)
    },
    validate_regex_declaration: |pattern, has_sym| {
        crate::regex_syntax::parse::regex_parse::validate_regex_declaration(pattern, has_sym)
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
        let sig_info = crate::value::signature::param_defs_to_sig_info(
            params,
            return_type,
            crate::value::signature::SigHome::Block,
        );
        HostValue::new(crate::value::signature::make_signature_value(
            sig_info, None,
        ))
    },
    make_text_signature: |text| {
        let mut attrs = std::collections::HashMap::new();
        for key in ["raku", "perl", "gist"] {
            attrs.insert(key.to_string(), Value::str_from(text));
        }
        HostValue::new(Value::make_instance(crate::sym!("Signature"), attrs))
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
    cache_version: crate::precomp_codec::cache_version::interpreter_version,
    missing_param_value: |param| {
        HostValue::new(crate::value::missing_param::missing_optional_param_value(
            param,
        ))
    },
    signature_params,
};

/// Install everything the syntax side asks the runtime.
// Cost: O(1).
pub fn install() {
    crate::parse_hooks::install(&PARSE_HOOKS);
}

/// [`crate::parse_hooks::ParseHooks::signature_params`]: the parameters of the
/// `Signature` object.
// Cost: O(p), p = signature parameters.
fn signature_params(source: SignatureSource<'_>) -> Option<Vec<SignatureParam>> {
    let built;
    let literal = match source {
        SignatureSource::Params(defs, return_type) => {
            let info = crate::value::signature::param_defs_to_sig_info(
                defs,
                return_type.cloned(),
                crate::value::signature::SigHome::Block,
            );
            built = crate::value::signature::make_signature_value(info, None);
            &built
        }
        SignatureSource::Host(host) => host.value(),
    };
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = literal.view()
    else {
        return None;
    };
    if class_name != crate::sym!("Signature") {
        return None;
    }
    let attributes = attributes.as_map();
    let params = attributes.get("params")?;
    let ValueView::Array(params, ..) = params.view() else {
        return None;
    };
    Some(
        params
            .iter()
            .map(|param| match param.view() {
                ValueView::Instance { attributes, .. } => {
                    let attrs = attributes.as_map();
                    let sigiled_name = match attrs.get("name").map(Value::view) {
                        Some(ValueView::Str(name)) => name.to_string(),
                        _ => String::new(),
                    };
                    let is_named = matches!(
                        attrs.get("named").map(Value::view),
                        Some(ValueView::Bool(true))
                    );
                    let named_keys = match attrs.get("named_names").map(Value::view) {
                        Some(ValueView::Array(names, ..)) => names
                            .iter()
                            .filter_map(|value| match value.view() {
                                ValueView::Str(name) => Some(name.to_string()),
                                _ => None,
                            })
                            .collect(),
                        _ => Vec::new(),
                    };
                    SignatureParam {
                        sigiled_name,
                        is_named,
                        named_keys,
                    }
                }
                _ => SignatureParam {
                    sigiled_name: String::new(),
                    is_named: false,
                    named_keys: Vec::new(),
                },
            })
            .collect(),
    )
}

#[cfg(test)]
mod tests {
    use crate::ast::{Expr, Stmt};
    use crate::value::{HostValueExt, ValueView};

    /// A `:(...)` signature literal parses to a host `Signature` object built
    /// through the parse hooks this module installs.
    #[test]
    fn signature_literal_parses_to_a_host_signature() {
        crate::value::install_host_value_codec();
        let (stmts, _) = crate::parser::parse_program(":(:$a is raw);").unwrap();
        assert!(matches!(
            stmts.as_slice(),
            [Stmt::SetLine(..), Stmt::Expr(Expr::Host(host))] if matches!(host.value().view(), ValueView::Instance { class_name, .. } if class_name == crate::sym!("Signature"))
        ));
    }
}
