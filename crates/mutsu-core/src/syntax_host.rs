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
/// `Signature` object, each followed by those of its sub-signature
/// (`[$a, $b]`), which bind variables of the same scope.
// Cost: O(p), p = signature parameters, nested ones included.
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
    let mut found = Vec::new();
    collect_params(literal, &mut found).then_some(found)
}

/// Append the parameters of the `Signature` object `signature`; `false` when it
/// is none.
// Cost: O(p), p = its parameters, nested ones included; recursion as deep as
// the sub-signatures nest.
fn collect_params(signature: &Value, found: &mut Vec<SignatureParam>) -> bool {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = signature.view()
    else {
        return false;
    };
    if class_name != crate::sym!("Signature") {
        return false;
    }
    let attributes = attributes.as_map();
    let Some(ValueView::Array(params, ..)) = attributes.get("params").map(Value::view) else {
        return false;
    };
    for param in params.iter() {
        let ValueView::Instance { attributes, .. } = param.view() else {
            found.push(SignatureParam {
                sigiled_name: String::new(),
            });
            continue;
        };
        let attrs = attributes.as_map();
        let sigiled_name = match attrs.get("name").map(Value::view) {
            Some(ValueView::Str(name)) => name.to_string(),
            _ => String::new(),
        };
        found.push(SignatureParam { sigiled_name });
        if let Some(nested) = attrs.get("sub_signature") {
            collect_params(nested, found);
        }
    }
    true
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
