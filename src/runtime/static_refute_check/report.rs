//! Where a refuted call is and how it is reported: the call's position in its
//! statement's text, and the compile-time `X::TypeCheck::Argument`
//! (`static_refute_check`, #18874).

use crate::ast::SrcSpan;
use crate::value::{RuntimeError, RuntimeErrorCode, Value, ValueView};

use super::{Declared, Interpreter, Rules, Site};

/// The byte offset of the `index`-th site's call in `source`: the k-th
/// occurrence of its name in its statement's text, when the statement holds
/// exactly as many calls to the name as the text has occurrences.
// Cost: O(c + s), c = sites, s = length of the statement.
pub(super) fn call_offset(sites: &[Site<'_>], index: usize, source: &str) -> Option<usize> {
    let site = &sites[index];
    let span = site.span;
    if span == SrcSpan::NONE {
        return None;
    }
    let inside = |other: &Site<'_>| {
        other.name == site.name && other.span.from >= span.from && other.span.to <= span.to
    };
    let rank = sites[..index].iter().filter(|other| inside(other)).count();
    let total = sites.iter().filter(|other| inside(other)).count();
    let text = source.get(span.from as usize..span.to as usize)?;
    let occurrences = word_occurrences(text, site.name);
    (occurrences.len() == total).then(|| span.from as usize + occurrences[rank])
}

/// Whether the rest of the call's statement, from byte `from`, holds a word
/// quote (`<a>`, `«a»`, `qw/a/`, `q:w/a/`). The parser folds `<a>` to the
/// same `Str` literal as `"a"`, but rakudo does not judge a word quote
/// statically (`f(<a>)` is a run-time type check failure), so such a call
/// is left to the binder. A `<` that is not a quote only makes the pass
/// skip a call it could have judged.
// Cost: O(s), s = length of the statement.
pub(super) fn written_with_word_quote(source: &str, from: usize, span: SrcSpan) -> bool {
    source
        .get(from..(span.to as usize).max(from))
        .is_none_or(|rest| {
            rest.contains(['<', '\u{ab}']) || rest.contains("qw") || rest.contains(":w")
        })
}

/// The byte offsets in `text` where `name` stands as a whole routine name.
// Cost: O(s), s = length of `text`.
fn word_occurrences(text: &str, name: &str) -> Vec<usize> {
    let word_char = |c: char| c.is_alphanumeric() || c == '_';
    text.match_indices(name)
        .map(|(at, _)| at)
        .filter(|&at| {
            let before = text[..at].chars().next_back();
            let after = text[at + name.len()..].chars().next();
            let joins_after = |c: char| {
                word_char(c)
                    || (matches!(c, '-' | '\'')
                        && text[at + name.len() + 1..]
                            .chars()
                            .next()
                            .is_some_and(char::is_alphabetic))
            };
            !before.is_some_and(|c| {
                word_char(c) || matches!(c, '$' | '@' | '%' | '&' | '.' | '!' | '-' | '\'' | ':')
            }) && !after.is_some_and(joins_after)
        })
        .collect()
}

/// The compile-time `X::TypeCheck::Argument` for the call at byte `at`.
// Cost: O(p + a + s), p = parameters, a = arguments, s = length of `source`.
pub(super) fn refutation_error(
    name: &str,
    rules: Rules,
    candidates: &[Declared<'_>],
    args: &[Value],
    source: &str,
    at: usize,
) -> RuntimeError {
    let arg_types = Interpreter::arg_type_names(args);
    let signatures: Vec<String> = match rules {
        Rules::Core => crate::builtins::rakudo_protos::proto_signature(name)
            .into_iter()
            .collect(),
        Rules::CoreOnly => crate::builtins::rakudo_protos::only_signature(name)
            .map(str::to_string)
            .into_iter()
            .collect(),
        Rules::CoreArray => crate::runtime::listop_functions::array_parameter_signature(name)
            .map(str::to_string)
            .into_iter()
            .collect(),
        Rules::LoopControl => ["( --> Nil)", "(Label:D $x --> Nil)"]
            .map(str::to_string)
            .to_vec(),
        Rules::Only | Rules::Multi | Rules::Proto => candidates
            .iter()
            .map(|declared| {
                Interpreter::build_signature_string(&declared.params, declared.return_type, None)
            })
            .collect(),
    };
    let call = format!("Calling {name}({})", arg_types.join(", "));
    let message = match rules {
        Rules::Only | Rules::CoreOnly => format!(
            "{call} will never work with declared signature {}",
            signatures.join("")
        ),
        Rules::Multi | Rules::CoreArray | Rules::LoopControl => format!(
            "{call} will never work with any of these multi signatures:\n    {}",
            signatures.join("\n    ")
        ),
        Rules::Proto | Rules::Core => format!(
            "{call} will never work with signature of the proto {}",
            signatures.join("")
        ),
    };
    let signature = signatures.join("\n");
    let line = 1 + source[..at].matches('\n').count();
    let column = 1 + source[..at]
        .rsplit('\n')
        .next()
        .map_or(0, |l| l.chars().count());
    let pos = source[..at].chars().count();
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    attrs.insert("objname".to_string(), Value::str(name.to_string()));
    attrs.insert("signature".to_string(), Value::str(signature));
    attrs.insert(
        "arguments".to_string(),
        Value::array(arg_types.into_iter().map(Value::str).collect()),
    );
    if matches!(rules, Rules::Proto | Rules::Core) {
        attrs.insert("protoguilt".to_string(), Value::TRUE);
    }
    attrs.insert("line".to_string(), Value::int(line as i64));
    attrs.insert("column".to_string(), Value::int(column as i64));
    attrs.insert("pos".to_string(), Value::int(pos as i64));
    // What `X::Comp.gist` renders: the text around the call (#19994).
    let (pre, post) = crate::source_excerpt::prepost_of_pos(source, pos);
    attrs.insert("pre".to_string(), Value::str(pre));
    attrs.insert("post".to_string(), Value::str(post));
    let mut err = RuntimeError::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    err.set_line(Some(line));
    err.set_column(Some(column));
    err.set_parse_pos(pos);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::TypeCheck::Argument"),
        attrs,
    )));
    err
}

/// Store the `X::Comp` position of `refutation` (its line and the text
/// around the call) on `mixed`, the refutation with `X::Comp` mixed in, with
/// `file` as its file and `is-compile-time` set, as rakudo's `SET_FILE_LINE`
/// and `SET_PRE_POST` do (#19994).
// Cost: O(1).
fn stamp_comp_position(refutation: &Value, mixed: &Value, file: Option<&Value>) {
    let ValueView::Instance { attributes, .. } = refutation.view() else {
        return;
    };
    let position: Vec<(&str, Value)> = ["line", "pre", "post"]
        .into_iter()
        .filter_map(|name| Some((name, attributes.as_map().get(name)?.clone())))
        .collect();
    let target = match mixed.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => mixed.clone(),
    };
    let ValueView::Instance { attributes, .. } = target.view() else {
        return;
    };
    for (name, value) in position {
        attributes.store_through_container(name, value);
    }
    if let Some(file) = file {
        attributes.store_through_container("filename", file.clone());
    }
    attributes.store_through_container("is-compile-time", Value::TRUE);
}

impl Interpreter {
    /// Stores the position of `placed` on `mixed`, the same exception with
    /// `X::Comp` mixed in, wherever the role in force keeps it.
    // Cost: O(1) method calls.
    pub(crate) fn stamp_comp_exception(
        &mut self,
        placed: &Value,
        mixed: &Value,
        file: Option<&Value>,
    ) -> Result<(), RuntimeError> {
        stamp_comp_position(placed, mixed, file);
        self.set_comp_role_position(placed, mixed, file)
    }

    /// When the program declares `X::Comp` as Raku source (the prelude role,
    /// `run_prelude_x_comp.rs`), its attributes are the role's own: set them
    /// through its `SET_FILE_LINE` and `SET_PRE_POST`, as rakudo's compiler
    /// does (#19994). The native marker role has neither method, and its
    /// position is the one [`stamp_comp_position`] stored.
    // Cost: O(1) method calls.
    pub(in crate::runtime) fn set_comp_role_position(
        &mut self,
        refutation: &Value,
        mixed: &Value,
        file: Option<&Value>,
    ) -> Result<(), RuntimeError> {
        let ValueView::Instance { attributes, .. } = refutation.view() else {
            return Ok(());
        };
        let attr = |name: &str| attributes.as_map().get(name).cloned().unwrap_or(Value::NIL);
        let (line, pre, post) = (attr("line"), attr("pre"), attr("post"));
        let file = file.cloned().unwrap_or(Value::NIL);
        match self.call_method_with_values(mixed.clone(), "SET_FILE_LINE", vec![file, line]) {
            Err(e) if e.is_method_not_found() => return Ok(()),
            other => other?,
        };
        self.call_method_with_values(mixed.clone(), "SET_PRE_POST", vec![pre, post])?;
        Ok(())
    }
}

/// The refuted calls as one error: the call itself when there is one, else
/// rakudo's `X::Comp::Group` of them, each keeping its own position.
// Cost: O(e), e = refuted calls.
pub(super) fn grouped(mut errors: Vec<RuntimeError>) -> Result<(), RuntimeError> {
    if errors.len() <= 1 {
        return errors.pop().map_or(Ok(()), Err);
    }
    // rakudo's group holds the last refutation as its panic and the ones
    // before it as sorrows.
    let mut sorrows: Vec<Value> = errors
        .iter()
        .filter_map(|e| e.exception.as_deref().cloned())
        .collect();
    let panic = sorrows.pop();
    let message = errors
        .iter()
        .map(|e| e.message.to_string())
        .collect::<Vec<_>>()
        .join("\n");
    let mut first = errors.remove(0);
    first.exception = Some(Box::new(Value::make_comp_group(
        message.clone(),
        panic,
        sorrows,
        Vec::new(),
    )));
    first.set_grouped(errors);
    Err(first)
}
