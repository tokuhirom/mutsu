//! Where a compile-time error about a type name points (#24339): behind the
//! name after `does`, `of`, `returns`, `trusts`, `-->` or a declarator, ahead
//! of the parameter, ahead of the name of a class whose composition fails.
//! The tree keeps no position of these names, so the text of the unit is
//! searched from the line of the statement on.

use crate::value::{RuntimeError, RuntimeErrorCode, Value, ValueView};

/// What stands ahead of the name an error is about.
enum Ahead<'a> {
    /// One of these words; the error points behind the name.
    Word(&'a [&'a str]),
    /// `-->`; the error points behind the name.
    Arrow,
    /// The `(`, `,` or `->` a parameter follows, which the error points behind.
    Parameter,
    /// Anything but a part of the name; the error points at the name.
    Use,
}

/// `err` with the position of the type name it is about, when `source`, the
/// text of its unit, shows one. An error that has a position keeps it, and one
/// that is not about a type name is returned as it is.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_type_name(mut err: RuntimeError, source: Option<&str>) -> RuntimeError {
    let Some(source) = source else {
        return err;
    };
    let Some(exception) = err.exception.as_deref().cloned() else {
        return err;
    };
    // A placeholder in a routine with a signature is refused where the routine
    // starts, and the parser refuses a trait at its statement.
    // So is one in a method without a signature.
    let in_method = placeholder_of_method(&exception);
    // So is the default of a variable.
    let of_variable = class_of(&exception).as_deref() == Some("X::Parameter::Default::TypeCheck")
        && attribute(&exception, "what").is_some_and(|what| what.to_string_value() == "variable");
    let routine = err.parse_pos().filter(|_| {
        in_method.is_some()
            || of_variable
            || matches!(
                class_of(&exception).as_deref(),
                Some("X::Signature::Placeholder" | "X::Comp::Trait::Unknown" | "X::Experimental")
            )
    });
    if class_of(&exception).as_deref() == Some("X::Comp::Group") {
        let parts = placed_parts(&exception);
        if !parts.is_empty() {
            return place_parts(err, parts, source);
        }
        // `my foo (3)`: the parser points at the type alone.
        if err.column().is_some() {
            let from = err.line().map_or(0, |line| line_offset(source, line));
            return place_declaration_type(err, &exception, source, from);
        }
    }
    if err.column().is_some() && routine.is_none() {
        return err;
    }
    let from = match routine {
        Some(pos) => source.char_indices().nth(pos).map_or(source.len(), |(at, _)| at),
        None => err.line().map_or(0, |line| line_offset(source, line)),
    };
    let text = |key: &str| attribute(&exception, key).map(|value| value.to_string_value());
    if let Some((name, method)) = in_method {
        let head = find(source, from, &method, &Ahead::Word(&["method", "submethod"]));
        if let Some(at) = find(source, head.unwrap_or(from), &name, &Ahead::Use) {
            place(&mut err, &exception, source, at);
        }
        return err;
    }
    match class_of(&exception).as_deref() {
        Some("X::InvalidType") => {
            let Some(name) = text("typename") else {
                return err;
            };
            let words = Ahead::Word(&["does", "hides", "of", "returns"]);
            if let Some(at) = find(source, from, &name, &words) {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Parameter::InvalidType") => {
            let Some(name) = text("typename") else {
                return err;
            };
            if let Some(at) = find(source, from, &name, &Ahead::Parameter) {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Undeclared") if text("what").as_deref() == Some("Type") => {
            let Some(name) = text("symbol") else {
                return err;
            };
            let at = find(source, from, &name, &Ahead::Word(&["trusts"]))
                .or_else(|| find(source, from, &name, &Ahead::Arrow));
            if let Some(at) = at {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Syntax::NoSelf" | "X::Attribute::Undeclared" | "X::Syntax::Self::WithoutObject") => {
            let name = text("variable").or_else(|| text("symbol")).unwrap_or_else(|| "self".to_string());
            // `$.x` is a call on `self`, for which rakudo gives no place.
            if name.starts_with("$.") {
                return err;
            }
            // The type may be declared behind another use of the name on the
            // line: `class A { has $!a }; class B is A { method m { $!a } }`.
            let own_body = match (text("package-kind"), text("package-name")) {
                (Some(kind), Some(package)) => {
                    let declared = crate::qualified::unqualified_part(crate::symbol::Symbol::intern(&package));
                    find(source, from, declared.as_str(), &Ahead::Word(&[&kind]))
                }
                _ => None,
            };
            let at = own_body
                .and_then(|body| find(source, body, &name, &Ahead::Use))
                .or_else(|| find(source, from, &name, &Ahead::Use));
            if let Some(at) = at {
                place(&mut err, &exception, source, at);
            }
        }
        // What an `augment` names, and the method it adds a second time.
        Some("X::Augment::NoSuchType" | "X::Syntax::Augment::Illegal") => {
            let Some(name) = text("package") else {
                return err;
            };
            let kinds = Ahead::Word(&["class", "grammar", "role", "module", "package"]);
            let augment = source[from..].find("augment").map_or(from, |at| from + at);
            if let Some(at) = find(source, augment, &name, &kinds) {
                place(&mut err, &exception, source, at - name.len());
            }
        }
        Some("X::Method::Duplicate") => {
            let Some(name) = text("method") else {
                return err;
            };
            let augment = source[from..].find("augment").map_or(from, |at| from + at);
            if let Some(at) = find(source, augment, &name, &Ahead::Word(&["method", "submethod"])) {
                place(&mut err, &exception, source, at - name.len());
            }
        }
        Some("X::Syntax::Variable::Initializer") => {
            let at = text("name").and_then(|name| {
                super::self_initializer_place::find_self_initialized(source, from, &name)
            });
            if let Some(at) = at {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Parameter::Default::TypeCheck") if of_variable => {
            let variable = find(source, from, "default", &Ahead::Word(&["is"]))
                .and_then(|end| carrier_of(&source[from..end - "default".len()], "variable"));
            if let Some(at) = variable {
                place(&mut err, &exception, source, from + at);
            }
        }
        Some("X::Parameter::Default::TypeCheck") => {
            let expected = attribute(&exception, "expected");
            let Some(ValueView::Package(name)) = expected.as_ref().map(Value::view) else {
                return err;
            };
            if let Some(at) = find_defaulted(source, from, &name.resolve()) {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Placeholder::Mainline" | "X::Placeholder::Block" | "X::Signature::Placeholder") => {
            let Some(name) = text("placeholder") else {
                return err;
            };
            if let Some(at) = find(source, from, &name, &Ahead::Use) {
                place(&mut err, &exception, source, at);
            }
        }
        // A computed `is default(...)`, which only its value refuses.
        Some("X::TypeCheck::Attribute::Default") => {
            let Some(name) = text("name") else {
                return err;
            };
            let public = name.replacen('!', ".", 1);
            let at = [public, name]
                .iter()
                .filter_map(|name| find(source, from, name, &Ahead::Use))
                .min();
            if let Some(at) = at {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Comp::Trait::Unknown") => {
            let (Some(name), Some(declaring)) = (text("subtype"), text("declaring")) else {
                return err;
            };
            let kind = text("type").unwrap_or_else(|| "is".to_string());
            if let Some(at) = find(source, from, &name, &Ahead::Word(&[&kind]))
                .and_then(|end| carrier_of(&source[from..end - name.len()], declaring.trim()))
            {
                place(&mut err, &exception, source, from + at);
            }
        }
        // `sub f is cached`: refused where the routine is named.
        Some("X::Experimental") if text("use").as_deref() == Some("cached") => {
            let start = err.parse_pos().map_or(0, |pos| {
                source.char_indices().nth(pos).map_or(source.len(), |(at, _)| at)
            });
            // The parser has placed an `also is cached` already.
            if source[start..].starts_with("also ") {
                return err;
            }
            let carrier = ["sub", "method", "submethod"]
                .into_iter()
                .filter_map(|word| carrier_of(&source[..start], word))
                .max();
            if let Some(at) = carrier {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Attribute::NoPackage" | "X::Attribute::Package") => {
            let Some(name) = text("name") else {
                return err;
            };
            // `has $x` declares `$!x`.
            let at = find(source, from, &name, &Ahead::Use)
                .or_else(|| find(source, from, &name.replacen('!', "", 1), &Ahead::Use));
            if let Some(at) = at {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Syntax::InfixInTermPosition") => {
            let Some(infix) = text("infix") else {
                return err;
            };
            // `f .= new` is kept as an assignment.
            if infix == "="
                && let Some(end) = infix_after_name(&source[from..], ".=")
                && infix_after_name(&source[from..], "=").is_none_or(|at| end < at)
                && let Some(failure) =
                    crate::parser::error_behind_unknown_name(source, from + end - ".=".len())
            {
                return failure.into();
            }
            if let Some(at) = infix_after_name(&source[from..], &infix) {
                // `g=3` assigns to what `g` answers, which nothing declares.
                let before = &source[..from + at - infix.len()];
                let name = &before[before.trim_end_matches(is_name_char).len()..];
                if infix == "=" && !name.is_empty() {
                    let line = 1 + before.matches('\n').count() as i64;
                    let undeclared = vec![(name.to_string(), line, Vec::new())];
                    return super::undeclared_routines::undeclared_routines_report(undeclared);
                }
                place(&mut err, &exception, source, from + at);
            }
        }
        Some("X::Bind::Rebind") => {
            let Some(name) = text("target") else {
                return err;
            };
            let bound = operators_behind_name(source, from, &name)
                .into_iter()
                .find(|&at| source[at..].starts_with(":="));
            if let Some(bound) = bound {
                let name_end = source[..bound].trim_end().len();
                place(&mut err, &exception, source, name_end - name.len());
            }
        }
        Some("X::Composition::NotComposable") => {
            let (Some(composer), Some(target)) = (text("composer"), text("target-name")) else {
                return err;
            };
            let composer = composer.trim_start_matches('(').trim_end_matches(')');
            if let Some(at) = refused_composer(source, from, composer, &target) {
                place(&mut err, &exception, source, at);
            }
        }
        Some("X::Comp::BeginTime") => place_begin_time(&mut err, source),
        Some("X::Comp::Group") => return place_declaration_type(err, &exception, source, from),
        _ => {}
    }
    err
}

/// `err`, a list of undeclared routines, as rakudo reports it when an operator
/// follows one of the names (`f == 3`, `say f = 3`): its parser takes the name
/// for a call and looks for an argument where the operator stands, so it stops
/// there and lists nothing. Any other error is returned as it is.
///
/// A word operator there (`f eq 3`) is a further undeclared name, for which
/// `suggest` finds the names close to it.
// Cost: O(u * s), u = the undeclared names, s = length of `source`, plus
// `suggest` for a word operator.
pub(crate) fn infix_behind_undeclared(
    err: RuntimeError,
    source: &str,
    suggest: &dyn Fn(&str) -> Vec<String>,
) -> RuntimeError {
    let Some(exception) = err.exception.as_deref() else {
        return err;
    };
    if class_of(exception).as_deref() != Some("X::Undeclared::Symbols") {
        return err;
    }
    let Some(routines) = attribute(exception, "unk_routines") else {
        return err;
    };
    let ValueView::Hash(routines) = routines.view() else {
        return err;
    };
    let line_of = |lines: &Value| match lines.view() {
        ValueView::Array(lines, ..) => lines.first().and_then(Value::as_int).unwrap_or(0),
        _ => lines.as_int().unwrap_or(0),
    };
    let operators_behind = |(name, lines): (&String, &Value)| {
        let from = usize::try_from(line_of(lines)).map_or(0, |line| line_offset(source, line));
        operators_behind_name(source, from, name)
    };
    let behind: Vec<usize> = routines.iter().flat_map(operators_behind).collect();
    let refused = behind
        .iter()
        .filter_map(|&at| Some((at, crate::parser::error_behind_unknown_name(source, at)?)));
    if let Some((_, failure)) = refused.min_by_key(|(at, _)| *at) {
        let err: RuntimeError = failure.into();
        let parts = err.exception.as_deref().map(placed_parts);
        return match parts {
            Some(parts) if !parts.is_empty() => place_parts(err, parts, source),
            _ => err,
        };
    }
    let words: Vec<_> = behind
        .iter()
        .filter_map(|&at| Some((at, crate::parser::unknown_infix_word(&source[at..])?)))
        .collect();
    if words.is_empty() {
        return err;
    }
    let suggested = |name: &str| {
        let lists = ["routine_suggestion", "type_suggestion"].map(|key| attribute(exception, key));
        lists.into_iter().flatten().find_map(|lists| match lists.view() {
            ValueView::Hash(lists) => match lists.get(name)?.view() {
                ValueView::Array(names, ..) => {
                    Some(names.iter().map(Value::to_string_value).collect::<Vec<_>>())
                }
                _ => None,
            },
            _ => None,
        })
    };
    let named = routines
        .iter()
        .map(|(name, lines)| (name.clone(), line_of(lines), suggested(name).unwrap_or_default()));
    let words = words.into_iter().map(|(at, word)| {
        let line = 1 + source[..at].matches('\n').count() as i64;
        (word.to_string(), line, suggest(word))
    });
    super::undeclared_routines::undeclared_routines_report(named.chain(words).collect())
}

/// The `$^a` that `exception` refuses in a method without a signature, and the
/// method's name. rakudo gives the error no class of its own.
// Cost: O(m), m = length of the message.
fn placeholder_of_method(exception: &Value) -> Option<(String, String)> {
    if class_of(exception).as_deref() != Some("X::AdHoc") {
        return None;
    }
    let text = ["message", "payload"].iter().find_map(|key| attribute(exception, key))?;
    let text = text.to_string_value();
    let named = text.strip_prefix("Placeholder variables (eg. ")?;
    let (name, advice) = named.split_once(") cannot be used in a method.")?;
    let (_, written) = advice.split_once("method ")?;
    let (method, _) = written.split_once(" (")?;
    Some((name.to_string(), method.to_string()))
}

/// Where the text behind the bare `name` and white space starts, for every
/// use of `name` in `source` from byte `from` on. `constant name = 3` declares
/// it, and a comment or a string does not use it.
// Cost: O(s + n * l), s = length of `source`, n = the places of `name`, l =
// length of a line.
fn operators_behind_name(source: &str, from: usize, name: &str) -> Vec<usize> {
    let part_of_name = |c: char| c.is_alphanumeric() || "_-'$@%&.!:^*?\\".contains(c);
    let is_use = |before: &str| {
        let line = before.rsplit('\n').next().unwrap_or(before);
        let statement = line.rsplit([';', '{', '}']).next().unwrap_or(line);
        let declared = statement.split_whitespace().any(|word| word == "constant");
        let quoted = line.matches('"').count() % 2 == 1;
        !declared && !quoted && !line.contains("# ") && !before.ends_with(part_of_name)
    };
    source[from..]
        .match_indices(name)
        .filter(|(at, _)| is_use(&source[..from + at]))
        .filter_map(|(at, _)| {
            let after = &source[from + at + name.len()..];
            let operator = after.trim_start();
            (operator.len() < after.len()).then_some(source.len() - operator.len())
        })
        .collect()
}

// Cost: O(1).
fn is_name_char(c: char) -> bool {
    c.is_alphanumeric() || "_-'".contains(c)
}

/// The end of the first `infix` in `source` that follows a bare name (`say = 5`).
// Cost: O(s), s = length of `source`.
fn infix_after_name(source: &str, infix: &str) -> Option<usize> {
    source.match_indices(infix).map(|(at, _)| at).find_map(|at| {
        let after = &source[at + infix.len()..];
        let before = source[..at].trim_end_matches([' ', '\t']);
        let head = before.trim_end_matches(is_name_char);
        let bare = head.len() < before.len() && !head.ends_with(['$', '@', '%', '&', '.', '!', ':']);
        (bare && !after.starts_with(['=', '>'])).then_some(at + infix.len())
    })
}

/// `err`, the group of `Type 'Foo' is not declared` and the `Malformed my` it
/// leads to, as two errors: the first points behind the type, the other
/// behind the declarator.
// Cost: O(s), s = length of `source`.
fn place_declaration_type(
    mut err: RuntimeError,
    group: &Value,
    source: &str,
    from: usize,
) -> RuntimeError {
    let sorrow = attribute(group, "sorrows").and_then(|sorrows| match sorrows.view() {
        ValueView::Array(items, ..) if items.len() == 1 => items.first().cloned(),
        _ => None,
    });
    let (Some(sorrow), Some(panic)) = (sorrow, attribute(group, "panic")) else {
        return err;
    };
    let text = |of: &Value, key: &str| attribute(of, key).map(|value| value.to_string_value());
    let (Some("X::Undeclared"), Some("X::Syntax::Malformed"), Some(name), Some(declarator)) = (
        class_of(&sorrow).as_deref(),
        class_of(&panic).as_deref(),
        text(&sorrow, "symbol"),
        text(&panic, "what"),
    ) else {
        return err;
    };
    let Some(end) = find(source, from, &name, &Ahead::Word(&[&declarator])) else {
        return err;
    };
    let mut malformed = RuntimeError::new(text(&panic, "message").unwrap_or_default());
    malformed.exception = Some(Box::new(panic.clone()));
    let declared = source[..end - name.len()].trim_end().len();
    place(&mut malformed, &panic, source, declared);
    err.message = text(&sorrow, "message").unwrap_or_default().into();
    place(&mut err, &sorrow, source, end);
    err.set_grouped(vec![malformed]);
    err
}

/// The sorrows and the panic of `group` when each says how far from the end of
/// the source it points; else none.
// Cost: O(p), p = number of parts.
fn placed_parts(group: &Value) -> Vec<(Value, usize)> {
    let sorrows = attribute(group, "sorrows").and_then(|sorrows| match sorrows.view() {
        ValueView::Array(items, ..) => Some(items.to_vec()),
        _ => None,
    });
    sorrows
        .unwrap_or_default()
        .into_iter()
        .chain(attribute(group, "panic"))
        .map(|part| match attribute(&part, crate::ast::compile_error::BYTES_TO_END)?.view() {
            ValueView::Int(left) => Some((part, usize::try_from(left).ok()?)),
            _ => None,
        })
        .collect::<Option<Vec<_>>>()
        .unwrap_or_default()
}

/// `err`, a group, as its `parts`, each at its own place in `source`.
// Cost: O(p * s), p = number of parts, s = length of `source`.
fn place_parts(mut err: RuntimeError, parts: Vec<(Value, usize)>, source: &str) -> RuntimeError {
    let mut placed = parts.into_iter().map(|(part, left)| {
        let message = attribute(&part, "message").map(|message| message.to_string_value());
        let mut one = RuntimeError::new(message.unwrap_or_default());
        one.exception = Some(Box::new(part.clone()));
        let at = source.len().saturating_sub(left);
        place(&mut one, &part, source, source.floor_char_boundary(at));
        one
    });
    let Some(first) = placed.next() else {
        return err;
    };
    let grouped = placed.collect();
    err.message = first.message.clone();
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    err.set_line(first.line());
    err.set_column(first.column());
    if let Some(pos) = first.parse_pos() {
        err.set_parse_pos(pos);
    }
    err.set_grouped(grouped);
    err
}

/// Where in `before`, the text up to the name of a trait, what carries the trait
/// is named: `declaring` is "a parameter", "variable" or the declarator.
// Cost: O(n), n = length of `before`.
fn carrier_of(before: &str, declaring: &str) -> Option<usize> {
    let behind = |at: usize| before.len() - before[at..].trim_start().len();
    // `also is NAME` is a statement of its own.
    let statement = behind(before.rfind([';', '{', '}']).map_or(0, |at| at + 1));
    if before[statement..].starts_with("also ") {
        return Some(statement);
    }
    match declaring {
        "a parameter" => {
            let list = before.rfind(['(', ',']).map(|at| at + 1);
            list.max(before.rfind("->").map(|at| at + 2)).map(behind)
        }
        "variable" | "an attribute" => before.rfind(['$', '@', '%', '&']),
        _ => {
            let declarators: &[&str] = match declaring {
                // `multi f` and `proto f` declare a sub too.
                "sub" => &["sub", "multi", "proto", "only"],
                "regex" => &["regex", "token", "rule"],
                _ => &[declaring],
            };
            declarators
                .iter()
                .filter_map(|word| Some(before.rfind(&format!("{word} "))? + word.len()))
                .max()
                .map(behind)
        }
    }
}

/// Where rakudo refuses `composer` as a role of the type `target`, declared
/// from byte `from` on: at the `also` of `also does`, else at the type's name.
// Cost: O(s), s = length of `source`.
fn refused_composer(source: &str, from: usize, composer: &str, target: &str) -> Option<usize> {
    let declared = find(source, from, target, &Ahead::Word(&["class", "grammar", "role"]))?;
    let does = find(source, declared, composer, &Ahead::Word(&["does"]))
        .map(|end| source[..end - composer.len()].trim_end().len() - "does".len());
    let also = does.and_then(|does| {
        let lead = source[..does].trim_end();
        (lead.len() < does && lead.ends_with("also")).then(|| lead.len() - "also".len())
    });
    Some(also.unwrap_or(declared - target.len()))
}

/// `err`, the refused composition of the class `name`, pointing at that name
/// where `source` declares it.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_composed_class(
    mut err: RuntimeError,
    name: &str,
    source: Option<&str>,
) -> RuntimeError {
    let (Some(source), None) = (source, err.column()) else {
        return err;
    };
    let Some(exception) = err.exception.as_deref().cloned() else {
        return err;
    };
    let from = err.line().map_or(0, |line| line_offset(source, line));
    // An anonymous class is written `class ::` or `class {`.
    let written: &[&str] = match name.starts_with("<anon") {
        true => &["::", "{"],
        false => &[name],
    };
    let at = written.iter().filter_map(|name| {
        find(source, from, name, &Ahead::Word(&["class", "grammar"])).map(|end| end - name.len())
    });
    if let Some(at) = at.min() {
        place(&mut err, &exception, source, at);
    }
    err
}

/// The class of the exception, mixins aside.
fn class_of(exception: &Value) -> Option<String> {
    match exception.view() {
        ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
        ValueView::Mixin(inner, _) => class_of(inner),
        _ => None,
    }
}

fn attribute(exception: &Value, key: &str) -> Option<Value> {
    match exception.view() {
        ValueView::Instance { attributes, .. } => {
            attributes.as_map().get(crate::symbol::Symbol::intern(key)).cloned()
        }
        ValueView::Mixin(inner, _) => attribute(inner, key),
        _ => None,
    }
}

/// Points `err` at the byte `at` of `source`.
// Cost: O(s), s = length of `source`.
fn place(err: &mut RuntimeError, exception: &Value, source: &str, at: usize) {
    place_exception(exception, source, at);
    let line_start = source[..at].rfind('\n').map_or(0, |nl| nl + 1);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    err.set_line(Some(1 + source[..at].matches('\n').count()));
    err.set_column(Some(source[line_start..at].chars().count() + 1));
    err.set_parse_pos(source[..at].chars().count());
}

/// Points `exception` alone at the byte `at` of `source`.
// Cost: O(s), s = length of `source`.
fn place_exception(exception: &Value, source: &str, at: usize) {
    let line = 1 + source[..at].matches('\n').count();
    let pos = source[..at].chars().count();
    let (pre, post) = crate::source_excerpt::prepost_of_pos(source, pos);
    let instance = match exception.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => exception.clone(),
    };
    if let ValueView::Instance { attributes, .. } = instance.view() {
        attributes.store_through_container("line", Value::int(line as i64));
        attributes.store_through_container("pos", Value::int(pos as i64));
        attributes.store_through_container("pre", Value::str(pre));
        attributes.store_through_container("post", Value::str(post));
        attributes.store_through_container("is-compile-time", Value::TRUE);
    }
}

/// `err` at the declaration of the operator or routine `name`, where rakudo
/// shows the error of a trait's argument: behind its declarator.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_declared(err: &mut RuntimeError, source: &str, name: &str) {
    let Some(exception) = err.exception.as_deref().cloned() else {
        return;
    };
    let from = err.line().map_or(0, |line| line_offset(source, line));
    let declared = source[from..].match_indices(name).map(|(at, _)| from + at).find(|&at| {
        let before = source[..at].trim_end();
        before.len() < at
            && ["sub", "multi", "proto", "only"].iter().any(|word| before.ends_with(word))
    });
    if let Some(at) = declared {
        place(err, &exception, source, at);
    }
}

/// `err`, which left a `BEGIN`, a `CHECK` or the initializer of a `constant`,
/// at the word that introduces it. A line with several of these words tells
/// them apart only for `constant x = BEGIN …`, where the `BEGIN` raised it.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_begin_time(err: &mut RuntimeError, source: &str) {
    let Some(exception) = err.exception.as_deref().cloned() else {
        return;
    };
    let words = ["BEGIN", "CHECK", "constant"];
    let Some(at) = word_of(err, source, &words).or_else(|| unfinished_constant(err, source)) else {
        return;
    };
    place(err, &exception, source, at);
    // The exception itself is at the start of the initializer.
    if source[at..].starts_with("constant")
        && let Some(initializer) = initializer_of(source, at)
        && let Some(raised) = attribute(&exception, "exception")
    {
        place_exception(&raised, source, initializer);
    }
}

/// The `constant` whose initializer the line of `err`, which has no position,
/// is a later line of.
// Cost: O(s), s = length of `source`.
fn unfinished_constant(err: &RuntimeError, source: &str) -> Option<usize> {
    let line = err.line().filter(|_| err.column().is_none())?;
    let ahead = &source[..line_offset(source, line)];
    let (at, word) = ahead.rmatch_indices("constant").next()?;
    let starts_word = !ahead[..at].ends_with(|c: char| c.is_alphanumeric() || "_-'$@%&:".contains(c));
    let declares = ahead[at + word.len()..].starts_with(char::is_whitespace);
    let unfinished = !ahead[at..].contains([';', '#', '}']);
    (starts_word && declares && unfinished).then_some(at)
}

/// Where the initializer of the declaration at `at` starts: behind its first
/// `=` outside of brackets.
// Cost: O(d), d = length of the declaration up to there.
fn initializer_of(source: &str, at: usize) -> Option<usize> {
    let mut depth = 0usize;
    for (offset, c) in source[at..].char_indices() {
        match c {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth = depth.checked_sub(1)?,
            ';' if depth == 0 => return None,
            '=' if depth == 0 => {
                let behind = at + offset + 1;
                let gap = source[behind..].find(|c: char| !c.is_whitespace())?;
                return Some(behind + gap);
            }
            _ => {}
        }
    }
    None
}

/// `err` at the one of `words` on its line that introduces what raised it.
/// Several of them are told apart only as [`place_begin_time`] says.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_word(err: &mut RuntimeError, source: &str, words: &[&str]) {
    let Some(exception) = err.exception.as_deref().cloned() else {
        return;
    };
    if let Some(at) = word_of(err, source, words) {
        place(err, &exception, source, at);
    }
}

/// Where the one of `words` that introduces what raised `err` stands on its
/// line, when `err` has no position.
// Cost: O(s), s = length of `source`.
fn word_of(err: &RuntimeError, source: &str, words: &[&str]) -> Option<usize> {
    let line = err.line().filter(|_| err.column().is_none())?;
    let start = line_offset(source, line);
    let text = source[start..].lines().next().unwrap_or_default();
    let name_char = |c: char| c.is_alphanumeric() || "_-'$@%&:".contains(c);
    let is_word = |at: usize, word: &str| {
        let (before, after) = (&text[..at], &text[at + word.len()..]);
        // Neither a part of a name nor in a comment or a string.
        !before.ends_with(name_char)
            && !after.starts_with(|c: char| c.is_alphanumeric() || "_-'".contains(c))
            && !before.contains('#')
            && before.matches('"').count() % 2 == 0
            && before.matches('\'').count() % 2 == 0
    };
    let mut places: Vec<usize> = words
        .iter()
        .flat_map(|word| text.match_indices(word).filter(|(at, word)| is_word(*at, word)))
        .map(|(at, _)| at)
        .collect();
    places.sort_unstable();
    let at = match places[..] {
        [at] => at,
        [outer, inner]
            if text[outer..inner].starts_with("constant")
                && text[outer..inner].trim_end().ends_with('=')
                && !text[outer..inner].contains(';') =>
        {
            inner
        }
        _ => return None,
    };
    Some(start + at)
}

/// Whether `err` is about the type a declaration names, which rakudo looks up as
/// it parses the declaration.
// Cost: O(1).
pub(crate) fn refuses_a_type_name(err: &RuntimeError) -> bool {
    let class = err.exception.as_deref().and_then(class_of);
    matches!(
        class.as_deref(),
        Some(
            "X::Undeclared"
                | "X::Undeclared::Symbols"
                | "X::InvalidType"
                | "X::Parameter::InvalidType"
                | "X::Syntax::Malformed"
                | "X::Comp::Group"
        )
    )
}

/// Whether `err` is about a variable declared nowhere, written ahead of what
/// raised `raised` at compile time or in that very statement: rakudo stops at
/// the variable as it reads it, so nothing behind it has run.
// Cost: O(s), s = length of `source`.
pub(crate) fn is_undeclared_ahead(
    err: &RuntimeError,
    raised: &RuntimeError,
    source: &str,
) -> bool {
    undeclared_places(err, raised, source).is_some_and(|(variable, raised)| {
        variable < raised || !source[raised..variable].contains([';', '\n'])
    })
}

/// Whether `err` is about a variable declared nowhere, written ahead of the
/// type name that `refused` is about: rakudo stops at the first of the two
/// (`my Nope $x = $zz` at the type).
// Cost: O(s), s = length of `source`.
pub(crate) fn is_undeclared_ahead_of_type(
    err: &RuntimeError,
    refused: &RuntimeError,
    source: &str,
) -> bool {
    undeclared_places(err, refused, source).is_some_and(|(variable, name)| variable < name)
}

/// Where `source` first has the name that the list of undeclared names `err`
/// shows, for a type argument (`my Array[Nope] $x`), whose report has no place.
// Cost: O(s), s = length of `source`.
fn listed_name(err: &RuntimeError, source: &str) -> Option<usize> {
    let (name, _) = err.message.split_once("\n    ")?.1.split_once(" used at line")?;
    let in_name = |c: char| c.is_alphanumeric() || "_-'$@%&".contains(c);
    source
        .match_indices(name)
        .map(|(at, _)| at)
        .find(|at| !source[..*at].ends_with(in_name) && !source[at + name.len()..].starts_with(in_name))
}

/// The byte offsets of the undeclared variable that `err` is about, and of what
/// raised `raised`.
// Cost: O(s), s = length of `source`.
fn undeclared_places(
    err: &RuntimeError,
    raised: &RuntimeError,
    source: &str,
) -> Option<(usize, usize)> {
    if !err.message.contains("Variable '") || !err.message.contains("' is not declared") {
        return None;
    }
    let shown_at = |err: &RuntimeError| {
        if let Some(pos) = err.parse_pos() {
            return source.char_indices().nth(pos).map(|(at, _)| at);
        }
        let (before, after) = (err.pre_context()?, err.post_context()?);
        let start = line_offset(source, err.line()?);
        let line = source[start..].lines().next()?;
        let at = line.find(&format!("{before}{after}"))?;
        Some(start + at + before.len())
    };
    let raised = shown_at(raised)
        .or_else(|| listed_name(raised, source))
        .or_else(|| word_of(raised, source, &["BEGIN", "CHECK", "constant", "enum", "use"]));
    Some((shown_at(err)?, raised?))
}

/// The byte offset at which the 1-based `line` of `source` starts.
// Cost: O(s), s = length of `source` up to the line.
pub(crate) fn line_offset(source: &str, line: usize) -> usize {
    source
        .split_inclusive('\n')
        .take(line.saturating_sub(1))
        .map(str::len)
        .sum()
}

/// The byte offset of the first parameter from byte `from` on that has the type
/// `name` and a default.
// Cost: O(s), s = length of `source`, for each parameter of the type.
fn find_defaulted(source: &str, mut from: usize, name: &str) -> Option<usize> {
    loop {
        let behind = find(source, from, name, &Ahead::Parameter)?;
        let parameter = source[behind..].trim_start();
        let written = parameter.split([',', ')', '{']).next()?;
        if written.contains('=') {
            return Some(source.len() - parameter.len());
        }
        from = source.len() - parameter.len() + name.len();
    }
}

/// The byte offset an error about `name` points at: the first use of the name
/// from byte `from` on that `ahead` introduces.
// Cost: O(s), s = length of `source`, plus O(l) per use, l = its line.
fn find(source: &str, from: usize, name: &str, ahead: &Ahead<'_>) -> Option<usize> {
    if name.is_empty() {
        return None;
    }
    let name_char = |c: char| c.is_alphanumeric() || matches!(c, '_' | ':' | '-' | '\'');
    // `Foo:D` and `Foo::B` are other names than `Foo`; `Foo:D: $y` ends one.
    let goes_on = |rest: &str| {
        let mut rest = rest.chars();
        match rest.next() {
            Some(':' | '-' | '\'') => rest.next().is_some_and(|c| c == ':' || c.is_alphabetic()),
            Some(c) => c.is_alphanumeric() || c == '_',
            None => false,
        }
    };
    source[from..].match_indices(name).find_map(|(at, _)| {
        let at = from + at;
        let before = &source[..at];
        let end = at + name.len();
        if goes_on(&source[end..]) {
            return None;
        }
        // Not in a comment.
        let line = &before[before.rfind('\n').map_or(0, |nl| nl + 1)..];
        if line.contains('#') {
            return None;
        }
        let lead = before.trim_end();
        match ahead {
            Ahead::Word(words) => (lead.len() < before.len()
                && words.iter().any(|word| {
                    lead.strip_suffix(word)
                        .is_some_and(|rest| !rest.ends_with(name_char))
                }))
            .then_some(end),
            Ahead::Arrow => lead.ends_with("-->").then_some(end),
            Ahead::Use => {
                (name.starts_with(['$', '@', '%', '&']) || !before.ends_with(name_char)).then_some(at)
            }
            Ahead::Parameter => {
                (lead.ends_with(['(', ',']) || lead.ends_with("->")).then_some(lead.len())
            }
        }
    })
}
