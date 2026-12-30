//! A name that nothing declares, in the header of a control statement:
//! `if Foo::Bar { }`.
//!
//! rakudo takes such a name for a routine, and a routine takes what follows it
//! as its arguments, the block of the statement included. The statement then
//! has no block, unless another one follows.
//!
//! rakudo decides by what it has seen so far: `for K { }; constant K = 1` is
//! refused too. It has run every `use` by then. The names of a module are known
//! here from a scan of its source, so all of this holds only while every module
//! of the unit was found (`type_index_is_complete`). The namespaces `X::` and
//! `CX::` have only known members either way.

use super::listop::{make_call_expr_from_listop_args, make_listop_expr, parse_listop_arg};
use crate::ast::Expr;
use crate::parser::expr::precedence::brace_goal::block_is_the_statements;
use crate::parser::parse_result::{PError, PResult};
use std::cell::RefCell;
use std::collections::HashMap;

thread_local! {
    /// Where the arguments of an undeclared name ended, and where the name
    /// starts, as addresses in the unit's text: rakudo's `$*BORG`.
    static CLAIMS: RefCell<HashMap<usize, usize>> = RefCell::new(HashMap::new());
}

/// The address behind the last character of `text` that is no white space.
// Cost: O(w), w = length of the white space.
fn end_of(text: &str) -> usize {
    text.as_ptr() as usize + text.trim_end().len()
}

/// The undeclared name whose arguments, a block among them, end at `rest`
/// within the expression that starts at `input`.
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn claimant<'a>(input: &'a str, rest: &str) -> Option<&'a str> {
    let header = input.get(..input.len().checked_sub(rest.len())?)?;
    let start = CLAIMS.with(|c| c.borrow().get(&end_of(header)).copied())?;
    let at = start.checked_sub(input.as_ptr() as usize)?;
    header.get(at..)?.split(char::is_whitespace).next()
}

/// Whether nothing declares `name` where it stands.
///
/// An `EVAL` knows the types and packages of its caller, not the other names, and a program
/// can add to `GLOBAL::` before the parse goes on, so such names are left to the
/// check behind the parse and to the run. The code block of a regex, parsed
/// when it matches, knows none of the names around it.
// Cost: as `names_known_term`; O(u) more, u = the unit's text, for a name that
// is not known.
fn is_unknown(name: &str) -> bool {
    use crate::parser::primary::{source_mentions, var::is_pseudo_package};
    use crate::parser::stmt::simple;
    let (package, last) = name.rsplit_once("::").unwrap_or(("", name));
    let head = name.split("::").next().unwrap_or(name);
    // `EXPORT::ALL::` is a stash.
    if last.is_empty() || head == "EXPORT" || crate::parser::parses_regex_code() {
        return false;
    }
    let exception = matches!(head, "X" | "CX") && !package.is_empty();
    if !(simple::type_index_is_complete() || exception)
        || is_pseudo_package(head) && (package.is_empty() || head != "GLOBAL")
        || simple::is_declared_symbol_name(name)
        || simple::is_imported_function(name)
        || crate::core_type_names::contains(name)
        || crate::core_routine_names::is_core_routine(name)
        || super::predicates::is_term_keyword(name)
        || super::predicates::is_infix_word_op(name)
        || crate::parser::binds_term_name(name)
        || crate::parser::term_keywords_shadowable()
        || names_known_term(name)
        || simple::has_type_in_package(name)
        || source_mentions(&["GLOBAL::<", "GLOBAL::{"])
    {
        return false;
    }
    if package.is_empty() {
        return !simple::parses_eval();
    }
    // A member of a package that this unit does not spell out itself.
    let member_elsewhere = simple::parses_eval()
        && (simple::is_user_declared_type(package)
            || !exception && simple::has_type_in_package(package)
            || crate::parser::eval_caller_knows_package(package))
        || crate::builtin_enum_consts::is_variant(last)
        || matches!(last, "True" | "False")
        || source_mentions(&[
            &format!("constant {last}"),
            &format!("use {package}"),
            &format!("need {package}"),
            &format!("require {package}"),
        ]);
    !member_elsewhere
}

/// Whether `text` starts with a block.
// Cost: O(1).
fn starts_with_block(text: &str) -> bool {
    text.starts_with('{') || text.starts_with("->") || text.starts_with("<->")
}

/// The call of `name`, which starts `input`, with the arguments at `text`, when
/// nothing declares the name and a block starts there: the one of the control
/// statement whose header this is, or any other behind a qualified name.
// Cost: as `is_unknown`, plus a parse of the arguments.
pub(super) fn call_with_block<'a>(
    name: &str,
    input: &'a str,
    text: &'a str,
) -> Option<PResult<'a, Expr>> {
    if !starts_with_block(text)
        || !(name.contains("::") || block_is_the_statements())
        || !is_unknown(name)
    {
        return None;
    }
    let parsed = match make_call_expr_from_listop_args(text, input, name.to_string()) {
        // Two terms in a row: the statement tells what is missing.
        Err(_) => parse_listop_arg(text)
            .map(|(rest, arg)| (rest, make_listop_expr(name.to_string(), input, vec![arg]))),
        parsed => parsed,
    };
    if let Ok((rest, _)) = &parsed {
        let end = end_of(&input[..input.len() - rest.len()]);
        CLAIMS.with(|c| c.borrow_mut().insert(end, input.as_ptr() as usize));
    }
    Some(parsed)
}

/// The call of the qualified `name` with the word operator at `text` as the
/// name of a further routine (`A::B eq 3`), when nothing declares the first.
// Cost: O(w), w = length of the word, plus `is_unknown` and a parse of the
// operand.
pub(super) fn call_with_infix_word<'a>(
    name: &str,
    input: &'a str,
    text: &'a str,
) -> Option<PResult<'a, Expr>> {
    if !name.contains("::") {
        return None;
    }
    let word = super::infix_after_listop::unknown_infix_word(text)?;
    if !is_unknown(name) {
        return None;
    }
    let (operand, _) = crate::parser::helpers::ws(&text[word.len()..]).ok()?;
    let (rest, operator) = make_call_expr_from_listop_args(operand, text, word.to_string()).ok()?;
    let call = make_listop_expr(name.to_string(), input, vec![operator]);
    Some(Ok((rest, call)))
}

/// The call of the qualified `name` with the `*`, `**` or the type `X` at `text`
/// as its argument (`A::B *`, `A::B X 3`), when nothing declares the name. Those
/// are infixes only behind a term.
// Cost: O(1), plus `is_unknown` and a parse of the arguments.
pub(super) fn call_with_term<'a>(
    name: &str,
    input: &'a str,
    text: &'a str,
) -> Option<PResult<'a, Expr>> {
    let exceptions = text
        .strip_prefix('X')
        .is_some_and(|after| after.starts_with(char::is_whitespace));
    if !name.contains("::") || !(text.starts_with('*') || exceptions) || !is_unknown(name) {
        return None;
    }
    if exceptions {
        let argument = Expr::BareWord("X".to_string());
        let call = make_listop_expr(name.to_string(), input, vec![argument]);
        return Some(Ok((&text[1..], call)));
    }
    Some(
        make_call_expr_from_listop_args(text, input, name.to_string()).or_else(|_| {
            let (rest, argument) = parse_listop_arg(text)?;
            Ok((
                rest,
                make_listop_expr(name.to_string(), input, vec![argument]),
            ))
        }),
    )
}

/// The error for the term `::name` at `input` when nothing declares the name.
// Cost: as `is_unknown`.
pub(super) fn unknown_symbol(name: &str, input: &str) -> Option<PError> {
    // The parameter of a role is not declared yet in the role's traits:
    // `role R[::T] does Q[::T]`.
    // `require ::name` looks for the module when it runs.
    let captured = [
        format!("[::{name}"),
        format!(", ::{name}"),
        format!("require ::{name}"),
    ];
    let captured = captured.each_ref().map(String::as_str);
    if crate::parser::primary::source_mentions(&captured) {
        return None;
    }
    is_unknown(name).then(|| {
        crate::parser::stmt::decl::refusal(
            "X::NoSuchSymbol",
            &format!("No such symbol '{name}'"),
            &[("symbol", name)],
            input,
        )
    })
}

/// Refuses `text`, which stands behind the qualified `name` and white space,
/// when it starts with an infix and nothing declares the name: rakudo looks for
/// an argument there.
// Cost: O(1), plus `is_unknown` and a parse of the argument at an operator.
pub(super) fn refuse_infix(name: &str, text: &str) -> Result<(), PError> {
    if !crate::qualified::is_qualified_str(name)
        || text.starts_with(|c: char| c.is_alphanumeric() || "{}()[];$@\"'.#".contains(c))
        || !is_unknown(name)
    {
        return Ok(());
    }
    super::infix_after_listop::refuse(text)
}

/// Whether `name` names something the parser already knows, and so cannot be a
/// routine call that takes a block.
// Cost: O(n + s), n = length of the name, s = the open scopes.
fn names_known_term(name: &str) -> bool {
    use crate::parser::stmt::simple;
    // `self` is the current method invocant, and `X` is the CORE exception
    // package. Both are complete terms, never routine calls that gobble a block.
    if name == "self" || name == "X" {
        return true;
    }
    // `nqp::const::NAME` is a compile-time integer constant (see
    // `compiler::nqp_forms::nqp_const_value`), a complete term.
    if name.starts_with("nqp::const::") {
        return true;
    }
    // A RakuAST model class is a CORE type object (`when RakuAST::Infix { }`),
    // abstract ones such as `RakuAST::Literal` included.
    if name.starts_with("RakuAST::")
        && (crate::core_type_names::contains(name)
            || crate::rakuast::is_registered_type_object(name))
    {
        return true;
    }
    // A type smiley (`when Map:D { }`) follows the name of a type.
    let name = [":D", ":U", ":_"]
        .iter()
        .find_map(|smiley| name.strip_suffix(smiley))
        .unwrap_or(name);
    if crate::known_types::is_known_type_constraint(name)
        || crate::known_compound_types::is_known_compound_type(name)
        || crate::builtin_enum_consts::is_variant(name)
        || crate::known_types::is_builtin_constant_term(name)
        || simple::is_user_declared_type(name)
        || simple::is_user_declared_value_term(name)
        || simple::is_user_declared_enum_value(name)
        // A `constant FOO is export` in a `use`d module: a complete nullary
        // term, harvested by the module scan.
        || simple::is_imported_value_term(name)
        // A declared routine takes the block elsewhere, under another message.
        || simple::is_user_declared_sub(name)
        // A class declared in a `unit module` is registered under its short
        // name while the remaining compilation unit is parsed.  Its valid
        // package-qualified spelling therefore needs the same protection from
        // block gobbling as the short name (`RakuConfig::BadConfig`, from
        // RakuConfig, is the ecosystem example).
        || name
            .rsplit_once("::")
            .is_some_and(|(_, last)| simple::is_user_declared_type(last))
    {
        return true;
    }
    // A package-qualified enum value: `when Day::Mon { }`,
    // `when HTTP::HPACK::Indexing::Indexed { }`. The head names the enum type
    // (or, for a constant, the declaring package) and the last segment one of
    // its values.
    if let Some((head, last)) = name.rsplit_once("::") {
        let head_is_enum_type = simple::is_user_declared_enum_type(head)
            || head
                .rsplit_once("::")
                .is_some_and(|(_, short)| simple::is_user_declared_enum_type(short));
        let head_is_type = simple::is_user_declared_type(head)
            || head
                .rsplit_once("::")
                .is_some_and(|(_, short)| simple::is_user_declared_type(short))
            || crate::known_types::is_known_type_constraint(head)
            || crate::known_compound_types::is_known_compound_type(head);
        let last_is_value = simple::is_user_declared_enum_value(last)
            || crate::builtin_enum_consts::is_variant(last)
            || simple::is_imported_value_term(last);
        if (head_is_enum_type && !last.is_empty())
            || (head_is_type && (last_is_value || last.contains('-')))
        {
            return true;
        }
    }
    false
}
