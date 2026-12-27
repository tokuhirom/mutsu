use super::*;
use crate::parser::expr::precedence_meta_ops::cannot_meta_because;

pub fn syntax_exception(class_name: &str, message: impl Into<String>) -> PError {
    let message = message.into();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    let exception =
        crate::ast::compile_error::CompileError::make_instance(Symbol::intern(class_name), attrs);
    PError::fatal_with_exception(message, Box::new(exception))
}

/// What rakudo says about a prefix that looks as if it took the whole range.
// Cost: O(1).
fn precedence_range_message(action: &str) -> String {
    format!(
        "To {action} a range, parenthesize the whole range.\n(Or parenthesize the whole endpoint expression, if you meant that.)"
    )
}

pub fn worry_precedence_range(action: &str) -> PError {
    let message = precedence_range_message(action);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "action",
        crate::ast::compile_error::ErrAttr::str(action.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Worry::Precedence::Range"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// Check if the left expression of a range operator is a bare prefix `|` or `~`
/// (not parenthesized), which creates a precedence ambiguity warning.
/// We check the original input text rather than the AST because parentheses
/// are transparent in the AST (`(|4)` and `|4` produce the same tree).
/// It is a worry of the compilation, an error only under `use fatal`.
// Cost: O(l), l = the length of the line.
pub fn check_range_precedence_worry(input: &str) -> Result<(), PError> {
    let trimmed = input.trim_start();
    let action = if trimmed.starts_with('|') && !trimmed.starts_with("|(") {
        "apply a Slip flattener to"
    } else if trimmed.starts_with('~') && !trimmed.starts_with("~(") {
        "stringify"
    } else {
        return Ok(());
    };
    if crate::parser::stmt::simple::fatal_pragma() {
        return Err(worry_precedence_range(action));
    }
    if crate::parser::stmt::simple::worries_suppressed() {
        return Ok(());
    }
    let at = crate::parser::primary::source_span(trimmed, trimmed).from;
    crate::parser::add_parse_worry(
        precedence_range_message(action).replace('\n', "\n    "),
        crate::parser::primary::current_line_number(trimmed),
        crate::parser::primary::span_text::here_pointer(at),
    );
    Ok(())
}

/// The worry of `LEFT ,= …` and `LEFT xx= …` on a scalar or an array: the
/// result holds its own container. `input` starts at the left operand, a
/// variable or its declaration (`my @a ,= 3`), whose sigil is `sigil`.
/// It is a worry of the compilation, an error only under `use fatal`.
// Cost: O(l), l = the length of the line.
pub fn check_self_referential_assign(
    input: &str,
    sigil: Option<char>,
    op: crate::parser::stmt::assign::CompoundAssignOp,
) -> Result<(), PError> {
    use crate::parser::stmt::assign::CompoundAssignOp;
    let operator = match op {
        CompoundAssignOp::Comma => ",",
        CompoundAssignOp::ListRepeat => "xx",
        _ => return Ok(()),
    };
    let container = match sigil {
        Some('$') => "scalar",
        Some('@') => "array",
        _ => return Ok(()),
    };
    let message = format!(
        "Using {operator} on a {container} is probably NOT what you want, as it will create\n\
         a self-referential structure with little meaning"
    );
    if crate::parser::stmt::simple::fatal_pragma() {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        );
        let exception = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Comp::AdHoc"),
            attrs,
        );
        let mut error = PError::fatal_with_exception(message, Box::new(exception));
        error.remaining_len = Some(input.trim_start().len());
        return Err(error);
    }
    if crate::parser::stmt::simple::worries_suppressed() {
        return Ok(());
    }
    let trimmed = input.trim_start();
    let at = crate::parser::primary::source_span(trimmed, trimmed).from;
    crate::parser::add_parse_worry(
        message.replace('\n', "\n    "),
        crate::parser::primary::current_line_number(trimmed),
        crate::parser::primary::span_text::here_pointer(at),
    );
    Ok(())
}

/// The sigil of the variable `target` is, written at `input`; `None` for any
/// other operand (an element, a parenthesized term, a sigilless name).
// Cost: O(w), w = whitespace before the operand.
pub fn operand_sigil(target: &Expr, input: &str) -> Option<char> {
    match target {
        Expr::Var(_) | Expr::ArrayVar(_) => input.trim_start().chars().next(),
        _ => None,
    }
}

/// `err` pointing at `input`, the start of the expression it is about, when it
/// refuses a chain of operators that do not associate and has no position yet.
// Cost: O(k), k = length of the class name.
pub fn at_expression(err: PError, input: &str) -> PError {
    at_comma_list(err, input, input)
}

/// [`at_expression`] for an error of the element at `element` in the comma list
/// at `input`: rakudo reads the list and its elements as one expression.
// Cost: O(k), k = length of the class name.
pub fn at_comma_list(mut err: PError, input: &str, element: &str) -> PError {
    if err.remaining_len.is_none_or(|at| at == element.len())
        && err.exception.as_ref().is_some_and(|exception| {
            matches!(
                exception.class_name(),
                "X::Syntax::NonAssociative" | "X::Syntax::NonListAssociative"
            )
        })
    {
        err.remaining_len = Some(input.len());
    }
    err
}

// Cost: O(k), k = length of the operators.
pub fn non_list_associative_error(lhs: &str, rhs: &str) -> PError {
    operator_pair_error(
        "X::Syntax::NonListAssociative",
        format!(
            "Only identical operators may be list associative; since '{}' and '{}' differ, they are non-associative and you need to clarify with parentheses",
            lhs, rhs
        ),
        lhs,
        rhs,
    )
}

pub fn non_associative_error(op_name: &str) -> PError {
    syntax_exception(
        "X::Syntax::NonAssociative",
        format!("Non-associative operator '{}' cannot be chained", op_name),
    )
}

/// Non-associative chain of two named operators (e.g. `1 <=> 2 <=> 3`).
/// Carries `.left` / `.right` like rakudo's `X::Syntax::NonAssociative`.
// Cost: O(k), k = length of the operators.
pub fn non_associative_pair_error(left: &str, right: &str) -> PError {
    let message = format!(
        "Operators '{}' and '{}' are non-associative and require parentheses",
        left, right
    );
    operator_pair_error("X::Syntax::NonAssociative", message, left, right)
}

/// The refusal `class` of a chain of the operators `left` and `right`.
// Cost: O(k), k = length of the message.
fn operator_pair_error(class: &str, message: String, left: &str, right: &str) -> PError {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let mut attrs = ErrAttrs::new();
    attrs.insert("message", ErrAttr::str(message.clone()));
    attrs.insert("left", ErrAttr::str(left.to_string()));
    attrs.insert("right", ErrAttr::str(right.to_string()));
    let exception = CompileError::make_instance(Symbol::intern(class), attrs);
    PError::fatal_with_exception(message, Box::new(exception))
}

/// `X::Syntax::CannotMeta` for `OP=` where `OP` is a chaining or structural
/// comparison operator (`6 >== 2`, `6 cmp= 2`, `6 ~~= 2`, `6 ..= 2`, ...).
/// rakudo's METAOP_ASSIGN refuses to compose an assignment out of a diffy
/// operator: `$x OP= $y` desugars to `$x = $x OP $y`, which only makes sense
/// when `OP` combines exactly two operands into one result. A chaining
/// comparison (`1 < 2 < 3`) and a non-associative structural one (`1 cmp 2`,
/// which cannot itself be chained) aren't that, so rakudo rejects the metaop
/// outright rather than silently picking a meaning. `dba` is rakudo's own
/// vocabulary for the operator category ("chaining" / "structural infix")
/// and appears verbatim in both the message and the `.dba` attribute;
/// `.meta`/`.operator`/`.reason` mirror rakudo's own `X::Syntax::CannotMeta`
/// attributes (verified against `raku -e '6 >== 2'`).
pub fn cannot_meta_assign_diffy_error(op: &str, dba: &str, remaining_len: usize) -> PError {
    let message =
        format!("Cannot make assignment out of {op} because {dba} operators are too diffy");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "meta",
        crate::ast::compile_error::ErrAttr::str("make assignment out of".to_string()),
    );
    attrs.insert(
        "operator",
        crate::ast::compile_error::ErrAttr::str(op.to_string()),
    );
    attrs.insert(
        "reason",
        crate::ast::compile_error::ErrAttr::str("too diffy".to_string()),
    );
    attrs.insert(
        "dba",
        crate::ast::compile_error::ErrAttr::str(dba.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::CannotMeta"),
        attrs,
    );
    let mut err = PError::raw(
        format!("X::Syntax::CannotMeta: {message}"),
        Some(remaining_len),
    );
    err.exception = Some(Box::new(exception));
    err
}

/// `X::Syntax::ConditionalOperator::PrecedenceTooLoose`: something looser than
/// the conditional `?? !!` sits inside a branch and needs parentheses -- an
/// assignment operator (`$a ?? $a = 1 !! $a = 2`), the comma list separator
/// (`1 ?? 2,3 !! 4,5`), or a colonpair adverb (`1 ?? 3 :foo !! 2`). `op` is
/// rakudo's own spelling of the offending operator and appears verbatim in
/// both the message and the `.operator` attribute (verified against
/// `raku -e '...'` for each shape: the message is always exactly "Precedence
/// of {op} is too loose to use inside ?? !!; please parenthesize").
pub fn conditional_precedence_too_loose_error(op: &str) -> PError {
    let message =
        format!("Precedence of {op} is too loose to use inside ?? !!; please parenthesize");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "operator",
        crate::ast::compile_error::ErrAttr::str(op.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::ConditionalOperator::PrecedenceTooLoose"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// `X::Syntax::ConditionalOperator::SecondPartInvalid`: the else-branch was
/// introduced with something other than `!!` -- rakudo recognizes `::` and a
/// bare `:` as typos for it (`1 ?? 3 :: 2`, `1 ?? 3 : 2`) and names the
/// offending spelling directly, both in the message and the `.second-part`
/// attribute.
pub fn conditional_second_part_invalid_error(second_part: &str) -> PError {
    let message = format!("Please use !! rather than {second_part}");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "second-part",
        crate::ast::compile_error::ErrAttr::str(second_part.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::ConditionalOperator::SecondPartInvalid"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// `X::Syntax::ConditionalOperator::SecondPartGobbled`: the then-branch was a
/// bareword call parsed as a listop, which swallowed the `!!` as part of its
/// own argument list (`1 ?? rt123115 !! 3`, where `!! 3` parses as the
/// double-negation prefix operator applied to `3`, becoming `rt123115`'s sole
/// argument).
pub fn conditional_second_part_gobbled_error() -> PError {
    syntax_exception(
        "X::Syntax::ConditionalOperator::SecondPartGobbled",
        "Your !! was gobbled by the expression in the middle; please parenthesize",
    )
}

/// Refuse a `!` with no operator after it (`5 ! == 3`) and C's conditional
/// (`1 ? 2 : 3`), unless the program declared an infix of that name. `r` starts
/// after the left operand.
// Cost: O(1) unless `r` starts with one, then O(s), s = length of the statement.
pub fn refuse_c_operator(r: &str) -> Result<(), PError> {
    if !r.starts_with(['!', '?'])
        || crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r).is_some()
    {
        return Ok(());
    }
    if let Some(after) = r.strip_prefix('!')
        && (after.is_empty()
            || after.starts_with(|c: char| c.is_whitespace() || ";)]}".contains(c)))
    {
        return Err(PError::comp_adhoc_at(
            "Negation metaoperator not followed by valid infix".to_string(),
            after,
        ));
    }
    // A `:` later in the statement makes a `?` the conditional.
    if let Some(after) = r.strip_prefix('?')
        && !after.starts_with('?')
        && after.split(';').next().is_some_and(|s| s.contains(':'))
    {
        return Err(PError::obsolete_at(
            "? and : for the ternary conditional operator",
            "?? and !!",
            after,
        ));
    }
    Ok(())
}

/// Refuse a metaoperator over an infix that takes none: `!`, `R`, `X` or `Z`
/// before a method call's `.` or before `:=`, and `!` before an operator that
/// does not answer a Bool (`5 !+ 3`). `r` starts at the metaoperator.
// Cost: O(1) unless `r` starts with one, then O(o), o = length of the operator.
pub fn refuse_meta_of_fixed_infix(r: &str) -> Result<(), PError> {
    const FIDDLY: &str = "too fiddly";
    let (meta, inner) = match r.as_bytes().first() {
        Some(b'!') => ("negate", &r[1..]),
        Some(b'R') => ("reverse the args of", &r[1..]),
        Some(b'X') => ("cross with", &r[1..]),
        Some(b'Z') => ("zip with", &r[1..]),
        Some(b'S') => ("sequence the args of", &r[1..]),
        _ => return Ok(()),
    };
    if inner.starts_with(":=") {
        let (dba, reason) = match meta {
            "negate" => ("list assignment", "not iffy enough"),
            "reverse the args of" | "sequence the args of" => ("list assignment", FIDDLY),
            _ => ("list-infix", FIDDLY),
        };
        return Err(cannot_meta_because(meta, ":=", dba, reason, r.len()));
    }
    if let Some(after) = inner.strip_prefix('.')
        && !after.starts_with('.')
    {
        if after.trim_start().starts_with(['"', '\'']) {
            let message = if meta == "negate" {
                "X::Obsolete: Unsupported use of !. to concatenate strings; in Raku please use ~"
            } else {
                "X::Obsolete: Perl . is dead. Please use ~ to concatenate strings."
            };
            return Err(PError::expected_at(message, r));
        }
        // `1 S. 2`: before a blank it is Perl's `.`, as without the `S`.
        if r.starts_with('S') && after.starts_with(char::is_whitespace) {
            return Err(PError::obsolete_at(". to concatenate strings", "~", after));
        }
        let op = if after.starts_with('=') { ".=" } else { "." };
        return Err(cannot_meta_because(
            meta,
            op,
            "dotty-infix",
            FIDDLY,
            r.len(),
        ));
    }
    if meta == "negate" && crate::parser::expr::any_user_infix() {
        refuse_negated_declared(r)?;
    }
    if meta == "negate"
        && let Some((op, dba)) = not_iffy_operator(inner)
    {
        return Err(cannot_meta_because(
            meta,
            op,
            dba,
            "not iffy enough",
            r.len(),
        ));
    }
    Ok(())
}

/// Refuse the `!` at the start of `input` before a declared infix, when an
/// operator of its level answers no Bool. `!op` can be an operator itself.
// Cost: O(s + k), s = enclosing parser scopes, k = entries of its `prec` hash.
pub fn refuse_negated_declared(input: &str) -> Result<(), PError> {
    use crate::parser::stmt::simple::is_user_defined_infix;
    if super::parse_custom_infix_word(input).is_some_and(|(name, _)| is_user_defined_infix(&name)) {
        return Ok(());
    }
    if let Some(declared) = input.strip_prefix('!')
        && let Some((name, len)) = super::parse_custom_infix_word(declared)
    {
        super::custom_infix::refuse_missing_level(&name, &declared[len..])?;
    }
    match input.strip_prefix('!').and_then(not_iffy_declared) {
        Some((op, dba)) => Err(cannot_meta_because(
            "negate",
            &op,
            &dba,
            "not iffy enough",
            input.len(),
        )),
        None => Ok(()),
    }
}

/// The declared infix `input` starts with, and the name of its precedence
/// level, when an operator of that level answers no Bool.
// Cost: O(s + k), s = enclosing parser scopes, k = entries of its `prec` hash.
fn not_iffy_declared(input: &str) -> Option<(String, String)> {
    use crate::op_prec::{OpPrec, for_name};
    use crate::parser::stmt::simple::{is_user_defined_infix, lookup_op_prec};
    let (op, _) = super::parse_custom_infix_word(input)?;
    if !is_user_defined_infix(&op) {
        return None;
    }
    let name = ["infix:<", &op, ">"].concat();
    let prec = lookup_op_prec(&name).or_else(|| for_name(&name).map(OpPrec::from_entries))?;
    let entry = |key: &str| prec.entries().find(|(k, _)| *k == key).map(|(_, v)| v);
    if entry("iffy").is_some() {
        return None;
    }
    let dba = entry("dba")?.to_string();
    Some((op, dba))
}

/// The infix operator `input` starts with, and what Rakudo calls its
/// precedence level, when it answers no Bool and so takes no `!`.
// Cost: O(1), a fixed number of operators.
fn not_iffy_operator(input: &str) -> Option<(&'static str, &'static str)> {
    // A longer operator comes before the one it starts with.
    const SYMBOLS: &[(&str, &str)] = &[
        ("+&", "multiplicative"),
        ("+<", "multiplicative"),
        ("+>", "multiplicative"),
        ("+|", "additive"),
        ("+^", "additive"),
        ("+", "additive"),
        ("-", "additive"),
        ("**", "exponentiation"),
        ("*", "multiplicative"),
        ("/", "multiplicative"),
        ("%", "multiplicative"),
    ];
    const WORDS: &[(&str, &str)] = &[
        ("div", "multiplicative"),
        ("mod", "multiplicative"),
        ("gcd", "multiplicative"),
        ("lcm", "multiplicative"),
        ("x", "replication-x"),
        ("xx", "replication-xx"),
        ("min", "tight-minmax"),
        ("max", "tight-minmax"),
        ("cmp", "structural"),
        ("leg", "structural"),
    ];
    if ["--", "//", "%%"].iter().any(|op| input.starts_with(op)) {
        return None;
    }
    let symbol = SYMBOLS.iter().find(|(op, _)| input.starts_with(op));
    // `%h`, `+$x` after a `!` is no operator only where a term stands, which
    // the caller has ruled out; a sigil and its name still read as a term.
    if let Some(&(op, _)) = symbol
        && op == "%"
        && input[1..].starts_with(|c: char| c.is_alphanumeric() || c == '_')
    {
        return None;
    }
    symbol
        .or_else(|| {
            WORDS.iter().find(|(op, _)| {
                input
                    .strip_prefix(op)
                    .is_some_and(|after| !is_ident_char(after.as_bytes().first().copied()))
            })
        })
        .copied()
}
