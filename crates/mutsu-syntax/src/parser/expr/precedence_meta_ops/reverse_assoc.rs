//! The `R` metaoperator keeps its base operator's precedence level and
//! reverses its associativity (#18907, #23347).
//!
//! `-` and `/` are left-associative, so `R-` and `R/` are right-associative:
//! `1 R- 2 R- 3` is `1 R- (2 R- 3)` (rakudo `0`). A reversed operator also
//! takes the nearest operand on its left at its own level, so `1 + 2 R- 3` is
//! `1 + (2 R- 3)`, while a left-associative operator after it groups to the
//! left as usual (`1 R- 2 + 3` is `(1 R- 2) + 3`) and takes that one
//! application alone: `1 R- 2 R- 3 + 4` is `1 R- ((2 R- 3) + 4)`. The operands
//! before it wait in [`Shifted`]. A list-associative operator stays one under
//! `R`, and mixes with no other (#23355).
//!
//! A hyper operator (`»*»`, `[«-»]`) keeps the level and the associativity of
//! its base operator too: `1 + @a »*» 2` is `1 + (@a »*» 2)` (#25034).
//!
//! Every precedence layer from `**` to `||` asks [`reversed_infix`] for the
//! reversed and hyper operators of its own [`ReverseLevel`]. Those of an operator
//! declared `is tighter` or `is looser`, whose level is between two layers, are
//! read by [`reversed_between`].

use super::hyper_spelling::parse_hyper_op;
use super::meta_bracket::{
    BracketInfix, block_newline_terminates, parse_bracket_hyper_op, parse_bracket_infix_op,
    parse_meta_op,
};
use crate::ast::Expr;
use crate::parser::expr::operators::enrich_expected_error;
use crate::parser::expr::precedence::{
    infix_adverbs, non_associative_pair_error, non_list_associative_error, parse_custom_infix_word,
    try_custom_infix_word,
};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::assign::{parse_bracket_meta_assign_op, parse_meta_compound_assign_op};
use crate::parser::stmt::simple::{
    PREC_ADDITIVE, PREC_AND_AND, PREC_CHAINING, PREC_CONCAT, PREC_CONDITIONAL,
    PREC_ITEM_ASSIGNMENT, PREC_JUNCTIVE_AND, PREC_JUNCTIVE_OR, PREC_MULTIPLICATIVE, PREC_OR_OR,
    PREC_POWER, PREC_PREFIX, PREC_REPLICATION, PREC_STRUCTURAL, is_user_defined_infix,
    lookup_custom_infix_precedence,
};

/// The parser layer that reads an infix operator, tightest first.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ReverseLevel {
    Power,
    Multiplicative,
    Additive,
    Replication,
    Concatenation,
    /// `&`, `(&)`, `(.)`.
    JunctiveAnd,
    /// `|`, `^`, `(|)`, `(-)`, ...
    JunctiveOr,
    /// `..`, `but`, `does`, `cmp`, `<=>`, ...: the non-associative infixes.
    Structural,
    Chaining,
    TightAnd,
    TightOr,
    /// The level of an operator declared `is tighter` or `is looser`.
    Between(i32),
}

impl ReverseLevel {
    /// The level of the infix `op`, with any `R` and `!` before it dropped;
    /// `None` when no layer from `**` to `||` reads it.
    // Cost: O(log n + k), n = built-in operator count, k = length of `op`.
    fn of(op: &str) -> Option<Self> {
        let mut op = op;
        let prec = loop {
            if let Some(entries) = crate::op_prec::builtin("infix", op) {
                break entries.iter().find(|(key, _)| *key == "prec")?.1;
            }
            // A declared operator, before its name's `R` is read as a metaoperator.
            if let Some(level) = lookup_custom_infix_precedence(op) {
                return match level {
                    PREC_POWER => Some(Self::Power),
                    PREC_MULTIPLICATIVE => Some(Self::Multiplicative),
                    PREC_ADDITIVE => Some(Self::Additive),
                    PREC_REPLICATION => Some(Self::Replication),
                    PREC_CONCAT => Some(Self::Concatenation),
                    PREC_JUNCTIVE_AND => Some(Self::JunctiveAnd),
                    PREC_JUNCTIVE_OR => Some(Self::JunctiveOr),
                    PREC_STRUCTURAL => Some(Self::Structural),
                    PREC_CHAINING => Some(Self::Chaining),
                    PREC_AND_AND => Some(Self::TightAnd),
                    PREC_OR_OR => Some(Self::TightOr),
                    // `reversed_infix` refuses it.
                    crate::parser::stmt::simple::PREC_MISSING => Some(Self::Additive),
                    PREC_CONDITIONAL => None,
                    level if PREC_ITEM_ASSIGNMENT < level && level < PREC_PREFIX => {
                        Some(Self::Between(level))
                    }
                    _ => None,
                };
            }
            // `R[&infix:<->]` names the routine.
            if let Some((_, symbol)) = op.strip_prefix('&').and_then(crate::op_prec::split_op_name)
            {
                op = symbol;
                continue;
            }
            // A declared operator with no precedence trait is additive.
            if is_user_defined_infix(op) {
                return Some(Self::Additive);
            }
            op = op.strip_prefix(['R', '!'])?;
        };
        Some(match prec {
            "w=" => Self::Power,
            "u=" => Self::Multiplicative,
            "t=" => Self::Additive,
            "s=" => Self::Replication,
            "r=" => Self::Concatenation,
            "q=" => Self::JunctiveAnd,
            "p=" => Self::JunctiveOr,
            "n=" => Self::Structural,
            "m=" => Self::Chaining,
            "l=" => Self::TightAnd,
            "k=" => Self::TightOr,
            _ => return None,
        })
    }

    /// Whether two operators of this level need parentheses.
    // Cost: O(1).
    fn is_non_associative(self) -> bool {
        self == Self::Structural
    }

    /// Whether an operator of this level under an odd number of `R` groups to
    /// the right: `**` is right-associative, so `R**` groups to the left, and a
    /// chaining operator stays one under `R`.
    // Cost: O(1).
    fn reversed_groups_right(self) -> bool {
        !matches!(self, Self::Power | Self::Chaining)
    }
}

/// A reversed operator (`R-`, `R[-]`, `[R-]`, `!R==`) or a hyper one (`»-»`,
/// `[»-»]`) at the start of a text.
struct Reversed {
    meta: String,
    op: String,
    len: usize,
    /// The two DWIM sides of a hyper operator, whose `meta` is empty.
    hyper: Option<(bool, bool)>,
}

impl Reversed {
    /// The operator as an error message names it.
    // Cost: O(k), k = length of the operator.
    fn spelling(&self) -> String {
        match self.hyper {
            Some(dwim) => hyper_spelling(&self.op, dwim),
            None => format!("{}{}", self.meta, self.op),
        }
    }

    /// The operator under the metaoperators, and whether they reverse it: two
    /// `R` leave the operator as it is.
    // Cost: O(k), k = length of the operator, plus the probes of its name.
    fn base(&self) -> (&str, bool) {
        let mut op = self.op.as_str();
        let mut turned = self.meta.contains('R');
        // A declared operator may have an `R` at the front of its name.
        while !is_user_defined_infix(op) && crate::op_prec::builtin("infix", op).is_none() {
            if let Some(under) = op.strip_prefix('R') {
                turned = !turned;
                op = under;
            } else if let Some(under) = op.strip_prefix('!') {
                op = under;
            } else {
                break;
            }
        }
        (op, turned)
    }
}

/// The spelling of the hyper operator over `op`.
// Cost: O(k), k = length of the operator.
fn hyper_spelling(op: &str, (dwim_left, dwim_right): (bool, bool)) -> String {
    let open = if dwim_left { '«' } else { '»' };
    let close = if dwim_right { '»' } else { '«' };
    format!("{open}{op}{close}")
}

// Cost: O(1).
fn starts_hyper(r: &str) -> bool {
    ["»", "«", ">>", "<<"]
        .iter()
        .any(|mark| r.starts_with(mark))
}

/// The hyper operator at the start of `r`, bare or in brackets: its base
/// operator, DWIM sides and length. `None` for an assignment (`»+=»`, `«+»=`)
/// and for one whose base operator no layer from `**` to `||` reads.
// Cost: O(k), k = length of the operator.
fn hyper_op_at(r: &str) -> Option<(ReverseLevel, Reversed)> {
    let (op, dwim_left, dwim_right, len) = if starts_hyper(r.trim_start_matches('S')) {
        parse_hyper_op(r)?
    } else if r.starts_with('[') && parse_bracket_meta_assign_op(r).is_none() {
        parse_bracket_hyper_op(r)?
    } else {
        return None;
    };
    if r[len..]
        .strip_prefix('=')
        .is_some_and(|after| !after.starts_with(['=', '>']))
    {
        return None;
    }
    let level = ReverseLevel::of(&op)?;
    let hyper = Some((dwim_left, dwim_right));
    let meta = String::new();
    Some((
        level,
        Reversed {
            meta,
            op,
            len,
            hyper,
        },
    ))
}

/// Whether a layer from `**` to `||` reads the hyper operator over `op`.
// Cost: as `ReverseLevel::of`.
pub(super) fn is_tight_hyper_base(op: &str) -> bool {
    ReverseLevel::of(op).is_some()
}

/// The spelling of the reversed or hyper operator of `level` at the start of `r`.
// Cost: O(k), k = length of the operator.
pub fn reversed_spelling_at(r: &str, level: ReverseLevel) -> Option<String> {
    reversed_op_at(r, level).map(|op| op.spelling())
}

/// The reversed or hyper operator of `level` at the start of `r`.
// Cost: O(k), k = length of the operator.
fn reversed_op_at(r: &str, level: ReverseLevel) -> Option<Reversed> {
    leveled_op_at(r)
        .filter(|(found, _)| *found == level)
        .map(|(_, op)| op)
}

/// The reversed or hyper operator at the start of `r`, with its level. `None`
/// for the assignment forms (`R-=`), which the assignment layers read.
// Cost: O(k), k = length of the operator.
fn leveled_op_at(r: &str) -> Option<(ReverseLevel, Reversed)> {
    if let Some(found) = hyper_op_at(r) {
        return Some(found);
    }
    let (meta, op, len) = if r.starts_with('R') || r.starts_with("!R") {
        let found = parse_meta_op(r)?;
        if parse_meta_compound_assign_op(r).is_some() {
            return None;
        }
        found
    } else if r.starts_with('[') {
        let BracketInfix::MetaOp(meta, op, len) = parse_bracket_infix_op(r)? else {
            return None;
        };
        if !(meta == "R" || meta == "!" && op.starts_with('R'))
            || parse_bracket_meta_assign_op(r).is_some()
        {
            return None;
        }
        (meta, op, len)
    } else {
        return None;
    };
    let level = ReverseLevel::of(&op)?;
    Some((
        level,
        Reversed {
            meta,
            op,
            len,
            hyper: None,
        },
    ))
}

/// The applications of one precedence level whose right operand is still being
/// read, outermost first: an operator that groups to the right takes the
/// operand before it and leaves the application around it waiting.
#[derive(Default)]
pub struct Shifted(Vec<Expr>);

impl Shifted {
    /// The whole expression, once its level has read its last operand, `left`.
    // Cost: O(k), k = waiting applications.
    pub fn finish(self, left: Expr) -> Expr {
        self.0.into_iter().rev().fold(left, |right, mut waiting| {
            if let Some(slot) = right_operand(&mut waiting) {
                *slot = right;
            }
            waiting
        })
    }

    /// Leave the application `left` waiting and answer its right operand;
    /// `left` itself when it is no application.
    // Cost: O(1) amortized.
    fn shift(&mut self, mut left: Expr) -> Expr {
        let Some(slot) = right_operand(&mut left) else {
            return left;
        };
        let right = std::mem::replace(slot, Expr::Literal(crate::ast::Literal::NIL));
        self.0.push(left);
        right
    }
}

/// The right operand of a binary application.
// Cost: O(1).
pub(super) fn right_operand(expr: &mut Expr) -> Option<&mut Expr> {
    // `a !|| b`.
    let applied = match expr {
        Expr::Unary {
            op: crate::token_kind::TokenKind::Bang,
            expr,
            word: false,
        } => &mut **expr,
        expr => expr,
    };
    match applied {
        Expr::Binary { right, .. } | Expr::MetaOp { right, .. } | Expr::HyperOp { right, .. } => {
            Some(right)
        }
        Expr::InfixFunc { right, .. } if right.len() == 1 => right.first_mut(),
        _ => None,
    }
}

/// Read one reversed or hyper operator of `level` at `r` and its right operand, and
/// apply it to `left`. `built_here` says whether `left` is an application the
/// calling layer built, not a parenthesized or tighter operand: such an
/// application keeps waiting in `shifted` when the operator groups to the
/// right, and the caller ends with [`Shifted::finish`]. `None` when no such
/// operator starts at `r`.
// Cost: O(n), n = length of the operator and operand read.
pub fn reversed_infix<'a>(
    r: &'a str,
    left: &mut Expr,
    built_here: bool,
    shifted: &mut Shifted,
    level: ReverseLevel,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> Result<Option<&'a str>, PError> {
    let Some(op) = reversed_op_at(r, level) else {
        return Ok(None);
    };
    crate::parser::expr::precedence::refuse_missing_level(&op.op, &r[op.len..])?;
    // `R` turns the side a declared `is assoc<right>` groups to; `non` and
    // `chain` stay.
    let (base, turned) = op.base();
    let declared = crate::parser::stmt::simple::lookup_user_infix_assoc(base);
    if let Some(assoc @ ("non" | "list")) = declared.as_deref()
        && built_here
        && let Some(before) = applied_operator(left)
        && ReverseLevel::of(&before) == Some(level)
    {
        let next = op.spelling();
        if assoc == "non" {
            return Err(non_associative_pair_error(&before, &next));
        }
        // Only a chain of one operator is a list, and one of hypers is none.
        if before != next {
            return Err(non_list_associative_error(&before, &next));
        }
    }
    let groups_right = match declared.as_deref() {
        Some("right") => !turned,
        Some("chain" | "list") => false,
        _ => turned && level.reversed_groups_right(),
    };
    let list = is_list_associative(&op.op) || declared.as_deref() == Some("list");
    if list {
        reject_mixed_list_ops(left, built_here, &op.spelling())?;
    }
    let (after, _) = ws(&r[op.len..])?;
    let (rest, right) = operand(after).map_err(|err| {
        enrich_expected_error(
            err,
            "expected expression after reversed operator",
            after.len(),
        )
    })?;
    if level.is_non_associative() {
        crate::parser::expr::precedence::reject_structural_after(r, rest, &right, &op.spelling())?;
    }
    if list {
        crate::parser::primary::sunk_spans::note_infix(r, rest);
    }
    let written = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
    *left = if level == ReverseLevel::Power {
        power_chain(op, written, right)
    } else if built_here && !list && groups_right {
        reversed(op, shifted.shift(written), right)
    } else {
        reversed(op, written, right)
    };
    Ok(Some(rest))
}

/// Read the reversed or hyper form of an operator declared between the levels
/// `looser` and `tighter` (neither included) at `r`, and the operators of its
/// level that follow, and apply them to `left`. `applied` is the level of the
/// application that the calling loop built last. `operand` reads what is tighter
/// than the level it is given. Answers the rest and the level.
// Cost: O(n), n = length of the operators and operands read.
pub fn reversed_between<'a>(
    r: &'a str,
    left: &mut Expr,
    applied: Option<i32>,
    (looser, tighter): (i32, i32),
    operand: &dyn for<'b> Fn(&'b str, i32) -> PResult<'b, Expr>,
) -> Result<Option<(&'a str, i32)>, PError> {
    let Some((ReverseLevel::Between(level), _)) = leveled_op_at(r) else {
        return Ok(None);
    };
    if level <= looser || tighter <= level {
        return Ok(None);
    }
    let operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr> = &|s| operand(s, level);
    let mut shifted = Shifted::default();
    let mut built_here = applied == Some(level);
    let mut rest = r;
    let mut next = r;
    loop {
        let kind = ReverseLevel::Between(level);
        let taken = match reversed_infix(next, left, built_here, &mut shifted, kind, operand)? {
            Some(after) => Some(after),
            None => match declared_after(next, left, built_here, &mut shifted, kind, operand)? {
                Some(after) => Some(after),
                None => try_custom_infix_word(next, left, level - 1, level, operand)?,
            },
        };
        let Some(after) = taken else { break };
        built_here = true;
        rest = after;
        (next, _) = ws(rest)?;
        if block_newline_terminates(r, rest, next, left) {
            break;
        }
    }
    let last = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
    *left = shifted.finish(last);
    Ok(Some((rest, level)))
}

/// Read the infix at `r` that is declared at `level` with an `is assoc` that
/// says how it follows the other operators of its level, and its right operand.
/// The operator that comes next decides: one that is `right` takes the nearest
/// operand (`1 - 2 op 3` is `1 - (2 op 3)`), as in [`reversed_infix`]; one that
/// is `non` or `list` follows no other. `None` for an infix that groups to the
/// left, and when nothing of the level is before it.
// Cost: O(n), n = length of the operator and operand read.
pub fn declared_after<'a>(
    r: &'a str,
    left: &mut Expr,
    built_here: bool,
    shifted: &mut Shifted,
    level: ReverseLevel,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> Result<Option<&'a str>, PError> {
    if !crate::parser::expr::any_user_infix() {
        return Ok(None);
    }
    let Some((name, len)) = parse_custom_infix_word(r) else {
        return Ok(None);
    };
    let Some(assoc) = crate::parser::stmt::simple::lookup_user_infix_assoc(&name) else {
        return Ok(None);
    };
    if ReverseLevel::of(&name) != Some(level) {
        return Ok(None);
    }
    let before = applied_operator(left)
        .filter(|before| built_here && ReverseLevel::of(before) == Some(level));
    match (assoc.as_str(), before) {
        ("right", before) => {
            let (after, _) = ws(&r[len..])?;
            let (rest, right) = operand(after).map_err(|err| {
                let expected = "expected expression after infix operator";
                enrich_expected_error(err, expected, after.len())
            })?;
            let (rest, adverbs) = infix_adverbs(rest)?;
            let written = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
            let nearest = match before {
                Some(_) => shifted.shift(written),
                None => written,
            };
            *left = Expr::InfixFunc {
                name,
                left: Box::new(nearest),
                right: std::iter::once(right).chain(adverbs).collect(),
                modifier: None,
            };
            Ok(Some(rest))
        }
        ("non", Some(before)) => Err(non_associative_pair_error(&before, &name)),
        ("list", Some(before)) if before != name => Err(non_list_associative_error(&before, &name)),
        _ => Ok(None),
    }
}

/// The spelling of the infix that `expr` applies.
// Cost: O(k), k = length of the operator.
fn applied_operator(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Binary { op, .. } => Some(crate::op_names::token_kind_to_op_name(op)),
        Expr::MetaOp { meta, op, .. } => Some(format!("{meta}{op}")),
        Expr::HyperOp { op, .. } => Some(op.clone()),
        Expr::InfixFunc { name, right, .. } if right.len() == 1 => Some(name.clone()),
        _ => None,
    }
}

/// Whether the infix `op`, reversed or not, is list-associative.
// Cost: O(log n + k), n = built-in operator count, k = length of `op`.
pub(in crate::parser) fn is_list_associative(op: &str) -> bool {
    let op = op.trim_start_matches('R');
    crate::op_prec::builtin("infix", op).is_some_and(|entries| {
        entries
            .iter()
            .any(|&(key, value)| key == "assoc" && value == "list")
    })
}

/// Refuse the list-associative operator spelled `next` after an application of
/// another operator of its level that the caller built (`1 | 2 R| 3`).
// Cost: O(k), k = length of the operators.
fn reject_mixed_list_ops(left: &Expr, built_here: bool, next: &str) -> Result<(), PError> {
    let previous = match left {
        _ if !built_here => return Ok(()),
        Expr::Binary { op, .. } => crate::op_names::token_kind_to_op_name(op),
        Expr::MetaOp { meta, op, .. } => format!("{meta}{op}"),
        Expr::HyperOp {
            op,
            dwim_left,
            dwim_right,
            ..
        } => hyper_spelling(op, (*dwim_left, *dwim_right)),
        Expr::InfixFunc { name, right, .. } if right.len() == 1 => name.clone(),
        _ => return Ok(()),
    };
    if previous == next {
        return Ok(());
    }
    Err(non_list_associative_error(&previous, next))
}

/// [`reject_mixed_list_ops`] for the plain operator `next` after a reversed
/// or hyper one (`1 R| 2 | 3`); the layers check their own plain operators.
// Cost: O(log n + k), as `is_list_associative`.
pub fn reject_list_op_after_reversed(
    left: &Expr,
    built_here: bool,
    next: &str,
) -> Result<(), PError> {
    let after_meta = match left {
        Expr::MetaOp { meta, .. } => meta == "R",
        Expr::HyperOp { .. } => true,
        _ => false,
    };
    if after_meta && is_list_associative(next) {
        return reject_mixed_list_ops(left, built_here, next);
    }
    Ok(())
}

/// Whether the infix at `r` is one declared at the level of `**` under an even
/// number of `R` or a hyper. Unlike `**` it groups to the left, unless it is
/// `is assoc<right>`, so its right operand has no operator of the level in it.
// Cost: O(k), k = length of the operator, plus the probes of its name.
pub fn is_left_power_infix(r: &str) -> bool {
    if !crate::parser::expr::any_user_infix() {
        return false;
    }
    let Some((ReverseLevel::Power, op)) = leveled_op_at(r) else {
        return false;
    };
    let (base, turned) = op.base();
    !turned
        && is_user_defined_infix(base)
        && crate::parser::stmt::simple::lookup_user_infix_assoc(base).as_deref() != Some("right")
}

/// `left R** right`, grouped to the left: the operand of `**` is read with the
/// powers after it, so the `R**` chain `right` leads with takes `left` as its
/// first operand (`2 R** 3 R** 2` is `(2 R** 3) R** 2`). `**` under a hyper
/// groups to the right as `**` does.
// Cost: O(k), k = `R**` operators in `right`.
fn power_chain(op: Reversed, left: Expr, right: Expr) -> Expr {
    if !op.base().1 {
        return reversed(op, left, right);
    }
    let mut spine = Vec::new();
    let mut first = right;
    loop {
        match first {
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } if meta == "R" && ReverseLevel::of(&op) == Some(ReverseLevel::Power) => {
                let hyper = None;
                let len = 0;
                spine.push((
                    Reversed {
                        meta,
                        op,
                        len,
                        hyper,
                    },
                    *right,
                ));
                first = *left;
            }
            Expr::HyperOp {
                op,
                left,
                right,
                dwim_left,
                dwim_right,
            } if op.starts_with('R') && ReverseLevel::of(&op) == Some(ReverseLevel::Power) => {
                let hyper = Some((dwim_left, dwim_right));
                let (meta, len) = (String::new(), 0);
                spine.push((
                    Reversed {
                        meta,
                        op,
                        len,
                        hyper,
                    },
                    *right,
                ));
                first = *left;
            }
            other => {
                first = other;
                break;
            }
        }
    }
    let mut chain = reversed(op, left, first);
    while let Some((op, right)) = spine.pop() {
        chain = reversed(op, chain, right);
    }
    chain
}

// Cost: O(1).
fn reversed(op: Reversed, left: Expr, right: Expr) -> Expr {
    let (left, right) = (Box::new(left), Box::new(right));
    if let Some((dwim_left, dwim_right)) = op.hyper {
        return Expr::HyperOp {
            op: op.op,
            left,
            right,
            dwim_left,
            dwim_right,
        };
    }
    // rakudo runs `||` and its kind itself, also where a routine of that name is
    // declared, but `R||` calls the routine.
    if op.meta == "R"
        && matches!(op.op.as_str(), "||" | "&&" | "//" | "^^")
        && crate::parser::stmt::simple::is_user_defined_infix(&op.op)
    {
        return Expr::InfixFunc {
            name: op.op,
            left,
            right: vec![*right],
            modifier: Some("R".to_string()),
        };
    }
    Expr::MetaOp {
        meta: op.meta,
        op: op.op,
        left,
        right,
    }
}
