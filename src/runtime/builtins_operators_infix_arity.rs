//! The calls of a core infix operator's routine (`&infix:<cmp>`) that its
//! binary body does not answer: how many operands the routine takes, what a
//! lone operand is to it, and the operators that take a list of operands.
//!
//! A reduction (`[+] @a`) spreads its list before it gets here; a call of the
//! routine does not (`infix:<&&>((1, 2))` is `(1, 2)`), so each shape below is
//! the candidate Rakudo's setting declares for it.

use super::*;
use crate::compiled_operator::MetaKind;
use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
use crate::runtime::undefined_numeric::routine_no_match;
use crate::value::flat::deitemize_flat_operand;
use crate::value::{JunctionKind, ValueView};

/// Whether the core routine of `op` declares exactly two operands: no
/// reduction identity and no lone operand.
// Cost: O(1), a string match.
fn takes_exactly_two(op: &str) -> bool {
    matches!(
        op,
        "cmp" | "leg" | "<=>" | "coll" | "unicmp" | "~~" | "!~~" | "div" | "mod" | "=>"
            | ".." | "..^" | "^.." | "^..^" | "...^"
            | "(elem)" | "∈" | "∉" | "(cont)" | "∋" | "∌"
            | "(<)" | "⊂" | "⊄" | "(>)" | "⊃" | "⊅"
            | "(<=)" | "⊆" | "⊈" | "(>=)" | "⊇" | "⊉"
            | "(==)" | "≡" | "≢"
    )
}

/// What the `(\a)` candidate of a core infix routine answers.
#[derive(Clone, Copy, PartialEq)]
enum LoneOperand {
    /// The operand itself.
    Itself,
    /// Its `Str`.
    Text,
    /// Its `Bool`.
    Truth,
    /// `True`: nothing contradicts a comparison of one value.
    True,
    /// Its `Numeric`, which the caller computes.
    Number,
}

/// The `(\a)` candidate of a core routine that takes no, one or two operands,
/// or `None` when `op` is not one of those.
// Cost: O(1), a string match.
fn up_to_two(op: &str) -> Option<LoneOperand> {
    Some(match op {
        "and" | "or" | "+&" | "+|" | "+^" | "+<" | "+>" | "xx" => LoneOperand::Itself,
        "x" | "~&" | "~|" | "~^" => LoneOperand::Text,
        "?&" | "?|" | "?^" => LoneOperand::Truth,
        "%%" | "before" | "after" | "=:=" => LoneOperand::True,
        "+" | "-" | "*" | "/" | "**" | "%" | "gcd" | "lcm" => LoneOperand::Number,
        _ if crate::runtime::utils::is_chain_comparison_op(op) => LoneOperand::True,
        _ => return None,
    })
}

// Cost: O(1).
fn list_meta_kind(op: &str) -> MetaKind {
    if op == "X" {
        MetaKind::Cross
    } else {
        MetaKind::Zip
    }
}

/// Whether a call of the core routine of `op` with no operands is the Failure
/// `X::NoZeroArgMeaning`.
// Cost: O(1), a string match.
fn has_no_identity(op: &str) -> bool {
    matches!(
        op,
        "%" | "%%" | "gcd" | "+<" | "+>" | "x" | "xx" | "~&"
    )
}

impl Interpreter {
    /// `left ∘ right`, which takes Callables alone: the core candidate of the
    /// operator behind its opcode, its metaoperators and `[∘]`.
    // Cost: O(p + r), as `compose_callables`.
    pub(crate) fn compose_operands(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if self.type_matches_value("Callable", &left) && self.type_matches_value("Callable", &right)
        {
            Ok(self.compose_callables(left.into_deref(), right.into_deref()))
        } else {
            Err(routine_no_match("infix:<o>", &[left, right]))
        }
    }

    /// The answer of the core infix routine `op` for an operand count or an
    /// operand shape its binary body does not cover, or `None` when the caller
    /// goes on. 
    // Cost: O(n) for the operators that take a list (`X` O(prod e_i)), O(1)
    // plus the coercion of a lone operand for the others.
    pub(super) fn infix_routine_shape(
        &mut self,
        op: &str,
        args: &[Value],
        core_only: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        if op == "," {
            return Ok(Some(Value::array(
                crate::runtime::builtins_collection_listops::slurped_elements(args),
            )));
        }
        let got = args.len();
        // `&infix:<RZ+>` of anything but two operands.
        if got != 2
            && !core_only
            && let Some(inner) = op.strip_prefix('R')
            && inner.starts_with(['R', 'Z', 'X'])
            && inner.len() > 1
            && !self.user_infix_override(&format!("infix:<{op}>"))
        {
            let reversed: Vec<Value> = args.iter().rev().cloned().collect();
            return self.call_infix_routine(inner, &reversed).map(Some);
        }
        // `&infix:<Zxy>`, also of an operator the program declares.
        if !core_only
            && let Some(inner) = op.strip_prefix(['Z', 'X']).filter(|inner| !inner.is_empty())
            && let Some(meta) = self.list_meta_of_reduction(op)
        {
            let inner = inner
                .strip_prefix('[')
                .and_then(|inner| inner.strip_suffix(']'))
                .unwrap_or(inner);
            // The routine's `+lol`: a lone list is the list of operands.
            let operands = if got == 1 {
                let lists = self.one_arg_rule_list(args)?;
                self.listed_operands(&lists)?
            } else {
                args.to_vec()
            };
            return match operands.as_slice() {
                [] => Ok(Some(Value::seq(Vec::new()))),
                [only] => {
                    let elements = self.listed_operands(&deitemize_flat_operand(only))?;
                    Ok(Some(Value::seq(elements)))
                }
                _ => self
                    .meta_op_value(meta, Symbol::intern(inner), operands)
                    .map(Some),
            };
        }
        if let [left, right] = args {
            return match op {
                // A user's `infix:<X>` that calls the core one must not come
                // back to itself.
                "X" | "Z" if !core_only => {
                    let kind = list_meta_kind(op);
                    self.list_meta_value(kind, args.to_vec()).map(Some)
                }
                "o" | "∘"
                    if !(self.type_matches_value("Callable", left)
                        && self.type_matches_value("Callable", right))
                        && !self.user_infix_override("infix:<o>") =>
                {
                    Err(routine_no_match("infix:<o>", args))
                }
                _ => Ok(None),
            };
        }
        if takes_exactly_two(op) {
            return Err(RuntimeError::new(if got < 2 {
                too_few_positionals(2, Some(2), got)
            } else {
                too_many_positionals(2, 2, got)
            }));
        }
        if let Some(lone) = up_to_two(op) {
            return match args {
                [] if has_no_identity(op) => {
                    Ok(Some(crate::runtime::utils::no_zero_arg_meaning_failure(op)))
                }
                [] => Ok(None),
                [only] => self.lone_infix_operand(op, lone, only),
                _ => Err(RuntimeError::new(too_many_positionals(0, 2, got))),
            };
        }
        match (op, args) {
            ("&&" | "||" | "//" | "^^" | "xor" | "but", [only]) => Ok(Some(only.clone())),
            ("o" | "∘", [_, _, _, ..]) => Err(RuntimeError::new(too_many_positionals(0, 2, got))),
            ("o" | "∘", [only]) if !self.type_matches_value("Callable", only) => {
                Err(routine_no_match("infix:<o>", args))
            }
            ("~", [only]) if !Self::is_buffer(only) => {
                // The lone operand is the list, itemized or not.
                if self.type_matches_value("Iterable", only) {
                    let elements = self.listed_operands(&deitemize_flat_operand(only))?;
                    return self.joined_operands(&elements);
                }
                self.lone_infix_operand(op, LoneOperand::Text, only)
            }
            ("~", [_, _, _, ..]) if !args.iter().any(Self::is_buffer) => self.joined_operands(args),
            ("|" | "&" | "^", _) => {
                let kind = match op {
                    "|" => JunctionKind::Any,
                    "&" => JunctionKind::All,
                    _ => JunctionKind::One,
                };
                let states = self.one_arg_rule_list(args)?;
                Ok(Some(Value::junction(kind, self.listed_operands(&states)?)))
            }
            ("X" | "Z", [_, ..]) => {
                // The routine's `+lol`: a lone list is the list of operands.
                let lists = self.one_arg_rule_list(args)?;
                let lists = self.listed_operands(&lists)?;
                self.list_meta_value(list_meta_kind(op), lists).map(Some)
            }
            ("..." | "^...", [only]) => {
                let mut elements = self.listed_operands(&deitemize_flat_operand(only))?;
                if op == "^..." && !elements.is_empty() {
                    elements.remove(0);
                }
                Ok(Some(Value::seq(elements)))
            }
            // A lone operand has nothing between its two excluded ends.
            ("^...^", [_]) => Ok(Some(Value::seq(Vec::new()))),
            _ => Ok(None),
        }
    }

    /// The operands the `+values` slurpy of a list-taking core infix (`max`,
    /// `minmax`, `andthen`) reads out of `args`.
    // Cost: O(n), n = arguments, or elements of a lone iterable.
    pub(super) fn slurped_infix_operands(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        // The topicalizing three take `+a` and read a lone itemized list too.
        if let [only] = args
            && matches!(op, "andthen" | "orelse" | "notandthen")
            && self.type_matches_value("Iterable", only)
        {
            return self.listed_operands(&deitemize_flat_operand(only));
        }
        let list = self.one_arg_rule_list(args)?;
        self.listed_operands(&list)
    }

    // Cost: O(n), n = elements; a deferred list runs its source.
    fn listed_operands(&mut self, list: &Value) -> Result<Vec<Value>, RuntimeError> {
        self.reify_gather_seq(list)?;
        self.reify_map_grep_seq(list)?;
        Ok(crate::runtime::value_to_list(list))
    }

    // Cost: O(1).
    fn is_buffer(value: &Value) -> bool {
        matches!(value.view(), ValueView::Instance { class_name, .. }
            if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()))
    }

    /// `infix:<~>(*@args)`: the operands, flattened, joined.
    // Cost: O(n) plus the elements' `Str`, n = flattened elements.
    fn joined_operands(&mut self, args: &[Value]) -> Result<Option<Value>, RuntimeError> {
        let flat = self.call_method_with_values(Value::array(args.to_vec()), "flat", vec![])?;
        self.call_method_with_values(flat, "join", vec![]).map(Some)
    }

    /// The `(\a)` candidate of `op` applied to `only`; `None` leaves an operand
    /// whose number is itself to the caller.
    // Cost: O(1) plus the coercion method.
    fn lone_infix_operand(
        &mut self,
        op: &str,
        lone: LoneOperand,
        only: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let coercion = match lone {
            LoneOperand::Itself => return Ok(Some(only.clone())),
            LoneOperand::Truth => return Ok(Some(Value::truth(self.eval_truthy_result(only)?))),
            LoneOperand::True => {
                // A Junction autothreads: one answer per eigenstate.
                return Ok(Some(match only.view() {
                    ValueView::Junction { kind, values } => {
                        Value::junction(kind, vec![Value::TRUE; values.len()])
                    }
                    _ => Value::TRUE,
                }));
            }
            LoneOperand::Text => "Str",
            LoneOperand::Number => match only.view() {
                ValueView::Hash(_)
                | ValueView::Seq(_)
                | ValueView::Slip(_)
                | ValueView::LazyList(_)
                | ValueView::Instance { .. }
                | ValueView::Bool(_)
                | ValueView::Junction { .. } => "Numeric",
                _ if only.is_range() => "Numeric",
                _ => return Ok(None),
            },
        };
        if let ValueView::Junction { kind, values } = only.view() {
            let states = values
                .iter()
                .map(|state| self.call_infix_routine(op, std::slice::from_ref(state)))
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(Some(Value::junction(kind, states)));
        }
        self.call_method_with_values(only.clone(), coercion, vec![])
            .map(Some)
    }
}
