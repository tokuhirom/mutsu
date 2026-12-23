//! The rows of a zip (`Z`, `zip`, `[Z]`): each operand is a column, and a
//! finite column's elements move into the rows without another copy.

use super::vm_helpers_lazy_adaptor::{is_item_seq, is_unbounded_operand, pull_operand_of};
use super::*;
use crate::value::PullOperand;

/// One operand of a zip: a finite column's elements, handed out to the rows,
/// or an unbounded one that is pulled as the rows need it.
enum ZipColumn {
    Finite(std::vec::IntoIter<Value>),
    Pulled(PullOperand),
}

impl ZipColumn {
    // Cost: O(f), f = elements of a finite operand.
    fn of(v: &Value) -> Self {
        if is_unbounded_operand(v) {
            ZipColumn::Pulled(pull_operand_of(v))
        } else {
            ZipColumn::Finite(zip_operand_list(v).into_iter())
        }
    }
}

/// The elements of a finite zip operand. `Nil` in zip context is a
/// one-element list (not empty): `Nil Z+ 2` is `(2)`, Nil coercing to 0.
pub(crate) fn zip_operand_list(v: &Value) -> Vec<Value> {
    match v.view() {
        ValueView::Nil => vec![Value::NIL],
        _ if is_item_seq(v) => vec![v.clone()],
        _ => crate::runtime::value_to_list(v),
    }
}

impl Interpreter {
    /// The first `rows` rows of a zip whose shortest column is the finite one
    /// (at least one column is a plain list): finite columns are read whole,
    /// unbounded ones pulled only as far as the rows need. Fewer rows come
    /// back when a lazy column turns out shorter.
    // Cost: O(sum f_i + n * r) pulls, f_i = elements of each finite column,
    // n = columns, r = rows.
    pub(crate) fn zip_rows_bounded(
        &mut self,
        columns: &[Value],
    ) -> Result<Vec<Vec<Value>>, RuntimeError> {
        self.zip_column_rows(columns.iter().map(ZipColumn::of).collect())
    }

    /// The rows of `columns` ([`Self::zip_rows_bounded`]).
    // Cost: O(n * r) pulls and moves, n = columns, r = rows.
    fn zip_column_rows(
        &mut self,
        mut columns: Vec<ZipColumn>,
    ) -> Result<Vec<Vec<Value>>, RuntimeError> {
        let finite_len = |c: &ZipColumn| match c {
            ZipColumn::Finite(items) => Some(items.len()),
            ZipColumn::Pulled(_) => None,
        };
        let rows = columns.iter().filter_map(finite_len).min().unwrap_or(0);
        let mut out: Vec<Vec<Value>> = Vec::with_capacity(rows);
        'rows: for i in 0..rows {
            let mut row = Vec::with_capacity(columns.len());
            for column in &mut columns {
                let item = match column {
                    ZipColumn::Finite(items) => items.next(),
                    ZipColumn::Pulled(operand) => self.pull_operand(operand, i)?,
                };
                match item {
                    Some(v) => row.push(v),
                    None => break 'rows,
                }
            }
            out.push(row);
        }
        Ok(out)
    }

    /// [`Self::zip_rows_bounded`] for a plain `Z` / `zip`: an operand that is
    /// a mutable Array hands out its element containers, as Rakudo's `Z`
    /// builds each row from what the operands' iterators produce, so a row
    /// element aliases `@a[i]` (`for @a Z @b -> ($x is rw, $y) { $x = 0 }`,
    /// #21208). Other operands (a List, a Range, a lazy list) keep their values.
    // Cost: as `zip_rows_bounded`, plus O(e) to promote an Array operand's
    // e slots once (promotion is idempotent).
    pub(crate) fn zip_rows_with_element_containers(
        &mut self,
        columns: &[Value],
    ) -> Result<Vec<Vec<Value>>, RuntimeError> {
        let columns = columns
            .iter()
            .map(|c| match Self::zip_column_element_cells(c) {
                Some(cells) => ZipColumn::Finite(cells.into_iter()),
                None => ZipColumn::of(c),
            })
            .collect();
        self.zip_column_rows(columns)
    }

    /// The element containers a zip column hands out: those of a mutable,
    /// non-itemized Array. An itemized Array (`$[1, 2]`, an element of
    /// `@m`) is one item of its column, not a list of elements.
    // Cost: O(e) the first time an Array's e slots are promoted.
    pub(crate) fn zip_column_element_cells(c: &Value) -> Option<Vec<Value>> {
        match c.view() {
            ValueView::Array(_, kind) if !kind.is_itemized() => Self::array_element_cells(c),
            _ => None,
        }
    }
}
