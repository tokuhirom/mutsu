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
        // The mark of a Set in a `$` variable stays out of the row.
        ValueView::Scalar(inner) if inner.is_quanthash() => vec![inner.clone()],
        _ => crate::runtime::value_to_list(v),
    }
}

impl Interpreter {
    /// `raw_args` as the core routine `name` takes them: each variable
    /// reference as its value. `zip` reads a Set, a Bag or a Mix in a `$`
    /// variable as one item, which only the reference tells from a bare one:
    /// it is marked with a `Scalar`, as `@a = $set` marks it.
    // Cost: O(a), a = arguments.
    pub(super) fn plain_call_args(&self, name: Symbol, raw_args: &[Value]) -> Vec<Value> {
        let marks_sets = raw_args.len() > 1 && name == crate::sym!("zip");
        raw_args
            .iter()
            .map(|arg| {
                marks_sets
                    .then(|| self.item_of_set_variable(arg))
                    .flatten()
                    .unwrap_or_else(|| super::vm_call_helpers::unwrap_var_ref_arg(arg.clone()))
            })
            .collect()
    }

    /// The marked item of [`Self::plain_call_args`], or `None` when `arg` is
    /// no reference to a `$` variable that holds a Set, a Bag or a Mix in a
    /// container of its own.
    // Cost: O(1): one slot read or one env probe.
    fn item_of_set_variable(&self, arg: &Value) -> Option<Value> {
        let (name, value, slot) = arg.as_varref()?;
        let value = value.deref_container();
        if !value.is_quanthash() || name.as_str().starts_with(['@', '%', '&', '\\']) {
            return None;
        }
        let is_bound = match slot.and_then(|slot| self.locals.get(slot as usize)) {
            Some(holder) => Self::binding_reads_bound_decont(holder),
            None => self
                .env()
                .get(name.as_str())
                .is_some_and(Self::binding_reads_bound_decont),
        };
        (!is_bound).then(|| Value::scalar(value))
    }

    /// The first `rows` rows of a zip whose shortest column is the finite one
    /// (at least one column is a plain list): finite columns are read whole,
    /// unbounded ones pulled once more than there are rows. Fewer rows come
    /// back when a lazy column turns out shorter.
    // Cost: O(sum f_i + n * r) pulls, f_i = elements of each finite column,
    // n = columns, r = rows.
    pub(crate) fn zip_rows_bounded(
        &mut self,
        columns: &[Value],
    ) -> Result<Vec<Vec<Value>>, RuntimeError> {
        self.reify_zip_columns(columns)?;
        self.zip_column_rows(columns.iter().map(ZipColumn::of).collect())
    }

    /// Runs the callback of each finite column that is a still-deferred `.map`
    /// or `.grep`: [`zip_operand_list`] reads such a Seq as empty.
    // Cost: O(sum e_i) callback calls, e_i = elements of each such column.
    fn reify_zip_columns(&mut self, columns: &[Value]) -> Result<(), RuntimeError> {
        for column in columns {
            self.reify_map_grep_seq(column)?;
        }
        Ok(())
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
        let Some(rows) = columns.iter().filter_map(finite_len).min() else {
            return Ok(Vec::new());
        };
        let mut out: Vec<Vec<Value>> = Vec::with_capacity(rows);
        // The round after the last row reads every column once more, as
        // rakudo's does: an endless column is pulled `rows + 1` times.
        for i in 0..=rows {
            let mut row = Vec::with_capacity(columns.len());
            for column in &mut columns {
                row.extend(match column {
                    ZipColumn::Finite(items) => items.next(),
                    ZipColumn::Pulled(operand) => self.pull_operand(operand, i)?,
                });
            }
            if row.len() < columns.len() {
                break;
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
        self.reify_zip_columns(columns)?;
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
