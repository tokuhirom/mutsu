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
        // An object of an `Array` or `Hash` subclass keeps its own mark.
        ValueView::Scalar(inner) if inner.is_iterable_instance() => {
            vec![inner.clone().with_instance_itemized(true)]
        }
        _ => crate::runtime::value_to_list(v),
    }
}

/// Whether the core routine `name` takes its arguments as the columns of a
/// table.
// Cost: O(1).
pub(super) fn reads_columns(name: &str) -> bool {
    matches!(name, "zip" | "cross" | "roundrobin")
}

/// Whether `value` is the container of one item: a Scalar's, not the cell that
/// shares an `@` or `%` variable.
// Cost: O(1).
pub(crate) fn holds_an_item(value: &Value) -> bool {
    value.is_container_ref()
        && match value.deref_container().view() {
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Hash(..) => value.deref_container().hash_is_itemized(),
            _ => true,
        }
}

impl Interpreter {
    /// Whether the `$` variable `name_idx` was bound to something that is not a
    /// Scalar (`my $x := (1, 2)`), so it reads as that and not as one item.
    // Cost: O(1): one slot read or one env probe.
    pub(super) fn variable_has_no_container(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> bool {
        self.itemize_var_reads_bound_decont(code, name_idx, slot) || {
            // A process-level dynamic bound with `PROCESS::<$X> := v`
            // has no container, from whichever frame it is read.
            let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
            name.trim_start_matches('$').starts_with('*') && self.scalar_name_has_no_container(name)
        }
    }

    /// [`Self::variable_has_no_container`] for the variable `name` of a
    /// reference, whose slot is `slot` when it is a local.
    // Cost: O(1): one slot read or one env probe.
    pub(super) fn varref_has_no_container(&self, name: Symbol, slot: Option<u32>) -> bool {
        match slot.and_then(|slot| self.locals.get(slot as usize)) {
            Some(holder) => Self::binding_reads_bound_decont(holder),
            None => self
                .env()
                .get(name.as_str())
                .is_some_and(Self::binding_reads_bound_decont),
        }
    }

    /// The Array, List or Hash in `held` when the reference to `name` that
    /// carried it is a term bound to it: given `@a`, the term `h` is the Array
    /// itself, no item. The term's alias record names `@a`, which would be
    /// taken for a variable to box.
    // Cost: as `varref_has_no_container`; O(1) for a variable with a sigil.
    pub(super) fn aggregate_of_term(
        &self,
        name: Symbol,
        slot: Option<u32>,
        held: &Value,
    ) -> Option<Value> {
        let is_term = name
            .as_str()
            .starts_with(crate::runtime::term_names::TERM_PREFIX);
        if !is_term || !self.varref_has_no_container(name, slot) {
            return None;
        }
        let held = held.deref_container();
        matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_)).then_some(held)
    }

    /// [`OpCode::ListInfixItem`] for `list`.
    // Cost: O(1).
    pub(super) fn list_infix_item(
        &self,
        code: &CompiledCode,
        variable: Option<u32>,
        slot: Option<u32>,
        list: Value,
    ) -> Value {
        let ValueView::Array(items, _) = list.view() else {
            return list;
        };
        // A Slip was spliced into the list, which is what the operand gives.
        let [item] = items.items() else {
            return list.clone();
        };
        let is_item = match variable {
            Some(name_idx) => !self.variable_has_no_container(code, name_idx, slot),
            None => holds_an_item(item),
        };
        // A user's `infix:<X>` or `infix:<Z>` takes the operand itself.
        if is_item
            && !self.user_infix_override("infix:<X>")
            && !self.user_infix_override("infix:<Z>")
        {
            list.clone()
        } else {
            item.deref_container()
        }
    }

    /// `raw_args` as the core routine `name` takes them: each variable
    /// reference as its value. `zip`, `cross` and `roundrobin` read a `$`
    /// variable or an element as one item, whose container the rows hold:
    /// it becomes the List of that container.
    // Cost: O(a), a = arguments.
    pub(super) fn plain_call_args(
        &mut self,
        code: &CompiledCode,
        name: Symbol,
        raw_args: Vec<Value>,
    ) -> Vec<Value> {
        let lists_items = reads_columns(name.as_str())
            && raw_args.iter().filter(|a| !a.is_any_pair_value()).count() > 1;
        raw_args
            .into_iter()
            .map(|arg| {
                lists_items
                    .then(|| self.item_column(code, &arg))
                    .flatten()
                    .unwrap_or_else(|| super::vm_call_helpers::unwrap_var_ref_arg(arg))
            })
            .collect()
    }

    /// [`Self::try_native_function`] for a call by name. The program may have
    /// declared a routine of that name somewhere, so its arguments are still
    /// tagged with their variables; unless that routine takes the call, they are
    /// handed over as [`Self::plain_call_args`] has them.
    // Cost: O(a) beyond the routine's own, a = arguments; one routine resolution
    // when an argument is tagged.
    pub(super) fn try_native_arm(
        &mut self,
        code: &CompiledCode,
        name: Symbol,
        args: &mut Vec<Value>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        if Self::args_of_core_routine(name.as_str(), args).is_some() {
            match self.fallback_answers_with_user_routine(name.as_str(), args, Some(site)) {
                Ok(true) => {}
                Ok(false) => *args = self.plain_call_args(code, name, std::mem::take(args)),
                Err(e) => return Some(Err(e)),
            }
        }
        self.try_native_function(name, args, site.literal_native_args)
    }

    /// The one-item List of [`Self::plain_call_args`], or `None` when `arg` is
    /// neither a `$` variable with a container of its own nor the container
    /// of an element.
    // Cost: O(1): one slot read or one env probe.
    fn item_column(&mut self, code: &CompiledCode, arg: &Value) -> Option<Value> {
        let Some((name, value, _)) = arg.as_varref() else {
            return holds_an_item(arg).then(|| Value::array(vec![arg.clone()]));
        };
        if name.as_str().starts_with(['@', '%', '&', '\\']) {
            return None;
        }
        let is_bound = self.varref_has_no_container(name, arg.varref_slot());
        if is_bound || matches!(value.deref_container().view(), ValueView::Slip(..)) {
            return None;
        }
        self.stack.push(arg.clone());
        self.exec_make_array_op(code, 1, false, &[]).ok()?;
        self.stack.pop()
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

    /// The columns of `zip(@a)` and `roundrobin(@a)`: the elements of `arg`,
    /// each in its container unless it was bound to a list (`@a[0] := (1, 2)`).
    /// `None` when `arg` is no Array.
    // Cost: O(e), e = elements of the Array.
    pub(crate) fn columns_of_one_array(arg: &Value) -> Option<Vec<Value>> {
        // Read before the slots are promoted, which itemizes a bound list.
        let values = match arg.view() {
            ValueView::Array(..) => crate::runtime::value_to_list(arg),
            _ => return None,
        };
        let cells = Self::zip_column_element_cells(arg)?;
        if values.len() != cells.len() {
            return Some(values);
        }
        Some(
            cells
                .into_iter()
                .zip(values)
                .map(|(cell, value)| match value.deref_container().view() {
                    ValueView::Array(_, kind) if !kind.is_itemized() => value.deref_container(),
                    _ => cell,
                })
                .collect(),
        )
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
