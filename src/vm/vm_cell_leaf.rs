//! Calls of small closure bodies over captured scalars, without a frame
//! ([`crate::opcode::cell_leaf`]): `{ $n++ }`, `{ $sum += $_ }`, `{ $_ + $k }`.
//!
//! The light closure call gives such a body an env tier, because it stores by
//! name: some 9,000 instructions around an addition. Here the variables are
//! the cells the closure captured, asked what the by-name store would ask of
//! them. The run reads them, keeps what the body assigns aside, and writes
//! the cells at the very end; until then whatever is not plain arithmetic
//! gives up with nothing changed, and the call goes on as it would have.
//!
//! With other threads running, a body that writes one variable stores its
//! result only over the value it started from, and one that writes several
//! takes the ordinary call.

use super::vm_cell_scalar_store::is_inert_cell_payload;
use super::*;
use crate::light_closure_shape::LightClosureShape;
use crate::opcode::cell_leaf::{
    CellLeaf, CellLeafCmp, CellLeafOp, CellLeafVar, MAX_CELL_LEAF_CELLS,
};
use crate::opcode::int_leaf::{self, IntLeafOp, MAX_INT_LEAF_PARAMS};

type Cell = crate::gc::Gc<crate::value::ContainerCell>;

/// The deepest the stack of a run may grow.
const DEPTH: usize = 6;

/// A variable of the running body.
#[derive(Default)]
struct Var {
    /// Its cell; `None` for one captured by value or declared by the body.
    cell: Option<Cell>,
    /// What it held when the body first read it.
    seen: Option<Value>,
    /// What the body has assigned to it.
    assigned: Option<Value>,
}

impl Var {
    /// The variable's value, as far as the body can tell.
    // Cost: O(1).
    fn read(&mut self) -> Option<Value> {
        if let Some(value) = &self.assigned {
            return Some(value.clone());
        }
        if self.seen.is_none() {
            self.seen = self.cell.as_ref().map(|cell| cell.load());
        }
        self.seen.clone().filter(is_inert_cell_payload)
    }
}

/// What a run answered.
pub(super) struct LeafAnswer {
    pub(super) value: Value,
    /// The run ended in the container of the topic. Another run of the same
    /// body may take the branch that computes a value.
    topic: bool,
}

/// The operand stack of a run.
struct Operands {
    values: [Value; DEPTH],
    top: usize,
}

impl Operands {
    // Cost: O(1).
    fn push(&mut self, value: Value) -> Option<()> {
        *self.values.get_mut(self.top)? = value;
        self.top += 1;
        Some(())
    }

    // Cost: O(1).
    fn pop(&mut self) -> Option<Value> {
        self.top = self.top.checked_sub(1)?;
        Some(std::mem::replace(
            self.values.get_mut(self.top)?,
            Value::NIL,
        ))
    }
}

/// `a op b` of two `Int`s within the machine range, or of two numbers of which
/// one is a `Num`.
// Cost: O(1).
fn arith(op: IntLeafOp, a: &Value, b: &Value) -> Option<Value> {
    if let (Some(a), Some(b)) = (a.as_int(), b.as_int()) {
        return int_leaf::apply(op, a, b).map(Value::int);
    }
    let (a, b) = (number(a)?, number(b)?);
    Some(Value::num(match op {
        IntLeafOp::Add => a + b,
        IntLeafOp::Sub => a - b,
        IntLeafOp::Mul => a * b,
        _ => return None,
    }))
}

/// An `Int` or a `Num` as a `Num`.
// Cost: O(1).
fn number(value: &Value) -> Option<f64> {
    value.as_num().or_else(|| value.as_int().map(|n| n as f64))
}

/// Whether `a` and `b`, two `Int`s or two `Num`s, compare so.
// Cost: O(1).
fn compare(cmp: CellLeafCmp, a: &Value, b: &Value) -> Option<bool> {
    fn holds<T: PartialOrd>(cmp: CellLeafCmp, a: T, b: T) -> bool {
        match cmp {
            CellLeafCmp::Eq => a == b,
            CellLeafCmp::Ne => a != b,
            CellLeafCmp::Lt => a < b,
            CellLeafCmp::Le => a <= b,
            CellLeafCmp::Gt => a > b,
            CellLeafCmp::Ge => a >= b,
        }
    }
    match (a.as_int(), b.as_int()) {
        (Some(a), Some(b)) => Some(holds(cmp, a, b)),
        _ => Some(holds(cmp, a.as_num()?, b.as_num()?)),
    }
}

/// Whether no two of `vars` name one container, as `$p` and `$q` do after
/// `f($z, $z)` with `is rw` parameters or two `:=` to one element. Each
/// variable has its own copy during a run, so a store to one would not reach
/// the other.
// Cost: O(v^2) pointer comparisons, v = the variables (at most
// `MAX_CELL_LEAF_CELLS`).
fn are_apart(vars: &[Var]) -> bool {
    vars.len() < 2
        || vars.iter().enumerate().all(|(n, var)| {
            let Some(cell) = &var.cell else {
                return true;
            };
            // A cell that holds another cell stands for that one.
            cell.lock()
                .unwrap_or_else(|e| e.into_inner())
                .is_plain_scalar_store_slot()
                && !vars[..n].iter().any(|other| {
                    other
                        .cell
                        .as_ref()
                        .is_some_and(|other| crate::gc::Gc::ptr_eq(cell, other))
                })
        })
}

/// Run `leaf` over `args` and `vars`: what the body answers. Only `vars` changes.
// Cost: O(n), n = ops of the leaf.
fn run(leaf: &CellLeaf, cc: &CompiledCode, args: &[Value], vars: &mut [Var]) -> Option<LeafAnswer> {
    let mut topic = false;
    let mut stack = Operands {
        values: [const { Value::NIL }; DEPTH],
        top: 0,
    };
    let mut at = 0usize;
    while let Some(op) = leaf.ops.get(at) {
        at += 1;
        match *op {
            CellLeafOp::Nop => {}
            CellLeafOp::Param(n) => stack.push(args.get(usize::from(n))?.clone())?,
            CellLeafOp::AnswerParam(n) => {
                let value = args.get(usize::from(n))?.clone();
                stack.push(Interpreter::readonly_param_cell(value))?;
            }
            CellLeafOp::Const(i) => stack.push(cc.constants.get(i as usize)?.clone())?,
            CellLeafOp::Bool(b) => stack.push(Value::truth(b))?,
            CellLeafOp::Cell(n) => {
                let value = vars.get_mut(usize::from(n))?.read()?;
                stack.push(value)?;
            }
            CellLeafOp::Arith(op) => {
                let (b, a) = (stack.pop()?, stack.pop()?);
                stack.push(arith(op, &a, &b)?)?;
            }
            CellLeafOp::Compare(cmp) => {
                let (b, a) = (stack.pop()?, stack.pop()?);
                stack.push(Value::truth(compare(cmp, &a, &b)?))?;
            }
            CellLeafOp::DivisibleBy { negated } => {
                let (b, a) = (stack.pop()?.as_int()?, stack.pop()?.as_int()?);
                stack.push(Value::truth((a.checked_rem(b)? == 0) != negated))?;
            }
            CellLeafOp::Step {
                cell,
                increment,
                prefix,
            } => {
                let var = vars.get_mut(usize::from(cell))?;
                let old = var.read()?;
                let by = Value::int(if increment { 1 } else { -1 });
                let new = arith(IntLeafOp::Add, &old, &by)?;
                var.assigned = Some(new.clone());
                stack.push(if prefix { new } else { old })?;
            }
            CellLeafOp::Update { cell, op } => {
                let operand = stack.pop()?;
                let var = vars.get_mut(usize::from(cell))?;
                let new = arith(op, &var.read()?, &operand)?;
                var.assigned = Some(new.clone());
                stack.push(new)?;
            }
            CellLeafOp::Store(n) => {
                let value = stack.pop().filter(is_inert_cell_payload)?;
                vars.get_mut(usize::from(n))?.assigned = Some(value);
            }
            CellLeafOp::Drop => {
                // An object may have a `sink` of its own.
                if !stack.pop()?.is_inert_scalar_store_payload() {
                    return None;
                }
            }
            CellLeafOp::JumpIfFalse(target) => {
                let condition = stack.pop()?;
                let holds = match condition.as_bool() {
                    Some(holds) => holds,
                    None => condition.as_int()? != 0,
                };
                if !holds {
                    at = target as usize;
                }
            }
            CellLeafOp::Jump(target) => at = target as usize,
            CellLeafOp::AnswerCell(n) => {
                let var = vars.get_mut(usize::from(n))?;
                if !var.read()?.is_inert_scalar_store_payload() {
                    return None;
                }
                stack.push(Value::container_ref(var.cell.clone()?))?;
            }
            CellLeafOp::AnswerOwn { cell, name_idx } => {
                let value = vars.get_mut(usize::from(cell))?.read()?;
                if !value.is_inert_scalar_store_payload() {
                    return None;
                }
                let held = value.into_container_ref();
                if let ValueView::ContainerRef(cell) = held.view() {
                    cell.mark_declared_untyped();
                }
                let name = crate::vm::vm_value_helpers::const_str(cc, name_idx);
                crate::value::name_container_cell(&held, name);
                stack.push(held)?;
            }
            CellLeafOp::AnswerTopic => {
                topic = true;
                stack.push(args.first()?.clone())?;
            }
        }
    }
    let value = stack.pop()?;
    (stack.top == 0).then_some(LeafAnswer { value, topic })
}

impl Interpreter {
    /// The light call of closure `data` (code `cc` of shape `shape`) on `args`
    /// as its cell leaf. `in_loop`: the argument is an element of the loop that
    /// calls, whose container the loop's caller can name (`cell_leaf_item`).
    /// `None`: nothing changed, and the caller goes on with the call.
    // Cost: O(a + n + v), a = arguments, n = leaf ops, v = the captured
    // variables it names; one compile a chunk.
    #[inline(never)]
    pub(super) fn try_cell_leaf(
        &self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        (args, in_loop): (&[Value], bool),
    ) -> Option<LeafAnswer> {
        let leaf = cc
            .jit
            .leaf
            .cell
            .get_or_init(|| {
                let names_args = shape.params == 0
                    || shape.topic_param
                    || super::vm_int_leaf::names_ints(data, cc);
                if shape.routine || !names_args || shape.params as usize > MAX_INT_LEAF_PARAMS {
                    return None;
                }
                CellLeaf::of(cc, |slot| shape.arg_of_slot(slot)).map(Box::new)
            })
            .as_deref()?;
        if !leaf.is_live() {
            return None;
        }
        let answer = self.run_cell_leaf(leaf, data, cc, shape, (args, in_loop));
        leaf.note_run(answer.is_some());
        answer
    }

    /// Run `leaf` as [`Self::try_cell_leaf`] says.
    // Cost: O(a + n + v), as there.
    fn run_cell_leaf(
        &self,
        leaf: &CellLeaf,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        (args, in_loop): (&[Value], bool),
    ) -> Option<LeafAnswer> {
        if (leaf.answers_topic && !in_loop)
            || args.len() != shape.params as usize
            || (shape.bare && !data.is_bare_block)
            || !super::vm_int_leaf::leaves_enabled()
            || !self.mark_ctx.store_flags_clear()
            || (crate::local_read_names::any()
                && cc
                    .locals
                    .iter()
                    .any(|name| crate::local_read_names::possible(name)))
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
            || data
                .env
                .get_sym(crate::symbol::well_known::return_type())
                .is_some()
        {
            return None;
        }
        // An untyped parameter takes any scalar; another one is known to take
        // an `Int`.
        let takes_any = shape.topic_param || {
            let syms = data.param_name_syms();
            syms.light_bindable
                || matches!(
                    syms.light_call_legacy,
                    Some(crate::value::LightCallLegacy::Placeholders)
                )
        };
        let mut params = [const { Value::NIL }; MAX_INT_LEAF_PARAMS];
        for (param, arg) in params.iter_mut().zip(args) {
            let value = super::vm_call_light::arg_binding_value(arg).deref_container();
            if value.as_int().is_none() && !(takes_any && is_inert_cell_payload(&value)) {
                return None;
            }
            *param = value;
        }
        let mut vars: [Var; MAX_CELL_LEAF_CELLS] = Default::default();
        for (var, of) in vars.iter_mut().zip(&leaf.vars) {
            *var = self.cell_leaf_var(data, cc, shape, of)?;
        }
        if leaf.vars.iter().any(|of| of.written) && !are_apart(&vars[..leaf.vars.len()]) {
            return None;
        }
        let answer = run(leaf, cc, &params[..args.len()], &mut vars)?;
        if !self.commit_cell_leaf(&leaf.vars, &vars) {
            return None;
        }
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        Some(answer)
    }

    /// The value of a built-in's call of `callee` on `args` as its cell leaf,
    /// behind the checks the light value call makes (`call_closure_light_at`).
    /// The built-in takes no container, so a body may end in its topic
    /// (`@a.max({ $n++; $_ })`).
    // Cost: as `try_cell_leaf`.
    pub(super) fn try_cell_leaf_value(&self, callee: &Value, args: &[Value]) -> Option<Value> {
        let ValueView::Sub(data) = callee.view() else {
            return None;
        };
        let (data, cc) = super::vm_closure_light_call::light_closure_of(&data, args)?;
        if matches!(cc.jit.leaf.cell.get(), Some(None))
            || self.dispatch.wrap_skip_once.is_some()
            || self.in_lvalue_assignment
            || data.is_decl_expr_thunk
            || self.has_wrap_chain(&data)
            || data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            || Self::sub_multi_method_dispatcher_name(&data).is_some()
        {
            return None;
        }
        let shape = cc.light_closure_shape.get()?.as_ref()?;
        self.try_cell_leaf(&data, &cc, shape, (args, true))
            .map(|answer| answer.value.deref_container())
    }

    /// The captured variable `of` of closure `data`, when nothing but its cell
    /// (or, if the body only reads it, its value) can answer for the name.
    // Cost: O(c + r), c = binding cells chained in front of the variable, r =
    // the closure's readonly record.
    fn cell_leaf_var(
        &self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        of: &CellLeafVar,
    ) -> Option<Var> {
        let held = data.env.get_sym(of.sym)?;
        let name = crate::vm::vm_value_helpers::const_str(cc, of.name_idx);
        if !self.captured_name_is_plain_but_for_type(name, of.sym) {
            return None;
        }
        // The body reads the variable from the upvalue array: it must be the
        // same one (a module's `my $z` beside the main file's).
        if let Some(index) = of.upvalue {
            match data.upvalues.get(index as usize)? {
                Some(captured) if captured.same_binding(held) => {}
                // One nothing seems to write is captured by value.
                None if !of.written && !cc.declared_in_routine => {
                    return self
                        .unrecorded_capture(data, cc, shape, of.sym)
                        .filter(is_inert_cell_payload)
                        .map(|value| Var {
                            seen: Some(value),
                            ..Var::default()
                        });
                }
                _ => return None,
            }
        }
        let ValueView::ContainerRef(cell) = held.view() else {
            return (!of.written && is_inert_cell_payload(held)).then(|| Var {
                seen: Some(held.clone()),
                ..Var::default()
            });
        };
        if held.container_ref_is_itemized()
            || cell.readonly_kind().is_some()
            || self.lexicals.readonly_kind_sym(of.sym).is_some()
            || data.captured_readonly.as_ref().is_some_and(|record| {
                record.marks.iter().any(|(sym, _)| *sym == of.sym)
                    || record.bound_reads.iter().any(|(sym, _)| *sym == of.sym)
            })
            || (crate::value::readonly_binding_cells_possible()
                && matches!(
                    super::vm_check_read_only_binding::binding_chain_decision(held.clone()),
                    Some(super::vm_check_read_only::FreeVarBinding::Readonly(..))
                ))
            || (cell.may_have_side_edges()
                && (crate::value::cell_descriptor_hook::is_hooked(&cell)
                    || crate::value::quanthash_weight_ref(&cell).is_some()))
        {
            return None;
        }
        Some(Var {
            cell: Some(cell.clone()),
            ..Var::default()
        })
    }

    /// Write what the body assigned. `false`, with nothing written, when a
    /// variable does not take its value as it is, or another thread may have
    /// changed one meanwhile.
    // Cost: O(v), v = the variables.
    fn commit_cell_leaf(&self, of: &[CellLeafVar], vars: &[Var]) -> bool {
        let written = || {
            of.iter()
                .zip(vars)
                .filter_map(|(of, var)| Some((of, var, var.cell.as_ref()?, var.assigned.as_ref()?)))
        };
        let threads = self.threads.shared_vars_active
            || crate::value::container_lock::multi_mutator_threads_live();
        if threads && written().count() > 1 {
            return false;
        }
        let taken = written().all(|(of, _, cell, value)| {
            match crate::value::lookup_cell_constraint_unless_trivial(cell) {
                Some(declared) => {
                    self.types.subsets_keep_core_names()
                        && super::vm_set_upvalue::is_exactly_of(&declared, value)
                }
                // The type of the name is another variable's, or unknown.
                None => !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(of.sym),
            }
        });
        if !taken
            || !written().all(|(_, _, cell, _)| {
                cell.lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .is_plain_scalar_store_slot()
            })
        {
            return false;
        }
        for (_, var, cell, value) in written() {
            let mut held = cell.lock().unwrap_or_else(|e| e.into_inner());
            if threads
                && (!held.is_plain_scalar_store_slot()
                    || var
                        .seen
                        .as_ref()
                        .is_some_and(|seen| seen.nanbox_bits() != held.nanbox_bits()))
            {
                return false;
            }
            let old = std::mem::replace(&mut *held, value.clone());
            drop(held);
            drop(old);
        }
        true
    }

    /// What a loop gets of the `answer` a cell leaf gave for its element: the
    /// element's container when the run ended in the topic.
    // Cost: O(1).
    pub(super) fn cell_leaf_item(&mut self, cc: &CompiledCode, answer: LeafAnswer) -> Value {
        let LeafAnswer { value, topic } = answer;
        if topic && self.topic_is_bound_element(cc) {
            return self.promote_topic_element(value.clone()).unwrap_or(value);
        }
        value
    }
}
