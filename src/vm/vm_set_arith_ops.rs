//! Set comparison ops (subset/superset) and junction ops -- split from
//! `vm_set_ops` (§7-8). The binary set operators live in
//! `runtime::utils::set_algebra`.
use super::vm_set_ops::refuse_lazy_sets;
use super::vm_undefined_operands::refuse_mu_operand;
use super::*;

impl Interpreter {
    /// The four subset/superset opcodes. Rakudo declares these operators
    /// over `Any`, so a Junction operand autothreads (all/none before
    /// any/one, as for `∈`), rather than being coerced into a one-element Set:
    /// `none(@a) ⊆ any(@b)` is a Junction of per-pair answers.
    ///
    /// A user `multi infix:<(<)>` (or its Texas/Unicode twin) is asked first with
    /// the operands as written, as for the binary set operators.
    // Cost: O(e1 + e2) per threaded pair, e = elements of each operand.
    fn exec_set_compare_op(
        &mut self,
        names: [&str; 2],
        f: fn(&mut Interpreter, Value, Value) -> Result<Value, RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_set_operands_unwalked()?;
        for name in names {
            if let Some(result) = self.try_user_infix(name, &left, &right)? {
                self.stack.push(result);
                return Ok(());
            }
        }
        let op = names[0].trim_start_matches("infix:<").strip_suffix('>');
        refuse_mu_operand(op.unwrap_or(names[0]), &left, &right)?;
        refuse_lazy_sets(&left, &right)?;
        let (left, right) = self.walk_set_operands(None, left, right)?;
        let result = self.eval_binary_with_junctions(left, right, f)?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_set_subset_op(&mut self) -> Result<(), RuntimeError> {
        self.exec_set_compare_op(["infix:<(<=)>", "infix:<⊆>"], |_, l, r| {
            Ok(Value::truth(crate::vm::vm_set_ops::quant_hash_subset(
                &l, &r,
            )))
        })
    }

    pub(super) fn exec_set_superset_op(&mut self) -> Result<(), RuntimeError> {
        self.exec_set_compare_op(["infix:<(>=)>", "infix:<⊇>"], |_, l, r| {
            Ok(Value::truth(crate::vm::vm_set_ops::quant_hash_subset(
                &r, &l,
            )))
        })
    }

    pub(super) fn exec_set_strict_subset_op(&mut self) -> Result<(), RuntimeError> {
        self.exec_set_compare_op(["infix:<(<)>", "infix:<⊂>"], |_, l, r| {
            Ok(Value::truth(
                crate::vm::vm_set_ops::quant_hash_strict_subset(&l, &r),
            ))
        })
    }

    pub(super) fn exec_set_strict_superset_op(&mut self) -> Result<(), RuntimeError> {
        self.exec_set_compare_op(["infix:<(>)>", "infix:<⊃>"], |_, l, r| {
            Ok(Value::truth(
                crate::vm::vm_set_ops::quant_hash_strict_subset(&r, &l),
            ))
        })
    }

    pub(super) fn exec_junction_any_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        self.stack
            .push(runtime::merge_junction(JunctionKind::Any, left, right));
    }

    pub(super) fn exec_junction_all_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        self.stack
            .push(runtime::merge_junction(JunctionKind::All, left, right));
    }

    pub(super) fn exec_junction_one_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        self.stack
            .push(runtime::merge_junction(JunctionKind::One, left, right));
    }

    /// Execute a multi-operand junction opcode. Pops `count` values from
    /// the stack. If a user-defined infix operator exists in scope, calls
    /// it once with all operands (list-associative). Otherwise builds the
    /// junction from all values.
    pub(super) fn exec_junction_n_op(
        &mut self,
        count: u32,
        kind: JunctionKind,
        infix_name: &str,
    ) -> Result<(), RuntimeError> {
        let n = count as usize;
        let mut values: Vec<Value> = Vec::with_capacity(n);
        for _ in 0..n {
            values.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        values.reverse();

        // Check for user-defined override
        if let Some(def) = loan_env!(self, resolve_function_with_types(infix_name, &values))
            .ok()
            .flatten()
        {
            let empty_fns = CompiledFns::default();
            let result = self.compile_and_call_function_def(&def, values.clone(), &empty_fns)?;
            self.stack.push(result);
            return Ok(());
        }

        // No user override: build junction from all values
        let result = Value::junction(kind, runtime::junction_operands(values));
        self.stack.push(result);
        Ok(())
    }
}
