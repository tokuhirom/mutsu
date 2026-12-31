//! Element-wise assignment (`»+=»`, `X+=`, `Z=`) into a left side that is not a
//! plain variable: see `OpCode::AssignTargets` (#23204).

use super::*;
use crate::opcode::ThroughSource;
use crate::symbol::Symbol;

impl Compiler {
    /// Whether a hyper assignment stores its result into a slice of a variable
    /// that may hold no element containers to store through: an undefined
    /// scalar the store makes a hash (`my $h; $h<a b> »=» 7`), or a `SetHash`.
    // Cost: O(1).
    pub(super) fn is_named_assign_target(left: &Expr) -> bool {
        match left {
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => {
                matches!(target.as_ref(), Expr::Var(_) | Expr::HashVar(_))
                    && (*is_positional || !matches!(index.as_ref(), Expr::Whatever))
                    // One element is no slice: `%w<k> »+=» 1` writes into the
                    // array the element holds.
                    && !matches!(index.as_ref(), Expr::Literal(_) | Expr::Var(_))
            }
            _ => false,
        }
    }

    /// Compile `left` as the containers it denotes, the way the operand of
    /// `return-rw` is: a subscript yields the element containers, an `is rw`
    /// accessor the attribute's.
    // Cost: O(n), n = size of `left`.
    pub(super) fn compile_assign_targets(&mut self, left: &Expr, hyper: bool) {
        // `%h{*}` denotes the containers of all the values, as `%h.values` does.
        let values;
        let mut left = left;
        if let Expr::Index {
            target,
            index,
            is_positional: false,
            ..
        } = left
            && matches!(index.as_ref(), Expr::Whatever)
        {
            values = Expr::MethodCall {
                target: target.clone(),
                name: Symbol::intern("values"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            left = &values;
        }
        // `@a»[0] »+=» 1`: the elements the subscripts name.
        let cells = matches!(left, Expr::HyperMethodCall { .. })
            .then(|| self.core_list_cells(left, super::list_item_cells::containers_source))
            .flatten();
        let left = cells.as_ref().unwrap_or(left);
        let elems_only = std::mem::replace(&mut self.rw_tail_elems_only, false);
        let block = std::mem::replace(&mut self.rw_tail_block, false);
        self.compile_return_rw_arg(left);
        self.rw_tail_elems_only = elems_only;
        self.rw_tail_block = block;
        self.code.emit(OpCode::AssignTargets { hyper });
    }

    /// `LEFT meta[&op] RIGHT`, a metaoperator over a routine used as an infix.
    /// Under `X` or `Z` an assignment (`$x X[&op]= 1, 2`) goes through the
    /// containers of its targets, which the operand's value does not hold.
    // Cost: O(n), n = size of the operands.
    pub(super) fn compile_routine_meta_op(
        &mut self,
        meta: &str,
        infix: crate::rakuast::function_meta::RoutineInfix,
        left: &Expr,
        right: &Expr,
    ) {
        use crate::rakuast::function_meta::{apply, declared_routine, list_routine, pair_callable};
        let metas = format!("{meta}{}", infix.metas);
        // `$a R[&($f)] $b` is a call of `$f`, whose arguments the operands are
        // as written. The routine is evaluated between them, which a call
        // cannot do when both the first operand and the routine have effects.
        if metas.bytes().all(|b| b == b'R')
            && let Some((term, operand)) = declared_routine(&format!("&{}", infix.name), right)
            && (Self::effect_free_read(left) || Self::effect_free_read(term))
        {
            return self.compile_expr(&apply(
                &metas,
                term,
                infix.assigns,
                left.clone(),
                operand.clone(),
            ));
        }
        let routine = Expr::CodeVar(infix.name.to_string());
        let reversed = metas.len() - metas.trim_start_matches('R').len();
        let mut rest = metas[reversed..].chars();
        let Some(list) = rest.next().filter(|_| infix.assigns) else {
            return self.compile_expr(&apply(
                &metas,
                &routine,
                infix.assigns,
                left.clone(),
                right.clone(),
            ));
        };
        let (first, second) = if reversed % 2 == 1 {
            (right, left)
        } else {
            (left, right)
        };
        // Each further `R` swaps the operands the routine gets.
        let second_assigned = rest.as_str().matches('R').count() % 2 == 1;
        for (operand, assigned) in [(first, !second_assigned), (second, second_assigned)] {
            if assigned {
                self.compile_assign_targets(operand, false);
            } else {
                self.compile_expr(operand);
            }
            self.code.emit(OpCode::ContainerizePair);
        }
        let with = self.code.add_constant(Value::str("with".to_string()));
        self.code.emit(OpCode::LoadConst(with));
        self.compile_expr(&pair_callable(rest.as_str(), &routine, true));
        self.code.emit(OpCode::MakeNamedArg {
            readonly: false,
            lazy: false,
        });
        let name_idx = self
            .code
            .add_constant(Value::str(list_routine(list).to_string()));
        self.code.emit(OpCode::CallFunc {
            name_idx,
            arity: 3,
            arg_sources_idx: None,
            literal_native_args: 0,
            static_arg_types: crate::opcode::StaticArgTypes::NONE,
        });
    }

    /// `target».=method`: each element is assigned its own result, in its own
    /// container, so every holder of `$a`'s array sees `$a».=succ`. `call` is
    /// the hyper method call on `target`.
    // Cost: O(n), n = size of `call`.
    pub(super) fn compile_hyper_method_assign(&mut self, target: &Expr, call: &Expr) {
        if let Expr::Var(name) = target
            && name != "_"
            && Self::is_plain_lexical_name(name)
        {
            let name_idx = self.variable_name_constant(name);
            self.code.emit(OpCode::CheckReadOnlyModify(name_idx));
        }
        self.compile_assign_targets(target, true);
        self.compile_expr(call);
        let Expr::HyperMethodCall { name, .. } = call else {
            return;
        };
        self.code
            .emit(OpCode::AssignThroughTargets(ThroughSource::HyperMethod(
                *name,
            )));
    }

    /// `LEFT »OP=» RIGHT` through the containers of `left`; `base_op` is the
    /// operator without its `=` (`=` itself for `»=»`).
    // Cost: O(n), n = size of the operands.
    pub(super) fn compile_hyper_assign_through(
        &mut self,
        base_op: &str,
        left: &Expr,
        right: &Expr,
        dwim_left: bool,
        dwim_right: bool,
    ) {
        let op = Symbol::intern(base_op);
        self.compile_assign_targets(left, true);
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::DerefContainer);
        self.compile_expr(right);
        if !dwim_left || dwim_right {
            self.keep_operand_cell(right);
            // `@a »/=» @a[0]`: the steps after the first divide by the new
            // element.
            self.mark_trailing_index_as_invocant_ref(right.peel_parens(), false, false, true);
        }
        // Only a right side that sets the length can be the longer one.
        // Its cycled steps apply the operator again, so keep the right side.
        let cycled_right = (dwim_left && !dwim_right).then(|| {
            let name = format!("__mutsu_tmp_hyper_rhs_{}", self.code.constants.len());
            let idx = self.variable_name_constant(&name);
            self.code.emit(OpCode::Dup);
            self.emit_store_by_name(idx);
            idx
        });
        self.emit_lex_import_meta(op);
        if base_op != "=" {
            self.code.note_compound_op(self.code.ops.len());
        }
        self.emit_hyper_base_op(base_op, dwim_left, dwim_right);
        self.note_hyper_operands(left, right);
        let source = match cycled_right {
            Some(idx) => {
                self.emit_read_by_name(idx);
                ThroughSource::Cycled(op)
            }
            None => ThroughSource::Hyper,
        };
        self.code.emit(OpCode::AssignThroughTargets(source));
    }
}
