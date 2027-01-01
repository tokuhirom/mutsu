//! Code-form CAS on array elements (`cas(@arr[i], &code)` /
//! `cas(@arr[d1;d2], &code)`) over the Track B celled atomic store, plus the
//! typed-constraint enforcement shared by every element-CAS write (roadmap T5:
//! the container's `of`-type must survive celling — `my Int @a` rejects a
//! wrong-typed `cas` swap with X::TypeCheck::Assignment exactly like a plain
//! element assignment, and raku checks the swap value even when the compare
//! fails).

use super::*;
use crate::runtime::shared_store::atomic_lane_str_key;

impl Interpreter {
    /// The element-type constraint a CAS write into `name`'s celled atomic
    /// store must satisfy: the declared constraint (`my Int @a` / `my Int %h`),
    /// or the element `value_type` embedded in the container node itself (a
    /// bound alias has no declared constraint on its own name).
    pub(super) fn atomic_elem_type_constraint(&mut self, name: &str) -> Option<String> {
        if let Some(c) = self.var_type_constraint(name) {
            return Some(c);
        }
        let node = {
            self.threads
                .shared_vars
                .get(atomic_lane_str_key(name, false))
                .or_else(|| {
                    self.threads
                        .shared_vars
                        .get(atomic_lane_str_key(name, true))
                })
                .or_else(|| self.threads.shared_vars.get(name))
        }
        .or_else(|| self.env.get(name).cloned())?;
        match node.view() {
            ValueView::Array(a, _) => a.value_type.clone(),
            ValueView::Hash(h) => h.value_type.clone(),
            _ => None,
        }
    }

    /// Enforce `name`'s element-type constraint on a CAS swap value. Native
    /// int element types (`atomicint`, `int`, ...) accept any Int like the
    /// assignment path's coercion does; `Any`/`Mu` and `Nil` writes pass.
    pub(super) fn check_atomic_elem_type(
        &mut self,
        name: &str,
        new_val: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(constraint) = self.atomic_elem_type_constraint(name) else {
            return Ok(());
        };
        // An element of a narrow native-int array: MoarVM refuses every atomic
        // on it, the lenient ones included (#12008).
        if name.starts_with('@') && super::builtins_atomic_target::is_narrow_declared_type(&constraint)
        {
            return Err(crate::runtime::builtins_atomic_target::narrow_atomic_refusal(name));
        }
        if matches!(constraint.as_str(), "Any" | "Mu") || new_val.is_nil() {
            return Ok(());
        }
        if crate::runtime::native_types::is_native_array_element_type(&constraint) {
            // The assignment path coerces into native elements; only reject
            // values that cannot live in a native slot at all.
            if matches!(new_val.view(), ValueView::Int(_) | ValueView::Num(_)) {
                return Ok(());
            }
        }
        if !self.declared_type_accepts(&constraint, new_val)? {
            return Err(self.type_check_element_failure(name, &constraint, new_val));
        }
        Ok(())
    }

    /// General code-form CAS retry loop over one cell: an element of
    /// `container`, or the `$` variable `name` when there is none. The user
    /// closure runs OUTSIDE the cell lock (it re-enters the VM — the Track B re-entrancy rule shared with GC
    /// safepoints, ADR-0001 §3-6): read, compute, type-check, then
    /// compare-and-store under the lock, retrying on interference.
    pub(super) fn cas_cell_code_loop(
        &mut self,
        name: &str,
        slot: Option<u32>,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        code: &Value,
        container: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        // A narrow native-int array refuses before the block ever runs (#12008).
        self.refuse_narrow_element(name)?;
        loop {
            let held = cell.load();
            if held.is_proxy_value() {
                return Err(super::builtins_atomic_cas::proxy_load_refusal());
            }
            // An element that is not there yet is made by the store.
            let missing = held.is_hash_entry_ref_value();
            let current = if missing { held.hash_entry_read() } else { held.clone() };
            let new_val = {
                let call_args = if let ValueView::Sub(sub) = code.view() {
                    if sub.params.is_empty() && sub.empty_sig {
                        Vec::new()
                    } else {
                        vec![current.clone()]
                    }
                } else {
                    vec![current.clone()]
                };
                self.call_sub_value(code.clone(), call_args)?
            };
            let answer = new_val.clone();
            if missing {
                let stored = Self::itemize_value_for_element_store(new_val);
                self.write_missing_element(&held, stored)?;
                return Ok(Self::itemize_scalar_store_value(answer));
            }
            // The cell is a `Scalar`, so an aggregate is itemized on the way
            // in, as a plain `=` store does.
            let new_val = match container {
                Some(container) => {
                    let new_val = self.atomic_elem_store_value(container, new_val);
                    self.check_atomic_elem_type(name, &new_val)?;
                    Self::itemize_value_for_element_store(new_val)
                }
                None => {
                    let new_val = self.atomic_target_store_value(name, slot, cell, new_val)?;
                    Self::itemize_scalar_store_value(new_val)
                }
            };
            let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
            if crate::runtime::builtins_atomic::cas_retry_matches(&current, &guard) {
                *guard = new_val;
                // One item, so that a sunk `cas` leaves a Seq it stored alone.
                return Ok(Self::itemize_scalar_store_value(answer));
            }
        }
    }

    /// Code-form CAS on a 1-dim array element: `cas(@arr[idx], &code)`.
    /// Args: [array_name_str, array, index, code]
    pub(super) fn builtin_cas_array_elem_code(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if args.len() != 4 {
            return Err(RuntimeError::new(
                "__mutsu_cas_array_elem_code requires 4 arguments (array_name, array, index, code)",
            ));
        }
        let arr_name = args[0].to_string_value();
        let code = args[3].clone();
        let elem = self.atomic_elem_cell(&arr_name, &args[1], &args[2])?;
        let r = self.cas_cell_code_loop(&arr_name, None, &elem.cell, &code, Some(&args[1]));
        if r.is_ok()
            && elem.on_lane
            && let Ok(mut dirty) = self.threads.shared_vars_dirty.write()
        {
            dirty.insert(arr_name.clone());
        }
        r
    }

    /// Code-form CAS on a multidim array element: `cas(@arr[d1;d2], &code)`.
    /// Args: [array_name_str, array, dimensions_list, code]. Mirrors
    /// `builtin_cas_array_multidim`: the whole read-compute-compare+set cycle
    /// anchors on the top-level slot's cell, with the closure running outside
    /// the lock and the compare against the nested element re-done under it.
    pub(super) fn builtin_cas_array_multidim_code(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if args.len() != 4 {
            return Err(RuntimeError::new(
                "__mutsu_cas_array_multidim_code requires 4 arguments (array_name, array, dims, code)",
            ));
        }
        let arr_name = args[0].to_string_value();
        let dims: Vec<i64> = match args[2].view() {
            ValueView::Array(elems, ..) => elems
                .iter()
                .map(|v| match v.view() {
                    ValueView::Int(i) => i,
                    _ => v.to_string_value().parse::<i64>().unwrap_or(0),
                })
                .collect(),
            _ => vec![0],
        };
        let code = args[3].clone();
        let top = Value::int(dims.first().copied().unwrap_or(0));
        let elem = self.atomic_elem_cell(&arr_name, &args[1], &top)?;
        let cell = elem.cell;
        let inner_dims: &[i64] = if dims.len() > 1 { &dims[1..] } else { &[] };
        if inner_dims.is_empty() {
            let r = self.cas_cell_code_loop(&arr_name, None, &cell, &code, Some(&args[1]));
            if r.is_ok()
                && elem.on_lane
                && let Ok(mut dirty) = self.threads.shared_vars_dirty.write()
            {
                dirty.insert(arr_name.clone());
            }
            return r;
        }
        self.refuse_narrow_element(&arr_name)?;
        loop {
            let current = {
                let guard = cell.lock().unwrap_or_else(|e| e.into_inner());
                crate::runtime::builtins_atomic_shared::multidim_get(&guard, inner_dims)
            };
            let new_val = {
                let call_args = if let ValueView::Sub(sub) = code.view() {
                    if sub.params.is_empty() {
                        self.env.insert("_".to_string(), current.clone());
                        self.env.insert("$_".to_string(), current.clone());
                        Vec::new()
                    } else {
                        vec![current.clone()]
                    }
                } else {
                    vec![current.clone()]
                };
                self.call_sub_value(code.clone(), call_args)?
            };
            let new_val = self.atomic_elem_store_value(&args[1], new_val);
            self.check_atomic_elem_type(&arr_name, &new_val)?;
            let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
            if crate::runtime::builtins_atomic::cas_retry_matches(&current, &crate::runtime::builtins_atomic_shared::multidim_get(&guard, inner_dims)) {
                *guard = crate::runtime::builtins_atomic_shared::multidim_set(&guard, inner_dims, new_val);
                if let Ok(mut dirty) = self.threads.shared_vars_dirty.write() {
                    dirty.insert(arr_name.clone());
                }
                return Ok(Value::NIL);
            }
        }
    }
}
