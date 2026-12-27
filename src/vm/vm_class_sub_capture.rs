//! The variables of the scope around a class that the subs of its body name
//! (#24964): `sub f($x) { my class P { sub get { $x }; method m { get } } }`.
//!
//! A method takes them into its `captured_env`. A sub has none: it reads its
//! capture bucket (ADR-0024), and the subs of a class share one, filled where
//! the declaration of the class runs. As for the methods, the last run of the
//! declaration decides which variables they are.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::symbol::Symbol;

impl Interpreter {
    /// Give the `subs` that the body of `class` declares the variables of the
    /// running frame they name. `around` holds the frame's slots the body can
    /// see.
    // Cost: O(s * (k + v * (l + d))), s = `subs`, k = the routines of the program
    // with the name of one, v = its free variables, l = `around`, d = the env
    // tiers probed.
    pub(crate) fn capture_declared_class_subs(
        &mut self,
        code: &CompiledCode,
        class: &str,
        subs: &[Symbol],
        around: &[(Symbol, u32)],
    ) {
        if subs.is_empty() {
            return;
        }
        let owner = Symbol::intern(class);
        let bucket = format!("{}{class}>", crate::runtime::CLASS_CAPTURE_PREFIX);
        let mut seen: Vec<Symbol> = Vec::new();
        for name in subs {
            if seen.contains(name) {
                continue;
            }
            seen.push(*name);
            let bodies: Vec<std::sync::Arc<crate::opcode::CompiledFunction>> = {
                let keys = self.fn_keys_for_base(name.as_str());
                let registry = self.types.routines();
                keys.iter()
                    .filter_map(|key| registry.functions.get(key))
                    .filter(|def| def.package == owner && def.name == *name)
                    .filter_map(|def| def.compiled_fn().cloned())
                    .collect()
            };
            for body in bodies {
                self.capture_class_sub(code, class, name.as_str(), &body, &bucket, around);
            }
        }
    }

    /// [`Self::capture_declared_class_subs`] for the compiled `body` of one sub.
    // Cost: O(v * (l + d)), as above.
    fn capture_class_sub(
        &mut self,
        code: &CompiledCode,
        class: &str,
        name: &str,
        body: &crate::opcode::CompiledFunction,
        bucket: &str,
        around: &[(Symbol, u32)],
    ) {
        let free: rustc_hash::FxHashSet<Symbol> = body
            .code
            .free_var_syms
            .iter()
            .chain(&body.code.free_var_writes)
            .chain(&body.code.free_var_rebinds)
            .copied()
            .collect();
        let mut cells: Vec<(String, Value)> = Vec::new();
        for sym in free {
            let variable = sym.as_str();
            if !crate::env::is_user_variable_key(variable) || crate::qualified::is_qualified(sym) {
                continue;
            }
            let slot = around.iter().find(|(outer, _)| *outer == sym);
            let cell = if let Some((_, slot)) = slot {
                let slot = *slot as usize;
                self.box_decl_local_cell_any_sigil(code, slot);
                self.locals.get(slot).cloned()
            } else {
                self.eval_caller_capture(code, sym, Some(class))
                    .or_else(|| self.captured_variable_of_owner(sym, class))
            };
            let Some(cell) = cell.filter(|cell| !cell.is_nil()) else {
                continue;
            };
            cells.push((variable.to_string(), cell));
        }
        if cells.is_empty() {
            return;
        }
        self.lexicals.unit_lexicals_write(|table| {
            table.entry(bucket.to_string()).or_default().extend(cells);
        });
        self.lexicals.note_bucket_owner(name, bucket, body);
    }
}
