//! END phasers installed before their compilation unit starts running.

use crate::ast::Stmt;
use crate::env::Env;
use crate::runtime::{EndPhaser, Interpreter, NameSet};
use crate::symbol::Symbol;

impl Interpreter {
    /// Install an END at its source position before its unit runs. An END in
    /// an unreached block still runs, with unassigned values for that block's
    /// own lexicals.
    // Cost: O(l), l = seeded lexicals.
    pub(crate) fn preinstall_end_phaser(
        &mut self,
        body: Vec<Stmt>,
        end_index: u32,
        package: String,
        lexicals: &[String],
        order_base: u64,
    ) {
        if self.control.main_end_slots.contains_key(&end_index) {
            return;
        }
        let order = if order_base == super::super::end_order::MAIN {
            order_base + super::super::end_order::slot(Some(end_index), 0)
        } else {
            let order = order_base
                + super::super::end_order::slot(None, self.control.end_phaser_seq);
            self.control.end_phaser_seq += 1;
            order
        };
        let slot = self.control.end_phasers.len();
        // An unreached END's local lexicals never received an assignment.
        let mut env = Env::new();
        let mut dead_keys = NameSet::default();
        for name in lexicals {
            let sym = Symbol::intern(name);
            env.insert_sym(sym, crate::runtime::end_phasers::unassigned_lexical_value(name));
            dead_keys.insert(sym);
        }
        self.control.end_phasers.push(EndPhaser {
            body,
            env,
            package,
            unit: self.executing_unit_sym_for_module_load(),
            dead_keys,
            order,
            capture_seq: None,
            fixtures: None,
            unit_routines: Default::default(),
            import_chain: None,
        });
        self.control.main_end_slots.insert(end_index, slot);
    }

    /// An unreached END never refreshes its preinstalled slot, but still sees
    /// the routines and imports its EVAL unit compiled, including outer EVAL
    /// imports that leave the registry before the END runs at program exit.
    // Cost: O(r + p * s), r = registered routines, p = this unit's ENDs,
    // s = visible import sets.
    pub(crate) fn refresh_unreached_eval_end_phasers(&mut self) {
        let Some(frame) = self.control.compunit_leave_frames.last() else {
            return;
        };
        let indices = frame.end_indices.clone();
        if indices.is_empty() {
            return;
        }
        let routines = self.eval_unit_routines();
        let imports = self.active_lexical_import_chain();
        for index in indices {
            let Some(slot) = self.control.main_end_slots.get(&index).copied() else {
                continue;
            };
            let phaser = &mut self.control.end_phasers[slot];
            if phaser.capture_seq.is_none() {
                phaser.unit_routines = routines.clone();
                phaser.import_chain = Some(imports.clone());
            }
        }
    }
}
