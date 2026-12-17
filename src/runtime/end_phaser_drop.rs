//! Remove the original unit's END phasers before a CHECK-rewritten restart.

use crate::runtime::Interpreter;

impl Interpreter {
    /// The main program's original tree gives way to its CHECK-rewritten tree.
    // Cost: O(e log e), e = registered END phasers.
    pub(crate) fn drop_main_end_phasers(&mut self) {
        let indices: Vec<u32> = self
            .control
            .main_end_slots
            .iter()
            .filter_map(|(index, slot)| {
                (self.control.end_phasers[*slot].order < super::super::end_order::RUNTIME)
                    .then_some(*index)
            })
            .collect();
        self.control.drop_end_phaser_indices(&indices);
    }

    /// Remove only the original ENDs of the EVAL compunit being rewritten.
    /// An END installed by a nested EVAL in its CHECK phase remains live.
    // Cost: O(e log e), e = registered END phasers.
    pub(crate) fn drop_current_compunit_end_phasers(&mut self) {
        let indices = self
            .control
            .compunit_leave_frames
            .last_mut()
            .map(|frame| std::mem::take(&mut frame.end_indices))
            .unwrap_or_default();
        self.control.drop_end_phaser_indices(&indices);
    }

}

impl crate::runtime::control_state::ControlState {
    /// Remove preinstalled slots, then remap every surviving source index.
    // Cost: O(e log e), e = registered END phasers.
    fn drop_end_phaser_indices(&mut self, indices: &[u32]) {
        let mut slots: Vec<usize> = indices
            .iter()
            .filter_map(|index| self.main_end_slots.remove(index))
            .collect();
        if slots.is_empty() {
            return;
        }
        slots.sort_unstable();
        for slot in self.main_end_slots.values_mut() {
            *slot -= slots.partition_point(|removed| *removed < *slot);
        }
        let mut index = 0;
        self.end_phasers.retain(|_| {
            let keep = slots.binary_search(&index).is_err();
            index += 1;
            keep
        });
    }
}
