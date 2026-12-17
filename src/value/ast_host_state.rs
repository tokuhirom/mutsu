//! The runtime state the interpreter keeps on routine and parameter
//! declarations, in the erased host slots of the syntax tree (ADR-21905 D3).

use std::sync::{Arc, LazyLock};

use crate::ast::host_slot::{HostCell, HostSlot};
use crate::ast::{FunctionDef, ParamDef};
use crate::value::param_trait_meta::ParamTraitMeta;
use crate::value::{CapturedReadonly, RoutineCell, Value};

/// The routine state on a [`FunctionDef`].
pub(crate) trait FunctionDefHostExt {
    /// The routine's composition cell (ADR-11827), shared by every clone of
    /// the declaration; made on first use.
    fn routine_cell(&self) -> &RoutineCell;
    /// Give the declaration (and its later clones) its own cell.
    fn set_routine_cell(&mut self, cell: RoutineCell);
    /// The code value a `Routine.add_dispatchee` candidate stands for.
    fn dispatchee(&self) -> Option<&Value>;
    /// The readonly marks of the frame the declaration registered in.
    fn captured_readonly(&self) -> Option<&CapturedReadonly>;
}

/// The slot of a declaration that stands for the code value `code`.
// Cost: O(1), one allocation.
pub(crate) fn dispatchee_slot(code: Value) -> HostSlot {
    HostSlot::new(Arc::new(code))
}

/// The slot of a declaration that registered under the readonly `marks`.
// Cost: O(1), one allocation.
pub(crate) fn captured_readonly_slot(marks: CapturedReadonly) -> HostSlot {
    HostSlot::new(Arc::new(marks))
}

/// The slot of a declaration whose composition cell is `cell`.
// Cost: O(1), two allocations.
pub(crate) fn routine_cell_slot(cell: RoutineCell) -> HostCell {
    HostCell::filled(cell)
}

/// The cell a declaration answers if its slot held anything else (it never
/// does: only this module fills it).
static NO_CELL: LazyLock<RoutineCell> = LazyLock::new(RoutineCell::default);

impl FunctionDefHostExt for FunctionDef {
    // Cost: O(1).
    #[inline]
    fn routine_cell(&self) -> &RoutineCell {
        self.routine_host
            .get_or_init(RoutineCell::default)
            .unwrap_or(&NO_CELL)
    }

    // Cost: O(1).
    fn set_routine_cell(&mut self, cell: RoutineCell) {
        self.routine_host = routine_cell_slot(cell);
    }

    // Cost: O(1).
    #[inline]
    fn dispatchee(&self) -> Option<&Value> {
        self.dispatchee_host.get::<Value>()
    }


    // Cost: O(1).
    #[inline]
    fn captured_readonly(&self) -> Option<&CapturedReadonly> {
        self.captured_readonly_host.get::<CapturedReadonly>()
    }

}

/// The parameter state on a [`ParamDef`].
pub(crate) trait ParamDefHostExt {
    /// The `Parameter` object the declaration's custom traits mutated,
    /// shared by every clone of the declaration.
    fn trait_meta(&self) -> &ParamTraitMeta;
}

static NO_META: LazyLock<ParamTraitMeta> = LazyLock::new(ParamTraitMeta::default);

impl ParamDefHostExt for ParamDef {
    // Cost: O(1).
    #[inline]
    fn trait_meta(&self) -> &ParamTraitMeta {
        self.trait_host
            .get_or_init(ParamTraitMeta::default)
            .unwrap_or(&NO_META)
    }
}
