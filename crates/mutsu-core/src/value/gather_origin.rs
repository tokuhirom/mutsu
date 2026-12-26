//! Where a `gather` was written (#19680).
//!
//! A gather body runs when it is pulled, often long after the frame that
//! evaluated the `gather` returned, and possibly from another compunit or
//! package. Each pull restores the compunit and package the body was written
//! in. They used to travel as string-keyed entries of the captured env
//! (`__mutsu_gather_unit`, `__mutsu_gather_package`), which every pull read by
//! name and re-interned. They are typed fields now, as `list_context` and
//! `cached_no_sink` became before them.

use crate::symbol::Symbol;
use crate::value::CapturedReadonly;

/// The compunit and package a `gather` was evaluated in.
#[derive(Clone, Debug)]
pub struct GatherOrigin {
    /// `current_unit` at the `gather`: private compunit routines resolve from it.
    pub unit: Symbol,
    /// The executing compunit, whose source file and imports the body sees.
    pub defining_unit: Symbol,
    /// `current_package` at the `gather`: a bare call in the body resolves there.
    pub package: Symbol,
    /// The body is a loop used as an expression, whose sequence collects the
    /// iterations' values: a `take` in it goes to a `gather` further out.
    pub loop_values: bool,
    /// Which of the outer variables the body writes were read-only where the
    /// `gather` was evaluated: a parameter there stays read-only in the body.
    pub readonly: Option<CapturedReadonly>,
}
