//! The Raku-level profiler (ADR-0106).
//!
//! Two halves, deliberately different in kind (ADR-0106 D1):
//!
//! - [`counts`] — **exact** per-line hits, per-routine entries and
//!   per-callsite calls, taken at chokepoints the VM already runs through.
//!   Deterministic, load-independent, and the only thing a test may assert
//!   (D5).
//! - [`sampler`] — **sampled** time. A timer thread bumps one global epoch;
//!   the next VM poll on each thread notices the bump and records the Raku
//!   stack it is standing on. Times are statistical and never asserted.
//! - [`region`] — **which interpreter subsystem** a sampled interval went to
//!   (D4): call resolution, method dispatch, the regex walk, the parser, a
//!   native builtin, an `nqp::` op, GC. Without it a profile names the Raku
//!   line and leaves the next step -- which part of mutsu -- to callgrind.
//!
//! [`options`] is the surface all of that is armed through (`--profile`,
//! `MUTSU_PROFILE=1`), and [`document`] / [`text`] / [`report`] are the output:
//! one JSON document, one text rendering of the same document, both emitted at
//! process exit.
//!
//! Everything here is reached only from inside the armed branch of
//! `crate::vm::vm_poll`, so a run that never profiles does not execute a
//! single instruction of it (ADR-0106 §8 gates 1/1b/1c).

pub mod aggregate;
pub mod counts;
pub mod document;
pub mod options;
pub mod region;
pub mod report;
pub mod sampler;
pub mod snapshot;
pub mod text;

use crate::symbol::Symbol;

/// A `(file, line)` pair, the unit both halves of the profile attribute to.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct LineLocation {
    pub file: Symbol,
    pub line: u32,
}

/// A routine's identity: its package, its short name, and the file its body
/// was declared in (`None` for the mainline or a native routine).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct RoutineLocation {
    pub package: Symbol,
    pub name: Symbol,
    pub file: Option<Symbol>,
}

/// One caller's edge into a routine — NYTProf's most useful column, and the
/// one a flat line table cannot produce (ADR-0106 D3).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct CallsiteLocation {
    pub caller_file: Symbol,
    pub caller_line: u32,
    pub package: Symbol,
    pub name: Symbol,
}

/// A `(file, line)` pair together with the subsystem a sample caught running
/// there -- the key of the per-line region split (ADR-0106 D4).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct LineRegion {
    pub location: LineLocation,
    pub region: region::Region,
}

pub use counts::{end_line_visit, record_line_at, record_routine_frame};
pub use options::configure;
pub use region::{Region, enter};
pub use report::flush_at_exit;
pub use sampler::{arm, exclude_non_raku, sample_if_due};
