//! Loop kernels: the branches of a loop its kernel cannot run (ADR-18034 D4).
//!
//! An op off the kernel's list declines the loop when every iteration runs it.
//! When a jump goes around it, the kernel bails there instead, and the general
//! path runs that iteration from its start. Leaving is right at any point of an
//! iteration, so the bail sits at the start of the straight run of ops that
//! ends in the unlisted one: the ops before it in that run (its operands, say)
//! would be thrown away with the iteration, and need not be typed.
//!
//! Three things ask for a bail point, each before anything is lowered: the
//! scan (`vm_loop_kernel_types::carried_slots`) for an op off the list, the
//! typing pass for a listed op on a value no kernel holds (`@log.push("at $i")`),
//! and the entry for a call that reaches no sub kernel. Each time the pass that
//! asked starts over with the point added, so every pass skips the same ops.

use super::vm_loop_kernel_decl::next_target;
use super::vm_loop_kernel_types::{LoopShape, nested_range, nested_while};
use super::*;

/// A region with more such branches declines: each costs a scan.
const MAX_BAIL_POINTS: usize = 32;

/// The bail points of a region, each `(ip, resume)`: the kernel bails at `ip`,
/// and the first op after it that another path reaches is at `resume`.
#[derive(Default, Clone, Debug)]
pub(super) struct BailPoints(Vec<(u32, u32)>);

impl BailPoints {
    /// Whether the kernel leaves before it reaches the op at `ip`.
    // Cost: O(b), b = bail points.
    pub(super) fn covers(&self, ip: usize) -> bool {
        self.0
            .iter()
            .any(|&(at, resume)| (at..resume).contains(&(ip as u32)))
    }

    /// Whether the kernel bails at `ip`.
    // Cost: O(b), b = bail points.
    pub(super) fn contains(&self, ip: usize) -> bool {
        self.resume(ip).is_some()
    }

    // Cost: O(b), b = bail points.
    fn resume(&self, ip: usize) -> Option<usize> {
        self.0
            .iter()
            .find(|p| p.0 as usize == ip)
            .map(|p| p.1 as usize)
    }

    /// Add a point the scan found. `None` when the region has too many.
    // Cost: O(1) amortized.
    pub(super) fn add(&mut self, (ip, resume): (usize, usize)) -> Option<()> {
        (self.0.len() < MAX_BAIL_POINTS).then(|| self.0.push((ip as u32, resume as u32)))
    }
}

/// The bail point that leaves out the op at `ip`, or `None` when no jump goes
/// around it (or `bails` leaves it out already).
// Cost: O(n * (j + b)), n = ops in the region, j = jumps, b = bail points.
pub(super) fn branch_of(
    code: &CompiledCode,
    shape: &LoopShape,
    bails: &BailPoints,
    ip: usize,
) -> Option<(usize, usize)> {
    let mut walk = BranchWalk::new(bails);
    for (start, end, _) in shape.segments() {
        walk.segment(start, end);
        let mut i = start;
        while i < end {
            if let Some(resume) = walk.at(code, i) {
                i = resume;
                continue;
            }
            if i == ip {
                walk.unlisted(i);
                return walk.found;
            }
            i += 1;
        }
    }
    None
}

/// A segment the scan is inside of: the region's own, or a nested loop's
/// condition or body.
struct Level {
    start: usize,
    end: usize,
    /// Where the straight run of ops being scanned starts.
    run: usize,
}

/// Follows the scan of a region to say where an unlisted op's branch starts
/// and ends.
pub(super) struct BranchWalk<'b> {
    known: &'b BailPoints,
    /// Innermost last. A nested loop's levels leave the `run` of the level
    /// around it where the loop's own op stood.
    levels: Vec<Level>,
    /// Targets of the jumps scanned so far.
    targets: Vec<usize>,
    /// The bail point the unlisted op the scan stopped at asks for.
    pub(super) found: Option<(usize, usize)>,
}

impl<'b> BranchWalk<'b> {
    // Cost: O(1).
    pub(super) fn new(known: &'b BailPoints) -> Self {
        BranchWalk {
            known,
            levels: Vec::new(),
            targets: Vec::new(),
            found: None,
        }
    }

    /// The scan starts on one of the region's own segments.
    // Cost: O(1) amortized.
    pub(super) fn segment(&mut self, start: usize, end: usize) {
        self.levels.clear();
        self.enter(start, end);
    }

    // Cost: O(1) amortized.
    fn enter(&mut self, start: usize, end: usize) {
        self.levels.push(Level {
            start,
            end,
            run: start,
        });
    }

    /// The scan reached `i`. Where it goes on instead when `i` is a bail point.
    // Cost: O(j + b), j = jumps scanned, b = bail points.
    pub(super) fn at(&mut self, code: &CompiledCode, i: usize) -> Option<usize> {
        let mut starts_run = self.targets.contains(&i);
        while self.levels.len() > 1 && self.levels.last().is_some_and(|l| i >= l.end) {
            self.levels.pop();
            starts_run = true;
        }
        let level = self.levels.last_mut()?;
        if starts_run {
            level.run = i;
        }
        if let Some(resume) = self.known.resume(i) {
            return Some(resume);
        }
        match &code.ops[i] {
            OpCode::Jump(t) | OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) => {
                self.targets.push(*t as usize);
                level.run = i + 1;
            }
            OpCode::Next(None) => {
                self.targets.push(next_target(code, level.start, level.end));
                level.run = i + 1;
            }
            OpCode::Last(None) => level.run = i + 1,
            _ => {
                if let Some((_, _, start, end, _)) = nested_range(code, i) {
                    self.enter(start, end);
                } else if let Some((cond, body, end)) = nested_while(code, i) {
                    self.enter(body, end);
                    self.enter(cond, body);
                }
            }
        }
        None
    }

    /// The op at `i` is not on the list. The innermost segment in which a jump
    /// goes around it bails; a loop inside that segment is left out whole.
    // Cost: O(d * j), d = nesting depth, j = jumps scanned.
    pub(super) fn unlisted(&mut self, i: usize) {
        let mut after = i;
        for level in self.levels.iter().rev() {
            let around = (self.targets.iter().copied())
                .filter(|&t| t > after && t <= level.end)
                .min();
            if let Some(resume) = around {
                self.found = Some((level.run, resume));
                return;
            }
            after = after.max(level.end - 1);
        }
    }
}
