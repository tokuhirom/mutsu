//! The `.rotor` stepper: one implementation shared by the eager
//! `Interpreter::dispatch_rotor` and the lazy [`crate::value::ListGen::Rotor`]
//! (#9158).

use crate::value::Value;
use std::sync::Arc;

/// How many elements one `.rotor` spec takes.
#[derive(Debug, Clone)]
pub enum RotorCount {
    /// A fixed count.
    Fixed(usize),
    /// `*` / `Inf` / `**`: everything that is left.
    Rest,
    /// `a..b` / `a..*`: the counts `a, a+1, ...`, cycling after `len` of them
    /// (`len` `None`: unbounded).
    Range { start: i64, len: Option<usize> },
}

/// One `.rotor` spec: take `count` elements, then move on by `count + gap`.
/// A sub-list of no elements takes nothing and moves nothing, so its gap does
/// not apply.
#[derive(Debug, Clone)]
pub struct RotorSpec {
    pub count: RotorCount,
    pub gap: i64,
}

/// Why a [`RotorState::step`] could not continue.
#[derive(Debug, Clone, Copy)]
pub struct RotorUnderflow {
    /// The length of the sub-list the gap belongs to.
    pub count: i64,
    /// The gap: negative, and larger than that length.
    pub gap: i64,
}

/// The elements a `.rotor` holds back, by index, as Rakudo's `Rotor` iterator
/// does: a negative gap leaves the tail of a sub-list for the next one, and a
/// positive gap skips elements not read yet, so after an overlap it leaves out
/// what follows the held-back ones (`3 => -3, 2 => 1` gives `0 1 2`, `0 1`,
/// `2 4 5`).
#[derive(Debug, Clone, Default)]
pub struct RotorWindow {
    /// Read and not yet dropped, in order.
    held: Vec<usize>,
    /// The next element to read.
    next: usize,
}

/// What [`RotorWindow::take`] answers.
#[derive(Debug, Clone)]
pub enum RotorTake {
    /// A full sub-list.
    Full(Vec<usize>),
    /// The source ended first: the elements that were left, maybe none.
    Short(Vec<usize>),
}

impl RotorWindow {
    /// How many elements are used up: a cycle that leaves this unchanged would
    /// go on forever.
    // Cost: O(1).
    pub fn used(&self) -> usize {
        self.next - self.held.len()
    }

    /// The next `count` elements, then on by `gap` (`count + gap >= 0`).
    /// `has(i)` tells whether the source has an element `i`; it is asked in
    /// order, and only for what is needed.
    // Cost: O(count) plus at most `count` calls of `has`.
    pub fn take<E>(
        &mut self,
        count: usize,
        gap: i64,
        mut has: impl FnMut(usize) -> Result<bool, E>,
    ) -> Result<RotorTake, E> {
        while self.held.len() < count {
            if !has(self.next)? {
                return Ok(RotorTake::Short(std::mem::take(&mut self.held)));
            }
            self.held.push(self.next);
            self.next += 1;
        }
        let chunk = self.held[..count].to_vec();
        let dropped = if count == 0 {
            0
        } else if gap < 0 {
            count.saturating_sub(gap.unsigned_abs() as usize)
        } else {
            self.next = self.next.saturating_add(gap as usize);
            count
        };
        self.held.drain(..dropped);
        Ok(RotorTake::Full(chunk))
    }

    /// Everything that is left of a source of `len` elements.
    // Cost: O(r), r = elements left.
    pub fn take_rest(&mut self, len: usize) -> Vec<usize> {
        let mut rest = std::mem::take(&mut self.held);
        rest.extend(self.next..len);
        self.next = self.next.max(len);
        rest
    }
}

/// The cursor of one `.rotor` over a list.
#[derive(Debug, Clone)]
pub struct RotorState {
    specs: Arc<Vec<RotorSpec>>,
    partial: bool,
    window: RotorWindow,
    spec_idx: usize,
    /// Position inside the current `Range` spec's counts.
    range_sub_idx: usize,
    /// Cursor position at the start of the current spec cycle. A full pass
    /// through every spec that advances the cursor by zero (a lone
    /// `rotor(0)`, `rotor(0, 0)`, or `rotor(2 => -2)`, where count + gap is 0
    /// for every spec) would never terminate, so it stops instead. A mixed
    /// cycle that does advance somewhere (`rotor(0, 1, *)`) is fine.
    cycle_start_pos: usize,
    done: bool,
    /// The indices of the last sub-list [`RotorState::step`] answered.
    last: Vec<usize>,
}

impl RotorState {
    // Cost: O(1).
    pub fn new(specs: Vec<RotorSpec>, partial: bool) -> Self {
        let done = specs.is_empty();
        RotorState {
            specs: Arc::new(specs),
            partial,
            window: RotorWindow::default(),
            spec_idx: 0,
            range_sub_idx: 0,
            cycle_start_pos: 0,
            done,
            last: Vec::new(),
        }
    }

    /// The indices of the elements of the last sub-list answered.
    // Cost: O(1).
    pub fn last_indices(&self) -> &[usize] {
        &self.last
    }

    /// Whether some spec can move the cursor backwards past the start of the
    /// list (a negative gap larger than its count), which raises
    /// `X::OutOfRange` mid-iteration. Only a rotor that cannot is run lazily:
    /// a pure iterator has no way to throw.
    // Cost: O(s), s = specs.
    pub fn can_underflow(specs: &[RotorSpec]) -> bool {
        specs.iter().any(|spec| {
            let min_count = match spec.count {
                RotorCount::Fixed(n) => n as i64,
                RotorCount::Rest => 0,
                RotorCount::Range { start, .. } => start.max(0),
            };
            min_count.saturating_add(spec.gap) < 0
        })
    }

    /// The next sub-list of `items`, `Ok(None)` at the end.
    // Cost: O(c) for a sub-list of c elements.
    pub fn step(&mut self, items: &[Value]) -> Result<Option<Value>, RotorUnderflow> {
        if self.done {
            return Ok(None);
        }
        // Detect a non-advancing full cycle at each cycle boundary.
        // The counts of a range are a round of their own.
        if self.spec_idx > 0
            && self.range_sub_idx == 0
            && self.spec_idx.is_multiple_of(self.specs.len())
        {
            let used = self.window.used();
            if used == self.cycle_start_pos {
                self.done = true;
                return Ok(None);
            }
            self.cycle_start_pos = used;
        }
        let spec = &self.specs[self.spec_idx % self.specs.len()];
        let count = match &spec.count {
            RotorCount::Fixed(n) => Some(*n),
            RotorCount::Rest => None,
            RotorCount::Range { start, len } => {
                let sub = match len {
                    Some(n) if *n > 0 => self.range_sub_idx % n,
                    _ => self.range_sub_idx,
                };
                start.checked_add(sub as i64).map(|c| c.max(0) as usize)
            }
        };
        let Some(count) = count else {
            self.done = true;
            self.last = self.window.take_rest(items.len());
            return Ok((!self.last.is_empty()).then(|| self.chunk(items)));
        };
        let gap = spec.gap;
        if (count as i64).saturating_add(gap) < 0 {
            self.done = true;
            return Err(RotorUnderflow {
                count: count as i64,
                gap,
            });
        }
        let has = |i: usize| Ok::<_, RotorUnderflow>(i < items.len());
        match self.window.take(count, gap, has)? {
            RotorTake::Full(chunk) => self.last = chunk,
            RotorTake::Short(rest) => {
                self.done = true;
                let answered = self.partial && !rest.is_empty();
                self.last = rest;
                return Ok(answered.then(|| self.chunk(items)));
            }
        }
        match &spec.count {
            RotorCount::Range { len, .. } => {
                self.range_sub_idx += 1;
                if len.is_some_and(|n| self.range_sub_idx >= n) {
                    self.range_sub_idx = 0;
                    self.spec_idx += 1;
                }
            }
            _ => self.spec_idx += 1,
        }
        Ok(Some(self.chunk(items)))
    }

    /// The sub-list of the elements `self.last` names.
    // Cost: O(c), c = elements of the sub-list.
    fn chunk(&self, items: &[Value]) -> Value {
        // A live Array may have become shorter since the element was held back.
        let item = |&i: &usize| items.get(i).cloned().unwrap_or(Value::NIL);
        Value::array(self.last.iter().map(item).collect())
    }
}
