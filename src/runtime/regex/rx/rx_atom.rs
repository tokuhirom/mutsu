//! One-grapheme atom tests for the compiled engine, with an ASCII fast path
//! that is *derived from*, never a restatement of, `match_consuming_atom`
//! (ADR-0135 D4).
//!
//! On first use a program asks `match_consuming_atom` itself, once per
//! printable ASCII character, whether each of its atoms accepts that
//! character as a whole grapheme, and keeps the answers as a 128-bit set per
//! atom. At a position where the grapheme is provably that one character, the
//! set answers; anywhere else the full function runs.
//!
//! "Provably one character": `c` is printable ASCII, TAB, or LF after a
//! character other than CR (so never half of a CR LF pair), the character
//! before it is ASCII or absent (so no Prepend or other cluster reaches into
//! it), and the character after it is ASCII or absent (so no Extend,
//! SpacingMark or ZWJ extends it). Under those
//! three conditions `grapheme_end(pos) == pos + 1` and `pos` is a grapheme
//! boundary, which are exactly the two facts `match_consuming_atom` checks
//! before testing the character; the probe below reproduces them by testing
//! `c` at the start of `[c, ' ']`.

use super::{RxOp, RxProgram};
use crate::runtime::Interpreter;
use crate::runtime::regex_types::{ClassItem, RegexAtom};
use crate::symbol::Symbol;

/// Printable ASCII, plus TAB and LF, the characters the fast path covers. A
/// control character is a grapheme of its own (UAX #29 GB4/GB5) except that
/// CR LF is one: LF is covered only after a character other than CR.
const PRINTABLE: std::ops::Range<u32> = 0x20..0x7f;

#[inline]
fn fast_char(c: u32) -> bool {
    PRINTABLE.contains(&c) || c == 0x09 || c == 0x0a
}

impl RxProgram {
    /// Atom `i`'s ASCII acceptance set, probed on first use. `None` for an
    /// atom the probe cannot stand in for: a composite class with a named
    /// item (`<+alpha -[x]>`) may fall back to a grammar token of that name,
    /// which depends on the package and reads the real subject past `pos`.
    // Cost: O(1) after the first call for atom `i`; O(95) on it, or O(1) for
    // a [`PureAtomKey`] atom another program of this thread already probed.
    fn ascii_set(&self, i: usize, interp: &mut Interpreter, pkg: Symbol) -> Option<u128> {
        *self.ascii[i].get_or_init(|| {
            let atom = &self.atoms[i];
            let ic = self.atom_ic[i];
            let mut set = 0u128;
            // The table is shared with the zero-width assertions, which never
            // reach `rx_atom_at`.
            if !super::rx_compile::is_consuming(atom) {
                return Some(set);
            }
            if composite_has_named_item(atom) {
                return None;
            }
            // `ß` matches the two characters `ss`, which no probe of one
            // character shows.
            if ic && matches!(atom, RegexAtom::LiteralGrapheme(_)) {
                return None;
            }
            let key = PureAtomKey::of(atom, ic);
            if let Some(key) = key
                && let Some(known) = PURE_ATOM_SETS.with(|m| m.borrow().get(&key).copied())
            {
                return known;
            }
            let probed = (|| {
                for c in (0x09..0x7f).filter(|&c| fast_char(c)).filter_map(char::from_u32) {
                    match interp.match_consuming_atom(atom, &[c, ' '], 0, pkg, ic) {
                        Some(1) => set |= 1u128 << (c as u32),
                        None => {}
                        // An atom that can consume more than the one character
                        // (a case fold that expands) is not a yes/no set: leave
                        // it to the full test.
                        Some(_) => return None,
                    }
                }
                Some(set)
            })();
            if let Some(key) = key {
                PURE_ATOM_SETS.with(|m| m.borrow_mut().insert(key, probed));
            }
            probed
        })
    }
}

/// An atom whose `match_consuming_atom` answer is a function of the atom and
/// the `:ignorecase` flag alone: no package, interpreter state or class item
/// list is consulted. Its probed set is therefore the same in every program,
/// and [`PURE_ATOM_SETS`] keeps one probe per key instead of one per program
/// (a grammar's first parse compiles hundreds of programs, and 98% of their
/// consuming atoms are single literals; issue #17640).
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum PureAtomKey {
    Literal(char, bool),
    Any(bool),
    Newline(bool),
    NotNewline(bool),
}

impl PureAtomKey {
    fn of(atom: &RegexAtom, ic: bool) -> Option<Self> {
        match atom {
            RegexAtom::Literal(c) => Some(Self::Literal(*c, ic)),
            RegexAtom::Any => Some(Self::Any(ic)),
            RegexAtom::Newline => Some(Self::Newline(ic)),
            RegexAtom::NotNewline => Some(Self::NotNewline(ic)),
            _ => None,
        }
    }
}

thread_local! {
    /// Probed ASCII sets of [`PureAtomKey`] atoms. The values are still the
    /// answers of `match_consuming_atom` itself (ADR-0135 D4); only the
    /// repeat probes are shared. Bounded by the distinct literal characters
    /// the thread's regexes use, times two for `:ignorecase`.
    static PURE_ATOM_SETS: std::cell::RefCell<std::collections::HashMap<PureAtomKey, Option<u128>>> =
        std::cell::RefCell::new(std::collections::HashMap::new());
}

/// Does `atom` hold a named class item, which `match_consuming_atom` may
/// resolve as a grammar token when the built-in class rejects the character?
fn composite_has_named_item(atom: &RegexAtom) -> bool {
    match atom {
        RegexAtom::CompositeClass { positive, negative } => positive
            .iter()
            .chain(negative)
            .any(|item| matches!(item, ClassItem::NamedBuiltin(_))),
        _ => false,
    }
}

/// Is the grapheme at `pos` provably the single character `chars[pos]`, and
/// is that character one the fast path covers? (See the module doc.)
#[inline]
fn single_ascii(chars: &[char], pos: usize) -> Option<u32> {
    let c = *chars.get(pos)? as u32;
    // The common case first: printable ASCII.
    if c.wrapping_sub(PRINTABLE.start) >= PRINTABLE.end - PRINTABLE.start
        && (!fast_char(c) || (c == 0x0a && pos > 0 && chars[pos - 1] == '\r'))
    {
        return None;
    }
    if pos > 0 && !chars[pos - 1].is_ascii() {
        return None;
    }
    if chars.get(pos + 1).is_some_and(|n| !n.is_ascii()) {
        return None;
    }
    Some(c)
}

impl Interpreter {
    /// Where `program.atoms[i]` ends when matched at `pos`, if it matches.
    // Cost: O(1) on the ASCII fast path; O(g) otherwise, g = the grapheme's
    // length (plus the class's item count), as `match_consuming_atom`.
    #[inline]
    pub(super) fn rx_atom_at(
        &mut self,
        program: &RxProgram,
        i: usize,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> Option<usize> {
        if let Some(c) = single_ascii(chars, pos)
            && let Some(set) = program.ascii_set(i, self, pkg)
        {
            return (set & (1u128 << c) != 0).then_some(pos + 1);
        }
        self.rx_consume_atom(program, i, chars, pos, pkg)
    }

    /// Where the straight `program` ([`RxProgram::straight`]) ends when run
    /// from `start`, if it matches: its atoms tested one after another by
    /// [`Self::rx_atom_at`], the test its `Atom` ops make in a run. A straight
    /// run has no choice point to return to, so this is the run's one end,
    /// found without the run's entry (a scratch, a capture level).
    // Cost: O(k) on ASCII text, O(k * g) otherwise, k = the program's atoms,
    // g = a grapheme's length.
    pub(super) fn rx_straight_end(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        start: usize,
        pkg: Symbol,
    ) -> Option<usize> {
        debug_assert!(program.straight);
        let mut pos = start;
        for op in &program.ops {
            match *op {
                RxOp::Atom(i) => pos = self.rx_atom_at(program, i as usize, chars, pos, pkg)?,
                _ => break,
            }
        }
        Some(pos)
    }

    /// `program.atoms[i]` at `pos` past the ASCII fast path. In a markless
    /// program the atom tests the grapheme's mark-stripped base and consumes
    /// the whole grapheme: what `:m` compares, in the subject's own
    /// positions (a one-character ASCII grapheme has no marks to strip).
    // Cost: O(g) as `match_consuming_atom`; markless, plus stripping the
    // grapheme, O(g) with one allocation, g = the grapheme's length.
    fn rx_consume_atom(
        &mut self,
        program: &RxProgram,
        i: usize,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> Option<usize> {
        let atom = &program.atoms[i];
        let ic = program.atom_ic[i];
        if !program.markless || program.atom_exact[i] || pos >= chars.len() {
            return self.match_consuming_atom(atom, chars, pos, pkg, ic);
        }
        let end = super::super::regex_helpers::grapheme_end(chars, pos);
        if end == pos + 1 && chars[pos].is_ascii() {
            return self.match_consuming_atom(atom, chars, pos, pkg, ic);
        }
        let (base, _) = crate::value::regex_caps::strip_marks_text(&chars[pos..end]);
        let consumed = self.match_consuming_atom(atom, &base, 0, pkg, ic)?;
        (consumed == base.len()).then_some(end)
    }

    /// Match `program.atoms[i]` repeatedly from `pos`, at most `max` times,
    /// pushing the position after each iteration onto `ends`; the number of
    /// iterations. Each step answers exactly what [`Self::rx_atom_at`] would,
    /// with the atom's ASCII set looked up once for the run.
    // Cost: O(k) on ASCII text, O(k * g) otherwise, k = the iterations
    // matched, g = a grapheme's length.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn rx_atom_run(
        &mut self,
        program: &RxProgram,
        i: usize,
        chars: &[char],
        pos: usize,
        max: u32,
        pkg: Symbol,
        ends: &mut Vec<usize>,
    ) -> u32 {
        self.rx_atom_run_plain(program, i, chars, pos, max, pkg, ends).0
    }

    /// [`Self::rx_atom_run`], also answering whether every iteration took
    /// the ASCII-set path (each consumed character is provably one printable
    /// ASCII grapheme the set accepted).
    // Cost: as `rx_atom_run`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn rx_atom_run_plain(
        &mut self,
        program: &RxProgram,
        i: usize,
        chars: &[char],
        pos: usize,
        max: u32,
        pkg: Symbol,
        ends: &mut Vec<usize>,
    ) -> (u32, bool) {
        let set = program.ascii_set(i, self, pkg);
        let mut at = pos;
        let mut n = 0u32;
        let mut plain = true;
        while n < max {
            let next = match (set, single_ascii(chars, at)) {
                (Some(set), Some(c)) => (set & (1u128 << c) != 0).then_some(at + 1),
                _ => {
                    plain = false;
                    self.rx_consume_atom(program, i, chars, at, pkg)
                }
            };
            let Some(next) = next else { break };
            at = next;
            ends.push(at);
            n += 1;
        }
        (n, plain)
    }

    /// The largest give-back count `j` in `min..n` of a run whose positions
    /// are `run_ends` (`run_ends[c]` is where the cursor stands after `c`
    /// iterations) at which the single-grapheme atom `next_atom` that follows
    /// the run might match, or `None` when it provably matches at none of
    /// them. A position is ruled out only when the grapheme there is provably
    /// one printable ASCII character that `next_atom`'s ASCII set rejects, so
    /// pruning the give-backs above `j` removes only retries that fail at
    /// once, with nothing to undo.
    // Cost: O(1) when the run is plain and its set is disjoint from the next
    // atom's, else O(n - j), the give-backs ruled out.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn rx_run_giveback_top(
        &mut self,
        program: &RxProgram,
        run_atom: usize,
        plain: bool,
        next_atom: usize,
        chars: &[char],
        run_ends: &[usize],
        min: usize,
        n: usize,
        pkg: Symbol,
    ) -> Option<usize> {
        let Some(set) = program.ascii_set(next_atom, self, pkg) else {
            return n.checked_sub(1).filter(|&j| j >= min);
        };
        // Every character the run consumed is one printable ASCII grapheme its
        // own set accepted: if the next atom's set shares none of them, no
        // give-back position can match it.
        if plain
            && program
                .ascii_set(run_atom, self, pkg)
                .is_some_and(|run_set| run_set & set == 0)
        {
            return None;
        }
        (min..n).rev().find(|&j| match single_ascii(chars, run_ends[j]) {
            Some(c) => set & (1u128 << c) != 0,
            None => true,
        })
    }

    /// Where `:sigspace`'s `<.ws>` (`RegexAtom::WsRule`) ends at `pos`: a
    /// `ws` method wrapped with `.wrap` runs through its wrapper chain, as in
    /// the walk; otherwise the built-in `<!ww> \s*` (`ws_rule_end`).
    // Cost: O(w), w = the whitespace run at `pos`; with a wrapped `ws`, one
    // call of the wrapper chain.
    #[inline]
    pub(super) fn rx_ws_at(&mut self, chars: &[char], pos: usize, pkg: Symbol) -> Option<usize> {
        if let Some(end) = self.try_wrapped_token_end(chars, pos, pkg, "ws") {
            return end;
        }
        if let Some(end) = self.user_sigspace_ws_end(chars, pos, pkg) {
            return end;
        }
        super::super::regex_helpers::ws_rule_end(chars, pos)
    }
}

/// The one-grapheme atom tested right after the run at `pc`, past any op that
/// neither consumes nor can fail (closing a capture group, filing an alias):
/// it is tested at the position the run gave back to. `None` when anything
/// else comes first.
// Cost: O(k), k = the capture-closing ops skipped (as many as groups the run
// ends).
pub(super) fn next_atom_after_run(program: &RxProgram, pc: u32) -> Option<usize> {
    program.ops[pc as usize + 1..].iter().find_map(|op| match *op {
        RxOp::CloseCapture { .. } | RxOp::Named { .. } => None,
        RxOp::Atom(next) => Some(Some(next as usize)),
        _ => Some(None),
    })?
}
