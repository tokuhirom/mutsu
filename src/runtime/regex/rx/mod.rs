//! The compiled regex engine of ADR-0135: a `RegexPattern` compiled to a flat
//! instruction program ([`RxProgram`]) and run by one backtracking loop
//! (`rx_vm`).
//!
//! Slice A (#10251) covers the regular core of the language: one-grapheme
//! atoms, zero-width assertions, groups, capture groups (nested ones in
//! capture levels of their own, `rx_levels`), aliases, backreferences, the
//! `<(` / `)>` markers, sequential alternation (`||`), and greedy / frugal /
//! ratcheted / counted / separated quantifiers over any of these. Slice B
//! (#10252) adds `|` alternation, ranked by the walk's LTM key (`rx_ltm`),
//! lookaround, `:i` / `:m` and `&`. Slice C (#10253) adds the call-out atoms
//! that run Raku code on the caller's interpreter: `{ … }`, `<?{ … }>`,
//! `<!{ … }>` and `:my` declarations (`Code`, `VarDecl`), then the
//! interpolation atoms: a capture-isolated group (`<$rx>`), `$x` of an in-regex
//! `:my` lexical and `<{ … }>` (`DropCapture`, `CapAtom`). Slice D (#10254) adds
//! the `<subrule>` call (`Call`): a plain rule or a proto runs as a frame in the
//! run's own loop (`rx_frame`, `rx_call`), any other callee goes through the
//! walk's producer, and a quantified call (`<x>*`) is a loop of committed calls;
//! `~` goal matches compile too. A pattern
//! holding anything else is declined as a whole and keeps the tree walk
//! (ADR-0135 D5); the reason is reported under `MUTSU_VM_STATS`.
//!
//! What an atom *accepts* is never restated here (ADR-0135 D4): a consuming
//! atom is tested by `match_consuming_atom` and a zero-width assertion by
//! `regex_match_atom_in_pkg`, the functions the walk itself uses. Captures go
//! into the walk's own `CapStore` through the walk's own delta builders
//! (`capture_group_delta`, `store_apply_named_capture`), so a compiled match
//! produces the captures the walk would have produced.

mod rx_atom;
mod rx_call;
mod rx_call_plan;
mod rx_call_symbolic;
mod rx_capture_ops;
mod rx_compile;
mod rx_compile_compound;
mod rx_entry;
mod rx_frame;
mod rx_levels;
mod rx_ltm;
mod rx_scan;
mod rx_scope;
mod rx_temporize;
mod rx_vm;

pub(super) use rx_entry::{EndsWanted, ignoremark_strips_subject};
pub(super) use rx_compile::pattern_contains_code;
use crate::runtime::regex_types::{RegexAtom, RegexToken};

/// One instruction. Register operands index [`RxProgram::nregs`] registers;
/// `u32` operands are program counters or table indexes.
#[derive(Clone, Copy, Debug)]
pub(super) enum RxOp {
    /// Match the one-grapheme atom `atoms[i]` at `pos`, advancing past it.
    Atom(u32),
    /// `atoms[atom]` repeated `min..=max` times (`max == u32::MAX`: no
    /// bound): every iteration is matched up front, then the loop exits at
    /// the longest count, giving back one iteration per backtrack down to
    /// `min` — or, when `possessive` (ratchet), never giving back. The
    /// frugal form stays a `Repeat` loop.
    AtomRun {
        atom: u32,
        min: u32,
        max: u32,
        possessive: bool,
    },
    /// The built-in `<.ws>` that `:sigspace` inserts (`RegexAtom::WsRule`):
    /// advance past its one, committed end (`rx_ws_at`).
    Ws,
    /// Test the zero-width assertion `atoms[i]` at `pos`.
    Assert(u32),
    /// `pos` is the start of the subject (a nested pattern's leading `^`).
    AssertStart,
    /// `pos` is the end of the subject (a pattern's trailing `$`).
    AssertEnd,
    /// Push a choice point resuming at `alt`, continue at `prefer`.
    Split {
        prefer: u32,
        alt: u32,
    },
    Jmp(u32),
    /// `regs[r] = pos`.
    Mark(u16),
    /// `regs[r] =` the positional-capture count of the store.
    PosBase(u16),
    /// `regs[r] =` the backtrack-stack height.
    Height(u16),
    /// Drop every choice point above `regs[r]` (ratchet).
    Cut(u16),
    /// `regs[r] = 0`.
    CtrZero(u16),
    /// `regs[r] += 1`.
    CtrInc(u16),
    /// A quantifier's loop head over counter `ctr`: below `min` iterations the
    /// body is mandatory; at `max` the loop exits; in between both are tried,
    /// the body first when `greedy`.
    Repeat {
        ctr: u16,
        min: u32,
        max: u32,
        body: u32,
        exit: u32,
        greedy: bool,
    },
    /// Evaluate the count code of the `** { … }` quantifier `toks[tok]` when the
    /// quantifier is reached (`eval_regex_repeat_code`), and store its bounds in `regs[min]` and `regs[max]`
    /// (`usize::MAX`: no bound). Fails when the code does.
    RepeatCount {
        tok: u32,
        min: u16,
        max: u16,
    },
    /// [`RxOp::Repeat`] with its bounds read from registers.
    RepeatDyn {
        ctr: u16,
        min: u16,
        max: u16,
        body: u32,
        exit: u32,
        greedy: bool,
    },
    /// The end of one iteration of a nullable loop body that began at
    /// `regs[start]`: fail when it consumed nothing and, after `regs[ctr]`
    /// iterations, such an iteration no longer counts toward `min..=max`
    /// (`max == u32::MAX`: no bound) — the walk's `zero_width_iter_counts`.
    ZeroIter {
        ctr: u16,
        start: u16,
        min: u32,
        max: u32,
    },
    /// [`RxOp::ZeroIter`] with its bounds read from registers (`usize::MAX`:
    /// no maximum), for a nullable `** { … }` body.
    ZeroIterDyn {
        ctr: u16,
        start: u16,
        min: u16,
        max: u16,
    },
    /// `pos` has moved past `regs[start]` (a separated quantifier's step).
    Advanced {
        start: u16,
    },
    /// `regs[ctr] >= min` (a separated quantifier's minimum count).
    AtLeast {
        ctr: u16,
        min: u32,
    },
    /// `regs[ctr] >= regs[min]` (a `** { … } % sep` quantifier's minimum).
    AtLeastReg {
        ctr: u16,
        min: u16,
    },
    /// `regs[ctr] <= regs[max]` (`usize::MAX`: no bound), for the first atom
    /// of a `** { … } % sep` quantifier, which is not under its loop head.
    AtMostReg {
        ctr: u16,
        max: u16,
    },
    /// Open a capture level for a `( … )` whose body captures (`rx_levels`).
    OpenCapture,
    /// Open an inline level: part of the enclosing level's regex (a `&`
    /// conjunction's first branch), so code inside it sees the enclosing
    /// level's captures and match start as well as its own.
    OpenInline,
    /// Open the level of one iteration of the unseparated quantifier
    /// `toks[tok]` whose body runs code (`plain_iter_needs_view`): an inline
    /// level whose code sees the iterations appended since `regs[pos_base]`
    /// folded, with this one's own captures folded in place (the walk's
    /// `regex_match_plain_view`). `ClosePlainIter` merges its captures back.
    OpenPlainIter {
        tok: u32,
        pos_base: u16,
    },
    /// Close an `OpenPlainIter` level, merging its captures into the enclosing
    /// level as a `[ … ]`'s are merged (`group_merge_delta`).
    ClosePlainIter,
    /// Open the level of one iteration of the separated quantifier `toks[tok]`
    /// whose earlier iterations were collected since `regs[base]` — an atom's,
    /// or a separator's when `sep`: an inline level whose code sees the
    /// iterations folded so far, with this one's own captures folded in place.
    /// `name_sets[names]` are the names under the token.
    OpenSepIter {
        tok: u32,
        base: u16,
        sep: bool,
        names: u32,
    },
    /// Open a capture level for a capture-isolated group (`<$rx>`): a regex of
    /// its own, so it inherits none of the enclosing level's `:my` lexicals.
    OpenIsolated,
    /// Close a `( … )` opened at `regs[start]`: its captures are the level
    /// `OpenCapture` opened when `nested`, else none.
    CloseCapture {
        start: u16,
        nested: bool,
    },
    /// Close the capture level `OpenCapture` opened for a capture-isolated
    /// group (`<$rx>`) and drop its captures.
    DropCapture,
    /// Match `atoms[i]`, whose match reads or writes captures (a
    /// backreference, a `<(` / `)>` marker) or runs a nested pattern (`<{ … }>`,
    /// `<~~>`), through its shared definition (`regex_leaf_atom`), and
    /// merge the capture delta it returns.
    CapAtom(u32),
    /// The lookaround `atoms[i]` (`<?before …>`, `<!after …>`): its body runs
    /// as a nested run of its own program, which sees none of the enclosing
    /// captures but shares its `:my` lexicals. Zero-width: it passes or fails,
    /// and files the lexicals the body's code wrote.
    Look(u32),
    /// Apply `toks[tok]`'s `$<name>=` / `$N=` alias over `regs[start]..pos`,
    /// with the positional count at token start in `regs[pos_base]`.
    Named {
        tok: u32,
        start: u16,
        pos_base: u16,
    },
    /// Apply `toks[tok]`'s `%<name>=` hash capture over `regs[start]..pos`,
    /// with the positional count its key and value slots start at in
    /// `regs[pos_base]` (`apply_hash_capture`).
    HashCap {
        tok: u32,
        start: u16,
        pos_base: u16,
    },
    /// The empty arm of `toks[tok]`'s `?`: reserve the atom's capture slots
    /// (Nil, or an empty list under a nested list quantifier), apply the
    /// alias where the walk does, and mark nested list-quantified names, as
    /// `zero_arms[plan]` says.
    ZeroArm {
        tok: u32,
        pos_base: u16,
        plan: u32,
    },
    /// Mark every capture name in `name_sets[names]` (the names under a
    /// quantified token) quantified, before its first iteration.
    QuantNames {
        names: u32,
    },
    /// Fold the quantified `toks[tok]`'s per-iteration capture slots, pushed
    /// since the positional count `regs[pos_base]`, into one list per slot.
    Fold {
        tok: u32,
        pos_base: u16,
    },
    /// `regs[r] =` the number of collected separated-quantifier iterations.
    SepBase(u16),
    /// Close the innermost capture level as one collected iteration: a
    /// separator's when `sep`, else an atom's.
    Collect {
        sep: bool,
    },
    /// The end of the separated quantifier `toks[tok]`: fold the iterations
    /// collected since `regs[base]` into its capture delta; `name_sets[names]`
    /// are the names under it.
    SepEmit {
        tok: u32,
        base: u16,
        names: u32,
    },
    /// `regs[r] =` the innermost level's capture-trail length (`CapStore::mark`).
    CapMark(u16),
    /// The end of a separated quantifier whose iterations filed their (named
    /// only) captures straight into the enclosing level since the trail length
    /// `regs[base]` (ADR-10488 D3): mark quantified every name in
    /// `name_sets[names]` and every name an iteration filed under, as folding
    /// the iterations' own levels would have.
    SepNames {
        base: u16,
        names: u32,
    },
    /// The end of a `&` conjunction `toks[tok]` whose first branch ran in
    /// the capture level opened at `regs[start]`: every other branch must
    /// match exactly `regs[start]..pos` (a nested run of its own program);
    /// all branches' captures then merge into the enclosing level. When
    /// `seeded` (an other branch runs code or reads a `$x` lexical), each
    /// nested run starts from the enclosing level's view.
    ConjTail {
        tok: u32,
        start: u16,
        seeded: bool,
    },
    /// A `|` alternation, `ltm_alts[i]`: rank its branches at `pos` by the
    /// walk's LTM key and enter them best first, each lower-ranked one only
    /// when everything above it has failed (ADR-0135 D4).
    LtmAlt(u32),
    /// The end of one `||` branch: pad the alternation `alts[alt]`'s
    /// positional slot space past what the branch took since `regs[pos_base]`
    /// (unless `suppress_padding`), and mark its list-valued names quantified.
    AltTail {
        alt: u32,
        pos_base: u16,
        suppress_padding: bool,
    },
    /// A call-out: run the `{ … }` block, `<?{ … }>` or `<!{ … }>` assertion
    /// `atoms[i]` on the caller's interpreter and merge the capture delta it
    /// returns (`regex_code_atom`). Fails when an assertion
    /// fails or the block dies.
    Code(u32),
    /// A call-out: run the `:my` / `:our` declaration `atoms[i]` and merge the
    /// lexicals it declared (`regex_var_decl_atom`).
    VarDecl(u32),
    /// A call-out: run the `:temp` / `:let` statement held by the code atom
    /// `atoms[i]`, and keep what it saved until the rule ends (`rx_temporize`).
    Temporize(u32),
    /// A call-out: run the `$( … )` / `@( … )` atom `atoms[i]`, whose code
    /// yields a pattern (or a list of them), and enter the ends it matches at
    /// `pos` highest priority first, each with its capture delta (as a frame
    /// of its own when it runs in a frame-running loop). The lower-priority ends wait
    /// on the backtrack stack as one choice point.
    InterpEnds(u32),
    /// Install the closure scope of the spliced Regex value `atoms[atom]` (a
    /// `CaptureIsolatedGroupScoped`) for its body, keeping the scope's handle
    /// in register `slot` (`rx_scope`).
    ScopeEnter {
        atom: u32,
        slot: u16,
    },
    /// Uninstall the scope `ScopeEnter` installed into register `slot`.
    ScopeExit {
        slot: u16,
    },
    /// A scoped `[:m …]` group, `atoms[i]`: its ends at `pos`, matched over
    /// the mark-stripped subject and mapped back
    /// (`regex_match_ends_from_caps_in_pkg`, which runs the body's own program
    /// there), entered highest priority first with the group's capture delta.
    GroupEnds(u32),
    /// A `<subrule>` call, `atoms[atom]` (ADR-0135 D3). The callee is resolved
    /// when the call is reached: a plain rule whose program exists runs as an
    /// [`rx_frame::Frame`] in this same loop, and its ends are entered one at a
    /// time as it returns; any other callee (a proto, one with arguments, a
    /// left-recursive one) is asked for its ends up front by the growing-seed
    /// loop (`regex_lr_seed`, an eager call) and they are entered highest
    /// priority first. `commit` (the call's token is
    /// ratcheted) drops every other end the moment the first one is entered.
    Call {
        atom: u32,
        commit: bool,
    },
    /// The end of a `~` goal match's goal, which ran in a capture level of its
    /// own after the inner pattern's (`Collect`ed since `regs[base]`): close it
    /// and merge both levels' captures into the enclosing one, the goal's first
    /// (the order the walk's `GoalMatch` arm merges them).
    GoalEnd {
        base: u16,
    },
    /// The goal matched: the failure handler the inner pattern's end pushed at
    /// `regs[height]` is not needed (the choice points above it, the goal's own
    /// other ends, stay).
    GoalOk {
        height: u16,
    },
    /// The goal found no match after an end of the inner pattern: record the
    /// failure (`record_goal_failure`) for the "expected goal" report, and fail.
    GoalFail {
        tok: u32,
    },
    /// A quantifier whose range is empty (`a ** 3..1`), reached: raise
    /// "Quantifier range is empty" (`X::Syntax::Regex::QuantifierValue`), as
    /// the walk does where it reaches the atom, and fail.
    EmptyRange,
    /// A `~` that is not between two atoms (`/ a ~ /`), reached: raise
    /// "Unrecognized regex metacharacter ~", as rakudo does at compile time,
    /// and fail.
    BareTilde,
    /// A complete match ending at `pos`; in a callee frame, the return.
    Match,
}

/// A compiled pattern. A pure function of the pattern (a `<subrule>` compiles to
/// a call carrying its atom, resolved when the call is reached, so no program is
/// keyed by package), memoized in its `PatternEngineCaches`.
pub(crate) struct RxProgram {
    pub(super) ops: Vec<RxOp>,
    pub(super) atoms: Vec<RegexAtom>,
    /// Per atom: whether it is tested under `:i` (its pattern level's flag).
    pub(super) atom_ic: Vec<bool>,
    /// Per atom: it sits in a mark-exact level (`[:!m …]`, `\x[E1]` in a
    /// `:m` scope), which a markless program tests on the subject's own
    /// grapheme, marks included (#18847).
    pub(super) atom_exact: Vec<bool>,
    /// A mark-exact level holds an op other than an atom, an assertion, a
    /// group or a backreference, so no markless program is made of it.
    pub(super) exact_uncovered: bool,
    /// Compiled for a whole-`:m` rule run as a frame over the caller's own
    /// subject ([`rx_compile::compile_markless`]): every consuming atom tests
    /// the mark-stripped base of the grapheme at `pos` and consumes the whole
    /// grapheme, so positions stay in the subject's coordinates.
    pub(super) markless: bool,
    pub(super) toks: Vec<RegexToken>,
    /// One per `||`: its shared positional width and list-valued names.
    pub(super) alts: Vec<super::regex_helpers::AlternationListFlags>,
    /// The capture-name sets `QuantNames`, `SepEmit` and `SepNames` mark,
    /// interned once when the pattern compiles: they are a function of the
    /// pattern, which the walk recomputes (as strings) at every execution.
    pub(super) name_sets: Vec<Box<[crate::symbol::Symbol]>>,
    /// One per `ZeroArm`: what the empty arm of a `?` writes.
    pub(super) zero_arms: Vec<ZeroArmPlan>,
    pub(super) nregs: usize,
    /// Whether the program runs Raku code or reads an in-regex lexical (a
    /// `Code`, `VarDecl` or `<{ … }>` op, or a `$x` interpolation). The
    /// position-only matcher treats code atoms as inert and has no lexicals to
    /// read, so it must not run a program that has any.
    pub(super) has_code: bool,
    /// Whether that code may redispatch (`callsame`), so that a frame of the
    /// program keeps the arguments of its call (`regex_rule_dispatch`).
    pub(super) redispatches: bool,
    /// The `:my $*x = …` declarations of the pattern, as
    /// `Interpreter::enter_grammar_dynvar_decls` takes them: one inside a group
    /// is bound at the rule's entry and initialized where the group runs it.
    pub(super) dynvar_decls: Box<[String]>,
    /// Whether the program holds a `Call` op, so a run of it may switch frames.
    pub(super) has_call: bool,
    /// The program is straight: one-grapheme atoms (`Atom`) one after another,
    /// then `Match`. Such a run takes no choice point, captures nothing and
    /// runs no code, so its one possible end is its atoms matched in order
    /// (`rx_straight_end`), which a look-around body answers without entering
    /// a nested run.
    pub(super) straight: bool,
    /// The first op that is not a capture-span bookkeeping op (`Mark`,
    /// `PosBase`): where a leading run starts when the pattern opens with a
    /// capture group or alias (`(\w+) …`, `$<k>=[\w+] …`). See
    /// `rx_scan::leading_run`.
    pub(super) lead_pc: u32,
    /// One per `|`: its token (in `toks`) and each branch's first op.
    pub(super) ltm_alts: Vec<LtmAltTable>,
    /// Per-atom printable-ASCII acceptance sets, each probed the first time
    /// that atom is matched (see `rx_atom`): a grammar compiles a program
    /// per rule and most of their atoms are never reached on a given input,
    /// so probing every atom of a program on its first run cost a large
    /// grammar's first parse ~160M instructions (#17640).
    pub(super) ascii: Box<[std::sync::OnceLock<Option<u128>>]>,
    /// The pattern's derived slots, read for [`Self::declared_ratchet`] when a
    /// call enters this program as a frame. Shared, not copied: the flag is set
    /// when the body is parsed for a subrule call, which can come after the
    /// program was first compiled from the same pattern.
    pub(super) derived: std::sync::Arc<crate::runtime::regex_types::PatternDerived>,
    /// The call-site id of atom 0 (ADR-22757 R1): atom `i`'s `Call` op keeps
    /// its plan under id `call_site_base + i` (`rx_call_plan`). `u32::MAX`
    /// for a program without calls, or when the ids ran out.
    pub(super) call_site_base: u32,
}

impl RxProgram {
    /// Whether the program is the body of a `rule` or `token`, whose result a
    /// call commits to whatever the call site's own ratchet.
    // Cost: O(1).
    pub(super) fn declared_ratchet(&self) -> bool {
        self.derived
            .declared_ratchet
            .load(std::sync::atomic::Ordering::Relaxed)
    }
}

/// What the empty arm of a `?` writes, computed when the pattern compiles.
pub(super) struct ZeroArmPlan {
    /// The atom's capture slots, each Nil or (`true`) an empty list
    /// (`capture_group_list_flags`).
    pub(super) flags: Box<[bool]>,
    /// The names under a nested list quantifier, which render as empty lists
    /// (`collect_nested_list_quantified_names`).
    pub(super) list_names: Box<[crate::symbol::Symbol]>,
    /// Whether the token's own alias is applied over the empty span.
    pub(super) named_zero_capture: bool,
}

/// A compiled `|`: the alternation token (`toks[tok]`, whose atom holds the
/// branches the LTM ranking measures) and the pc each branch starts at.
pub(super) struct LtmAltTable {
    pub(super) tok: u32,
    pub(super) pcs: Box<[u32]>,
    /// The NFA of all the branches, measured once per ranking
    /// (`ltm_rank_alternation`).
    pub(super) nfa: super::regex_ltm_nfa::LtmNfaSlots,
    /// The `|` sits in a mark-exact level (`atom_exact`), so a markless
    /// program ranks it on the subject itself, marks included.
    pub(super) exact: bool,
}
