//! Resolving a `<subrule>` call for the compiled engine (ADR-0135 D3).
//!
//! A call is a frame in the run's own loop when the callee is a plain rule, or
//! a proto whose candidates all have programs, and a *bridge* to the walk's
//! producer otherwise (D5). The frame shapes are the ones the walk resolves
//! with one end per candidate, with the one difference the compiled engine
//! allows: a rule that calls itself is fine as long as it cannot re-enter *at
//! the same position* (`subrule_cannot_left_reenter`), because a frame, unlike
//! the walk's stream, needs no left-recursion activation to stay sound.

use std::sync::Arc;

use super::super::regex_grammar_cursor::{RuleEntry, RuleSelf};
use super::super::regex_lr_state::lr_name_active;
use super::super::regex_token_candidates::TokenCandidates;
use super::RxProgram;
use super::rx_entry::{candidate_runs_as_frame, markless_program_for, program_for};
use super::rx_call_plan::PlanAnswer;
use super::rx_scope::CallWindow;
use crate::runtime::Interpreter;
use crate::runtime::regex::regex_dynparams::{
    ANY_DYNAMIC_TOKEN_PARAM, ANY_RULE_READS_ROUTINE, SavedDynParams, regex_args_need_window,
};
use crate::runtime::regex::regex_helpers::{
    CODE_ATOMS_INERT, LTM_DECLARATIVE_MODE,
    grammar_dynvar_scope_pop, grammar_dynvar_scope_push, strip_marks_keep_exact_or_all,
};
use crate::runtime::methods_grammar::GrammarDynvarFrame;
use crate::runtime::regex_types::{NamedAtom, RegexAtom, RegexCaptures, RegexPattern};
use crate::symbol::Symbol;
use crate::value::Value;
use crate::vm::vm_stats_regex_vm::record_regex_eager;

/// (rule, caller package) → (token generation, the call's target).
type TargetCache = rustc_hash::FxHashMap<(Symbol, Symbol), (u64, CallTarget)>;

thread_local! {
    /// The verdict for a call, per (rule, caller package),
    /// stamped with the token generation it was reached under — the inline
    /// cache of ADR-0135 D3. Kept only for a rule whose candidates the
    /// argument-less memo holds (a fully static one); anything else is
    /// resolved afresh at every call.
    static TARGETS: std::cell::RefCell<TargetCache> =
        std::cell::RefCell::new(rustc_hash::FxHashMap::default());
}

/// A `<subrule>` call, resolved ([`Interpreter::rx_call_resolve`]).
pub(super) struct ResolvedCall {
    /// The frame it runs as, or why it bridges.
    pub(super) verdict: CallTarget,
    /// The evaluated arguments of a call with arguments.
    pub(super) args: Option<Vec<Value>>,
    /// The arguments as given, when `args` has defaults filled in.
    pub(super) given: Option<Vec<Value>>,
    /// The binding window installed for a frame's callee. The caller owns its
    /// uninstall from here on.
    pub(super) window: Option<CallWindow>,
}

/// What a `<subrule>` call runs as a frame.
#[derive(Clone)]
pub(super) enum CallTarget {
    /// One plain rule: program, dispatch package and declaration package.
    Plain(Arc<RxProgram>, Symbol, Symbol),
    /// A single plain `:m` rule: mark-stripped and markless programs, dispatch
    /// and declaration packages, and candidates. With no subject marks,
    /// the call is a [`CallTarget::Plain`] frame of the first program; over
    /// one that has marks it is a frame of the markless program, whose atoms
    /// compare each grapheme's base (`rx_call_resolve` settles which); with
    /// neither, it is evaluated eagerly over the stripped subject.
    PlainMarkless(
        Arc<RxProgram>,
        Option<Arc<RxProgram>>,
        Symbol,
        Symbol,
        Arc<TokenCandidates>,
    ),
    /// A proto: the `:sym<…>` candidates, ranked at the call by the walk's own
    /// LTM measurement (ADR-0046), of which the first that matches wins. A
    /// whole-`:m` candidate runs its mark-stripped or markless program
    /// (`candidate_program_for`).
    Proto(Arc<TokenCandidates>),
    /// No rule of that name: a builtin (`<.ws>`, `<wb>`, `<alpha>`, …) the walk's
    /// single-candidate arm decides, with at most one end.
    Single,
    /// No rule of that name, but a plain grammar METHOD of it: the method runs
    /// once on the calling frame's cursor and answers at most one end
    /// (`regex_grammar_method_end`).
    Method,
    /// A call evaluated eagerly by the growing-seed loop (`subrule_seed_ends`),
    /// every end up front, and entered highest priority first; the reason is
    /// its `MUTSU_VM_STATS` leaf. Taken by a rule that may re-enter itself at
    /// the same position, or one called while an evaluation of the same name
    /// is live, whose re-entries read the seed (`lr-seed`); and by a callee
    /// with no program of its own (`declined-callee`), most often a `:m` rule,
    /// whose ends the all-ends entry finds by running its mark-stripped
    /// program (anything it does walk, that entry counts as walked).
    Eager(Arc<TokenCandidates>, &'static str),
    /// A token with a wrap chain (`.^find_method('t').wrap(..)`): the wrapper
    /// is user code around the rule's invocation, run once
    /// (`try_wrapped_token_subrule_dispatch`) for at most one end.
    Wrapped,
    /// A rule of a grammar under a custom HOW, whose `find_method` may hand back
    /// a wrapper to run instead (`try_custom_how_subrule_dispatch`); when it
    /// does not, the candidates are evaluated eagerly as for
    /// [`CallTarget::Eager`], with left-recursion bookkeeping forced.
    CustomHow(Arc<TokenCandidates>),
}

/// Whether stripping marks leaves `chars` as they are, so a `:m` pattern
/// matches over exactly this subject. Only the published match target answers
/// (its stripped view is built once per match); a subject that is not it, or a
/// slice of it, is treated as having marks.
// Cost: O(1) once the target's stripped view exists; O(n) to build it on the
// first `:m` use of a match, n = subject chars.
pub(super) fn subject_has_no_marks(chars: &[char]) -> bool {
    crate::runtime::regex::regex_helpers::current_match_target().is_some_and(|target| {
        target.chars().len() == chars.len() && target.stripped().is_unchanged()
    })
}

impl Interpreter {
    /// Resolve the `<subrule>` call `name` made from `pkg`, by a rule whose code
    /// runs in `code_package`, at a position where
    /// the caller's captures are `caps`. A call with arguments evaluates them
    /// here, once, and a bridged call hands them to the walk's producer, so
    /// user code in an argument never runs twice. `None` when an argument
    /// fails to evaluate: the call does not match, as in the walk.
    ///
    /// A frame that needs a binding window (the callee's `$*` parameters, or
    /// an object or closure argument baking cannot carry into its code blocks)
    /// comes back with the window installed (`ResolvedCall::window`): the
    /// caller records it in the run's scopes (`rx_scope`), so backtracking
    /// across the frame removes and re-installs it, and the callee's return
    /// uninstalls it. The window is installed before the callee is resolved,
    /// because its pattern may interpolate a `$*` parameter
    /// (`rule r($*w) { $*w }`), as in the walk.
    // Cost: O(1) expected for an argument-less call without a window (one
    // memoized candidate probe, plus the memoized call-graph verdicts); with
    // arguments, their evaluation and the candidate resolution (memoized per
    // argument list); O(c) more for a proto of c candidates (a program probe
    // each); O(b) for a window of b bindings.
    pub(super) fn rx_call_resolve(
        &mut self,
        name: &NamedAtom,
        site: Option<u32>,
        (pkg, code_package): (Symbol, Option<Symbol>),
        caps: &crate::runtime::regex_types::RegexCaptures,
        chars: &[char],
        pos: usize,
    ) -> Option<ResolvedCall> {
        let spec = name.spec();
        let args = if spec.arg_exprs.is_empty() {
            None
        } else {
            // An argument that reads `self` (`<.helper(self)>`) sees the
            // calling rule's, as the code blocks of a rule do.
            let needs_self = spec
                .arg_exprs
                .iter()
                .any(|e| crate::runtime::regex::regex_code_atom::code_needs_self(e));
            let rule_self = self
                .regex_state
                .take_rule_self()
                .unwrap_or(RuleSelf::EnteredAt { from: pos, pos });
            let self_mark = self.enter_rule_self(needs_self, rule_self, chars, pkg);
            // The arguments are code of the calling rule.
            let eval = |interp: &mut Self| {
                interp.eval_regex_call_args(&spec.arg_exprs, caps, chars, pos)
            };
            let evaluated = match code_package {
                Some(declared) if declared != pkg => {
                    self.in_rule_package(Some(declared), pkg, eval)
                }
                _ => eval(self),
            };
            if let Some(mark) = self_mark {
                self.end_scoped_fixtures(mark);
            }
            let values = evaluated?;
            Some(self.mark_rw_regex_args(spec, pkg, values))
        };
        let (args, given) = match self.rule_args_with_defaults(
            spec,
            pkg,
            args.as_deref().unwrap_or(&[]),
            (chars, pos),
        ) {
            Some(completed) => (Some(completed), Some(args.unwrap_or_default())),
            None => (args, None),
        };
        // A planned argument-less site (ADR-22757 R1) knows its target and
        // whether the callee needs a window.
        let planned = match (&args, site) {
            (None, Some(site)) => self.rx_call_planned(name, site, pkg, chars, pos),
            _ => PlanAnswer::Miss,
        };
        let (window, verdict) = match planned {
            // No candidate of the proto can begin here: no match.
            PlanAnswer::NoCandidate => return None,
            PlanAnswer::Hit(target, window_free) => {
                let window = if window_free
                    && !ANY_DYNAMIC_TOKEN_PARAM.load(std::sync::atomic::Ordering::Relaxed)
                {
                    None
                } else {
                    self.rx_call_window(name, pkg, &[])
                };
                (window, target)
            }
            PlanAnswer::Miss => self.rx_call_unplanned(name, site, pkg, args.as_deref()),
        };
        let verdict = match verdict {
            CallTarget::PlainMarkless(program, markless, sub_pkg, owner_pkg, candidates) => {
                if subject_has_no_marks(chars) {
                    CallTarget::Plain(program, sub_pkg, owner_pkg)
                } else if let Some(markless) = markless {
                    CallTarget::Plain(markless, sub_pkg, owner_pkg)
                } else {
                    CallTarget::Eager(candidates, "ignoremark-callee")
                }
            }
            verdict => verdict,
        };
        // An evaluation of this name is live (a growing-seed loop further up):
        // this call may be its re-entry, which the loop's bookkeeping answers.
        let verdict = match verdict {
            CallTarget::Plain(..) | CallTarget::Proto(_) if lr_name_active(spec.lookup_sym) => {
                let (candidates, _) =
                    self.parsed_subrule_candidates(spec, pkg, args.as_deref().unwrap_or(&[]));
                CallTarget::Eager(candidates, "lr-seed")
            }
            verdict => verdict,
        };
        // User dispatch around the rule's invocation, which the walk's
        // producer tries before anything else: a wrapped token, then a custom
        // HOW's `find_method` for a call that names rules.
        // Asked once per call: both the wrapped-token check here and the
        // rule frame's routine slot depend on it, and each ask takes the
        // registry's read lock.
        let any_wraps = self.types.has_any_wrap_chains();
        let verdict = if any_wraps
            && self.token_method_has_wrap_chain(pkg.as_str(), &spec.lookup_name)
        {
            CallTarget::Wrapped
        } else if !self.types.registry().grammar_custom_how.is_empty()
            && matches!(
                verdict,
                CallTarget::Plain(..) | CallTarget::Proto(_) | CallTarget::Eager(..)
            )
        {
            let (candidates, _) =
                self.parsed_subrule_candidates(spec, pkg, args.as_deref().unwrap_or(&[]));
            CallTarget::CustomHow(candidates)
        } else {
            verdict
        };
        // Only a call the engine evaluates keeps the window: the producer
        // installs its own.
        let window = match (&verdict, window) {
            (CallTarget::Plain(..) | CallTarget::Proto(_), window) => {
                let own = match &verdict {
                    CallTarget::Plain(program, ..) => &program.dynvar_decls[..],
                    _ => &[],
                };
                self.rx_call_rule_frame(name, (chars, pos, pkg), own, window, any_wraps)
            }
            // An eager call holds the window around its evaluation only; the
            // seed loop pushes the routine frame itself, around each
            // candidate's evaluation (`subrule_candidate_ends_with_frame`).
            (CallTarget::Eager(..) | CallTarget::Wrapped | CallTarget::CustomHow(_), window) => {
                self.rx_call_rule_frame(name, (chars, pos, pkg), &[], window, any_wraps)
                    .map(|w| CallWindow { routine: None, ..w })
            }
            (_, Some(saved)) => {
                self.restore_subrule_dynamic_params(saved);
                None
            }
            (_, None) => None,
        };
        Some(ResolvedCall {
            verdict,
            args,
            given,
            window,
        })
    }

    /// Install the binding window a call of `name` with `args` runs its callee
    /// in, when it needs one: what the walk's producer installs around the
    /// callee's whole match (`install_subrule_dynamic_params`).
    // Cost: O(1) when no rule declares a `$*` parameter, no argument is opaque
    // and the call cannot name a lexical; else O(a + b), a = the arguments,
    // b = the bindings installed.
    pub(super) fn rx_call_window(
        &mut self,
        name: &NamedAtom,
        pkg: Symbol,
        args: &[Value],
    ) -> Option<SavedDynParams> {
        let spec = name.spec();
        // `<&r>` naming a lexical Regex: its defining scope joins the window,
        // since its code blocks read it where the cursor reaches them.
        if crate::runtime::regex::regex_lexical_ref::may_name_lexical_regex(spec) {
            return self.install_subrule_dynamic_params(spec, pkg, args);
        }
        if !ANY_DYNAMIC_TOKEN_PARAM.load(std::sync::atomic::Ordering::Relaxed)
            && !regex_args_need_window(args)
        {
            // The callee's runtime parameters (`regex_rule_params`), then its
            // `"…"` atoms' qq thunks, run at rule entry: both are read from the
            // window.
            let prior = self.install_runtime_rule_params(
                &spec.lookup_name,
                spec.lookup_sym,
                pkg,
                args,
                None,
            );
            return self.install_subrule_qq_thunks(&spec.lookup_name, pkg, prior);
        }
        self.install_subrule_dynamic_params_named(&spec.lookup_name, pkg, args, None)
    }

    /// A proto candidate's own window: its `:my $*x` declarations, entered
    /// when the call dispatches to it rather than at the proto call, so a
    /// sibling candidate never runs them (#20742).
    // Cost: O(1) when the program's grammar declares no `:my $*x`; else one
    // hash probe, plus the initializers' evaluation for a candidate that
    // declares some.
    pub(super) fn rx_candidate_window(
        &mut self,
        name: &NamedAtom,
        sym: Option<&str>,
        entered: (&[char], usize, Symbol),
    ) -> Option<CallWindow> {
        if self.regex_state.grammar_rule_dynvar_decls.is_empty() {
            return None;
        }
        let frame = self.enter_grammar_candidate_dynvars(
            &name.spec().lookup_name,
            sym,
            RuleEntry::cursor(entered),
        )?;
        let (saved, keys) = crate::runtime::methods_grammar::into_window_parts(frame);
        Some(CallWindow {
            saved,
            attach: keys.clone(),
            scope_keys: Some(keys),
            routine: None,
        })
    }

    /// Enter the declarations `decls` of a regex the grammar's table does not
    /// list ([`RxProgram::dynvar_decls`]), under the conditions of
    /// `enter_grammar_rule_dynvars`.
    // Cost: O(1) without declarations; else O(d), d = the declarations, plus
    // their initializers.
    fn enter_own_dynvars(
        &mut self,
        decls: &[String],
        entry: RuleEntry<'_>,
    ) -> Option<GrammarDynvarFrame> {
        if decls.is_empty()
            || LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
            || CODE_ATOMS_INERT.with(std::cell::Cell::get)
        {
            return None;
        }
        self.enter_grammar_dynvar_decls(decls, entry)
    }

    /// [`Self::enter_own_dynvars`] for an eagerly evaluated call of the rule
    /// `name` whose candidate is `parsed`.
    // Cost: as `enter_own_dynvars`, plus one hash probe.
    pub(in crate::runtime::regex) fn enter_candidate_own_dynvars(
        &mut self,
        name: &str,
        parsed: &RegexPattern,
        entry: RuleEntry<'_>,
    ) -> Option<GrammarDynvarFrame> {
        let program = program_for(parsed)?;
        if program.dynvar_decls.is_empty() || self.grammar_rule_declares_dynvars(name) {
            return None;
        }
        self.enter_own_dynvars(&program.dynvar_decls, entry)
    }

    /// The whole window of a call that runs as a frame (`any_wraps`: whether
    /// any method wrap is installed, as the caller asked): `params` (what
    /// [`Self::rx_call_window`] installed) and then the callee's own `:my $*x`
    /// declarations, initialized for this invocation as the walk does at rule
    /// entry (`enter_grammar_rule_dynvars`), or, for a regex the grammar's table
    /// does not list, `own_decls`. The declarations are entered only
    /// once the call is known to be a frame, so a bridged call, whose producer
    /// enters its own, never runs an initializer twice.
    // Cost: O(1) when the program's grammar declares no `:my $*x`; else one
    // hash probe, plus the initializers' evaluation for a rule that declares
    // some.
    fn rx_call_rule_frame(
        &mut self,
        name: &NamedAtom,
        (chars, pos, pkg): (&[char], usize, Symbol),
        own_decls: &[String],
        params: Option<SavedDynParams>,
        any_wraps: bool,
    ) -> Option<CallWindow> {
        let rule_frame = if self.grammar_rule_declares_dynvars(&name.spec().lookup_name) {
            self.enter_grammar_rule_dynvars(
                &name.spec().lookup_name,
                None,
                RuleEntry::cursor((chars, pos, pkg)),
            )
        } else {
            // A regex that is no rule of the grammar being parsed.
            self.enter_own_dynvars(own_decls, RuleEntry::cursor((chars, pos, pkg)))
        };
        let routine = (any_wraps
            || ANY_RULE_READS_ROUTINE.load(std::sync::atomic::Ordering::Relaxed))
        .then(|| (pkg, name.spec().lookup_sym));
        if params.is_none() && rule_frame.is_none() && routine.is_none() {
            return None;
        }
        let mut saved = params.unwrap_or_default();
        let mut attach = self.window_attach_keys(&saved, &name.spec().lookup_name, pkg);
        let scope_keys = rule_frame.map(|frame| {
            let (frame_saved, keys) = crate::runtime::methods_grammar::into_window_parts(frame);
            saved.extend(frame_saved);
            attach.extend(keys.iter().cloned());
            keys
        });
        Some(CallWindow {
            saved,
            attach,
            scope_keys,
            routine,
        })
    }

    /// The shape `<name>` called from `pkg` runs as.
    // Cost: O(1) expected: one memoized candidate probe, plus the memoized
    // call-graph verdicts for the rule, per call; O(c) more for a proto of c
    // candidates (a program probe each).
    fn rx_call_target(&mut self, name: &NamedAtom, pkg: Symbol) -> CallTarget {
        let spec = name.spec();
        // `<&r>` may name a lexical Regex, a value of this call's scope: never
        // cached.
        if crate::runtime::regex::regex_lexical_ref::may_name_lexical_regex(spec) {
            return self.resolve_call_target(name, pkg);
        }
        // Nor is a grammar that the executing routine's class declares.
        if self.literal_qualified_spec(spec, pkg).is_some() {
            return self.resolve_call_target(name, pkg);
        }
        let generation =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        let (memo_sym, _) = crate::runtime::regex::regex_token_resolve::spec_resolution_key(spec);
        let key = (memo_sym, pkg);
        if let Some(hit) = TARGETS.with(|c| {
            c.borrow()
                .get(&key)
                .filter(|(cached, _)| *cached == generation)
                .map(|(_, target)| target.clone())
        }) {
            return hit;
        }
        let target = self.resolve_call_target(name, pkg);
        // A target from the executing method's lexical rule (#21432) is this
        // call site's, not the name's in `pkg`.
        if crate::runtime::regex::regex_token_resolve::parsed_candidates_are_memoized(memo_sym, pkg)
            && self.frame_lexical_spec(spec).is_none()
        {
            TARGETS.with(|c| {
                c.borrow_mut().insert(key, (generation, target.clone()));
            });
        }
        target
    }

    /// [`Self::rx_call_target`] with the one verdict a method definition can
    /// change, and so is never cached: a call with no rule of its name that
    /// names a plain grammar METHOD calls the method.
    // Cost: O(1) expected.
    pub(super) fn rx_call_target_checked(&mut self, name: &NamedAtom, pkg: Symbol) -> CallTarget {
        let target = self.rx_call_target(name, pkg);
        // A cached "no rule" verdict does not see the executing method's
        // lexical rules (#21432).
        if matches!(target, CallTarget::Single) && self.frame_lexical_spec(name.spec()).is_some() {
            return self.resolve_call_target(name, pkg);
        }
        if matches!(target, CallTarget::Single) && self.subrule_names_user_method(name.spec(), pkg)
        {
            return CallTarget::Method;
        }
        target
    }

    /// [`Self::rx_call_target`]'s cache miss: resolve the rule's candidates and
    /// decide the shape of the call.
    fn resolve_call_target(&mut self, name: &NamedAtom, pkg: Symbol) -> CallTarget {
        let spec = name.spec();
        let (candidates, raw_empty) = self.parsed_subrule_candidates(spec, pkg, &[]);
        if raw_empty {
            return CallTarget::Single;
        }
        self.call_target_from_candidates(name, pkg, candidates)
    }

    /// The shape of a call to the resolved `candidates`: a plain rule, a proto,
    /// or why it bridges.
    pub(super) fn call_target_from_candidates(
        &mut self,
        name: &NamedAtom,
        pkg: Symbol,
        candidates: Arc<TokenCandidates>,
    ) -> CallTarget {
        let spec = name.spec();
        // Several candidates and no proto, and no signature wins the dispatch:
        // the call dies as it does in rakudo, instead of running any of them.
        if candidates.dispatch_failed() {
            self.park_protoless_dispatch_error(&spec.lookup_name, pkg);
            return CallTarget::Single;
        }
        // Candidates none of which parses: a call of no rule, as in the walk.
        if candidates.is_empty() {
            return CallTarget::Single;
        }
        // `:m` remaps positions across the whole result set, which the all-ends
        // entry does over the mark-stripped subject. A single plain rule that
        // could be a frame is offered one (`PlainMarkless`), because a frame
        // enters its ends lazily: over a mark-free subject as compiled, over
        // one with marks as its markless compile.
        if candidates.iter().any(|(parsed, _, _, _)| parsed.ignore_mark) {
            if let [(parsed, sub_pkg, owner_pkg, None)] = &candidates[..]
                && self.subrule_cannot_left_reenter(spec.lookup_sym, pkg)
                && let stripped = strip_marks_keep_exact_or_all(parsed)
                && let Some(program) = program_for(&stripped)
            {
                let markless = markless_program_for(&stripped).cloned();
                return CallTarget::PlainMarkless(
                    Arc::clone(program),
                    markless,
                    *sub_pkg,
                    *owner_pkg,
                    candidates.clone(),
                );
            }
            // A proto whose every candidate runs as a frame over any subject is
            // one like any other: its ranking strips the marks itself, and the
            // entry picks each candidate's program (`candidate_program_for`).
            if !candidates
                .iter()
                .all(|(parsed, _, _, sym)| sym.is_some() && candidate_runs_as_frame(parsed))
            {
                return CallTarget::Eager(candidates, "ignoremark-callee");
            }
        }
        // Several candidates without a proto (multi rules) dedup their ends
        // across each other, which the growing-seed loop does; so does a mix
        // of both.
        let proto = candidates.iter().all(|(_, _, _, sym)| sym.is_some());
        if !proto && (candidates.len() != 1 || candidates[0].3.is_some()) {
            return CallTarget::Eager(candidates, "multi-candidate");
        }
        // A wrapped proto candidate (`^find_method('p:sym<a>').wrap(..)`) is
        // user code around that candidate's invocation, like a wrapped rule.
        if proto
            && candidates
                .iter()
                .filter_map(|(_, _, _, sym)| sym.as_deref())
                .any(|k| self.proto_candidate_has_wrap_chain(pkg, &spec.lookup_name, k))
        {
            return CallTarget::Eager(candidates, "wrapped-candidate");
        }
        // The caller's `:i` is NOT lent to a proto candidate's body, any more
        // than to a plain callee (rakudo: `token TOP { :i <t> }` over
        // `token t:sym<a> { a b }` does not match "aB"). Entering the candidates
        // as lazy frames also keeps the actions of `||` branches the match never
        // reaches from firing: an eager call computed every end of the body up
        // front.
        if !self.subrule_cannot_left_reenter(spec.lookup_sym, pkg) {
            return CallTarget::Eager(candidates, "lr-seed");
        }
        if candidates
            .iter()
            .any(|(parsed, _, _, _)| !candidate_runs_as_frame(parsed))
        {
            return CallTarget::Eager(candidates, "declined-callee");
        }
        if proto {
            return CallTarget::Proto(candidates);
        }
        let (parsed, sub_pkg, owner_pkg, _) = &candidates[0];
        match program_for(parsed) {
            Some(program) => CallTarget::Plain(Arc::clone(program), *sub_pkg, *owner_pkg),
            None => CallTarget::Eager(candidates, "declined-callee"),
        }
    }

    /// Evaluate a call the engine does not enter as a frame — a
    /// [`CallTarget::Eager`], [`CallTarget::Wrapped`] or
    /// [`CallTarget::CustomHow`] call — with the call's `window` installed for
    /// the evaluation only (it is eager, so nothing resumes in it), and the
    /// window's final values filed on each end's Match for its action, as the
    /// walk's producer files them. LOWEST PRIORITY FIRST.
    // Cost: the target's evaluation, plus O(b + e·b) to install, read back and
    // file a window of b bindings on e ends.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn rx_eager_call_ends(
        &mut self,
        atom: &RegexAtom,
        target: &CallTarget,
        window: Option<CallWindow>,
        args: &[Value],
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        options: (bool, bool),
    ) -> Vec<(usize, RegexCaptures)> {
        let RegexAtom::Named(name) = atom else {
            return Vec::new();
        };
        let spec = name.spec();
        if let Some(keys) = window.as_ref().and_then(|w| w.scope_keys.as_ref()) {
            grammar_dynvar_scope_push(keys.iter().cloned());
        }
        // The growing-seed loop evaluates the candidates eagerly, through the
        // all-ends entry: an eager call on `MUTSU_VM_STATS`.
        match target {
            CallTarget::Eager(_, why) => record_regex_eager(why),
            CallTarget::CustomHow(_) => record_regex_eager("custom-how"),
            _ => {}
        }
        let mut out = match target {
            CallTarget::Eager(candidates, _) => {
                self.subrule_seed_ends(spec, candidates, chars, pos, pkg, args, false, options)
            }
            CallTarget::Wrapped => self
                .try_wrapped_token_subrule_dispatch(spec, chars, pos, pkg, args)
                .unwrap_or_default(),
            CallTarget::CustomHow(candidates) => {
                match self.try_custom_how_subrule_dispatch(spec, chars, pos, pkg, args) {
                    Some(ends) => ends,
                    None => self
                        .subrule_seed_ends(spec, candidates, chars, pos, pkg, args, true, options),
                }
            }
            _ => {
                debug_assert!(false, "not an eager call target");
                Vec::new()
            }
        };
        let Some(window) = window else {
            return out;
        };
        let values: Vec<(String, Value)> = window
            .attach
            .iter()
            .filter_map(|key| self.env.get(key).map(|v| (key.clone(), v.clone())))
            .collect();
        if window.scope_keys.is_some() {
            grammar_dynvar_scope_pop();
        }
        self.restore_subrule_dynamic_params(window.saved);
        if !values.is_empty() {
            for (_, caps) in out.iter_mut() {
                crate::runtime::regex::regex_dynparams::attach_grammar_dynvars_to_named_caps(caps, atom, &values);
            }
        }
        out
    }
}
