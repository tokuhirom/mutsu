//! The slang work of a unit's own parse, replayed by the re-parse that builds
//! its `$*CU` (ADR-17558, #17558).
//!
//! `$*CU` is built from the unit's source text, parsed again
//! (`rakuast::compile_time_compunit`). That parse has no compile-time loader,
//! so a slang `use` in it would activate the slang in the activation
//! interpreter and run the slang's productions a second time (minting a second
//! copy of what the first parse minted). Instead the unit's own parse records
//! here what its slangs gave it -- each activation the parser applied, and
//! each answer a slang host returned for a production or an action override
//! -- and the re-parse of the same text takes those answers back without
//! running anything ([`ReplayGuard`]).
//!
//! The records live with the unit (`unit_source_text::Unit::slang_records`)
//! for its compile phase. A record is keyed by what the re-parse of the same
//! text asks again: the module and literal arguments of a `use`, and for a
//! host answer the rule, the text it matched in (by hash), the offset in that
//! text and, for an action override, the node the core action built.

use crate::compile_time_loader::LoadedExport;
use crate::slang_link::{
    HostAnswer, SlangActivation, SlangDeclarator, SlangRuleOverride, SlangUseArg,
};
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

/// One slang activation the unit's parse applied for a `use`.
struct RecordedActivation {
    module: String,
    args: Option<Vec<SlangUseArg>>,
    rules: Vec<SlangRuleOverride>,
    declarators: Vec<SlangDeclarator>,
    supersede_keywords: Vec<String>,
    /// Whether the activation came with a host (its rules are productions).
    hosted: bool,
    exports: Vec<LoadedExport>,
}

/// What identifies one host call to the re-parse of the same text.
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct AnswerKey {
    action: bool,
    rule: String,
    /// Hash of the text the host matched in.
    text: u64,
    /// Character offset in that text.
    start: usize,
    /// Fingerprint of the core node an action override was handed (0 for a
    /// production).
    node: u64,
}

/// The slang work of one unit's parse.
#[derive(Default)]
pub struct Records {
    activations: RefCell<Vec<RecordedActivation>>,
    /// Every answer given for a key, in the order the parse asked.
    answers: RefCell<HashMap<AnswerKey, Vec<HostAnswer>>>,
}

/// A re-parse in progress that replays `records`.
struct Replay {
    records: Rc<Records>,
    /// The address and length of the text being re-parsed: a parse nested in
    /// it (a module's export scan) is not the replayed one.
    buffer: (usize, usize),
    /// How many answers of each key the re-parse has taken.
    taken: HashMap<AnswerKey, usize>,
    /// The re-parse reached a slang `use` the unit's own parse has not
    /// applied yet (`replayed_activation`).
    unrecorded: bool,
    /// Where that `use` statement starts in the text, once the parser said
    /// (`cut_before`).
    cut: Option<usize>,
}

thread_local! {
    static REPLAY: RefCell<Option<Replay>> = const { RefCell::new(None) };
}

/// While alive, the parse of `source` replays `records`: a slang `use` applies
/// the recorded activation and a slang host answers from the record, and
/// nothing is recorded.
pub struct ReplayGuard(Option<Replay>);

impl ReplayGuard {
    // Cost: O(1).
    pub fn enter(records: Rc<Records>, source: &str) -> Self {
        let replay = Replay {
            records,
            buffer: (source.as_ptr() as usize, source.len()),
            taken: HashMap::new(),
            unrecorded: false,
            cut: None,
        };
        Self(REPLAY.with(|r| r.replace(Some(replay))))
    }
}

impl Drop for ReplayGuard {
    fn drop(&mut self) {
        let previous = self.0.take();
        REPLAY.with(|r| *r.borrow_mut() = previous);
    }
}

/// Whether a parse that only rebuilds a unit's tree from its source is in
/// progress ([`replayed_compunit`]): the unit's own parse already ran it.
// Cost: O(1).
pub fn replaying() -> bool {
    REPLAY.with(|r| r.borrow().is_some())
}

/// The records host calls of the parse in progress go to: the innermost unit's
/// while it compiles from source text, `None` during a replay.
// Cost: O(1).
pub fn recording_target() -> Option<Rc<Records>> {
    if replaying() {
        return None;
    }
    crate::unit_source_text::innermost_slang_records()
}

// Cost: O(n), n = length of `text`.
fn text_hash(text: &str) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    text.hash(&mut hasher);
    hasher.finish()
}

/// The key of a production `rule` matched at character offset `start` of `text`.
// Cost: O(n), n = length of `text`.
pub fn hook_key(rule: &str, text: &str, start: usize) -> AnswerKey {
    AnswerKey {
        action: false,
        rule: rule.to_string(),
        text: text_hash(text),
        start,
        node: 0,
    }
}

/// The key of the action override `rule` over `node`, at character offset
/// `start` of `source`.
// Cost: O(n + m), n = length of `source`, m = size of `node`.
pub fn action_key(
    rule: &str,
    node: &crate::rakuast::Item,
    source: &str,
    start: usize,
) -> AnswerKey {
    AnswerKey {
        action: true,
        rule: rule.to_string(),
        text: text_hash(source),
        start,
        node: crate::unit_source_text::tree_fingerprint(node),
    }
}

/// Record the answer a host gave for `key`.
// Cost: O(1) amortized.
pub fn record_answer(records: &Records, key: AnswerKey, answer: &HostAnswer) {
    records
        .answers
        .borrow_mut()
        .entry(key)
        .or_default()
        .push(answer.clone());
}

/// The recorded answer for `key` in the replay in progress: the next one the
/// unit's parse gave for it (the last one again once they are used up). An
/// error when no replay is in progress or the unit's parse never asked.
// Cost: O(1).
pub fn replayed_answer(key: &AnswerKey) -> HostAnswer {
    REPLAY.with(|r| {
        let mut replay = r.borrow_mut();
        let replay = replay
            .as_mut()
            .ok_or_else(|| format!("slang '{}': no recorded parse to replay", key.rule))?;
        let answers = replay.records.answers.borrow();
        let found = answers.get(key).filter(|found| !found.is_empty());
        let Some(found) = found else {
            return Err(format!(
                "slang '{}': the unit's own parse recorded no answer here",
                key.rule
            ));
        };
        let taken = replay.taken.entry(key.clone()).or_default();
        let answer = found[(*taken).min(found.len() - 1)].clone();
        *taken += 1;
        answer
    })
}

/// Record the slang activation the unit's parse applied for a `use` of
/// `module` with `args`. `loaded` are the routines the loaded module exports
/// to that `use`, for an activation the program interpreter made (whose own
/// exports list is empty).
// Cost: O(r), r = size of the activation.
pub fn record_activation(
    module: &str,
    args: Option<&[SlangUseArg]>,
    activation: &SlangActivation,
    loaded: Vec<LoadedExport>,
) {
    let Some(records) = recording_target() else {
        return;
    };
    let mut exports = activation.exports.clone();
    exports.extend(loaded);
    records.activations.borrow_mut().push(RecordedActivation {
        module: module.to_string(),
        args: args.map(<[SlangUseArg]>::to_vec),
        rules: activation.rules.clone(),
        declarators: activation.declarators.clone(),
        supersede_keywords: activation.supersede_keywords.clone(),
        hosted: activation.host.is_some(),
        exports,
    });
}

/// The activation the unit's parse applied for a `use` of `module` with
/// `args`, when the parse of `buffer` (its address and length) is a replay:
/// its host answers from the record. `None` when no replay of that text is in
/// progress; `Some(Err)` when the unit's parse recorded no such activation.
// Cost: O(a), a = recorded activations.
pub fn replayed_activation(
    module: &str,
    args: Option<&[SlangUseArg]>,
    buffer: (usize, usize),
) -> Option<Result<SlangActivation, String>> {
    REPLAY.with(|r| {
        let mut replay = r.borrow_mut();
        let replay = replay.as_mut().filter(|replay| replay.buffer == buffer)?;
        let activations = replay.records.activations.borrow();
        let Some(found) = activations
            .iter()
            .find(|a| a.module == module && a.args.as_deref() == args)
        else {
            drop(activations);
            replay.unrecorded = true;
            return Some(Err(format!(
                "the unit's own parse recorded no activation of '{module}'"
            )));
        };
        Some(Ok(SlangActivation {
            rules: found.rules.clone(),
            declarators: found.declarators.clone(),
            supersede_keywords: found.supersede_keywords.clone(),
            host: found.hosted.then(crate::slang_link::replay),
            exports: found.exports.clone(),
        }))
    })
}

/// Note that the `use` statement starting at `statement` failed to activate
/// its slang: when that is a re-parse reaching a `use` the unit's own parse
/// has not applied yet, the re-parse can build the unit up to it
/// ([`replayed_compunit`]).
// Cost: O(1).
pub fn cut_before(statement: &str) {
    REPLAY.with(|r| {
        let mut replay = r.borrow_mut();
        let Some(replay) = replay.as_mut().filter(|replay| replay.unrecorded) else {
            return;
        };
        let (start, len) = replay.buffer;
        let at = (statement.as_ptr() as usize).wrapping_sub(start);
        if at < len && replay.cut.is_none() {
            replay.cut = Some(at);
        }
    });
}

/// The `$*CU` of the unit `source` is the text of: its parse again, replaying
/// what its slangs gave its own parse (`records`) instead of running them.
///
/// A module that reads `$*CU` while the unit's parse is still at its `use`
/// (a `sub EXPORT` pushing a CHECK phaser) can come before a later slang
/// `use` of the unit, which the records do not hold yet. `$*CU` is then the
/// unit parsed so far, up to that `use`, as rakudo's is at that point; the
/// unit's check code builds it again from the whole text
/// (`unit_source_text::refresh_cu_resolution`).
// Cost: as [`crate::rakuast::compile_time_compunit`], once per slang `use` not
// yet applied.
pub fn replayed_compunit(
    source: &str,
    records: Rc<crate::slang_replay::Records>,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) -> Option<crate::rakuast::Item> {
    let (built, cut) = {
        let _replay = ReplayGuard::enter(Rc::clone(&records), source);
        // The unit's own parse reported its warnings: rebuilding `$*CU`
        // from its source must not report them again.
        let mut built = None;
        crate::parser::capture_parse_warnings(|| {
            built = crate::rakuast::compile_time_compunit(
                &crate::scope::NameScope::default(),
                source,
                imported,
                imported_type,
            )
            .ok();
        });
        (
            built,
            REPLAY.with(|r| r.borrow().as_ref().and_then(|replay| replay.cut)),
        )
    };
    match (built, cut) {
        (Some(cu), _) => Some(cu),
        (None, Some(cut)) if source.is_char_boundary(cut) => {
            replayed_compunit(&source[..cut], records, imported, imported_type)
        }
        _ => None,
    }
}
