//! Type words replayed in a slot frame (ADR-22636 D3, #18267).
//!
//! A slot frame shares its caller's env handle, so a by-name read in its
//! body would resolve through the caller's chain, not the method's unit. A
//! bare type word (`Node`, `Node.new(...)`) is admitted all the same through
//! an answer recorded from the lean frame and replayed under guards:
//!
//! - **Record.** The first calls run in the lean frame, whose own
//!   `GetBareWord` fills the site memo of the method's code. Once every
//!   recorded site's memo holds the type object of its own name, with no
//!   package context, the plan builds the slot body with each such
//!   `GetBareWord` replaced by a `LoadConst` of that type object
//!   ([`Interpreter::slot_replay_body`]). A memo that holds anything else
//!   (an enum value, a constant, a type of another name) keeps the lean
//!   frame for good.
//! - **Guard.** Per call ([`Interpreter::slot_replay_guard_ok`]): the
//!   registry write generation is the recorded one, and for each replayed
//!   name no frame anywhere holds lexical storage of it
//!   (`may_have_lexical_storage`), no env binds it or its term key to
//!   anything but its own type (`env_leaves_type_name_as`, whose
//!   `FOREIGN_BINDING` latch answers in O(1)), and no module hides it
//!   (`bare_name_visible_here`). With those, every chain resolves the name as
//!   the method's unit does, so the caller's chain answers what the lean
//!   frame's root would have.
//!
//! A `CallMethodMut` whose receiver is such a word (`Node.new(:$v)`) keeps
//! its own arm: its by-name receiver bookkeeping reads the type word, which
//! the guard holds to its type.

use super::*;

/// The type words a slot body reads by name, and the body that replays
/// them once recorded (module docs).
#[derive(Debug)]
pub(crate) struct SlotReplay {
    /// The constant indices of the body's `GetBareWord` sites.
    sites: Box<[u32]>,
    /// Every type word the body reads: the `GetBareWord` names and the
    /// receiver names of `CallMethodMut` on a type word.
    names: Box<[Symbol]>,
    /// The recorded body and the registry write generation it holds for;
    /// `None` once a site's answer proved not replayable.
    recorded: std::sync::OnceLock<Option<(std::sync::Arc<CompiledCode>, u64)>>,
}

/// Whether the bare word `name` is a plain type word a slot body may
/// replay: no smiley, no parameterization, not a `CORE::` or `::`-anchored
/// spelling.
// Cost: O(m), m = name bytes.
pub(super) fn replayable_type_word(name: &str) -> bool {
    !name.is_empty()
        && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !name.starts_with("CORE::")
        && !name.contains(['[', '(', '<', '{', '$', '@', '%', '&'])
        && crate::runtime::types::strip_type_smiley(name).0 == name
}

/// The type words of the slot body `cc` that [`slot_frame_body_ok`](super::vm_method_slot_frame::slot_frame_body_ok) admitted
/// (`GetBareWord` sites and `CallMethodMut` receivers on a type word);
/// `None` when it reads none.
// Cost: O(n), n = ops, once per plan.
pub(super) fn slot_replay_of(cc: &CompiledCode) -> Option<SlotReplay> {
    let mut sites = Vec::new();
    let mut names: Vec<Symbol> = Vec::new();
    let mut note = |name: Symbol| {
        if !names.contains(&name) {
            names.push(name);
        }
    };
    for op in &cc.ops {
        match *op {
            OpCode::GetBareWord(idx, _) => {
                sites.push(idx);
                note(cc.const_sym(idx));
            }
            OpCode::CallMethodMut {
                target_slot: None,
                target_name_idx,
                ..
            } => note(cc.const_sym(target_name_idx)),
            _ => {}
        }
    }
    (!names.is_empty()).then(|| SlotReplay {
        sites: sites.into(),
        names: names.into(),
        recorded: std::sync::OnceLock::new(),
    })
}

impl Interpreter {
    /// The slot body of a plan whose body reads type words: the recorded
    /// one, recording it now when every site's memo is warm (module docs);
    /// `None` while a site is cold, after a refusal, or when the registry
    /// moved since the recording.
    // Cost: O(1) once recorded; O(s) per call while recording, s = sites.
    pub(super) fn slot_replay_body<'p>(
        &self,
        replay: &'p SlotReplay,
        cc: &CompiledCode,
    ) -> Option<&'p CompiledCode> {
        let generation = self.types.registry_write_generation();
        let recorded = match replay.recorded.get() {
            Some(recorded) => recorded,
            None => {
                let sites = cc.constants.len();
                let mut answers = Vec::with_capacity(replay.sites.len());
                for &idx in replay.sites.iter() {
                    // A cold site: the lean frame has not resolved it yet.
                    let (value, context) =
                        cc.bareword_sites.cached(sites, idx as usize, generation)?;
                    let own_type = context.is_none()
                        && matches!(value.view(), ValueView::Package(sym)
                            if sym == cc.const_sym(idx));
                    if !own_type {
                        return replay.recorded.get_or_init(|| None).as_ref().map(|r| &*r.0);
                    }
                    answers.push(value);
                }
                let mut body = super::vm_method_slot_frame::slot_frame_body_code(cc);
                for (&idx, value) in replay.sites.iter().zip(answers) {
                    let at = body.add_unshared_constant(value);
                    for op in &mut body.ops {
                        if matches!(*op, OpCode::GetBareWord(i, _) if i == idx) {
                            *op = OpCode::LoadConst(at);
                        }
                    }
                }
                replay
                    .recorded
                    .get_or_init(|| Some((std::sync::Arc::new(body), generation)))
            }
        };
        let (body, recorded_generation) = recorded.as_ref()?;
        (*recorded_generation == generation).then_some(&**body)
    }

    /// The per-call guard of a replayed body (module docs).
    // Cost: O(w), w = replayed names, each O(1) while its latches are clear.
    pub(super) fn slot_replay_guard_ok(&self, replay: &SlotReplay) -> bool {
        replay.names.iter().all(|&name| {
            !crate::symbol::may_have_lexical_storage(name)
                && self.env_leaves_type_name_as(name, name)
                && self.bare_name_visible_here(name)
        })
    }
}
