//! The static link of a routine-nested sub's frame (ADR-12529; #8673).
//!
//! A sub declared inside a routine reads a free variable through a hidden
//! alias of the declaring activation (`vm_lexsub_aliases.rs`). The first read
//! of each name in a call found the alias by walking the env from the
//! callee's overlay through every caller below it, so under recursion
//! through siblings -- JSON::Fast's `jsonify` -> `unpretty-associative` ->
//! `jsonify` -- each first read walked the whole recursion depth.
//!
//! A frame now remembers the tier where its alias walk ended: the declaring
//! activation's. A sibling or recursive call declared in the same routine
//! binds its aliases in that same tier, so the callee takes it from its
//! caller's link instead of walking, and further reads in the frame use the
//! link. A frame without a usable link walks as before, so a path that never
//! records one is slower, never wrong. Debug builds check every linked answer
//! against the walk.
//!
//! The links live beside `lexsub_free_cache`, keyed the same way (the frame's
//! invocation id and routine-stack depth), and hold the tier weakly: a link
//! never keeps an activation's variables alive.

use super::*;
use std::sync::Weak;

/// `LexicalState::lexsub_links`: one entry per routine-nested sub frame that
/// read a free variable, innermost last.
pub(crate) type LexSubLinks = std::cell::RefCell<Vec<LexSubLink>>;

/// One frame's static link.
#[derive(Clone)]
pub(crate) struct LexSubLink {
    invocation: u64,
    depth: u32,
    tier: Weak<crate::env::Env>,
}

/// Links kept at most: a recursion deeper than this walks as before.
const LEXSUB_LINKS_CAP: usize = 64;

impl Interpreter {
    /// The alias cell of the running routine-nested sub's free variable
    /// `name`, as [`Self::lexsub_alias_binding`] answers it, read through the
    /// frame's static link when it has one.
    // Cost: O(1) with a link; otherwise the walk's O(d), d = env chain depth.
    pub(super) fn lexsub_alias_binding_linked(
        &self,
        name: &str,
        name_sym: Symbol,
    ) -> Option<Value> {
        if self.lexicals.lexsub_free_aliases.is_empty() || self.active_loop_param_shadows(name) {
            return None;
        }
        let stack = self.routine_stack();
        let depth = stack.len().checked_sub(1)?;
        let frame = &stack[depth];
        if frame.is_block {
            return None;
        }
        let list = self.lexicals.lexsub_free_aliases.get(&frame.name)?;
        let mut aliases = list.iter().filter(|(var, _)| *var == name_sym);
        let (_, alias) = *aliases.next()?;
        if aliases.next().is_some() {
            // Several declarations share the sub's name: the walk picks the one
            // bound in the live chain, which a single tier cannot answer.
            return self.lexsub_alias_binding(name, Some(name_sym)).cloned();
        }
        let env = self.env();
        if let Some(own) = env.overlay_get_sym(alias) {
            return Some(own.clone());
        }
        let answer = self.lexsub_link_read(depth, frame.invocation_id, alias);
        #[cfg(debug_assertions)]
        {
            let walked = self.lexsub_alias_binding(name, Some(name_sym));
            debug_assert!(
                match (&answer, walked) {
                    (Some(linked), Some(walked)) => linked.same_binding(walked),
                    (None, None) => true,
                    _ => false,
                },
                "lexsub static link: `{name}` of `{}` is not what the env walk answers",
                frame.name.as_str()
            );
        }
        answer
    }

    /// [`Self::lexsub_alias_slot_sym`] as an owned value, reading the
    /// alias through the frame's static link when the name is interned.
    // Cost: as `lexsub_alias_binding_linked`, then one latest-cell probe.
    pub(crate) fn lexsub_alias_slot_owned(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<Value> {
        let Some(sym) = name_sym else {
            return self.lexsub_alias_slot_sym(name, None).cloned();
        };
        // A shadowing loop parameter makes both reads below answer `None`.
        self.lexsub_alias_binding_linked(name, sym)
            .or_else(|| self.lexsub_alias_slot_sym(name, Some(sym)).cloned())
    }

    /// `alias` read through the link of the frame at `depth` (invocation
    /// `invocation`): its own, its caller's when that tier binds `alias` too,
    /// or a fresh walk that records one.
    // Cost: O(1) with a link; O(d) for the walk, d = env chain depth.
    fn lexsub_link_read(&self, depth: usize, invocation: u64, alias: Symbol) -> Option<Value> {
        let stack = self.routine_stack();
        let mut links = self.lexicals.lexsub_links.borrow_mut();
        // The frame's own link: the common case once its first read is done.
        if let Some(last) = links.last()
            && last.depth as usize == depth
            && last.invocation == invocation
            && let Some(tier) = last.tier.upgrade()
            && let Some(cell) = tier.overlay_get_sym(alias)
        {
            return Some(cell.clone());
        }
        // Drop the links of frames that have returned.
        while let Some(last) = links.last() {
            let at = last.depth as usize;
            let live = at <= depth
                && stack
                    .get(at)
                    .is_some_and(|f| f.invocation_id == last.invocation);
            if live {
                break;
            }
            links.pop();
        }
        if let Some(last) = links.last() {
            let at = last.depth as usize;
            if at == depth || at + 1 == depth {
                if let Some(tier) = last.tier.upgrade()
                    && let Some(cell) = tier.overlay_get_sym(alias)
                {
                    let cell = cell.clone();
                    if at + 1 == depth && links.len() < LEXSUB_LINKS_CAP {
                        // The caller's declaring activation is this frame's too.
                        links.push(LexSubLink {
                            invocation,
                            depth: depth as u32,
                            tier: Arc::downgrade(&tier),
                        });
                    }
                    return Some(cell);
                }
            }
        }
        let tier = self.env().caller_tier_holding(alias);
        let Some(tier) = tier else {
            drop(links);
            return self.env().get_sym(alias).cloned();
        };
        let cell = tier.overlay_get_sym(alias).cloned();
        let own = links
            .last()
            .is_some_and(|last| last.depth as usize == depth);
        if !own && links.len() < LEXSUB_LINKS_CAP {
            links.push(LexSubLink {
                invocation,
                depth: depth as u32,
                tier: Arc::downgrade(tier),
            });
        }
        cell
    }
}
