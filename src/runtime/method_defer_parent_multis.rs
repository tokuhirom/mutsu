//! The `multi` candidates of a parent class in a method's deferral chain, when
//! the call's own arguments do not choose among them.
//!
//! In Rakudo a parent's `multi`s are part of the running dispatch as far as
//! they match the call. When none of them does, or when the running method is
//! no `multi`, reaching the parent class starts a new dispatch with the
//! arguments the chain hands on: `nextwith("a")` out of a candidate for an Int
//! reaches the parent's candidate for a Str, and a chain that hands on
//! arguments nobody takes dies. The frame used to keep only the candidates that
//! match the first call, so both gave Nil. Such candidates now join the frame
//! marked `unmatched` (`matched_deferral_candidates`), and the ones that do not
//! bind are dropped here before the chain advances.

use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

/// The candidates of a deferral chain, each with the class it belongs to, in
/// the order the chain tries them.
pub(super) type RankedCandidates = Vec<(Symbol, std::sync::Arc<MethodDef>)>;

impl Interpreter {
    /// Drop the leading unmatched candidates of the frame at `frame_idx` that
    /// do not take the arguments the chain is about to hand on: `override_args`
    /// or the frame's own. `X::Multi::NoMatch` when that leaves nobody to
    /// answer, a method of the core apart.
    // Cost: one signature match per candidate dropped, plus one.
    pub(super) fn drop_unbinding_parent_multis(
        &mut self,
        frame_idx: usize,
        override_args: Option<&[Value]>,
    ) -> Result<(), RuntimeError> {
        let mut dropped: Option<Symbol> = None;
        loop {
            let frame = &self.dispatch.method_dispatch_stack[frame_idx];
            let (owner, def) = match frame.remaining.first() {
                Some(DeferralEntry::Candidate {
                    owner,
                    def,
                    unmatched: true,
                    ..
                }) => (*owner, std::sync::Arc::clone(def)),
                None if frame.exhausted_falls_through => return Ok(()),
                next if let Some(owner) = dropped
                    && next.is_none_or(|next| {
                        matches!(next, DeferralEntry::Candidate { def, .. } if !def.is_multi)
                    }) =>
                {
                    let args = handed_on_args(frame, override_args);
                    let receiver_class = frame.receiver_class.clone();
                    let invocant = frame.invocant.clone();
                    let method_name = self.deferring_method_name();
                    let signatures =
                        self.format_method_candidate_signatures(owner.as_str(), &method_name, None);
                    let profile = self.format_call_arg_profile(&args);
                    let concrete = !matches!(
                        invocant.view(),
                        ValueView::Package(_) | ValueView::ParametricRole { .. }
                    );
                    return Err(methods_signature_errors::make_multi_no_match_error_detailed(
                        &method_name,
                        &receiver_class,
                        concrete,
                        &profile,
                        &signatures,
                    ));
                }
                _ => return Ok(()),
            };
            let args = handed_on_args(frame, override_args);
            let receiver_class = frame.receiver_class.clone();
            let invocant = frame.invocant.clone();
            if self.deferred_method_candidate_binds(&receiver_class, &def, &args, &invocant)? {
                return Ok(());
            }
            dropped.get_or_insert(owner);
            self.dispatch.method_dispatch_stack[frame_idx]
                .remaining
                .remove(0);
        }
    }

    /// Put the unmatched candidate that takes the innermost frame's arguments
    /// first: `nextcallee` names one before anything else is handed on. When
    /// none takes them, the first stays, for the arguments it will be given.
    // Cost: one signature match per unmatched candidate in front.
    pub(super) fn choose_unmatched_parent_multi(&mut self) -> Result<(), RuntimeError> {
        let Some(frame) = self.dispatch.method_dispatch_stack.last() else {
            return Ok(());
        };
        let front: Vec<_> = frame
            .remaining
            .iter()
            .map_while(|entry| match entry {
                DeferralEntry::Candidate {
                    def,
                    unmatched: true,
                    ..
                } => Some(std::sync::Arc::clone(def)),
                _ => None,
            })
            .collect();
        if front.len() < 2 {
            return Ok(());
        }
        let receiver_class = frame.receiver_class.clone();
        let invocant = frame.invocant.clone();
        let args = frame.args.clone();
        for (at, def) in front.iter().enumerate() {
            if self.deferred_method_candidate_binds(&receiver_class, def, &args, &invocant)? {
                if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut() {
                    frame.remaining.drain(..at);
                }
                break;
            }
        }
        Ok(())
    }

    // Cost: O(|name|).
    fn deferring_method_name(&self) -> String {
        self.dispatch
            .samewith_context_stack
            .last()
            .map(|context| context.name.to_string())
            .unwrap_or_default()
    }
}

/// The arguments the frame's next candidate is called with. A wrapper hands on
/// the invocant as well.
// Cost: O(n), n = arguments.
fn handed_on_args(frame: &MethodDispatchFrame, override_args: Option<&[Value]>) -> Vec<Value> {
    match override_args {
        Some(args) if frame.in_wrapper => args.get(1..).unwrap_or_default().to_vec(),
        Some(args) => args.to_vec(),
        None => frame.args.clone(),
    }
}
