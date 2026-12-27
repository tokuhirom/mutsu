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
//! marked `unmatched` (`matched_deferral_candidates`), and the new dispatch is
//! made here when the chain gets to them.

use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

/// The candidates of a deferral chain, each with the class it belongs to, in
/// the order the chain tries them.
pub(super) type RankedCandidates = Vec<(Symbol, std::sync::Arc<MethodDef>)>;

impl Interpreter {
    /// Start the new dispatch when the innermost chain, the frame at
    /// `frame_idx`, has reached unmatched candidates: the ones that take the
    /// arguments it hands on (`override_args`, or the frame's own) stay, now
    /// matched, and the others go. `X::Multi::NoMatch` when that leaves nobody
    /// to answer, a method of the core apart.
    // Cost: one signature match per unmatched candidate in front.
    pub(super) fn dispatch_parent_multis(
        &mut self,
        frame_idx: usize,
        override_args: Option<&[Value]>,
    ) -> Result<(), RuntimeError> {
        let frame = &self.dispatch.method_dispatch_stack[frame_idx];
        let front = frame.unmatched_front();
        let Some((owner, _)) = front.first() else {
            return Ok(());
        };
        let owner = *owner;
        let args = handed_on_args(frame, override_args);
        let takers = self.takers_of(frame_idx, &front, &args)?;
        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
        frame.replace_front(front.len(), &takers);
        let answered = match frame.remaining.first() {
            None => frame.exhausted_falls_through,
            Some(DeferralEntry::Candidate { def, .. }) => def.is_multi,
            Some(_) => true,
        };
        if answered {
            return Ok(());
        }
        let receiver_class = frame.receiver_class.clone();
        let concrete = !matches!(
            frame.invocant.view(),
            ValueView::Package(_) | ValueView::ParametricRole { .. }
        );
        let method_name = self.deferring_method_name();
        let signatures =
            self.format_method_candidate_signatures(owner.as_str(), &method_name, None);
        let profile = self.format_call_arg_profile(&args);
        Err(methods_signature_errors::make_multi_no_match_error_detailed(
            &method_name,
            &receiver_class,
            concrete,
            &profile,
            &signatures,
        ))
    }

    /// Choose among unmatched candidates by the innermost frame's arguments:
    /// `nextcallee` names one before anything else is handed on. When none
    /// takes them they all stay, for the arguments the callee will be given.
    // Cost: one signature match per unmatched candidate in front.
    pub(super) fn choose_unmatched_parent_multi(&mut self) -> Result<(), RuntimeError> {
        let Some(frame_idx) = self.dispatch.method_dispatch_stack.len().checked_sub(1) else {
            return Ok(());
        };
        let frame = &self.dispatch.method_dispatch_stack[frame_idx];
        let front = frame.unmatched_front();
        let args = frame.args.clone();
        let takers = self.takers_of(frame_idx, &front, &args)?;
        if !takers.is_empty() {
            self.dispatch.method_dispatch_stack[frame_idx].replace_front(front.len(), &takers);
        }
        Ok(())
    }

    /// The candidates of `front` that bind `args`. The frame does not hold
    /// which arguments of the call were native values, so when nobody binds
    /// them as they are, a native parameter takes a value of its kind.
    // Cost: at most two signature matches per candidate.
    fn takers_of(
        &mut self,
        frame_idx: usize,
        front: &[(Symbol, std::sync::Arc<MethodDef>)],
        args: &[Value],
    ) -> Result<RankedCandidates, RuntimeError> {
        let takers = self.takers_as_told(frame_idx, front, args)?;
        if !takers.is_empty()
            || !front.iter().any(|(_, def)| {
                resolution_method_rank::has_native_positional_param(&self.types, def)
            })
        {
            return Ok(takers);
        }
        let sources = crate::opcode::ArgSourceNames::with_natives(
            vec![None; args.len()],
            args.iter()
                .zip(0..)
                .filter_map(|(arg, at)| Some((at, native_type_of(arg)?)))
                .collect(),
        );
        let told = self
            .dispatch
            .call_arg_sources
            .replace(std::sync::Arc::new(sources));
        let takers = self.takers_as_told(frame_idx, front, args);
        self.dispatch.call_arg_sources = told;
        takers
    }

    /// The candidates of `front` that bind `args` with the argument sources
    /// at hand.
    // Cost: one signature match per candidate.
    fn takers_as_told(
        &mut self,
        frame_idx: usize,
        front: &[(Symbol, std::sync::Arc<MethodDef>)],
        args: &[Value],
    ) -> Result<RankedCandidates, RuntimeError> {
        let frame = &self.dispatch.method_dispatch_stack[frame_idx];
        let receiver_class = frame.receiver_class.clone();
        let invocant = frame.invocant.clone();
        let role_bindings = self.types.registry().get_role_param_bindings(&receiver_class);
        let mut takers = RankedCandidates::new();
        for (owner, def) in front {
            // A predicate is asked when the candidate's turn comes.
            if self.method_joins_chain(&receiver_class, def, args, role_bindings.as_ref(), &invocant)? {
                takers.push((*owner, std::sync::Arc::clone(def)));
            }
        }
        Ok(takers)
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

impl MethodDispatchFrame {
    /// Replaces each [`DeferralEntry::Proto`] by the candidates behind it.
    // Cost: O(1) without such an entry in the chain's c entries beyond a scan
    // of them, O(c).
    pub(super) fn take_candidates_from_protos(&mut self) {
        if !self
            .remaining
            .iter()
            .any(|entry| matches!(entry, DeferralEntry::Proto { .. }))
        {
            return;
        }
        self.remaining = std::mem::take(&mut self.remaining)
            .into_iter()
            .flat_map(|entry| match entry {
                DeferralEntry::Proto { candidates, .. } => candidates,
                entry => vec![entry],
            })
            .collect();
    }

    /// The unmatched candidates the chain meets next.
    // Cost: O(c), c = those candidates.
    fn unmatched_front(&self) -> RankedCandidates {
        self.remaining
            .iter()
            .map_while(|entry| match entry {
                DeferralEntry::Candidate {
                    owner,
                    def,
                    unmatched: true,
                    ..
                } => Some((*owner, std::sync::Arc::clone(def))),
                _ => None,
            })
            .collect()
    }

    /// Put `matched` in the place of the next `len` entries.
    // Cost: O(r), r = remaining entries.
    fn replace_front(&mut self, len: usize, matched: &[(Symbol, std::sync::Arc<MethodDef>)]) {
        self.remaining.splice(
            ..len,
            matched
                .iter()
                .map(|(owner, def)| DeferralEntry::Candidate {
                    owner: *owner,
                    def: std::sync::Arc::clone(def),
                    wraps_spliced: false,
                    unmatched: false,
                }),
        );
    }
}

/// The native type a plain value unboxes to.
// Cost: O(1).
fn native_type_of(value: &Value) -> Option<Symbol> {
    match value.deref_container().view() {
        ValueView::Int(_) => Some(crate::sym!("int")),
        ValueView::Num(_) => Some(crate::sym!("num")),
        ValueView::Str(_) => Some(crate::sym!("str")),
        _ => None,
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
