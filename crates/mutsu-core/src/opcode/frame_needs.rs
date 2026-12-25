//! What a routine needs from the frame that runs it (ADR-23784 D1).
//!
//! [`FrameNeeds`] is one set of bits per body and per routine. A call path
//! that cannot provide a feature names it in a mask of refusals and tests that
//! mask once; it does not ask the routine's fields one by one. The bits that
//! only the body decides are computed here ([`CompiledCode::frame_needs`]);
//! the routine's traits, signature and return spec add theirs in the VM
//! (`vm_frame_needs`), which knows what its light binders can check.
//!
//! Which path provides what is the path's mask, not the bit's business.

use super::CompiledCode;
use crate::op_frame_class::FrameOpClass;

/// A set of frame features. See the module docs.
#[derive(Clone, Copy, PartialEq, Eq, Default, Debug)]
pub struct FrameNeeds(u64);

macro_rules! frame_needs_bits {
    ($($(#[$doc:meta])* $name:ident = $bit:expr;)*) => {
        impl FrameNeeds {
            $($(#[$doc])* pub const $name: FrameNeeds = FrameNeeds(1 << $bit);)*

            const NAMES: &'static [(&'static str, FrameNeeds)] =
                &[$((stringify!($name), FrameNeeds::$name)),*];
        }
    };
}

frame_needs_bits! {
    // --- The body ---
    /// A `state` variable (a bare `$` is one).
    STATE = 0;
    /// A `once` block, whose store is keyed by the routine's clone.
    ONCE = 1;
    /// A direct `samewith` call.
    SAMEWITH = 2;
    /// `callframe`, `CALLER::`, `&?ROUTINE` or `&?BLOCK`.
    CALLER_FRAME = 3;
    /// `nqp::usecapture` / `nqp::savecapture`.
    CALL_CAPTURE = 4;
    /// A routine or subset declared directly in the body, which the registry
    /// must forget on return.
    INNER_ROUTINE = 5;
    /// A class declared in the body.
    CLASS_DECL = 6;
    /// An enum declared in the body, whose names live in the frame's env.
    ENUM_DECL = 7;
    /// `callsame` and its relatives.
    DISPATCHER = 8;
    /// The body may read the implicit `%_`.
    NAMED_SLURPY_READ = 9;
    /// A name is looked up at run time in the static scope.
    NAME_LOOKUP = 10;
    /// A write to a variable of an enclosing scope.
    FREE_VAR_WRITE = 11;
    /// A read of `$_`.
    TOPIC_READ = 12;
    /// A write of `$_`.
    TOPIC_WRITE = 13;
    /// A read or write of `$/` or `$!`.
    ROUTINE_STATE = 14;

    // --- The routine ---
    /// `is rw`: the call sets up an lvalue return.
    RW_RESULT = 20;
    /// `is raw`: the result is not decontainerized.
    RAW_RESULT = 21;
    /// `is cached`.
    CACHED = 22;
    /// A declaration in the body that goes through the registry: a routine, a
    /// subset, a package.
    REGISTERS_DECL = 23;
    /// The body creates closures or calls code values: the frame is a root of
    /// its own, named after the routine.
    OWN_ROOT = 24;
    /// A return spec that is not checked through the routine's own cache.
    RETURN_UNCACHED = 25;
    /// A return spec no light return check handles.
    RETURN_GENERAL = 26;

    // --- The signature ---
    /// An explicit empty signature, which rejects every argument.
    EMPTY_SIGNATURE = 32;
    /// There is at least one declared parameter.
    PARAMS = 33;
    /// There are placeholder parameters (`$^a`).
    PLACEHOLDER_PARAMS = 34;
    /// The parameters' slots were not computed.
    PARAM_SLOTS_UNKNOWN = 35;
    /// A named parameter.
    PARAM_NAMED = 36;
    /// A `*%o` the named plan fills.
    PARAM_NAMED_SLURPY = 37;
    /// A `where` clause.
    PARAM_WHERE = 38;
    /// A `where` that is a regex match, whose `$/` the body sees.
    PARAM_WHERE_MATCH = 39;
    /// A parameter type a light bind cannot check, but which a dispatch that
    /// chose this routine has checked.
    PARAM_TYPE_BY_DISPATCH = 40;
    /// A literal parameter or a nameless one of such a type.
    PARAM_NAMELESS = 41;
    /// A parameter the light named-call plan does not bind.
    PARAM_UNPLANNED = 42;
    /// A positional parameter the positional-light bind does not take, for a
    /// reason with no bit of its own.
    PARAM_NOT_POSITIONAL_LIGHT = 43;

    /// A `where` clause the light prologue does not run
    /// (`positional_prologue::positional_where_deferrable`).
    PARAM_WHERE_GENERAL = 44;

    /// An op whose use of the frame is not modelled
    /// ([`FrameOpClass::Unsupported`]), so a new op sets it until it is
    /// classified. The light paths build a frame and run such an op; a path
    /// that runs a body without one must refuse it.
    UNKNOWN = 63;
}

impl FrameNeeds {
    /// Nothing.
    pub const NONE: FrameNeeds = FrameNeeds(0);

    /// Both sets together.
    // Cost: O(1).
    #[inline]
    #[must_use]
    pub const fn with(self, other: FrameNeeds) -> FrameNeeds {
        FrameNeeds(self.0 | other.0)
    }

    /// `self`, with `bit` when `cond` holds.
    // Cost: O(1).
    #[inline]
    #[must_use]
    pub const fn with_if(self, cond: bool, bit: FrameNeeds) -> FrameNeeds {
        if cond { self.with(bit) } else { self }
    }

    /// Whether any feature of `mask` is needed.
    // Cost: O(1).
    #[inline]
    pub const fn any_of(self, mask: FrameNeeds) -> bool {
        self.0 & mask.0 != 0
    }

    /// The names of the set bits, for a trace or a test.
    // Cost: O(b), b = the defined bits.
    pub fn names(self) -> Vec<&'static str> {
        Self::NAMES
            .iter()
            .filter(|(_, bit)| self.any_of(*bit))
            .map(|(name, _)| *name)
            .collect()
    }
}

/// A [`FrameNeeds`] computed on first use. Cloning yields an empty memo: a
/// clone may be adapted before it runs and must answer from its own shape.
#[derive(Debug, Default)]
pub struct FrameNeedsMemo(std::sync::OnceLock<FrameNeeds>);

impl Clone for FrameNeedsMemo {
    // Cost: O(1).
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl FrameNeedsMemo {
    /// The memoized set.
    // Cost: O(1) after the first call, which costs `compute`.
    #[inline]
    pub fn get_or_init(&self, compute: impl FnOnce() -> FrameNeeds) -> FrameNeeds {
        *self.0.get_or_init(compute)
    }
}

/// `MUTSU_CALL_FRAME=full` (ADR-23784 D6): every call of a routine binds and
/// runs with all the steps of the general frame, so `t/` run with it and
/// without it compares the short paths with the general one. Routine kernels, the
/// specializing tier and TRIR bodies, which run a call without that frame, are
/// off with it. Methods and closures have call paths of their own and are not
/// covered.
// Cost: O(1) after the first call.
#[inline]
pub fn full_frames() -> bool {
    static FULL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *FULL.get_or_init(|| std::env::var("MUTSU_CALL_FRAME").is_ok_and(|v| v == "full"))
}

impl CompiledCode {
    /// What this body needs from its frame. Asked at run time only: the
    /// compiler is still filling the fields it reads.
    // Cost: O(1) after the first call, O(ops) for that one.
    #[inline]
    pub fn frame_needs(&self) -> FrameNeeds {
        self.frame_needs_memo
            .get_or_init(|| self.compute_frame_needs())
    }

    // Cost: O(ops).
    fn compute_frame_needs(&self) -> FrameNeeds {
        FrameNeeds::NONE
            .with_if(!self.state_locals.is_empty(), FrameNeeds::STATE)
            .with_if(self.has_once, FrameNeeds::ONCE)
            .with_if(self.uses_samewith, FrameNeeds::SAMEWITH)
            .with_if(self.uses_callframe, FrameNeeds::CALLER_FRAME)
            .with_if(self.uses_capture, FrameNeeds::CALL_CAPTURE)
            .with_if(self.declares_inner_routines(), FrameNeeds::INNER_ROUTINE)
            .with_if(!self.class_decl_plans.is_empty(), FrameNeeds::CLASS_DECL)
            .with_if(!self.my_declared_enum_sym.is_empty(), FrameNeeds::ENUM_DECL)
            .with_if(self.uses_dispatcher, FrameNeeds::DISPATCHER)
            .with_if(self.may_observe_named_slurpy, FrameNeeds::NAMED_SLURPY_READ)
            .with_if(self.static_name_lookup, FrameNeeds::NAME_LOOKUP)
            .with_if(
                !self.free_var_writes.is_empty() || !self.free_var_container_writes.is_empty(),
                FrameNeeds::FREE_VAR_WRITE,
            )
            .with_if(self.reads_topic, FrameNeeds::TOPIC_READ)
            .with_if(self.writes_topic, FrameNeeds::TOPIC_WRITE)
            .with_if(
                self.uses_routine_state || self.sets_routine_state,
                FrameNeeds::ROUTINE_STATE,
            )
            .with_if(
                self.ops
                    .iter()
                    .any(|op| op.frame_class() == FrameOpClass::Unsupported),
                FrameNeeds::UNKNOWN,
            )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Two features sharing a bit would make every mask that names one refuse
    /// the other.
    #[test]
    fn every_feature_has_a_bit_of_its_own() {
        let mut seen = FrameNeeds::NONE;
        for (name, bit) in FrameNeeds::NAMES {
            assert!(!seen.any_of(*bit), "{name} shares its bit");
            seen = seen.with(*bit);
        }
    }

    #[test]
    fn a_body_reports_the_features_it_contains() {
        let mut code = CompiledCode::new();
        assert_eq!(code.frame_needs(), FrameNeeds::NONE);
        code = code.clone();
        code.has_once = true;
        code.uses_callframe = true;
        assert_eq!(code.frame_needs().names(), ["ONCE", "CALLER_FRAME"]);
    }

    #[test]
    fn a_clone_answers_from_its_own_shape() {
        let code = CompiledCode::new();
        assert!(!code.frame_needs().any_of(FrameNeeds::ONCE));
        let mut adapted = code.clone();
        adapted.has_once = true;
        assert!(adapted.frame_needs().any_of(FrameNeeds::ONCE));
    }
}
