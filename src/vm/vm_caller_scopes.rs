//! The declaration scopes of a caller, put aside while a callee runs.

use super::*;
use crate::runtime::scope_stack::ScopeFrame;

/// The loop and block scopes that are open in a caller. A callee that saw them
/// would register its own `my $x` there, and the caller's loop or block exit
/// would then restore (clobber) it:
///
/// - `sub f($n){ my $r=0; my @w=(1,); while @w.splice { f($n-1) if $n>0; $r+=10 }; $r }`
///   returned 0 instead of 10;
/// - `sub f($n){ my $r=0; { $r=10; f($n-1) if $n>0 }; $r }` returned 0.
pub(super) struct DeclarationScopes {
    loop_local_vars: ScopeFrame,
    loop_local_saved_env: ScopeFrame,
    block_declared_vars: ScopeFrame,
    /// The active loop parameters (ADR-0023).
    active_loop_param_names: ScopeFrame,
    active_loop_rw_param_names: ScopeFrame,
}

/// What a light sub call puts aside of its caller's scopes.
pub(super) struct LightCallerScopes {
    declarations: DeclarationScopes,
    /// `:=` / sigilless bind pairs are per-frame slot indices: a callee's
    /// pairs must neither see the caller's nor outlive the call (they
    /// accumulated once per call and made every later store scan them).
    local_bind_pairs: Vec<(usize, usize)>,
    /// The names a running closure holds (`frame_authoritative`): in the callee
    /// they mean other variables.
    frame_authoritative: Vec<crate::symbol::Symbol>,
}

impl Interpreter {
    /// Give the callee empty declaration scopes, and answer the caller's.
    // Cost: O(1).
    #[inline]
    pub(super) fn enter_declaration_scopes(&mut self) -> DeclarationScopes {
        DeclarationScopes {
            loop_local_vars: self.topic_state.loop_local_vars.push_frame(),
            loop_local_saved_env: self.topic_state.loop_local_saved_env.push_frame(),
            block_declared_vars: self.lexicals.block_declared_vars.push_frame(),
            active_loop_param_names: self.topic_state.active_loop_param_names.push_frame(),
            active_loop_rw_param_names: self.topic_state.active_loop_rw_param_names.push_frame(),
        }
    }

    /// Give the caller back what [`Self::enter_declaration_scopes`] put aside.
    // Cost: O(1) plus the scopes an abandoned body left open.
    #[inline]
    pub(super) fn leave_declaration_scopes(&mut self, caller: DeclarationScopes) {
        self.topic_state
            .loop_local_vars
            .pop_frame(caller.loop_local_vars);
        self.topic_state
            .loop_local_saved_env
            .pop_frame(caller.loop_local_saved_env);
        self.lexicals
            .block_declared_vars
            .pop_frame(caller.block_declared_vars);
        self.topic_state
            .active_loop_param_names
            .pop_frame(caller.active_loop_param_names);
        self.topic_state
            .active_loop_rw_param_names
            .pop_frame(caller.active_loop_rw_param_names);
    }

    /// [`Self::enter_declaration_scopes`] plus the bind pairs, for a call that
    /// bypasses `push_call_frame`. Every exit path restores them.
    // Cost: O(1).
    #[inline]
    pub(super) fn enter_light_scopes(&mut self) -> LightCallerScopes {
        LightCallerScopes {
            declarations: self.enter_declaration_scopes(),
            local_bind_pairs: std::mem::take(&mut self.local_bind_pairs),
            frame_authoritative: std::mem::take(&mut self.frame_authoritative),
        }
    }

    // Cost: O(1) plus the scopes an abandoned body left open.
    #[inline]
    pub(super) fn leave_light_scopes(&mut self, caller: LightCallerScopes) {
        self.leave_declaration_scopes(caller.declarations);
        self.local_bind_pairs = caller.local_bind_pairs;
        self.frame_authoritative = caller.frame_authoritative;
    }
}
