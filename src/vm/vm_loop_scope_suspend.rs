//! The dynamic variables of a loop body that a lazy `gather` or a parked
//! `await` suspends in.
//!
//! A suspension leaves the body's `my $*x` in the env, where the resumed body
//! and what it calls look it up. What the name meant before the loop is kept
//! with the suspended frame, so that the resumed loop can put it back when it
//! ends.

use super::vm_control_ops::ForLoopSpec;
use super::*;
use crate::runtime::utils::is_dynamic_name;
use crate::value::{HiddenDynamic, SuspendedLoopScope};

/// The dynamic variables that the body of a `gather` declares outside its
/// blocks and loops, while a bounded pull runs it.
#[derive(Debug)]
pub(crate) struct GatherBodyDynamics {
    /// The body's code object (its ops' address).
    pub(super) code: usize,
    /// The open loop scopes at the body's own level.
    pub(super) loop_depth: usize,
    pub(super) names: Vec<Symbol>,
}

/// The names of a `for` loop's own parameters that copy their element, and of
/// those that alias it.
///
/// ADR-0023: a copying parameter is a fresh, readonly, per-iteration binding
/// independent of value type. Recording it lets `block_captured_scalars` keep a
/// spawned `start {}`'s capture of the loop parameter off the cross-thread
/// bare-name lane even when the item is not a "plain" scalar type (e.g. an
/// Instance). An `<->`/rw loop parameter writes back to the source element, so
/// it stays on its pre-ADR path.
///
/// The parameters that ALIAS the source element (`is rw` / `<->` / sigilless
/// `\v` / a `.kv` value slot) are the second set. A closure over one of these
/// reads through the element container, so it must not be frozen into a
/// per-iteration snapshot -- see
/// `Interpreter::active_loop_rw_param_names`. The two sets are disjoint.
// Cost: O(p), p = the loop's parameters.
pub(super) fn loop_param_name_sets(
    spec: &ForLoopSpec,
    param_name: Option<&str>,
) -> (rustc_hash::FxHashSet<String>, rustc_hash::FxHashSet<String>) {
    let is_scalar = |name: &String| !name.starts_with(['&', '@', '%']) && name != "_";
    let copying = if spec.is_rw {
        Default::default()
    } else {
        param_name
            .map(str::to_string)
            .into_iter()
            .chain(
                spec.multi_param_names
                    .iter()
                    .map(|name| name.trim_start_matches('$').to_string()),
            )
            .filter(is_scalar)
            .collect()
    };
    let aliasing = spec
        .rw_param_names
        .iter()
        .filter(|name| !name.is_empty())
        .map(|name| name.trim_start_matches('$').to_string())
        .filter(is_scalar)
        .collect();
    (copying, aliasing)
}

impl Interpreter {
    /// Run a `for` loop over a lazy source, whose op is at `loop_ip`, with a
    /// scope for what its body declares, as the loops over a list have.
    // Cost: O(p + d) beside `run`, p = the loop's parameters, d = the names the
    // body declares.
    pub(super) fn in_lazy_loop_scope(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        loop_ip: usize,
        run: impl FnOnce(&mut Self) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let param_name = spec.param_idx.map(|idx| code.const_sym(idx).as_str());
        let (copying, aliasing) = loop_param_name_sets(spec, param_name);
        let own: Vec<Symbol> = copying.iter().map(|name| Symbol::intern(name)).collect();
        self.topic_state.push_loop_local_scope(copying, aliasing);
        self.resume_loop_scope_dynamics(code, loop_ip);
        if let Some(declared) = self.topic_state.loop_local_vars.last_mut() {
            declared.extend(own);
        }
        let result = run(self);
        match &result {
            Err(e) if super::vm_try_catch_gather::is_suspension(e) => {
                self.suspend_loop_local_scope(code, loop_ip);
            }
            _ => self.pop_loop_local_scope(code),
        }
        result
    }

    /// The pull that resumes a `gather` body runs it in another dynamic scope,
    /// `puller`: its dynamic variables replace the ones of the pull before, and
    /// one that it does not have is again what the body captured (`captured`).
    /// Those that the body declared (`own`), or that a suspended loop of it
    /// declared, stay; the puller's are seen again when that loop ends.
    // Cost: O(1) while no env tier holds a dynamic variable; otherwise O(e + v *
    // (h + o)), e = entries in the env tiers of the puller and the body, v = the
    // dynamic variables, h = those that suspended loops hide, o = `own`.
    pub(super) fn inherit_resuming_puller_dynamics(
        &mut self,
        puller: &crate::env::Env,
        captured: &crate::env::Env,
        own: &[Symbol],
    ) {
        if !crate::symbol::dynamic_tier_key_seen() {
            return;
        }
        let gone: Vec<(Symbol, Option<Value>)> = self
            .env()
            .tier_dynamic_entries()
            .into_iter()
            .filter(|(key, _)| puller.get_sym(*key).is_none())
            .map(|(key, _)| (key, captured.get_sym(key).cloned()))
            .collect();
        let seen = puller.tier_dynamic_entries().into_iter();
        for (key, value) in seen.map(|(key, value)| (key, Some(value))).chain(gone) {
            if own.contains(&key) {
                continue;
            }
            // The outermost loop is the last one that suspended.
            let hidden = self
                .async_state
                .suspended_loop_scopes
                .iter_mut()
                .rev()
                .flat_map(|scope| &mut scope.hidden)
                .find(|hidden| hidden.name == key);
            match (hidden, value) {
                (Some(hidden), value) => hidden.value = value,
                (None, Some(value)) => {
                    self.env_mut().insert_sym(key, value);
                }
                (None, None) => {
                    self.env_mut().remove_sym(key);
                }
            }
        }
    }

    /// `name` was declared by `code`: note a dynamic variable of the `gather`
    /// body being pulled that is in none of its loops or branches. A nested
    /// block takes its own back at its end ([`Self::close_nested_declarations`]).
    // Cost: O(1) outside such a body, else O(o), o = the variables noted.
    pub(super) fn note_gather_body_dynamic(&mut self, code: &CompiledCode, name: Symbol) {
        let loop_depth = self.topic_state.loop_local_vars.len();
        if let Some(body) = &mut self.async_state.gather_body_dynamics
            && body.code == code.ops.as_ptr() as usize
            && body.loop_depth == loop_depth
            && is_dynamic_name(name.as_str())
            && !body.names.contains(&name)
        {
            body.names.push(name);
        }
    }

    /// The loop at `loop_ip` suspends: keep what the dynamic variables of its
    /// body hide.
    // Cost: O(d), d = the names the body declared.
    pub(super) fn keep_loop_scope_dynamics(&mut self, code: &CompiledCode, loop_ip: usize) {
        let Some(saved) = self.topic_state.loop_local_saved_env.last() else {
            return;
        };
        let shadowed = self
            .topic_state
            .loop_local_vars
            .last()
            .map_or(&[][..], |declared| &declared.shadowed_slots);
        let hidden: Vec<HiddenDynamic> = saved
            .iter()
            .filter(|(name, _)| is_dynamic_name(name.as_str()))
            .map(|(&name, value)| HiddenDynamic {
                name,
                value: value.clone(),
                slot: shadowed
                    .iter()
                    .find(|(shadowing, _)| *shadowing == name)
                    .map(|&(_, slot)| slot),
            })
            .collect();
        if !hidden.is_empty() {
            self.async_state
                .suspended_loop_scopes
                .push(SuspendedLoopScope {
                    code: code.ops.as_ptr() as usize,
                    ip: loop_ip,
                    hidden,
                });
        }
    }

    /// The loop at `loop_ip` has opened its body's scope. When it goes on from
    /// a suspension, the dynamic variables its body declared are that scope's.
    // Cost: O(1); on a resume O(s + d), s = the suspended loops, d = the names.
    pub(super) fn resume_loop_scope_dynamics(&mut self, code: &CompiledCode, loop_ip: usize) {
        if self.async_state.suspended_loop_scopes.is_empty() {
            return;
        }
        let code_id = code.ops.as_ptr() as usize;
        let kept = &mut self.async_state.suspended_loop_scopes;
        let Some(at) = kept
            .iter()
            .rposition(|scope| scope.code == code_id && scope.ip == loop_ip)
        else {
            return;
        };
        for HiddenDynamic { name, value, slot } in kept.remove(at).hidden {
            if let Some(saved) = self.topic_state.loop_local_saved_env.last_mut() {
                saved.insert(name, value);
            }
            if let Some(declared) = self.topic_state.loop_local_vars.last_mut() {
                declared.insert(name);
                declared
                    .shadowed_slots
                    .extend(slot.map(|slot| (name, slot)));
            }
        }
    }

    /// The dynamic variables the innermost block has declared so far, with
    /// their values.
    // Cost: O(d), d = the names the block declared.
    pub(super) fn declared_block_dynamics(&self) -> Vec<(Symbol, Value)> {
        let Some(declared) = self.lexicals.block_declared_vars.last() else {
            return Vec::new();
        };
        declared
            .iter()
            .filter(|name| is_dynamic_name(name.as_str()))
            .filter_map(|&name| Some((name, self.env().get_sym(name)?.clone())))
            .collect()
    }
}
