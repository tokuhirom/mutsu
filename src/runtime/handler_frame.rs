//! The installing activation of an inline `CATCH`/`CONTROL` handler
//! (ADR-0072): the handler's bytecode belongs to the block that installed it,
//! but it runs at a deeper throw or `warn` site. These helpers give it that
//! block's slots and env for the run and route its writes back to them, for
//! both handler kinds (`catch_inline`, `control_inline`).
//!
//! The installing activation's live slots are the variables: a handler that
//! changes one writes it straight back there, and a write to one of its own
//! lexicals never lands in the env of the frame that threw, where a same-named
//! lexical of that frame would take it (ADR-12529 §3, slice 22).

use super::async_state::GatherPuller;
use super::*;

/// Saved execution state for a handler run against the *installing* frame's
/// lexicals while `self.locals` belongs to the deep throw/raise site.
pub(crate) struct InstallingFrame {
    /// Absolute slot index of the installing frame's slot 0 when its live
    /// slots seeded the run, so the flush writes the handler's changes
    /// straight back into them.
    live_base: Option<usize>,
    own_base: Option<usize>,
    saved_locals_base: crate::runtime::locals::CallerFrame,
    saved_upvalues: Vec<Option<Value>>,
    /// The reconstructed locals as seeded, so the flush writes back only slots
    /// the handler actually changed.
    seeded: Vec<Value>,
}

impl Interpreter {
    /// Swap `self.locals` for the locals of the frame that installed `code`,
    /// reconstructed from `env` by name (`code.locals[i]` names slot `i`).
    ///
    /// `installing_base` is the installing frame's base on the shared slot
    /// stack, when the caller knows it (a CATCH or CONTROL region records it). That
    /// frame is suspended below the throw site with its slots intact, so a
    /// non-`Nil` slot is taken from there: an env lookup by name at the throw
    /// site would find a same-named lexical of the dying routine instead.
    ///
    /// A handler's bytecode addresses the *installing* frame's slots, but at an
    /// inline run `self.locals` is the deep raise/throw site's array. `env` is the
    /// cross-frame-visible store, so it is where the installing frame's values can
    /// be found; this mirrors `reconcile_locals_from_env_at_site`. The upvalue
    /// array is cleared for the same reason: a `GetUpvalue` in the handler range
    /// must fall back to the env read rather than index the wrong frame's array.
    // Cost: O(l), l = the installing code's locals.
    pub(crate) fn enter_installing_frame(
        &mut self,
        code: &CompiledCode,
        installing: Option<(usize, usize)>,
        visible_slots: Option<&[(crate::symbol::Symbol, Option<u32>)]>,
    ) -> InstallingFrame {
        let installing_base = installing.map(|(base, _)| base);
        // The installing activation's upvalue array, saved by the call frame
        // it pushed next -- when that frame really is its own (its caller
        // base is the installing base). Without it a `GetUpvalue` in the
        // handler falls back to an env read at the throw site, where a
        // same-named lexical of the dying routine shadows the capture.
        let installing_upvalues = installing.and_then(|(base, depth)| {
            self.gather_puller_of(base, depth)
                .and_then(|at| self.async_state.gathers[at].puller.upvalues.clone())
                .or_else(|| {
                    self.installing_call_frame(base, depth)
                        .map(|f| f.saved_upvalues().to_vec())
                })
        });
        // The installing frame lies wholly below the executing one, or its
        // region cannot be trusted (a code object that grew after install).
        let live_base =
            installing_base.filter(|&b| installing_slots_live(code, b, self.locals.base()));
        // The installing activation is the executing frame itself (a `warn`
        // raised in the block, or a TRIR call that pushed no frame): its
        // slots are the variables there too (ADR-12529 §3). An earlier
        // handler run, raised under a pushed frame, wrote its change straight
        // into the live slot and left this activation's env entry behind,
        // so seeding from the env by name would lose that write (#19136).
        let own_base = installing_base.filter(|&b| {
            b == self.locals.base() && b + code.locals.len() <= self.locals.all_slots().len()
        });
        let handler_locals: Vec<Value> = code
            .locals
            .iter()
            .enumerate()
            .map(|(i, name)| {
                if let Some(b) = live_base.or(own_base) {
                    let v = &self.locals.all_slots()[b + i];
                    if !v.is_nil() {
                        return v.clone();
                    }
                }
                self.env().get(name).cloned().unwrap_or_else(|| {
                    name.strip_prefix('$')
                        .or_else(|| name.strip_prefix('@'))
                        .or_else(|| name.strip_prefix('%'))
                        .or_else(|| name.strip_prefix('&'))
                        .and_then(|bare| self.env().get(bare).cloned())
                        .unwrap_or(Value::NIL)
                })
            })
            .collect();
        let seeded = handler_locals.clone();
        // Live slots mean the handler runs on an env of its own
        // (`enter_handler_env`), whose tiers hold the installing activation's
        // locals only as of its last by-name write: its slots are the
        // variables. Show the handler's by-name reads (a `$x++` on an
        // env-synced local) the slot values, as the frame itself sees them.
        if let Some(visible_slots) = visible_slots {
            if live_base.or(own_base).is_some() {
                for &(name, slot) in visible_slots {
                    let Some(slot) = slot else { continue };
                    let v = &handler_locals[slot as usize];
                    if !v.is_nil() && !name.is_dynamic_var_env_key() && !name.is_frame_fixture() {
                        self.env_mut().insert_sym(name, v.clone());
                    }
                }
            }
        } else if live_base.is_some() {
            for (name, v) in code.locals_sym.iter().zip(&handler_locals) {
                // A dynamic resolves in the dynamic scope of the throw, which
                // the handler env already carries.
                if !v.is_nil()
                    && !name.with_str(str::is_empty)
                    && !name.is_dynamic_var_env_key()
                    && !name.is_frame_fixture()
                {
                    self.env_mut().insert_sym(*name, v.clone());
                }
            }
        }
        let saved_locals_base = self.locals.push_frame_from(&handler_locals);
        let saved_upvalues =
            std::mem::replace(&mut self.upvalues, installing_upvalues.unwrap_or_default());
        InstallingFrame {
            live_base,
            own_base,
            saved_locals_base,
            saved_upvalues,
            seeded,
        }
    }

    /// Restore the raise-site registers and flush back every slot the handler
    /// changed, so the installing frame (and any intervening by-name reader)
    /// observes the handler's writes. Only changed slots are written, to keep the
    /// blast radius minimal.
    ///
    /// When the installing activation's live slots seeded the run, a changed
    /// slot is written straight back into them, and that is the write: the
    /// by-name channels below exist to carry a value to a slot through the
    /// frames in between (each frame's return merge, then the installing
    /// frame's drain), and the drain would read that frame's env and put its
    /// stale value back over the slot once the merge no longer carries the
    /// write (ADR-12529 §3). The env is written only when it is the installing
    /// activation's own (`on_installing_env`, see `enter_installing_env`):
    /// the raise site's env belongs to the frame that raised, and a
    /// same-named lexical of that frame would take the write.
    pub(crate) fn leave_installing_frame(
        &mut self,
        code: &CompiledCode,
        st: InstallingFrame,
        on_installing_env: bool,
        visible_slots: Option<&[(crate::symbol::Symbol, Option<u32>)]>,
    ) {
        let InstallingFrame {
            live_base,
            own_base,
            saved_locals_base,
            saved_upvalues,
            seeded,
        } = st;
        // The flush below reads the handler's slots, so copy them out before
        // closing the frame — a frame's slots do not outlive it (ADR-0077).
        let handler_locals = self.locals.to_vec();
        self.locals.pop_frame(saved_locals_base);
        self.upvalues = saved_upvalues;
        for (i, name) in code.locals.iter().enumerate() {
            if name.is_empty() {
                continue;
            }
            if visible_slots.is_some_and(|slots| {
                !slots.iter().any(|(_, slot)| *slot == Some(i as u32))
            }) {
                continue;
            }
            if handler_locals[i] != seeded[i] {
                if let Some(b) = live_base.or(own_base) {
                    *self.locals.absolute_slot_mut(b + i) = handler_locals[i].clone();
                    self.note_inline_slot_write(b + i);
                    if on_installing_env {
                        self.env_mut()
                            .insert(name.clone(), handler_locals[i].clone());
                    }
                    continue;
                }
                self.env_mut()
                    .insert(name.clone(), handler_locals[i].clone());
                // The handler mutated the installing frame's lexical `name` by
                // writing `env` here. Record the name for the precise drain
                // (`apply_pending_rw_writeback`) every call site runs: drop-on-miss
                // for the same frame, plus retain-on-miss so a deeper raise site
                // carries it up to the installing frame.
                self.coherence.pending_rw_writeback_sources.push(name.clone());
                self.record_caller_var_writeback(name);
                // The value must also survive each frame exit between the raise
                // site and the installing frame (a callee whose argument is an
                // aggregate variable restores its caller's env on return and
                // would otherwise drop the write), which is what a run-time
                // named write needs.
                self.record_runtime_name_write(name);
                // This env write happened without a call opcode, so a leaf closure
                // between the raise site and the installing frame would otherwise
                // drop it on return. See `ControlState::inline_env_write_gen`.
                self.control.inline_env_write_gen += 1;
            }
        }
    }


    /// The call frame the installing activation (slot base `base`) pushed
    /// when it made its call at depth `depth`, if that is really its own.
    // Cost: O(1).
    fn installing_call_frame(&self, base: usize, depth: usize) -> Option<&crate::vm::VmCallFrame> {
        self.call_frames
            .get(depth)
            .filter(|f| f.saved_locals_base.as_ref().map(|c| c.base()) == Some(base))
    }



    /// The outermost gather whose pull began after the running handler was
    /// installed.
    // Cost: O(g), g = the gathers being pulled.
    fn outermost_gather_since_handler(&self) -> Option<usize> {
        let catches = self.control.catch_handlers.len();
        let controls = self.control.control_handlers.len();
        self.async_state.gathers.iter().position(|gather| {
            gather.puller.catch_handlers > catches || gather.handlers > controls
        })
    }

    /// The gather that the activation at slot base `base`, with `depth` call
    /// frames below it, is pulling, for a handler the activation installed. The
    /// handlers inside the one that runs are set aside, so a gather opened
    /// after its installation counts more of them than there are now.
    // Cost: O(g), g = the gathers being pulled.
    fn gather_puller_of(&self, base: usize, depth: usize) -> Option<usize> {
        let catches = self.control.catch_handlers.len();
        let controls = self.control.control_handlers.len();
        let level = self.control.nested_run_frames.len();
        self.async_state.gathers.iter().position(|gather| {
            gather.puller.base == base
                && gather.puller.depth == depth
                && gather.puller.level == level
                && (gather.puller.catch_handlers > catches || gather.handlers > controls)
        })
    }

    /// The executing frame as the puller of a gather: `env` and `upvalues` are
    /// its own, set aside for the body's.
    // Cost: O(1).
    pub(crate) fn gather_puller(
        &self,
        env: crate::env::Env,
        upvalues: Option<Vec<Option<Value>>>,
        base: usize,
    ) -> GatherPuller {
        GatherPuller {
            env,
            upvalues,
            base,
            depth: self.call_frames.len(),
            level: self.control.nested_run_frames.len(),
            catch_handlers: self.control.catch_handlers.len(),
        }
    }

    /// What a pull hands back to its puller, with the writes of the handlers
    /// that ran in it.
    // Cost: O(1).
    pub(crate) fn gather_puller_state(
        &self,
        puller: Option<GatherPuller>,
    ) -> (crate::env::Env, Vec<Option<Value>>) {
        match puller {
            Some(puller) => (puller.env, puller.upvalues.unwrap_or_default()),
            None => (self.env().clone(), Vec::new()),
        }
    }

    /// Make the installing activation's env the executing one for an inline
    /// handler run, so the handler's by-name reads (`GetGlobal`,
    /// `GetHashVar`, ...) resolve its own lexicals: at the throw site a
    /// same-named lexical of the dying routine would shadow them. That env is
    /// the one the installing activation saved in the call frame it pushed
    /// next (`call_frames[depth]`, when its caller base proves it is that
    /// activation's). The dynamics declared on the way to the throw stay
    /// visible, copied into the handler's overlay: rakudo runs the handler in
    /// the dynamic scope of the throw. `None` when there is no such frame; the
    /// handler then runs in the throw site's env, as before.
    // Cost: O(e), e = entries in the throw site's env tiers.
    fn enter_installing_env(
        &mut self,
        base: usize,
        depth: usize,
        live_slots: bool,
    ) -> Option<HandlerEnv> {
        let puller = self.gather_puller_of(base, depth);
        let frame_env = match puller {
            Some(at) => self.async_state.gathers[at].puller.env.clone(),
            None => self.installing_call_frame(base, depth)?.saved_env.clone(),
        };
        // A `sub EXPORT` hook's frame saved the module's env; the importer
        // that installed the handler lives in the env the use site kept.
        let installing = self.module.hook_importer_env(depth).cloned().unwrap_or(frame_env);
        let dynamics = self.env().tier_dynamic_entries();
        let mut env = crate::env::Env::scoped_child(installing);
        for (k, v) in &dynamics {
            env.insert_sym(*k, v.clone());
        }
        let throw_env = std::mem::replace(self.env_mut(), env);
        Some(HandlerEnv {
            throw_env,
            dynamics,
            on_installing: true,
            live_slots,
            puller,
        })
    }

    /// The env an inline handler for `code` runs on, installed by the
    /// activation at slot base `base` whose next call frame is `depth`.
    ///
    /// The installing activation's own env when its call frame has it
    /// ([`Self::enter_installing_env`]). Otherwise, when that activation's
    /// slots are live below the throw site (so `leave_installing_frame`
    /// writes the handler's changes straight into them), a private overlay of
    /// the throw site's env: the handler reads through it, but a lexical it
    /// writes does not land in the env of the frame that threw, where a
    /// same-named lexical of that frame would take it. `None` leaves the
    /// handler on the throw site's env itself, as before.
    // Cost: O(e), e = entries in the throw site's env tiers.
    pub(crate) fn enter_handler_env(
        &mut self,
        code: &CompiledCode,
        (base, depth): (usize, usize),
    ) -> Option<HandlerEnv> {
        let live_slots = installing_slots_live(code, base, self.locals.base());
        if let Some(st) = self.enter_installing_env(base, depth, live_slots) {
            return Some(st);
        }
        // The throw is in the body of a gather, whose env does not lead to the
        // frames that pull it: the puller's does.
        let puller = self.outermost_gather_since_handler();
        if !live_slots && puller.is_none() {
            return None;
        }
        let (parent, dynamics) = match puller {
            Some(at) => (
                self.async_state.gathers[at].puller.env.clone(),
                self.env().tier_dynamic_entries(),
            ),
            None => (self.env().clone(), Vec::new()),
        };
        let mut env = crate::env::Env::scoped_child(parent);
        for (k, v) in &dynamics {
            env.insert_sym(*k, v.clone());
        }
        let throw_env = std::mem::replace(self.env_mut(), env);
        Some(HandlerEnv {
            throw_env,
            dynamics,
            on_installing: false,
            live_slots,
            puller,
        })
    }

    /// A reflective CATCH or CONTROL handler keeps the lexical env it had when
    /// installed. A throw or warn raised in a nested block of the same
    /// activation has no intervening call-frame record, and the raise site's
    /// env may hold shadowing names.
    /// The handler's live slots are published into the private overlay by
    /// `enter_installing_frame` using its compile-time visible-slot map.
    // Cost: O(d + l), d = dynamic entries at the raise site, l = lexical names in the handler view.
    pub(crate) fn enter_reflective_handler_env(
        &mut self,
        code: &CompiledCode,
        scope: &crate::vm::HandlerInstallScope,
    ) -> Option<HandlerEnv> {
        let live_slots = installing_slots_live(code, scope.base, self.locals.base());
        if let Some(st) = self.enter_installing_env(scope.base, scope.depth, live_slots) {
            // That env is the one of the call: a block around the call shows
            // its own variable under a name that means another one here.
            for &(name, slot) in scope.visible_locals.iter() {
                if slot.is_none() && let Some(outer) = scope.env.get_sym(name).cloned() {
                    self.env_mut().insert_sym(name, outer);
                }
            }
            return Some(st);
        }
        let dynamics = self.env().tier_dynamic_entries();
        let mut env = crate::env::Env::scoped_child(scope.env.clone());
        for &(name, slot) in scope.visible_locals.iter() {
            if slot.is_none() && scope.env.get_sym(name).is_none() {
                env.mask_sym(name);
            }
        }
        for (key, value) in &dynamics {
            env.insert_sym(*key, value.clone());
        }
        let throw_env = std::mem::replace(self.env_mut(), env);
        Some(HandlerEnv {
            throw_env,
            dynamics,
            on_installing: false,
            live_slots,
            puller: None,
        })
    }

    /// The environment that the activation at slot base `base` put aside for
    /// the call at depth `depth`. `None` when no call frame holds it.
    // Cost: O(h), h = hooks running at once (nested `use`s).
    pub(crate) fn installing_env_mut(
        &mut self,
        base: usize,
        depth: usize,
    ) -> Option<&mut crate::env::Env> {
        self.installing_call_frame(base, depth)?;
        if self.module.hook_importer_env(depth).is_some() {
            return self.module.hook_importer_env_mut(depth);
        }
        self.call_frames
            .get_mut(depth)
            .map(|frame| &mut frame.saved_env)
    }

    /// Undo [`Self::enter_installing_env`] and route the handler's writes. A
    /// write to a lexical the throw site sees as the same variable also goes
    /// to the throw site's env (the by-name store the frames in between hand
    /// back up on return, as before); one the throw site shadows goes only to
    /// the installing activation's saved env. Dynamics go to the throw site.
    // Cost: O(w), w = names the handler wrote.
    pub(crate) fn leave_installing_env(
        &mut self,
        code: &CompiledCode,
        depth: usize,
        st: HandlerEnv,
        visible_slots: Option<&[(crate::symbol::Symbol, Option<u32>)]>,
    ) {
        let HandlerEnv {
            throw_env,
            dynamics,
            on_installing,
            live_slots,
            puller,
        } = st;
        let handler_env = std::mem::replace(self.env_mut(), throw_env);
        let topic = crate::sym!("_");
        let bang = crate::sym!("!");
        for (k, v) in handler_env.overlay_iter() {
            if *k == topic || *k == bang || k.is_frame_fixture() {
                continue;
            }
            // On a private overlay, a write to one of the installing
            // activation's own locals already went to its slot; anything
            // else (a dynamic, a lexical it captured from further out) goes
            // to the throw site, which hands it back up on return as before.
            if !on_installing && let Some(at) = puller {
                if live_slots && code.locals_sym.contains(k) {
                    continue;
                }
                let pulled = &self.async_state.gathers[at].puller.env;
                if k.is_dynamic_var_env_key() {
                    if !dynamics
                        .iter()
                        .any(|(dk, dv)| dk == k && dv.same_binding(v))
                    {
                        self.write_throw_env(*k, v.clone());
                    }
                    continue;
                }
                let same_var = match (self.env().get_sym(*k), pulled.get_sym(*k)) {
                    (None, _) => true,
                    (Some(a), Some(b)) => a.same_binding(b),
                    (Some(_), None) => false,
                };
                if same_var {
                    self.write_throw_env(*k, v.clone());
                }
                let pulled = &mut self.async_state.gathers[at].puller.env;
                pulled.insert_sym(*k, v.clone());
                continue;
            }
            if !on_installing {
                if !code.locals_sym.contains(k)
                    && !visible_slots.is_some_and(|slots| {
                        slots.iter().any(|(name, slot)| name == k && slot.is_some())
                    })
                {
                    self.write_throw_env(*k, v.clone());
                }
                continue;
            }
            if k.is_dynamic_var_env_key() {
                if dynamics
                    .iter()
                    .any(|(dk, dv)| dk == k && dv.same_binding(v))
                {
                    continue;
                }
                self.write_throw_env(*k, v.clone());
                continue;
            }
            // "The same variable" is binding identity, never structural
            // equality: `PartialEq` walks container and object contents, so
            // two same-shaped cyclic object graphs (a tree whose nodes point
            // back at their parent) recursed until the stack overflowed (#11014).
            let installing = self
                .module.hook_importer_env(depth)
                .or_else(|| match puller {
                    Some(at) => self.async_state.gathers.get(at).map(|g| &g.puller.env),
                    None => self.call_frames.get(depth).map(|f| &f.saved_env),
                });
            let same_var = match (
                self.env().get_sym(*k),
                installing.and_then(|e| e.get_sym(*k)),
            ) {
                (None, _) => true,
                (Some(a), Some(b)) => a.same_binding(b),
                (Some(_), None) => false,
            };
            // A write to one of the installing activation's own locals went
            // to its live slot; on the throw site's env it would only shadow
            // the name for the frames in between, whose slot-only lexical of
            // that name the chain does not see.
            let own_live = live_slots && code.locals_sym.contains(k);
            if same_var && !own_live {
                self.write_throw_env(*k, v.clone());
            }
            if let Some(e) = self.module.hook_importer_env_mut(depth) {
                e.insert_sym(*k, v.clone());
            } else if let Some(at) = puller {
                if let Some(gather) = self.async_state.gathers.get_mut(at) {
                    gather.puller.env.insert_sym(*k, v.clone());
                }
            } else if let Some(f) = self.call_frames.get_mut(depth) {
                f.saved_env.insert_sym(*k, v.clone());
            }
        }
    }

    /// A handler's write that lands on the throw site's env, where the frames
    /// in between hand it back up on return. It is logged for the carrier the
    /// throw site may be running in (`warn`, `EVAL`), so that frame
    /// reconciles its slot of that name; the handler's own run is not logged
    /// there (see [`crate::runtime::slot_coherence::SlotCoherence::suspend_carrier_for_handler`]).
    // Cost: O(1).
    fn write_throw_env(&mut self, k: crate::symbol::Symbol, v: Value) {
        if self.coherence.carrier_writes.is_some() {
            k.with_str(|name| self.coherence.note_caller_env_write(name));
        }
        self.env_mut().insert_sym(k, v);
    }


}

/// Whether the activation of `code` at slot base `base` lies wholly below
/// the executing frame (slot base `executing_base`), so its slots are live
/// and addressable. Not when it is the executing frame itself, or when
/// `code` grew after the region was installed.
// Cost: O(1).
fn installing_slots_live(code: &CompiledCode, base: usize, executing_base: usize) -> bool {
    base + code.locals.len() <= executing_base
}

/// The throw site's env, set aside while an inline handler runs in the
/// installing activation's (see `Interpreter::enter_installing_env`).
pub(crate) struct HandlerEnv {
    throw_env: crate::env::Env,
    /// The throw site's dynamics as copied into the handler's overlay, so only
    /// the ones the handler changed are written back.
    dynamics: Vec<(crate::symbol::Symbol, Value)>,
    /// Whether the handler runs on the installing activation's env, rather
    /// than on a private overlay of the throw site's (`enter_handler_env`).
    pub(crate) on_installing: bool,
    /// Whether the installing activation's slots are live below the throw
    /// site, so `leave_installing_frame` writes the handler's changes to its
    /// own locals straight into them and no env needs to carry them.
    live_slots: bool,
    /// The gather whose puller's env the handler runs on: the one that the
    /// installing activation pulls, or (`!on_installing`) one that a routine it
    /// called does.
    puller: Option<usize>,
}

impl crate::runtime::slot_coherence::SlotCoherence {
    /// Set aside the throw site's carrier log while a handler runs on an env
    /// of its own (`enter_handler_env`): the handler's by-name writes belong to
    /// the installing activation, and logged there they would make the frame
    /// that threw reconcile its same-named slot from an env that does not hold
    /// that variable. `None` (nothing set aside) when the handler runs on the
    /// throw site's env. Undone by [`Self::resume_carrier_after_handler`].
    // Cost: O(1).
    pub(crate) fn suspend_carrier_for_handler(
        &mut self,
        own_env: bool,
    ) -> Option<Option<std::collections::HashSet<String>>> {
        own_env.then(|| self.carrier_writes.take())
    }

    // Cost: O(1).
    pub(crate) fn resume_carrier_after_handler(
        &mut self,
        saved: Option<Option<std::collections::HashSet<String>>>,
    ) {
        if let Some(log) = saved {
            self.carrier_writes = log;
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The importer's env for the `sub EXPORT` hook whose call frame sits at
    /// `depth`, if one is running there.
    // Cost: O(h), h = hooks running at once (nested `use`s).
    fn hook_importer_env(&self, depth: usize) -> Option<&crate::env::Env> {
        self.export_hook_importer_envs
            .iter()
            .rev()
            .find(|(d, _)| *d == depth)
            .map(|(_, e)| e)
    }

    // Cost: O(h), h = hooks running at once (nested `use`s).
    fn hook_importer_env_mut(&mut self, depth: usize) -> Option<&mut crate::env::Env> {
        self.export_hook_importer_envs
            .iter_mut()
            .rev()
            .find(|(d, _)| *d == depth)
            .map(|(_, e)| e)
    }
}
