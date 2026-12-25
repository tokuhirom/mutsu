//! Copying a calling frame's slot-only locals into the caller-frame entry a
//! call pushes, so by-name readers of that frame (`CALLER::`, `callframe(N)`,
//! `nqp::getlexcaller`) see them although no store mirrored them into `env`
//! (#14337, #15048), and deferring that copy for a light call's entry, which
//! only a deeper reader can reach (#7565).

use super::*;

impl Interpreter {
    /// Copy the slot-only locals of the frame that is making this call (returned, for the `callframe_stack` entry pushed right
    /// after), so a by-name read of the immediate caller (`CALLER::<$x>`, `CALLER::`, `callframe`)
    /// sees them although no store mirrored them into `env` (#14337, #15048).
    ///
    /// `caller_code` is the address of the calling frame's live `CompiledCode`
    /// and `caller_base` the base of its slot window (`VmCallFrame::caller_code`
    /// / `saved_locals_base` for a call that already opened its frame, else the
    /// executing frame). Nothing is copied when the caller's chunk mirrors every
    /// store anyway. The entries hold them in a scoped overlay, so the flush
    /// costs O(k) in the copied locals, never a copy of the whole env.
    // Cost: O(k), k = the calling frame's slot-only locals; O(1) when none exist.
    pub(super) fn flush_calling_frame_slots(
        &self,
        caller_code: usize,
        caller_base: usize,
    ) -> Vec<(crate::symbol::Symbol, Value)> {
        if caller_code == 0 {
            return Vec::new();
        }
        // SAFETY: `caller_code` is the address of the calling frame's
        // `CompiledCode`, which stays alive while the frame waits for this call to
        // return (see `VmCallFrame::caller_code`, `Interpreter::running_code`).
        let code = unsafe { &*(caller_code as *const crate::opcode::CompiledCode) };
        if code.mirrors_all_params() {
            return Vec::new();
        }
        let mut flushed: Vec<(crate::symbol::Symbol, Value)> = Vec::new();
        for (slot, sym) in code.locals_sym.iter().enumerate() {
            if code.needs_env_sync.get(slot).copied().unwrap_or(true) {
                continue;
            }
            let Some(value) = self.locals.absolute_slot(caller_base + slot) else {
                break;
            };
            // A slot nothing has written yet is a declaration still to come: by
            // name it must not hide an outer variable of the same name.
            if value.is_nil() {
                continue;
            }
            // Only the names a store would have mirrored: plain user variables.
            // `self`, `?CLASS`, `$_`, `$!`, `$/` and the internal keys are the
            // frame's own state, and an env key by their name would mislead the
            // readers that look those up env-first (ADR-14792).
            if !sym.with_str(|name| name != "self" && crate::opcode::is_plain_user_var_name(name)) {
                continue;
            }
            flushed.push((*sym, value.clone()));
        }
        flushed
    }


    /// The lexicals the frame `entry` was pushed from declares itself, when
    /// the entry recorded that frame's code (`CallFrameEntry::flushed_frame`).
    /// A frame's env can be shared with its outer scope (a light call runs in
    /// its routine's closure env), so the env alone cannot tell the frame's own
    /// lexicals from an outer's.
    // Cost: O(1).
    pub(crate) fn calling_frame_local_names<'a>(
        &self,
        entry: &'a CallFrameEntry,
    ) -> Option<&'a [crate::symbol::Symbol]> {
        let (code, _) = entry.flushed_frame?;
        if code == 0 {
            return None;
        }
        // SAFETY: `code` is the address of the calling frame's `CompiledCode`,
        // which stays alive while that frame waits for the call the entry
        // records to return (see `flush_calling_frame_slots`); the entry is
        // only on `callframe_stack` during that call.
        let code = unsafe { &*(code as *const crate::opcode::CompiledCode) };
        Some(code.locals_sym.as_slice())
    }

    /// The lexicals the frame `entry` was pushed from has without declaring
    /// them: a routine and the mainline have their own `$_`, `$/` and `$!`,
    /// a block without a signature only `$_`, a pointy block none.
    // Cost: O(1).
    pub(crate) fn implicit_lexicals_of_frame(
        &self,
        entry: &CallFrameEntry,
    ) -> &'static [crate::symbol::Symbol] {
        static NAMES: std::sync::OnceLock<[crate::symbol::Symbol; 3]> = std::sync::OnceLock::new();
        let names = NAMES.get_or_init(|| ["_", "/", "!"].map(crate::symbol::Symbol::intern));
        let Some((code, _)) = entry.flushed_frame.filter(|(code, _)| *code != 0) else {
            return names;
        };
        // SAFETY: as in `calling_frame_local_names`.
        let code = unsafe { &*(code as *const crate::opcode::CompiledCode) };
        if code.is_routine || entry.code.is_none() {
            names
        } else if code.is_pointy_block {
            &[]
        } else {
            &names[..1]
        }
    }

    /// The env a by-name reader sees for `entry`: its own, plus the calling
    /// frame's slot-only locals when the light call that pushed it deferred
    /// copying them (`CallFrameEntry::flush_deferred`).
    // Cost: O(1) for an entry that was flushed at push; else
    // `flush_calling_frame_slots`' O(k).
    pub(crate) fn caller_entry_env<'a>(
        &self,
        entry: &'a CallFrameEntry,
    ) -> std::borrow::Cow<'a, Env> {
        match entry.flushed_frame {
            Some((code, base)) if entry.flush_deferred => {
                let flushed = self.flush_calling_frame_slots(code, base);
                std::borrow::Cow::Owned(caller_overlay_env(entry.env.clone(), &flushed))
            }
            _ => std::borrow::Cow::Borrowed(&entry.env),
        }
    }

    /// Record the frame a light call (`vm_call_light*`) is made from, as the
    /// full call path does, when some code in the program reads caller frames
    /// (`caller_frame_read_possible`). Without it a `$CALLER::CALLER::x` or
    /// `callframe(2)` in code this routine calls skipped this call's frame and
    /// read one frame too far out. Called after the callee's slot window is
    /// opened (`caller_base` is the caller's) and before its env is, while
    /// the executing state is still the caller's. Returns what it pushed;
    /// pass it to [`Self::pop_light_call_caller_frame`] on every exit.
    ///
    /// A reader of the immediate caller is never a light call, so this entry
    /// is only ever a deeper frame to a reader. Unless some code reads deeper
    /// frames' lexicals by name (`deep_caller_read_possible`,
    /// `non_eval_reflective_possible`), the calling frame's slot-only locals
    /// are not copied here: `callframe(N)` copies them if it ever builds this
    /// frame's `.my` (#7565). That copy was ~2.5k instructions per light call
    /// in every program that loads `Test`. On that path even the entry is
    /// not built: a [`LightFrameStub`] stands for it (ADR-7565).
    // Cost: O(1) when no code reads caller frames or only the immediate
    // caller's; else O(k), k = the calling frame's slot-only locals.
    pub(crate) fn push_light_call_caller_frame(&mut self, caller_base: usize) -> LightCallerFrame {
        if !crate::opcode::caller_frame_read_possible() {
            return LightCallerFrame::None;
        }
        let frame = (self.current_code, caller_base);
        if crate::opcode::deep_caller_read_possible()
            || crate::opcode::non_eval_reflective_possible()
        {
            let flushed = self.flush_calling_frame_slots(frame.0, frame.1);
            self.push_caller_env_entry(None, flushed, frame, false);
            return LightCallerFrame::Entry;
        }
        // Nothing reads this frame by name: only a `callframe` walk can see
        // it, and that walk rebuilds it from a stub (ADR-7565).
        let stub = LightFrameStub {
            at: self.callframe_stack.len(),
            routine_depth: self.routine_stack.len(),
            line: self.cur_source_line,
            file: self
                .executing_source_file_sym()
                .unwrap_or_else(|| crate::sym!("")),
            package: self.current_package_sym(),
            frame,
            code: self.block_stack.last().cloned(),
            env_depth: self.env.chain_depth(),
        };
        self.callframe_stack.light.push(stub);
        LightCallerFrame::Stub
    }
}

/// `base` with `flushed` in a scoped overlay on top. The flushed locals
/// never go on the live env: a callee or closure resolving a free name
/// through the live chain must not meet the caller's variables there.
// Cost: O(k), k = flushed locals, plus one env handle clone.
pub(super) fn caller_overlay_env(base: Env, flushed: &[(crate::symbol::Symbol, Value)]) -> Env {
    if flushed.is_empty() {
        return base;
    }
    // A block tier, not a frame root: the entry is the calling frame,
    // whose root (and static link, which `CALLER::OUTER::` reads,
    // #18787) lies below the overlay.
    let mut env = match Env::open_block_tier(base) {
        Ok((env, _)) => env,
        Err(env) => Env::scoped_child(env),
    };
    for (sym, value) in flushed {
        env.insert_sym(*sym, value.clone());
    }
    env
}
