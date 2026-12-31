use super::vm_control_ops::CStyleLoopSpec;
use super::*;

impl Interpreter {
    pub(super) fn exec_cstyle_loop_op(
        &mut self,
        code: &CompiledCode,
        spec: &CStyleLoopSpec,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Condition-driven loop: a lazy-pull take limit defers its suspension
        // to this loop's iteration boundary (see `lazy_take_boundary_defer`).
        // Only the condition and step keep that defer: a `take` in the body
        // suspends at the take and resumes right after it (#21421), under
        // whatever defer the enclosing construct set.
        let saved_defer = std::mem::replace(&mut self.async_state.lazy_take_boundary_defer, true);
        let mut resumed = None;
        let r = loop {
            let defer = (saved_defer, resumed);
            match self.exec_cstyle_loop_op_inner(code, spec, ip, compiled_fns, defer) {
                // As in `exec_while_loop_op`.
                Ok(Some(wait)) => resumed = Some(wait),
                Ok(None) => break Ok(()),
                Err(e) => break Err(e),
            }
        };
        self.async_state.lazy_take_boundary_defer = saved_defer;
        r
    }

    fn exec_cstyle_loop_op_inner(
        &mut self,
        code: &CompiledCode,
        spec: &CStyleLoopSpec,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
        (body_defer, resumed): (bool, Option<u32>),
    ) -> Result<Option<u32>, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler =
            crate::runtime::loop_handler_depth::LoopHandlerGuard::labeled(&spec.label);
        let cond_start = *ip + 1;
        let body_start = spec.cond_end as usize;
        let step_begin = spec.step_start as usize;
        let loop_end = spec.body_end as usize;
        // ADR-0052 Slice 1: own a stack base and truncate to it at the end of
        // every iteration, collecting or not (see `vm_for_loop_body.rs`).
        let stack_base = self.stack.len();
        let mut collected = if spec.collect { Some(Vec::new()) } else { None };

        // When resuming a gather coroutine that suspended inside this loop, the
        // marker is consumed here; the loop's actual state lives in locals/env
        // so re-entering from the top (cond re-check) continues correctly.
        let mut resume_in_body = false;
        // See `nested_loop_entry`: the resumed iteration re-enters at the nested loop op.
        let mut body_entry: Option<usize> = None;
        // As in `exec_while_loop_op`.
        let mut cond_entry: Option<usize> = None;
        if matches!(
            self.async_state.gather_for_loop_resume,
            Some(crate::value::ForLoopResumeState::CStyleLoop { .. })
        ) {
            // Restore the chained inner state (a loop nested in this body)
            // into the slot so the next loop op encountered resumes too.
            if let Some(crate::value::ForLoopResumeState::CStyleLoop {
                inner,
                in_body,
                site,
                resume_body_ip,
                body_stack,
            }) = self.async_state.gather_for_loop_resume.take()
            {
                resume_in_body = in_body;
                self.async_state.gather_for_loop_resume = inner.map(|b| *b);
                body_entry = self.async_state.nested_loop_entry(
                    code,
                    resume_in_body,
                    body_start,
                    step_begin,
                );
                if let Some(body_ip) = self.cond_loop_resume_entry(
                    code,
                    cond_start - 1,
                    site,
                    resume_body_ip,
                    body_stack,
                ) {
                    match in_body {
                        true => body_entry = Some(body_ip),
                        false => cond_entry = Some(body_ip),
                    }
                }
            }
        } else if code.has_block_state() {
            // Fresh entry to the loop statement: state variables declared in
            // the body re-initialize (fresh block clone per statement
            // execution — see `reset_state_locals_in_range`). Those of the
            // condition and step belong to the block around the loop.
            self.reset_state_locals_in_range(code, body_start, step_begin);
        }

        // Track loop-body declarations for per-iteration closure capture
        // (owned_captures). Balanced by pop on every exit path.
        self.topic_state
            .push_loop_local_scope(Default::default(), Default::default());
        self.resume_loop_scope_dynamics(code, cond_start - 1);
        // A DESTROY exists: the body's scalars die at each iteration end
        // (`vm_loop_body_release`), which a native kernel would skip.
        let release =
            crate::vm::vm_loop_body_release::loop_body_release_slots(code, body_start, step_begin);

        // ADR-19288 D5: a loop of closed Int/Num arithmetic and element
        // accesses runs natively from this iteration boundary on, as a
        // `while` whose body is the body and the step; a bail reruns its
        // iteration from the condition.
        #[cfg(feature = "jit")]
        let mut kernel_at: Option<u32> = release.is_none().then_some(0);
        #[cfg(feature = "jit")]
        let mut iterations: u32 = 0;
        // ADR-8819 D1: the condition, the body and the step run natively
        // together, iteration after iteration, under the `while` driver's
        // declines.
        #[cfg(feature = "jit")]
        let mut driver = super::vm_jit_while_driver::WhileDriver::cstyle(
            release.is_none()
                && !self.in_task_root_frame(code)
                && !spec.collect
                && code.state_locals.is_empty(),
            step_begin,
        );
        #[cfg(feature = "jit")]
        if cond_entry.is_some() && kernel_at.is_some() {
            kernel_at = Some(1);
        }
        #[cfg(feature = "jit")]
        if let Some(wait) = resumed {
            kernel_at = kernel_at.and(Some(wait));
        }
        #[cfg(not(feature = "jit"))]
        let _ = resumed;
        'c_loop: loop {
            #[cfg(feature = "jit")]
            if kernel_at == Some(iterations)
                && !resume_in_body
                && body_entry.is_none()
                && !spec.collect
            {
                let hot = iterations > 0;
                kernel_at = (!hot).then(super::vm_loop_kernel::hot_iterations);
                let shape = super::vm_loop_kernel_types::LoopShape::While {
                    cond: (cond_start, body_start),
                    body_end: loop_end,
                };
                match self.try_loop_kernel(
                    code,
                    cond_start - 1,
                    shape,
                    None,
                    (hot, !hot),
                    compiled_fns,
                ) {
                    Ok(super::vm_loop_kernel::LoopOutcome::Declined) => {
                        let range = (cond_start - 1, loop_end);
                        match self.try_loop_osr(code, range, hot, compiled_fns) {
                            Ok(super::vm_spec_osr::Osr::Declined) => {}
                            Ok(super::vm_spec_osr::Osr::Done) => break 'c_loop,
                            Ok(super::vm_spec_osr::Osr::Again { wait }) => {
                                self.pop_loop_local_scope(code);
                                return Ok(Some(wait));
                            }
                            Err(e) => {
                                self.pop_loop_local_scope(code);
                                return Err(e);
                            }
                        }
                    }
                    Ok(super::vm_loop_kernel::LoopOutcome::Done(_)) => break 'c_loop,
                    Ok(super::vm_loop_kernel::LoopOutcome::Bailed(_, wait)) => {
                        kernel_at = iterations.checked_add(1 + wait);
                    }
                    Err(e) => {
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                }
            }
            #[cfg(feature = "jit")]
            {
                iterations = iterations.saturating_add(1);
            }
            // Deferred lazy-pull suspension (see `gather_suspend_pending`):
            // the iteration boundary (post-step) is the exact point where
            // re-entering from the condition on resume continues correctly.
            if self.gather_suspend_boundary_reached() {
                self.async_state.gather_suspend_pending = false;
                let nested = self.async_state.gather_for_loop_resume.take();
                self.async_state.gather_for_loop_resume =
                    Some(crate::value::ForLoopResumeState::CStyleLoop {
                        inner: nested.map(Box::new),
                        in_body: false,
                        site: (code.ops.as_ptr() as usize, cond_start - 1),
                        resume_body_ip: None,
                        body_stack: Vec::new(),
                    });
                self.suspend_loop_local_scope(code, cond_start - 1);
                return Err(RuntimeError::new(
                    crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL,
                ));
            }
            // An iteration the native driver left on: its condition's, its
            // body's or its step's outcome, handled below as if it ran here.
            let mut driven_cond: Option<Result<(), RuntimeError>> = None;
            let mut driven_body: Option<Result<(), RuntimeError>> = None;
            let mut driven_step: Option<Result<(), RuntimeError>> = None;
            #[cfg(feature = "jit")]
            if !resume_in_body && body_entry.is_none() && cond_entry.is_none() {
                use super::vm_jit_while_driver::Driven;
                let ranges = (cond_start, body_start, loop_end);
                let tally = (&mut iterations, kernel_at);
                let frame = (stack_base, body_defer);
                match self.drive_while(&mut driver, code, ranges, frame, tally, compiled_fns) {
                    Driven::Interpreted => {}
                    Driven::Done => break 'c_loop,
                    Driven::Yield if self.control.is_halted() => break 'c_loop,
                    Driven::Yield => continue 'c_loop,
                    Driven::Cond(r) => driven_cond = Some(r),
                    Driven::Body(r) => driven_body = Some(r),
                    Driven::Step(r) => driven_step = Some(r),
                }
            }
            if let Some(step_res) = driven_step.take() {
                // The driver ran this iteration's condition and body; its
                // step left native code.
                if let Err(e) = step_res {
                    self.pop_loop_local_scope(code);
                    return Err(e);
                }
                self.stack.truncate(stack_base);
                continue 'c_loop;
            }
            if std::mem::take(&mut resume_in_body) || driven_body.is_some() {
                // Resuming part-way through an iteration, or the driver ran
                // this iteration's body: its condition was already checked.
            } else {
                let cond_res = match driven_cond.take() {
                    Some(r) => r,
                    None => {
                        self.topic_state.loop_cond_active = true;
                        let start = cond_entry.take().unwrap_or(cond_start);
                        let r = self.run_range_unpolled(code, start, body_start, compiled_fns);
                        self.topic_state.loop_cond_active = false;
                        r
                    }
                };
                if let Err(e) = cond_res {
                    self.pop_loop_local_scope(code);
                    return Err(e);
                }
                if !self.pop_loop_condition() {
                    break;
                }
            }
            'body_redo: loop {
                let body_res = match driven_body.take() {
                    Some(r) => r,
                    None => {
                        self.async_state.lazy_take_boundary_defer = body_defer;
                        let start = body_entry.take().unwrap_or(body_start);
                        let r = self.run_cond_loop_body(
                            code,
                            start..step_begin,
                            spec.collect,
                            compiled_fns,
                        );
                        self.async_state.lazy_take_boundary_defer = true;
                        r
                    }
                };
                // State mutations persist on every exit path (`next`/`redo`/
                // `last`/exception), not just normal completion.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, step_begin);
                }
                match body_res {
                    Ok(()) => {
                        if let Some(ref mut coll) = collected
                            && self.stack.len() > stack_base
                        {
                            crate::vm::vm_control_ops::collect_loop_value(
                                coll,
                                self.stack.pop().unwrap(),
                            );
                        }
                        self.stack.truncate(stack_base);
                        break 'body_redo;
                    }
                    Err(e) if e.is_succeed() => {
                        // A matched `when` abandons the body mid-range: the
                        // clause's value IS this iteration's value (ADR-0052),
                        // so a collecting loop must take it from the signal —
                        // `do for 1..3 { when 2 { "hit" }; "plain" }` is
                        // ("plain", "hit", "plain") in raku. Drop the abandoned
                        // body's own stack residue first.
                        self.stack.truncate(stack_base);
                        if let Some(ref mut coll) = collected
                            && let Some(v) = e.return_value
                        {
                            crate::vm::vm_control_ops::collect_loop_value(coll, v);
                        }
                        break 'body_redo;
                    }
                    Err(e)
                        if e.is_redo()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        continue 'body_redo;
                    }
                    Err(e)
                        if e.is_leave
                            && e.leave_callable_id().is_none()
                            && e.leave_routine().is_none()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        if let Some(v) = e.return_value {
                            if let Some(ref mut coll) = collected {
                                crate::vm::vm_control_ops::collect_loop_value(coll, v);
                            } else {
                                self.env_mut().insert("_".to_string(), v);
                            }
                        }
                        break 'c_loop;
                    }
                    Err(e)
                        if e.is_last()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        crate::vm::vm_control_ops::collect_loop_control_value(
                            &mut collected,
                            e.return_value,
                        );
                        break 'c_loop;
                    }
                    Err(e)
                        if e.is_next()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        crate::vm::vm_control_ops::collect_loop_control_value(
                            &mut collected,
                            e.return_value,
                        );
                        break 'body_redo;
                    }
                    Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                        // Gather coroutine suspend inside a `loop`/`while`/C-style
                        // loop. Run this iteration's step now (it would otherwise
                        // run after the body's normal completion below), so that
                        // re-entering the loop opcode on resume continues at the
                        // condition check exactly where normal flow would. Then
                        // park a marker so the outer forcer keeps `*ip` on this
                        // loop opcode (it stays unchanged on this Err path).
                        //
                        // A loop NESTED in the body (`for` over a lazy list)
                        // suspended part-way through this iteration instead: its
                        // continuation re-enters the body, so the step has not
                        // happened yet and the condition must not run again
                        // (`in_body`).
                        // A `take` in this body itself resumes right after the
                        // take, part-way through the iteration too (#21421).
                        let mut e = e;
                        let (resume_body_ip, body_stack) = self.cond_loop_take_resume(
                            &mut e, code, stack_base, body_start, step_begin,
                        );
                        let nested = self.async_state.gather_for_loop_resume.take();
                        let in_body = nested.is_some() || resume_body_ip.is_some();
                        if !in_body
                            && let Err(step_err) =
                                self.run_range(code, step_begin, loop_end, compiled_fns)
                        {
                            self.pop_loop_local_scope(code);
                            return Err(step_err);
                        }
                        self.async_state.gather_for_loop_resume =
                            Some(crate::value::ForLoopResumeState::CStyleLoop {
                                inner: nested.map(Box::new),
                                in_body,
                                site: (code.ops.as_ptr() as usize, cond_start - 1),
                                resume_body_ip,
                                body_stack,
                            });
                        self.suspend_loop_local_scope(code, cond_start - 1);
                        return Err(e);
                    }
                    Err(e) => {
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                }
            }
            self.release_loop_body_slots(release.as_deref());
            if self.control.is_halted() {
                break;
            }
            if let Err(e) = self.run_range_unpolled(code, step_begin, loop_end, compiled_fns) {
                self.pop_loop_local_scope(code);
                return Err(e);
            }
            // Iteration boundary: the step runs in statement position, so the
            // loop is back at its own base before the next condition check.
            self.stack.truncate(stack_base);
        }
        self.pop_loop_local_scope(code);
        if let Some(coll) = collected {
            self.stack.push(Value::array(coll));
        }
        *ip = loop_end;
        Ok(None)
    }

    pub(super) fn exec_repeat_loop_op(
        &mut self,
        code: &CompiledCode,
        cond_end: u32,
        body_end: u32,
        label: &Option<String>,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Condition-driven loop: see exec_cstyle_loop_op. As there, only the
        // condition keeps the boundary defer; a `take` in the body suspends
        // at the take and resumes right after it.
        let saved_defer = std::mem::replace(&mut self.async_state.lazy_take_boundary_defer, true);
        let spec = RepeatLoopSpec {
            cond_end,
            body_end,
            body_defer: saved_defer,
        };
        let r = self.exec_repeat_loop_op_inner(code, spec, label, ip, compiled_fns);
        self.async_state.lazy_take_boundary_defer = saved_defer;
        r
    }

    fn exec_repeat_loop_op_inner(
        &mut self,
        code: &CompiledCode,
        spec: RepeatLoopSpec,
        label: &Option<String>,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let RepeatLoopSpec {
            cond_end,
            body_end,
            body_defer,
        } = spec;
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::labeled(label);
        let body_start = *ip + 1;
        let cond_start = cond_end as usize;
        let loop_end = body_end as usize;
        // ADR-0052 Slice 1: own a stack base and truncate to it at the end of
        // every iteration (see `vm_for_loop_body.rs`). `repeat` never collects,
        // so it previously established no base at all.
        let stack_base = self.stack.len();

        // Fresh entry to the loop statement: state variables declared in the
        // body re-initialize (fresh block clone per statement
        // execution — see `reset_state_locals_in_range`). Skipped while a
        // gather-coroutine resume marker is pending (the re-entry continues
        // the same statement execution).
        let loop_ip = *ip;
        // Resuming a gather coroutine that suspended inside this loop
        // (`gather { repeat { take ... } until ... }` pulled lazily): the
        // marker says whether it stopped at an iteration boundary (just
        // before the condition) or part-way through the body. The loop's own
        // state lives in locals/env, so either way re-entering continues it.
        // Without this a lazy pull left the loop at its first suspension and
        // the gather ended early.
        let mut first = true;
        let mut body_entry: Option<usize> = None;
        if matches!(
            self.async_state.gather_for_loop_resume,
            Some(crate::value::ForLoopResumeState::CStyleLoop { site, .. })
                if site == (code.ops.as_ptr() as usize, loop_ip)
        ) {
            if let Some(crate::value::ForLoopResumeState::CStyleLoop {
                inner,
                in_body,
                site,
                resume_body_ip,
                body_stack,
            }) = self.async_state.gather_for_loop_resume.take()
            {
                self.async_state.gather_for_loop_resume = inner.map(|b| *b);
                body_entry = self
                    .async_state
                    .nested_loop_entry(code, in_body, body_start, cond_start);
                if let Some(body_ip) =
                    self.cond_loop_resume_entry(code, loop_ip, site, resume_body_ip, body_stack)
                {
                    body_entry = Some(body_ip);
                }
                // Stopped before the condition: check it first. Stopped in
                // the body: finish the body, then check it.
                first = body_entry.is_some();
            }
        } else if code.has_block_state() {
            self.reset_state_locals_in_range(code, body_start, cond_start);
        }

        // Track loop-body declarations for per-iteration closure capture
        // (owned_captures). Balanced by pop on every exit path.
        self.topic_state
            .push_loop_local_scope(Default::default(), Default::default());
        self.resume_loop_scope_dynamics(code, loop_ip);
        // See `vm_loop_body_release`.
        let release =
            crate::vm::vm_loop_body_release::loop_body_release_slots(code, body_start, cond_start);

        'repeat_loop: loop {
            // Deferred lazy-pull suspension (see `gather_suspend_pending`):
            // the boundary before the condition is where re-entering the
            // loop on resume continues correctly.
            if !first && self.gather_suspend_boundary_reached() {
                self.async_state.gather_suspend_pending = false;
                let nested = self.async_state.gather_for_loop_resume.take();
                self.async_state.gather_for_loop_resume =
                    Some(crate::value::ForLoopResumeState::CStyleLoop {
                        inner: nested.map(Box::new),
                        in_body: false,
                        site: (code.ops.as_ptr() as usize, loop_ip),
                        resume_body_ip: None,
                        body_stack: Vec::new(),
                    });
                self.suspend_loop_local_scope(code, loop_ip);
                return Err(RuntimeError::new(
                    crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL,
                ));
            }
            if !first {
                self.topic_state.loop_cond_active = true;
                let cond_res = self.run_range_unpolled(code, cond_start, loop_end, compiled_fns);
                self.topic_state.loop_cond_active = false;
                if let Err(e) = cond_res {
                    self.pop_loop_local_scope(code);
                    return Err(e);
                }
                if !self.pop_loop_condition() {
                    break;
                }
            }
            first = false;
            'body_redo: loop {
                self.async_state.lazy_take_boundary_defer = body_defer;
                let start = body_entry.take().unwrap_or(body_start);
                let body_res =
                    self.run_cond_loop_body(code, start..cond_start, false, compiled_fns);
                self.async_state.lazy_take_boundary_defer = true;
                // State mutations persist on every exit path (`next`/`redo`/
                // `last`/exception), not just normal completion.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, cond_start);
                }
                match body_res {
                    Ok(()) => {
                        self.stack.truncate(stack_base);
                        break 'body_redo;
                    }
                    Err(e)
                        if e.is_redo()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, label) =>
                    {
                        self.stack.truncate(stack_base);
                        continue 'body_redo;
                    }
                    Err(e)
                        if e.is_leave
                            && e.leave_callable_id().is_none()
                            && e.leave_routine().is_none()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, label) =>
                    {
                        self.stack.truncate(stack_base);
                        if let Some(v) = e.return_value {
                            self.env_mut().insert("_".to_string(), v);
                        }
                        break 'repeat_loop;
                    }
                    Err(e)
                        if e.is_last()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, label) =>
                    {
                        self.stack.truncate(stack_base);
                        break 'repeat_loop;
                    }
                    Err(e)
                        if e.is_next()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, label) =>
                    {
                        self.stack.truncate(stack_base);
                        break 'body_redo;
                    }
                    Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                        // A gather coroutine suspends inside this body: at a
                        // `take` here (resume right after it) or inside a
                        // loop nested in the body (resume into that loop).
                        // Anything else suspended at the end of the body, so
                        // the resume checks the condition next.
                        let mut e = e;
                        let (resume_body_ip, body_stack) = self.cond_loop_take_resume(
                            &mut e, code, stack_base, body_start, cond_start,
                        );
                        let nested = self.async_state.gather_for_loop_resume.take();
                        let in_body = nested.is_some() || resume_body_ip.is_some();
                        self.async_state.gather_for_loop_resume =
                            Some(crate::value::ForLoopResumeState::CStyleLoop {
                                inner: nested.map(Box::new),
                                in_body,
                                site: (code.ops.as_ptr() as usize, loop_ip),
                                resume_body_ip,
                                body_stack,
                            });
                        self.suspend_loop_local_scope(code, loop_ip);
                        return Err(e);
                    }
                    Err(e) => {
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                }
            }
            self.release_loop_body_slots(release.as_deref());
            if self.control.is_halted() {
                break;
            }
        }
        self.pop_loop_local_scope(code);
        *ip = loop_end;
        Ok(())
    }
}

/// The shape of one `repeat` loop op, bundled for its inner driver.
#[derive(Clone, Copy)]
struct RepeatLoopSpec {
    cond_end: u32,
    body_end: u32,
    /// The take-boundary defer the enclosing construct set, which the body
    /// runs under (see [`Interpreter::exec_cstyle_loop_op`]).
    body_defer: bool,
}
