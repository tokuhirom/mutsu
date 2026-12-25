//! The protected region of a `try` (or of a block with a `CATCH`/`CONTROL`):
//! the state it opens and closes, and how it treats what leaves its body.
//! Shared by the `TryCatch` op and compiled bodies (`vm_spec_try`).

use super::*;

/// The state `open_try_region` saved, for `close_try_region`.
pub(super) struct TryRegion {
    resume_ip: Option<(usize, usize)>,
    /// The routine stack's length below a bare block's own frame.
    routine_base: Option<usize>,
    /// `fatal_mode` and `lexical_fatal_mode` outside a genuine `try`.
    fatal: Option<(bool, bool)>,
    begin_time_base: u32,
    warn_base: (usize, usize),
}

/// A control signal that a region without a handler for it passes on, whatever
/// raised it (an illegal one is the caller's to tell apart:
/// `RuntimeError::is_illegal_control`).
// Cost: O(1).
pub(super) fn signal_passes_try(e: &RuntimeError) -> bool {
    e.is_last()
        || e.is_next()
        || e.is_redo()
        || e.is_proceed()
        || e.is_succeed_call()
        || e.is_warn()
        || e.is_take()
        || e.is_emit()
        || e.is_done()
        || e.is_react_done()
        || e.is_resume()
        || e.is_supply_body_done()
}

impl Interpreter {
    /// Open a protected region; `close_try_region` ends it on every exit.
    // Cost: O(1).
    pub(super) fn open_try_region(&mut self, traps: bool, is_bare_block: bool) -> TryRegion {
        // Reset any leftover resume_ip from previous exception handling so a
        // later .resume cannot accidentally jump into a sibling scope.
        let resume_ip = self.resume_ip.take();
        // A genuine bare block `{ ...; CATCH { } }` is a Raku callframe: push an
        // anonymous frame so a backtrace captured while running the protected
        // body (and visible inside the CATCH handler) includes this block. The
        // restore truncates on every exit path — Ok or Err — so it is
        // exception-safe and also reclaims frames a nested bare block leaked.
        let routine_base = is_bare_block.then(|| self.routine_stack_len());
        if is_bare_block {
            let call_line = self.current_source_line();
            let call_file = self.executing_source_file_sym();
            self.push_block_routine_with_location(
                self.current_package_sym(),
                crate::sym!(""),
                call_line,
                call_file,
                // An inlined bare block belongs to its enclosing routine.
                None,
            );
        }
        // A genuine `try` block implicitly turns on `use fatal` for its whole
        // lexical scope (body and CATCH/CONTROL handlers alike) — an unhandled
        // Failure sunk anywhere inside it throws immediately instead of staying
        // a soft value, per raku-doc/doc/Language/exceptions.rakudoc's `try
        // blocks` section. `traps` distinguishes a real `try` from the implicit
        // TryCatch wrapper the compiler adds around any block that merely
        // *contains* a CATCH/CONTROL phaser (that wrapper is not `try` itself
        // and must not turn on fatal).
        //
        // Both channels are set (#11391). `lexical_fatal_mode` is what the
        // store/sink explosion checks read; it is reset at every routine entry
        // to the callee's own compile-time state, so a Failure a routine
        // *called* from the try stores or sinks stays soft, as in rakudo,
        // where `try` fatalizes only the calls written in its own body.
        // `fatal_mode` stays dynamic: a `.map`/`.grep` Seq built by a called
        // routine still captures it (`SeqSource::MapGrep::fatal`).
        let fatal = traps.then_some((self.module.fatal_mode, self.module.lexical_fatal_mode));
        if traps {
            self.module.fatal_mode = true;
            self.module.lexical_fatal_mode = true;
        }
        TryRegion {
            resume_ip,
            routine_base,
            fatal,
            // ADR-0041 §9: a BEGIN-time region opened inside the protected body
            // (`constant X = die ...`, `BEGIN { die }`) never reaches its closing
            // opcode when the body throws. Unlike `check_phaser_depth`, a leaked
            // region keeps sub declarations rolled out of the registry, so close
            // any it left open before the handler resumes ordinary execution.
            begin_time_base: self.control.begin_time_hidden.len() as u32,
            // A `quietly` region opened inside the protected body is closed by a
            // plain `WarnSuppressPop` on its straight-through path only, so an
            // error escaping it (`try { quietly { die } }`) would leave warnings
            // suppressed for the rest of the process. `quietly` nests lexically
            // inside this region, so the suppression state on every exit equals
            // the state on entry.
            warn_base: self.io.warn_suppression_mark(),
        }
    }

    /// Close a region; `ok` when it did not end by an error passing on.
    // Cost: O(1) plus what the body left open.
    pub(super) fn close_try_region(&mut self, region: TryRegion, ok: bool) {
        self.begin_time_unwind_to(region.begin_time_base);
        self.io.restore_warn_suppression(region.warn_base);
        if let Some((fatal, lexical)) = region.fatal {
            self.module.fatal_mode = fatal;
            self.module.lexical_fatal_mode = lexical;
        }
        if let Some(base) = region.routine_base {
            self.truncate_routine_stack(base);
        }
        // Restore the outer resume_ip so an outer .resume sees the right
        // point. When the inner block escaped with an error (e.g. rethrow
        // of CX::Warn), keep the inner resume_ip so an outer handler can
        // resume at the original call site.
        if ok {
            self.resume_ip = region.resume_ip;
        }
    }

    /// The exception of `v` when it is an unhandled Failure, which a `try`
    /// that ends with it catches: it is marked handled.
    // Cost: O(1).
    pub(super) fn catch_live_failure(v: &Value) -> Option<Value> {
        if !crate::value::failure_class::is_failure_value(v) || v.is_failure_handled() {
            return None;
        }
        v.mark_failure_handled();
        let ValueView::Instance { attributes, .. } = v.view() else {
            return None;
        };
        attributes.as_map().get(crate::sym!("exception")).cloned()
    }

    /// The exception object a handler sees for `e`.
    ///
    /// Builds a Backtrace object from the string for legacy errors that only
    /// have a string backtrace. A *compile-time* diagnosis (anything doing
    /// `X::Comp`) reaches here with no backtrace at all, which used to leave
    /// `.backtrace` answering the empty-string placeholder — a `Str`, so
    /// `.is-runtime` could not be asked of it. rakudo always hands back a real
    /// `Backtrace` there, with `is-runtime` False; synthesize one from the live
    /// stack of the code that triggered the compilation (an `EVAL`, a `use`),
    /// which is exactly the non-setting frame rakudo's own compile-time
    /// backtrace ends with.
    // Cost: O(b), b = the backtrace's length.
    pub(super) fn caught_exception_value(&mut self, e: &RuntimeError) -> Value {
        let is_comp = e
            .exception
            .as_deref()
            .is_some_and(|ex| self.type_matches_value("X::Comp", ex));
        e.exception_value_with_backtrace(|| match e.backtrace() {
            Some(bt) => Some(Self::backtrace_value_from_string_with_runtime(bt, !is_comp)),
            None if is_comp => Some(self.build_backtrace_value_with_runtime(false)),
            None => None,
        })
    }
}
