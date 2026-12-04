//! `.map` / `.grep` that append a stage to a lazy pipe, answered in the VM
//! (#20195).

use super::*;

impl Interpreter {
    /// `.map(&f)` / `.grep(&f)` on a lazy list whose map or grep appends a
    /// lazy stage (`LazyList::map_grep_appends_stage`: a pipe, an infinite
    /// spec, a gather, a cat pull), or on a not-yet-run map/grep `Seq`: run
    /// the routine `Any`'s `map` / `grep` rows call (`dispatch_map_method`,
    /// `dispatch_grep_method`), which append the stage (`is_lazy_pipe_source`, `make_lazy_pipe`), instead of the
    /// by-name dispatcher, whose lazy step leaves this call to those same
    /// rows. `None` for any other call; for a method the receiver's pull
    /// answers (`lazy_receiver_pull`), which the general entry asks first;
    /// and when user code overrides the method on the receiver's type
    /// (`blocked`, the caller's lever-A answer).
    // Cost: O(1) to decline and to append the stage; the callback runs as the
    // stage is pulled.
    pub(super) fn try_lazy_pipe_stage(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
        blocked: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if blocked || !matches!(method, "map" | "grep") || target.is_lazy_match_value() {
            return None;
        }
        match target.view() {
            ValueView::LazyList(list) => {
                if !list.map_grep_appends_stage() {
                    return None;
                }
                if let Some(answer) = self.lazy_receiver_pull(target, &list, method, args) {
                    return Some(answer);
                }
            }
            // A not-yet-run `.map`/`.grep` Seq (or `IO::Handle.lines`): the
            // stage chains onto its source, which the routines below steal
            // (`MapGrepItems::Chain`, #11176) instead of running the upstream
            // callback over everything first.
            ValueView::Seq(body)
                if body.has_map_grep_stream_source() || body.has_io_lines_pipe_source() => {}
            _ => return None,
        }
        if method == "map" {
            Some(self.dispatch_map_method(target.clone(), args.to_vec()))
        } else {
            self.dispatch_grep_method(target.clone(), args.to_vec())
        }
    }
}
