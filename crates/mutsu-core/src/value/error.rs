use super::Value;
use super::ValueView;
use crate::routine_frame::ExitTarget;
use crate::symbol::Symbol;
use crate::value::ValueMap;

pub use crate::ast::parse_failure::RuntimeErrorCode;

/// A non-error control-flow signal carried by an `Err(RuntimeError)`.
///
/// Raku implements `return`/`last`/`next`/`take`/`emit`/... as control
/// exceptions that unwind the Rust call stack via `Result::Err`. Historically
/// each was a separate `bool` on `RuntimeError`; they are mutually exclusive (an
/// error carries at most one control signal), so they are being consolidated
/// into this single enum (analysis-2026-09 §2.2 / §7-4). Migration is incremental — only
/// the variants below have moved off their `bool` fields so far; the rest remain
/// `is_*: bool` on `RuntimeError` until later slices.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Control {
    /// `return` — non-local return carrying `return_value`.
    Return,
    /// `goto` (`is_goto`) — labelled jump; the label is in `RuntimeError::label`.
    Goto,
    /// `proceed` — fall through to the next `when` in a `given`.
    Proceed,
    /// `take` — yield a value to the enclosing `gather` (`return_value`).
    Take,
    /// `emit` — emit a value to the enclosing `supply`/`react` (`return_value`).
    Emit,
    /// `redo` — re-run the current loop iteration.
    Redo,
    /// `next` — skip to the next loop iteration.
    Next,
    /// `succeed` — leave the enclosing `when`/`given` successfully.
    Succeed,
    /// A `succeed` written in the program, on its way to the innermost `when`
    /// or `default` body, which turns it into `Succeed`. A loop, a `.map` or a
    /// block in between lets it through; `Succeed` ends there.
    SucceedCall,
    /// A resumable control signal (e.g. a resumed `warn`/CONTROL handler).
    Resume,
    /// `done` for a `react`/`supply` (consumed by the react runtime).
    ReactDone,
    /// The `supply { ... }` desugar's own `done` terminator (`ast::Stmt::SupplyBodyDone`):
    /// ends just the currently-executing closure's synchronous body, always caught
    /// at that closure's frame boundary — never a routine `return`, never travels
    /// to an enclosing react loop like `ReactDone` does.
    SupplyBodyDone,
    /// `warn` — emit a warning (resumable); message in `RuntimeError::message`.
    Warn,
    /// `last` — break out of the enclosing loop. (A `LEAVE`/routine unwind also
    /// sets the separate `is_leave` flag on top of this.)
    Last,
    /// `fail` — produce a Failure (see also `fail_handled`).
    Fail,
    /// A user `X::Control`-doing exception thrown as a control signal so CONTROL
    /// blocks (not CATCH) handle it.
    Done,
}

/// Cold, rarely-set routing/diagnostic fields of a [`RuntimeError`], boxed
/// behind a single `Option<Box<..>>` so the common error carries none of them
/// inline. Keeping these out of `RuntimeError` shrinks it below Clippy's
/// `result_large_err` threshold (was 272 B), so the ~1280 `Result<_,
/// RuntimeError>` signatures no longer need `#[allow(clippy::result_large_err)]`
/// (analysis-2026-09 §2.2 / §7-4). Every field is accessed through the getter/setter
/// methods on `RuntimeError`; the box is allocated lazily on first write.
/// ADR-0072: what an inline-run `CATCH` handler decided, carried on the error
/// back to the region that owns the handler so it applies the outcome without
/// running the handler a second time.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CatchInlineVerdict {
    /// A `when`/`default` matched: the exception is handled and the region ends
    /// normally (its value is `Nil`).
    Handled,
    /// The handler ran but matched nothing: the exception is still live and the
    /// region disposes of it exactly as if the handler had run while unwinding.
    Unhandled,
    /// The handler threw (an explicit `die`, `.rethrow`): the carried error is
    /// that *new* error and it propagates past the region.
    Rethrown,
}

/// What an inline `CATCH` run produced beyond its [`CatchInlineVerdict`]
/// (ADR-0072 Slice 3), carried next to the verdict stamp to the region that
/// applies it.
#[derive(Debug)]
pub enum CatchInlinePayload {
    /// The value a `when`/`default` succeeded with, for a region that keeps
    /// its handler's value (`nqp::handle`'s `catch_value`).
    Value(Value),
}

/// Renders a captured call stack as backtrace text, on demand.
pub trait LazyBacktraceText: Send + Sync + std::fmt::Debug {
    fn render(&self) -> String;
}

/// A backtrace string rendered on its first read: a `die` caught by a `try`
/// that never looks at the backtrace must not pay for rendering the whole
/// stack (#9172).
#[derive(Debug)]
pub struct BacktraceText {
    source: std::sync::Arc<dyn LazyBacktraceText>,
    rendered: std::sync::OnceLock<String>,
}

impl BacktraceText {
    /// The text, rendering it on the first call.
    // Cost: O(1) once rendered; the first call costs the render.
    pub fn as_str(&self) -> &str {
        self.rendered.get_or_init(|| self.source.render())
    }
}

/// Where a return signal came from, which decides what an explicit return
/// value means to a routine with a definite return value (`sub f(--> 42)`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ReturnOrigin {
    /// A `return` statement of the routine's own block (or any return of a
    /// routine without a definite return value). A bare one yields the
    /// definite value.
    #[default]
    Routine,
    /// A `return` nested in an inner block (or a closure): rakudo's
    /// `return` sub, which returns its argument -- `Nil` stays `Nil` instead
    /// of becoming the definite value, and any other value is returned as
    /// is (#20539).
    Nested,
    /// The `.return` method. Only the method form checks the enclosing
    /// routine's definite return value at run time (rakudo's `Mu.return` →
    /// `check-signature`); a `return X` from a nested block just returns `X`.
    Method,
}

#[derive(Debug, Default)]
pub struct RuntimeErrorCold {
    /// A declaration handler failed in the synthetic BEGIN region used
    /// for its initializer. Preserve the handler's own exception type.
    pub declaration_error: bool,
    /// The other compile-time errors reported together with this one, in
    /// source order: rakudo's `X::Comp::Group` of several sorrows, each
    /// rendered with its own position (`error_render::format_parse_error`).
    pub grouped: Vec<RuntimeError>,
    /// The worries of the compile this error ended, as its report lists them.
    pub other_worries: Vec<String>,
    /// Parse-error classification (set only for parse failures).
    pub code: Option<RuntimeErrorCode>,
    /// 1-based source line of a parse failure.
    pub line: Option<usize>,
    /// 1-based source column of a parse failure.
    pub column: Option<usize>,
    /// A human-readable hint appended to the rendered error.
    pub hint: Option<String>,
    /// A `LEAVE`/routine unwind targets a routine frame via this callable ID.
    pub leave_callable_id: Option<u64>,
    /// A `LEAVE`/routine unwind targets a routine frame via this `Pkg::name`.
    pub leave_routine: Option<String>,
    /// For non-local returns (CX::Return from a block), the callable ID of the
    /// lexically enclosing routine that the return targets, with its activation.
    pub return_target: Option<ExitTarget>,
    /// The lexical routine whose boundary converts `fail` to a Failure.
    pub fail_target: Option<ExitTarget>,
    /// The `fail` keyword raised this signal in code lexically inside a
    /// routine (`OpCode::Fail`): it returns from that routine, so a CATCH
    /// between the two lets it through (`vm_try_catch_ops`).
    pub fail_in_routine_body: bool,
    /// The value of the element an element store refused to replace. A
    /// read-modify-write names it instead of its list (#23183).
    pub refused_element: Option<Value>,
    /// The value that store was given: `OP=` on an element that is itself an
    /// Array or a Hash (`@l[2] := @v; @l[2] .= reverse`) is a list assignment
    /// to it.
    pub refused_store: Option<Value>,
    /// The error was thrown by a downstream tap callback while an `emit` was
    /// delivering to it (`runtime::supply_emit_frame::emit_to_supply`). It
    /// belongs to the consumer, not to the `supply` block that emitted: the
    /// block is not quit by it and the error keeps unwinding to whoever drove
    /// the emission, as in rakudo (#16083).
    pub from_downstream_tap: bool,
    /// Container name for Scalar container binding (e.g. when/default returning $a)
    pub container_name: Option<String>,
    /// The compile-time slot of [`Self::container_name`] in the frame that
    /// raised the signal, when the compiler resolved one.
    pub container_slot: Option<u32>,
    /// Formatted backtrace string from the call stack at the point of error,
    /// possibly still to be rendered (see [`BacktraceText`]).
    pub backtrace: Option<BacktraceText>,
    /// For an error raised by USING an unhandled Failure: the backtrace
    /// captured when `fail` originally ran. The throw-site attach combines it
    /// with the current stack as rakudo's dual-backtrace form
    /// ("...\n\nActually thrown at:\n...").
    pub failure_original_backtrace: Option<String>,
    /// For the lazy-gather take-limit signal: the code identity (ops pointer)
    /// and ip of the `Take` opcode that raised it. The innermost enclosing
    /// for-loop handler in the SAME code consumes it as the exact mid-body
    /// resume point (`resume_body_ip = ip + 1`), so statements after the take
    /// in the same iteration are not lost on coroutine resume.
    pub take_suspend_site: Option<(usize, usize)>,
    /// ADR-0072: this exception's `CATCH` handler has ALREADY run, inline at the
    /// throw site, and did not `.resume`. Carries the `CatchHandlerEntry::token`
    /// of the region whose handler ran, plus whether a `when`/`default` inside it
    /// matched. That region recognises its own token while unwinding and applies
    /// the verdict instead of running the handler a second time.
    pub catch_inline_verdict: Option<(u64, CatchInlineVerdict)>,
    /// The token of the `CATCH` region whose handler raised this control
    /// signal. That region's own `CONTROL` block must let it pass: a handler
    /// runs outside the protected body's scope (rakudo: a `return` in a CATCH
    /// is not offered to the same routine's CONTROL).
    pub raised_by_catch: Option<u64>,
    /// The token of the `CONTROL` handler that raised this error or signal.
    /// Neither the `CATCH` nor the `CONTROL` of the handler's own block sees it.
    pub raised_by_control: Option<u64>,
    /// For a `return` raised by an inline `CATCH`: the `routine_stack` depth
    /// of the routine that installed the handler. A routine frame at or
    /// above that depth sits between the handler's routine and the throw, so
    /// it must pass the signal on even when its callable id is the same (a
    /// proto and the candidate its `{*}` runs share one by name).
    pub catch_return_depth: Option<usize>,
    /// See [`CatchInlinePayload`]; only ever set alongside `catch_inline_verdict`.
    pub catch_inline_payload: Option<Box<CatchInlinePayload>>,
    /// The subscript and element constraint of a single-element store the type
    /// check refused. `.resume` re-runs that store with the constraint's type
    /// object, as Rakudo leaves the failing slot (#14153).
    pub element_store_resume: Option<Box<(Value, String)>>,
    /// The source position the CLI's `------>` snippet should point at, when
    /// it differs from `line`/`column` (the position reported in `at
    /// FILE:LINE`). Only "Two terms in a row across lines" sets this: rakudo
    /// reports the failure at the line that *introduced* the second term but
    /// echoes the *end of the previous line* with the caret there ("this
    /// statement never got its semicolon") -- two different positions from
    /// one failure, which `line`/`column` alone cannot represent (#8329).
    /// `None` means "same as `line`/`column`", the case for every other
    /// parse error.
    pub echo_line: Option<usize>,
    pub echo_column: Option<usize>,
    /// Source text immediately before a parse failure's eject point (current
    /// line only, matching rakudo's `X::Comp.pre`). Set alongside `line`/
    /// `column` by `parse_program` when the full source and offset are known.
    pub pre_context: Option<String>,
    /// Source text immediately after a parse failure's eject point (current
    /// line only, matching rakudo's `X::Comp.post`).
    pub post_context: Option<String>,
    /// Character offset of a parse failure in the parsed source (rakudo's
    /// `X::Comp.pos`); a REPL tells "input ended early" from a real error by
    /// `.pos == $code.chars`.
    pub parse_pos: Option<usize>,
    /// For a parse failure that occurred while parsing a `use`d module (or
    /// any other file distinct from the top-level entry point): the file
    /// that actually failed to compile, and its full source text. `line`/
    /// `column` above are always relative to *this* file when set, not to
    /// whatever source the CLI's entry point happens to be running. Without
    /// this, a parse error inside a `use`d module renders under the
    /// entry-point's own name/source (e.g. "at -e:498" for a failure that is
    /// really on line 5 of the imported module), which is both a wrong file
    /// label and — since the entry-point source is usually much shorter —
    /// often suppresses the source snippet entirely.
    pub source_file: Option<String>,
    pub source_text: Option<String>,
}

#[derive(Debug)]
pub struct RuntimeError {
    /// The error text. `Cow` so a fixed message -- every
    /// `RuntimeError::new("literal")` and, above all, the `"CX::Return"` of
    /// the control signal every routine return raises -- costs no allocation.
    /// `return_signal`'s `String` was a malloc/free pair per return, which a
    /// call-graph profile of `bench-fib` charged with essentially all of that
    /// benchmark's `malloc` time.
    pub message: std::borrow::Cow<'static, str>,
    pub return_value: Option<Value>,
    /// The control-flow signal this error carries, if any (see `Control`).
    /// Replaces the former `is_*` bools for the migrated signals; read via the
    /// `is_*()` accessor methods. The remaining `is_*: bool` fields below carry
    /// signals not yet migrated to the enum (later slices).
    pub control: Option<Control>,
    /// When true, the Failure produced from a `Control::Fail` error should be
    /// marked as handled. Set when UNDO phasers run in response to the fail.
    /// (A modifier on `Control::Fail`, kept as a separate flag.)
    pub fail_handled: bool,
    /// A `LEAVE`/routine unwind sets this *in addition to* `Control::Last` (it
    /// breaks loops like `last` but also targets a routine frame via
    /// `leave_callable_id`/`leave_routine`/`label`), so it cannot live in the
    /// single-signal `control` enum and stays a separate flag.
    pub is_leave: bool,
    /// Where a return signal came from (see `ReturnOrigin`). Kept inline
    /// (it fits the padding beside the flags) so stamping one costs nothing.
    pub return_origin: ReturnOrigin,
    pub label: Option<String>,
    /// Structured exception object (e.g. X::AdHoc, X::Promise::Vowed)
    pub exception: Option<Box<Value>>,
    /// Cold routing/diagnostic fields, allocated lazily. Accessed via the
    /// getter/setter methods below; `pub(crate)` only so the `..RuntimeError::new()`
    /// functional-update idiom keeps working at construction sites.
    pub cold: Option<Box<RuntimeErrorCold>>,
}

/// The runtime type-object Value for a type *name*, used as the `.expected`
/// attribute of type-check exceptions. Most types map to `Package(name)`
/// (`Package("Int") ~~ Int` is True), but a few core type objects have a
/// dedicated Value representation — notably `Nil`, whose type object is
/// `Value::Nil` (so a `Package("Nil")` would fail `~~ Nil` / `=== Nil`).
pub fn expected_type_object(name: &str) -> Value {
    match name {
        "Nil" => Value::Nil,
        _ => {
            // A type pinned to the outer scope (`CORE::C`) is that type.
            let own = name
                .strip_prefix("CORE::")
                .filter(|own| !own.starts_with("v6"))
                .unwrap_or(name);
            Value::Package(Symbol::intern(own))
        }
    }
}

impl RuntimeError {
    pub fn new(message: impl Into<std::borrow::Cow<'static, str>>) -> Self {
        Self {
            message: message.into(),
            return_value: None,
            control: None,
            fail_handled: false,
            is_leave: false,
            return_origin: ReturnOrigin::Routine,
            label: None,
            exception: None,
            cold: None,
        }
    }

    // ----- cold-field accessors (read) -----
    //
    // These mirror the former public fields; a `None` cold box reads as `None`.

    pub fn code(&self) -> Option<RuntimeErrorCode> {
        self.cold.as_ref().and_then(|c| c.code)
    }
    pub fn line(&self) -> Option<usize> {
        self.cold.as_ref().and_then(|c| c.line)
    }
    pub fn column(&self) -> Option<usize> {
        self.cold.as_ref().and_then(|c| c.column)
    }
    /// The `------>` snippet's own line, when it differs from [`Self::line`]
    /// (currently only "Two terms in a row across lines", #8329).
    pub fn echo_line(&self) -> Option<usize> {
        self.cold.as_ref().and_then(|c| c.echo_line)
    }
    pub fn echo_column(&self) -> Option<usize> {
        self.cold.as_ref().and_then(|c| c.echo_column)
    }
    pub fn hint(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.hint.as_deref())
    }
    /// The other compile-time errors reported together with this one, in
    /// source order: the rest of rakudo's `X::Comp::Group` of sorrows.
    pub fn grouped(&self) -> &[RuntimeError] {
        self.cold.as_ref().map_or(&[], |c| c.grouped.as_slice())
    }
    /// The worries of the compile this error ended, as its report lists them.
    pub fn other_worries(&self) -> &[String] {
        self.cold
            .as_ref()
            .map_or(&[], |c| c.other_worries.as_slice())
    }
    pub fn leave_callable_id(&self) -> Option<u64> {
        self.cold.as_ref().and_then(|c| c.leave_callable_id)
    }
    pub fn leave_routine(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.leave_routine.as_deref())
    }
    // Cost: O(1).
    pub fn return_target(&self) -> Option<ExitTarget> {
        self.cold.as_ref().and_then(|c| c.return_target)
    }
    // Cost: O(1).
    pub fn fail_target(&self) -> Option<ExitTarget> {
        self.cold.as_ref().and_then(|c| c.fail_target)
    }
    pub fn fail_in_routine_body(&self) -> bool {
        self.cold.as_ref().is_some_and(|c| c.fail_in_routine_body)
    }
    /// Whether this `fail` leaves another routine than the activation
    /// `invocation` of `callable_id`.
    // Cost: O(1).
    pub fn fail_passes_frame(&self, callable_id: Option<u64>, invocation: u64) -> bool {
        self.fail_target()
            .is_some_and(|target| !target.names(callable_id, invocation))
    }
    /// Whether this is a `return` signal stamped with the routine it leaves
    /// ([`Self::return_target`]). Every routine boundary that is
    /// not that target declines it: it is no part of that routine's result,
    /// so it must not meet the routine's return-type check on the way out.
    // Cost: O(1).
    pub fn is_targeted_return(&self) -> bool {
        self.return_value.is_some() && self.return_target().is_some()
    }
    pub fn from_downstream_tap(&self) -> bool {
        self.cold.as_ref().is_some_and(|c| c.from_downstream_tap)
    }
    // Cost: O(1).
    pub fn return_origin(&self) -> ReturnOrigin {
        self.return_origin
    }
    pub fn container_name(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.container_name.as_deref())
    }
    /// The backtrace text, rendering a lazily captured one on first read.
    /// To ask only whether there is one, use [`Self::has_backtrace`].
    pub fn backtrace(&self) -> Option<&str> {
        self.cold
            .as_ref()
            .and_then(|c| c.backtrace.as_ref())
            .map(BacktraceText::as_str)
            // A capture whose every frame is omitted from the concise text
            // renders empty, which reads as no backtrace at all.
            .filter(|text| !text.is_empty())
    }
    /// Whether a backtrace is attached, without rendering it.
    pub fn has_backtrace(&self) -> bool {
        self.cold.as_ref().is_some_and(|c| c.backtrace.is_some())
    }
    /// See `RuntimeErrorCold::source_file`.
    pub fn source_file(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.source_file.as_deref())
    }
    /// See `RuntimeErrorCold::source_text`.
    pub fn source_text(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.source_text.as_deref())
    }

    /// Move the container name and its slot out of the error, leaving both
    /// `None`.
    pub fn take_container_ref(&mut self) -> Option<(String, Option<u32>)> {
        let cold = self.cold.as_mut()?;
        let slot = cold.container_slot.take();
        cold.container_name.take().map(|name| (name, slot))
    }
    /// Move the hint out of the error, leaving it `None`.
    pub fn take_hint(&mut self) -> Option<String> {
        self.cold.as_mut().and_then(|c| c.hint.take())
    }

    // ----- cold-field accessors (write) -----
    //
    // Each lazily allocates the cold box on first write via `cold_mut`.

    fn cold_mut(&mut self) -> &mut RuntimeErrorCold {
        self.cold.get_or_insert_with(Default::default)
    }
    pub fn set_code(&mut self, v: Option<RuntimeErrorCode>) {
        self.cold_mut().code = v;
    }
    pub fn set_line(&mut self, v: Option<usize>) {
        self.cold_mut().line = v;
    }
    pub fn set_column(&mut self, v: Option<usize>) {
        self.cold_mut().column = v;
    }
    /// Set the `------>` snippet's own line/column, distinct from `line`/
    /// `column` (see [`Self::echo_line`]).
    pub fn set_echo_position(&mut self, line: usize, column: usize) {
        let cold = self.cold_mut();
        cold.echo_line = Some(line);
        cold.echo_column = Some(column);
    }
    pub fn set_hint(&mut self, v: Option<String>) {
        self.cold_mut().hint = v;
    }
    pub fn set_other_worries(&mut self, v: Vec<String>) {
        self.cold_mut().other_worries = v;
    }
    pub fn set_grouped(&mut self, v: Vec<RuntimeError>) {
        self.cold_mut().grouped = v;
    }
    pub fn set_leave_callable_id(&mut self, v: Option<u64>) {
        self.cold_mut().leave_callable_id = v;
    }
    pub fn set_leave_routine(&mut self, v: Option<String>) {
        self.cold_mut().leave_routine = v;
    }
    pub fn set_return_target(&mut self, v: Option<ExitTarget>) {
        self.cold_mut().return_target = v;
    }
    /// This refusal of an element store, recording the element's value.
    // Cost: O(1).
    pub fn refusing(mut self, held: Value) -> Self {
        self.cold_mut().refused_element = Some(held);
        self
    }
    /// This refusal of an element store, recording the value it was given.
    // Cost: O(1).
    pub fn storing(mut self, value: Value) -> Self {
        self.cold_mut().refused_store = Some(value);
        self
    }
    /// See `RuntimeErrorCold::refused_store`.
    // Cost: O(1).
    pub fn take_refused_store(&mut self) -> Option<Value> {
        self.cold.as_mut().and_then(|c| c.refused_store.take())
    }
    /// See `RuntimeErrorCold::refused_element`.
    // Cost: O(1).
    pub fn take_refused_element(&mut self) -> Option<Value> {
        self.cold.as_mut().and_then(|c| c.refused_element.take())
    }
    /// Let a `CATCH` see this `fail` though a routine encloses it.
    // Cost: O(1).
    pub fn clear_fail_in_routine_body(&mut self) {
        if let Some(cold) = self.cold.as_mut() {
            cold.fail_in_routine_body = false;
        }
    }
    // Cost: O(1).
    pub fn set_fail_in_routine_body(&mut self) {
        self.cold_mut().fail_in_routine_body = true;
    }
    pub fn set_fail_target(&mut self, v: Option<ExitTarget>) {
        self.cold_mut().fail_target = v;
    }
    pub fn set_from_downstream_tap(&mut self) {
        self.cold_mut().from_downstream_tap = true;
    }
    /// Whether the error was raised by a consumer of the supply, forgetting it:
    /// from here on it is an error of the code that consumer is written in.
    // Cost: O(1).
    pub fn take_from_downstream_tap(&mut self) -> bool {
        self.cold
            .as_mut()
            .is_some_and(|c| std::mem::take(&mut c.from_downstream_tap))
    }
    // Cost: O(1).
    pub fn set_return_origin(&mut self, origin: ReturnOrigin) {
        self.return_origin = origin;
    }
    pub fn set_container_ref(&mut self, v: Option<(String, Option<u32>)>) {
        let cold = self.cold_mut();
        (cold.container_name, cold.container_slot) = match v {
            Some((name, slot)) => (Some(name), slot),
            None => (None, None),
        };
    }
    /// Attach a backtrace that is rendered only when first read.
    pub fn set_backtrace_lazy(&mut self, source: std::sync::Arc<dyn LazyBacktraceText>) {
        self.cold_mut().backtrace = Some(BacktraceText {
            source,
            rendered: std::sync::OnceLock::new(),
        });
    }
    /// Record which file (and its full source) actually failed to parse, for
    /// a failure inside a `use`d module rather than the entry-point script.
    /// See `RuntimeErrorCold::source_file`.
    pub fn set_source_file_text(&mut self, file: String, text: String) {
        let cold = self.cold_mut();
        cold.source_file = Some(file);
        cold.source_text = Some(text);
    }
    pub fn set_pre_post_context(&mut self, pre: String, post: String) {
        let cold = self.cold_mut();
        cold.pre_context = Some(pre);
        cold.post_context = Some(post);
    }
    pub fn set_parse_pos(&mut self, pos: usize) {
        self.cold_mut().parse_pos = Some(pos);
    }
    pub fn parse_pos(&self) -> Option<usize> {
        self.cold.as_ref().and_then(|c| c.parse_pos)
    }
    pub fn pre_context(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.pre_context.as_deref())
    }
    pub fn post_context(&self) -> Option<&str> {
        self.cold.as_ref().and_then(|c| c.post_context.as_deref())
    }

    pub fn failure_original_backtrace(&self) -> Option<&str> {
        self.cold
            .as_ref()
            .and_then(|c| c.failure_original_backtrace.as_deref())
    }

    pub fn set_failure_original_backtrace(&mut self, v: Option<String>) {
        self.cold_mut().failure_original_backtrace = v;
    }

    /// See `RuntimeErrorCold::take_suspend_site`.
    pub fn take_suspend_site(&self) -> Option<(usize, usize)> {
        self.cold.as_ref().and_then(|c| c.take_suspend_site)
    }
    pub fn set_take_suspend_site(&mut self, v: Option<(usize, usize)>) {
        self.cold_mut().take_suspend_site = v;
    }

    /// See `RuntimeErrorCold::catch_inline_verdict` (ADR-0072).
    pub fn catch_inline_verdict(&self) -> Option<(u64, CatchInlineVerdict)> {
        self.cold.as_ref().and_then(|c| c.catch_inline_verdict)
    }
    /// See `RuntimeErrorCold::raised_by_catch`.
    pub fn raised_by_catch(&self) -> Option<u64> {
        self.cold.as_ref().and_then(|c| c.raised_by_catch)
    }
    pub fn set_raised_by_catch(&mut self, v: Option<u64>) {
        self.cold_mut().raised_by_catch = v;
    }
    /// See `RuntimeErrorCold::raised_by_control`.
    // Cost: O(1).
    pub fn raised_by_control(&self) -> Option<u64> {
        self.cold.as_ref().and_then(|c| c.raised_by_control)
    }
    // Cost: O(1).
    pub fn set_raised_by_control(&mut self, v: Option<u64>) {
        self.cold_mut().raised_by_control = v;
    }
    /// See `RuntimeErrorCold::catch_return_depth`.
    pub fn catch_return_depth(&self) -> Option<usize> {
        self.cold.as_ref().and_then(|c| c.catch_return_depth)
    }
    pub fn set_catch_return_depth(&mut self, v: Option<usize>) {
        self.cold_mut().catch_return_depth = v;
    }
    /// For a `return` a cross-frame `CATCH` raised: whether the routine frame
    /// at index `frame_index` of the routine stack lets it pass (`Some(true)`:
    /// the frame was pushed after the handler's routine) or takes it
    /// (`Some(false)`: the first routine frame unwound at or below the
    /// installer is the installer). `None` for any other signal, which the
    /// caller matches by callable id. Depth, not id, decides here: a proto and
    /// the candidate its `{*}` runs share an id, and a qualified call
    /// (`Pkg::f`) may bind none.
    // Cost: O(1).
    pub fn catch_return_passes_frame(&self, frame_index: usize) -> Option<bool> {
        self.catch_return_depth().map(|depth| frame_index >= depth)
    }
    /// Whether this is a `return` a `CATCH` of another routine raised at the
    /// throw site (ADR-19969: also inside a nested VM run). A boundary that
    /// runs user code with no routine frame of its own (a role submethod run
    /// by `does`) lets it pass to that routine rather than take it as its
    /// own `return` (#20090). A `CATCH` in the same routine as the throw sets
    /// no depth, so its `return` still ends the code it is in.
    // Cost: O(1).
    pub fn is_outer_catch_return(&self) -> bool {
        self.is_return() && self.catch_return_depth().is_some()
    }
    pub fn set_catch_inline_verdict(&mut self, v: Option<(u64, CatchInlineVerdict)>) {
        self.cold_mut().catch_inline_verdict = v;
    }
    pub fn set_catch_inline_payload(&mut self, v: Option<CatchInlinePayload>) {
        self.cold_mut().catch_inline_payload = v.map(Box::new);
    }
    /// See `RuntimeErrorCold::element_store_resume`.
    pub fn with_element_store_resume(mut self, index: Value, constraint: &str) -> Self {
        self.cold_mut().element_store_resume = Some(Box::new((index, constraint.to_string())));
        self
    }
    pub fn element_store_resume(&self) -> Option<&(Value, String)> {
        self.cold
            .as_ref()
            .and_then(|c| c.element_store_resume.as_deref())
    }

    /// Move the inline-CATCH payload out of the error, leaving it `None`.
    pub fn take_catch_inline_payload(&mut self) -> Option<CatchInlinePayload> {
        self.cold
            .as_mut()
            .and_then(|c| c.catch_inline_payload.take())
            .map(|b| *b)
    }

    /// `return` control signal (non-local return carrying `return_value`).
    pub fn is_return(&self) -> bool {
        self.control == Some(Control::Return)
    }
    /// `goto` control signal (labelled jump; label in `self.label`).
    pub fn is_goto(&self) -> bool {
        self.control == Some(Control::Goto)
    }
    /// `proceed` control signal (fall through to the next `when`).
    pub fn is_proceed(&self) -> bool {
        self.control == Some(Control::Proceed)
    }
    /// `take` control signal (yield to the enclosing `gather`).
    pub fn is_take(&self) -> bool {
        self.control == Some(Control::Take)
    }
    /// `emit` control signal (emit to the enclosing `supply`/`react`).
    pub fn is_emit(&self) -> bool {
        self.control == Some(Control::Emit)
    }
    /// `redo` control signal (re-run the current loop iteration).
    pub fn is_redo(&self) -> bool {
        self.control == Some(Control::Redo)
    }
    /// `next` control signal (skip to the next loop iteration).
    pub fn is_next(&self) -> bool {
        self.control == Some(Control::Next)
    }
    /// A `next` for the innermost loop. One with a label names a loop of the
    /// source, so the block of a `.map` or a `.grep` lets it pass, unless the
    /// method was given the label (`.map(&block, :label(L))`).
    // Cost: O(1); O(n) with a label of n bytes.
    pub fn is_own_next(&self) -> bool {
        self.is_next() && self.is_for_innermost_loop()
    }
    /// A `last` for the innermost loop: see [`Self::is_own_next`].
    pub fn is_own_last(&self) -> bool {
        self.is_last() && self.is_for_innermost_loop()
    }
    /// A `redo` for the innermost loop: see [`Self::is_own_next`].
    pub fn is_own_redo(&self) -> bool {
        self.is_redo() && self.is_for_innermost_loop()
    }
    // Cost: as `is_own_next`.
    fn is_for_innermost_loop(&self) -> bool {
        self.label
            .as_deref()
            .is_none_or(crate::loop_depth::innermost_method_loop_has)
    }
    /// `succeed` control signal (leave the enclosing `when`/`given`).
    pub fn is_succeed(&self) -> bool {
        self.control == Some(Control::Succeed) && self.exception.is_none()
    }
    /// [`Self::is_succeed`], or the `X::ControlFlow` a `succeed` with no
    /// clause to leave raises: what a `CONTROL` block is offered.
    pub fn is_any_succeed(&self) -> bool {
        matches!(self.control, Some(Control::Succeed | Control::SucceedCall))
    }
    /// See [`Control::SucceedCall`].
    pub fn is_succeed_call(&self) -> bool {
        self.control == Some(Control::SucceedCall)
    }
    /// Whether the error carries the value its routine returns: a `return`, or
    /// a clause's `succeed`, but not a `succeed` that goes on to its clause.
    pub fn is_value_exit(&self) -> bool {
        self.return_value.is_some() && !self.is_succeed_call()
    }
    /// The signal as the clause that a `succeed` leaves raises it.
    pub fn into_clause_succeed(mut self) -> Self {
        self.control = Some(Control::Succeed);
        self
    }
    /// Resumable control signal (resumed `warn`/CONTROL handler).
    pub fn is_resume(&self) -> bool {
        self.control == Some(Control::Resume)
    }
    /// `done` control signal for a `react`/`supply`.
    pub fn is_react_done(&self) -> bool {
        self.control == Some(Control::ReactDone)
    }
    /// The `supply { ... }` desugar's own `done` terminator — see
    /// [`Control::SupplyBodyDone`].
    pub fn is_supply_body_done(&self) -> bool {
        self.control == Some(Control::SupplyBodyDone)
    }
    /// `warn` control signal (resumable warning).
    pub fn is_warn(&self) -> bool {
        self.control == Some(Control::Warn)
    }
    /// `last` control signal (break out of the enclosing loop).
    pub fn is_last(&self) -> bool {
        self.control == Some(Control::Last)
    }
    /// `fail` control signal (produces a Failure).
    pub fn is_fail(&self) -> bool {
        self.control == Some(Control::Fail)
    }
    /// User `X::Control`-doing exception thrown as a control signal.
    pub fn is_done(&self) -> bool {
        self.control == Some(Control::Done)
    }

    /// Whether the exception is an `X::CompUnit::UnsatisfiedDependency`, with
    /// or without the `X::Comp` a `use` mixes in.
    // Cost: O(1).
    pub fn is_unsatisfied_dependency(&self) -> bool {
        self.exception.as_deref().is_some_and(|exception| {
            matches!(without_mixin(exception).view(), ValueView::Instance { class_name, .. }
                if class_name.as_str() == "X::CompUnit::UnsatisfiedDependency")
        })
    }

    /// Whether this error says that `module` itself could not be found, as
    /// opposed to a module it depends on.
    // Cost: O(n), n = length of the module name.
    pub fn is_missing_module(&self, module: &str) -> bool {
        self.is_unsatisfied_dependency()
            && self.exception.as_ref().is_some_and(|exception| {
                match without_mixin(exception).view() {
                    ValueView::Instance { attributes, .. } => attributes
                        .as_map()
                        .get("specification")
                        .is_some_and(|spec| spec.to_string_value() == module),
                    _ => false,
                }
            })
    }

    /// Check if this error represents a method-not-found error.
    pub fn is_method_not_found(&self) -> bool {
        if let Some(ref ex) = self.exception
            && let ValueView::Instance { class_name, .. } = ex.view()
        {
            return class_name.as_str() == "X::Method::NotFound";
        }
        self.message.contains("X::Method::NotFound")
            || self.message.contains("No such method '")
            || self.message.contains("No such private method '")
    }

    /// Check if this error is "the invocant has no method `name`" — as opposed
    /// to some *other* method being missing deeper inside the call. A caller
    /// that probes for an optional method must distinguish the two: treating
    /// any `X::Method::NotFound` as "the probe missed" swallows a genuine
    /// failure raised by the method it did find.
    pub fn is_method_not_found_for(&self, name: &str) -> bool {
        if !self.is_method_not_found() {
            return false;
        }
        if let Some(ref ex) = self.exception
            && let ValueView::Instance { attributes, .. } = ex.view()
            && let Some(m) = attributes.as_map().get(crate::sym!("method"))
        {
            return m.to_string_value() == name;
        }
        self.message
            .contains(&format!("No such method '{name}' for"))
            || self
                .message
                .contains(&format!("No such private method '!{name}' for"))
    }

    /// The type an `X::Method::NotFound` names (its `typename`), if the error
    /// carries the exception object.
    // Cost: O(1).
    pub fn method_not_found_typename(&self) -> Option<String> {
        let exception = self.exception.as_deref()?;
        let ValueView::Instance { attributes, .. } = exception.view() else {
            return None;
        };
        attributes
            .as_map()
            .get(crate::sym!("typename"))
            .map(Value::to_string_value)
    }

    /// Whether the optional method lookup itself missed on this receiver.
    /// A found method can call a missing method with the same name on a
    /// different type; that inner failure must still propagate.
    pub fn is_method_not_found_for_receiver(&self, name: &str, receiver: &Value) -> bool {
        if !self.is_method_not_found_for(name) {
            return false;
        }
        let Some(exception) = self.exception.as_deref() else {
            return true;
        };
        let ValueView::Instance { attributes, .. } = exception.view() else {
            return true;
        };
        let attr_map = attributes.as_map();
        let Some(typename) = attr_map.get("typename") else {
            return true;
        };
        let typename = typename.to_string_value();
        if typename == crate::value::types::what_type_name(receiver) {
            return true;
        }
        // The miss names the type dispatch saw, which need not be the
        // receiver's own spelling: a List literal dispatched as its Array
        // view, an Int read through its Scalar container, a `.VAR` view or a
        // role mixin, a value of a subclass. Any type the receiver, or the
        // value its container holds, nominally is counts as the receiver's
        // own miss.
        receiver.isa_check(&typename) || {
            let held = receiver.descalarize().deref_container();
            let held = match held.view() {
                ValueView::ContainerView(cell) => cell.load(),
                // A variable's `.VAR` descriptor dispatches as the value it
                // holds.
                ValueView::Instance { attributes, .. } => attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_var_value"))
                    .map(|value| value.clone().into_deref())
                    .unwrap_or_else(|| held.clone()),
                _ => held,
            };
            held.isa_check(&typename)
        }
    }

    /// Check if this error represents a multi-dispatch no-match
    /// (`X::Multi::NoMatch`). Used by constructor/accessor dispatch to decide
    /// whether to fall back to a default candidate (e.g. `Mu.new`).
    pub fn is_multi_no_match(&self) -> bool {
        if let Some(ref ex) = self.exception
            && let ValueView::Instance { class_name, .. } = ex.view()
        {
            return class_name.as_str() == "X::Multi::NoMatch";
        }
        let msg = self.message.to_lowercase();
        msg.contains("no matching candidates") || msg.contains("none of these signatures matches")
    }

    /// Whether a call of `name` that mutsu makes by itself (`say` asking for
    /// a `gist`) found nothing to run: the method is missing, or none of its
    /// candidates takes the call. An error of the method that did run, a call
    /// of another missing method included, is the program's own.
    // Cost: O(m), m = length of the message.
    pub fn is_dispatch_miss(&self, name: &str) -> bool {
        self.is_method_not_found_for(name)
            || (self.is_multi_no_match() && self.message.contains(&format!("caller {name}(")))
    }

    /// Create a RuntimeError from an exception Value.
    /// Extracts the message from the exception's attributes and wraps it.
    pub fn from_exception_value(ex: Value) -> Self {
        let msg = if let ValueView::Instance { attributes, .. } = ex.view() {
            attributes
                .as_map()
                .get(crate::sym!("message"))
                .map(|v| v.to_string_value())
                .unwrap_or_else(|| ex.to_string_value())
        } else {
            ex.to_string_value()
        };
        let mut err = Self::new(msg);
        err.exception = Some(Box::new(ex));
        err
    }

    pub fn last_signal() -> Self {
        Self {
            message: std::borrow::Cow::Borrowed("X::ControlFlow"),
            control: Some(Control::Last),
            ..Self::new("")
        }
    }

    pub fn next_signal() -> Self {
        Self {
            message: std::borrow::Cow::Borrowed("X::ControlFlow"),
            control: Some(Control::Next),
            ..Self::new("")
        }
    }

    pub fn redo_signal() -> Self {
        Self {
            message: std::borrow::Cow::Borrowed("X::ControlFlow"),
            control: Some(Control::Redo),
            ..Self::new("")
        }
    }

    /// The `X::ControlFlow` a loop-control statement becomes when there is no
    /// construct to act on. `next` outside any loop is still a *control*
    /// exception in rakudo — a `CONTROL` block catches it — but an ordinary
    /// `try` catches it too, and `$!` ends up holding it:
    ///
    /// ```raku
    /// try { my $i; { $i++; next; $i--; } };
    /// say $!.^name;      # X::ControlFlow
    /// say $!.illegal;    # next
    /// ```
    ///
    /// So it keeps its `control` flag (that is what routes it to a `CONTROL`
    /// block) *and* carries the typed exception, and the pair of those two is
    /// what [`Self::is_illegal_control`] reads to stop `try` passing it through
    /// the way it passes a signal that some loop is waiting for.
    pub fn control_flow_illegal(control: Control, illegal: &str, enclosing: &str) -> Self {
        let mut attrs = ValueMap::default();
        attrs.insert("illegal".to_string(), Value::str(illegal.to_string()));
        attrs.insert("enclosing".to_string(), Value::str(enclosing.to_string()));
        attrs.insert(
            "message".to_string(),
            Value::str(format!("{illegal} without {enclosing}")),
        );
        let mut err = Self::typed("X::ControlFlow", attrs);
        err.control = Some(control);
        err
    }

    /// A loop-control signal raised with no construct to act on (see
    /// [`Self::control_flow_illegal`]). `try` must **not** pass this one
    /// through: there is nothing further up that would consume it, so passing
    /// it on makes it uncatchable.
    /// A control signal that carries the value it *yields* rather than a value
    /// it returns. `take`/`emit`/`done` all put that value in `return_value`,
    /// and every routine-call boundary tests `return_value.is_some()` to spot a
    /// non-local `return` — so without this predicate a `take` in a routine
    /// with no enclosing `gather` was silently turned into `return 1`.
    pub fn is_yield_signal(&self) -> bool {
        self.is_take()
            || self.is_emit()
            || self.is_done()
            || self.is_react_done()
            || self.is_succeed_call()
    }

    pub fn is_illegal_control(&self) -> bool {
        self.exception.is_some()
            && matches!(
                self.control,
                Some(Control::Next)
                    | Some(Control::Last)
                    | Some(Control::Redo)
                    // With an exception, a `proceed` under no `when`.
                    | Some(Control::Proceed)
                    // `take` only ever becomes an Err when there is no enclosing
                    // `gather` to consume it (both raise sites test
                    // `gather_items_len()` first), so it is in the same position:
                    // nothing further up will take it, and rakudo's `try` catches
                    // it (`try { take 1 }` leaves `$!` = "take without gather").
                    | Some(Control::Take)
                    // `emit` only ever becomes an Err when there is no dynamically
                    // enclosing supply/react to consume it (the raise site checks
                    // `active_supply_emitters`/`supply_emit_buffer` first) — same
                    // position as `take`.
                    | Some(Control::Emit)
                    // `done`/`ReactDone` is raised unconditionally at the opcode
                    // (it must keep propagating through nested `try`s to reach its
                    // react/supply drive loop), so unlike the others above it is
                    // NOT always illegal — the raise site picks between the plain,
                    // exception-less `done_signal()` for the legitimate case and
                    // this `react_done_signal()` (which carries an exception) only
                    // when no drive loop is dynamically active. The `exception.is_some()`
                    // guard above is what tells the two apart here.
                    | Some(Control::ReactDone)
                    // `succeed` under no `when`/`default` body.
                    | Some(Control::Succeed)
            )
    }

    pub fn goto_signal(label: String) -> Self {
        Self {
            message: std::borrow::Cow::Borrowed("X::ControlFlow"),
            control: Some(Control::Goto),
            label: Some(label),
            ..Self::new("")
        }
    }

    pub fn proceed_signal() -> Self {
        Self {
            control: Some(Control::Proceed),
            ..Self::new("")
        }
    }

    pub fn succeed_signal() -> Self {
        Self {
            control: Some(Control::Succeed),
            ..Self::new("")
        }
    }

    /// A benign control signal that unwinds a synchronously-running on-demand
    /// `supply { ... }` body when it emits to a consumer that has already
    /// signalled `done`. Carries `is_react_done` (so the react runtime treats it
    /// as normal completion) but no `X::ControlFlow` exception, so it never
    /// surfaces to user code.
    pub fn supply_terminate_signal() -> Self {
        Self {
            control: Some(Control::ReactDone),
            ..Self::new("")
        }
    }

    /// The `supply { ... }` desugar's own `done` terminator (see
    /// [`Control::SupplyBodyDone`]). Always caught locally at the frame
    /// boundary of the closure that raised it (`vm_closure_dispatch.rs`), so
    /// it carries no exception payload — nothing ever observes it as a
    /// user-visible error.
    pub fn supply_body_done_signal() -> Self {
        Self {
            control: Some(Control::SupplyBodyDone),
            ..Self::new("")
        }
    }

    pub fn resume_signal() -> Self {
        Self {
            control: Some(Control::Resume),
            ..Self::new("")
        }
    }

    /// The genuine, still-propagating `done` signal — raised at the `done`
    /// opcode when a react/supply drive loop is dynamically active somewhere
    /// up the call stack. Carries no exception (mirrors `last_signal`/
    /// `next_signal`/`redo_signal`): `try` must let it keep propagating
    /// rather than convert it into a caught exception early, since the
    /// eventual handler is the drive loop's own `is_react_done()` check, not
    /// necessarily the nearest `try`.
    pub fn done_signal() -> Self {
        Self {
            control: Some(Control::ReactDone),
            ..Self::new("")
        }
    }

    /// `done` raised with **no** react/supply drive loop dynamically active —
    /// see [`Self::done_signal`] for the legitimate counterpart. When `done`
    /// propagates unhandled this way, it
    /// becomes X::ControlFlow with illegal=>"done", enclosing=>"supply or
    /// react". Pre-set the exception so throws-like / CATCH can match the
    /// correct type; [`Self::is_illegal_control`] is what makes `try` convert
    /// it into a caught exception immediately instead of passing it through.
    pub fn react_done_signal() -> Self {
        let mut attrs = ValueMap::default();
        attrs.insert("illegal".to_string(), Value::str("done".to_string()));
        attrs.insert(
            "enclosing".to_string(),
            Value::str("supply or react".to_string()),
        );
        attrs.insert(
            "message".to_string(),
            Value::str("done without supply or react".to_string()),
        );
        let xcf = Self::typed("X::ControlFlow", attrs);
        Self {
            control: Some(Control::ReactDone),
            exception: xcf.exception,
            ..Self::new("")
        }
    }

    #[inline]
    pub fn return_signal(value: Value) -> Self {
        Self {
            message: std::borrow::Cow::Borrowed("CX::Return"),
            return_value: Some(value),
            control: Some(Control::Return),
            ..Self::new("")
        }
    }

    pub fn warn_signal(message: impl Into<std::borrow::Cow<'static, str>>) -> Self {
        Self {
            message: message.into(),
            control: Some(Control::Warn),
            ..Self::new("")
        }
    }

    pub fn take_signal(value: Value) -> Self {
        // When CX::Take propagates unhandled (no CONTROL block catches it),
        // it becomes X::ControlFlow with illegal=>"take", enclosing=>"gather".
        // Pre-set the exception so throws-like can match the correct type.
        let mut attrs = ValueMap::default();
        attrs.insert("illegal".to_string(), Value::str("take".to_string()));
        attrs.insert("enclosing".to_string(), Value::str("gather".to_string()));
        attrs.insert(
            "message".to_string(),
            Value::str("take without gather".to_string()),
        );
        let xcf = Self::typed("X::ControlFlow", attrs);
        Self {
            // The human-readable text this signal shows if nothing consumes
            // it. The `control` flag is what routes it to a CONTROL block, so
            // naming the failure here costs nothing and stops an escaping
            // signal reporting itself as "CX::Take".
            message: std::borrow::Cow::Borrowed("take without gather"),
            control: Some(Control::Take),
            return_value: Some(value),
            exception: xcf.exception,
            ..Self::new("")
        }
    }

    pub fn emit_signal(value: Value) -> Self {
        // When CX::Emit propagates unhandled (no enclosing supply/react), it
        // becomes X::ControlFlow with illegal=>"emit", enclosing=>"supply or
        // react". Pre-set the exception so throws-like / CATCH can match the
        // correct type; the supply/react runtime consumes the `is_emit` flag
        // before this exception is ever observed.
        let mut attrs = ValueMap::default();
        attrs.insert("illegal".to_string(), Value::str("emit".to_string()));
        attrs.insert(
            "enclosing".to_string(),
            Value::str("supply or react".to_string()),
        );
        attrs.insert(
            "message".to_string(),
            Value::str("emit without supply or react".to_string()),
        );
        let xcf = Self::typed("X::ControlFlow", attrs);
        Self {
            // The human-readable text this signal shows if nothing consumes
            // it. The `control` flag is what routes it to a CONTROL block, so
            // naming the failure here costs nothing and stops an escaping
            // signal reporting itself as "CX::Take".
            message: std::borrow::Cow::Borrowed("emit without supply or react"),
            control: Some(Control::Emit),
            return_value: Some(value),
            exception: xcf.exception,
            ..Self::new("")
        }
    }

    /// Warn signal with a resume value stored in return_value.
    pub fn warn_signal_with_resume(
        message: impl Into<std::borrow::Cow<'static, str>>,
        resume_value: Value,
    ) -> Self {
        Self {
            message: message.into(),
            control: Some(Control::Warn),
            return_value: Some(resume_value),
            ..Self::new("")
        }
    }
}

/// `exception` without the roles mixed into it.
// Cost: O(d), d = nested mixins.
fn without_mixin(exception: &Value) -> &Value {
    let mut inner = exception;
    while let ValueView::Mixin(value, _) = inner.view() {
        inner = value;
    }
    inner
}

#[cfg(test)]
mod tests {
    use super::RuntimeErrorCode;

    #[test]
    fn runtime_error_code_display_names_are_stable() {
        assert_eq!(
            RuntimeErrorCode::ParseUnparsed.to_string(),
            "PARSE_UNPARSED"
        );
        assert_eq!(
            RuntimeErrorCode::ParseExpected.to_string(),
            "PARSE_EXPECTED"
        );
        assert_eq!(RuntimeErrorCode::ParseGeneric.to_string(), "PARSE_GENERIC");
    }

    #[test]
    fn runtime_error_code_parse_classification() {
        assert!(RuntimeErrorCode::ParseUnparsed.is_parse());
        assert!(RuntimeErrorCode::ParseExpected.is_parse());
        assert!(RuntimeErrorCode::ParseGeneric.is_parse());
    }

    /// Every routine return raises a `Control::Return` signal, so its message
    /// must never allocate. `Cow::Borrowed` is the whole point of the field's
    /// type -- if this ever becomes `Owned`, the return path is mallocing and
    /// freeing a string per call again (it cost ~7% of `bench-fib`'s retired
    /// instructions before `Cow` landed).
    #[test]
    fn control_signal_messages_do_not_allocate() {
        use super::{Control, RuntimeError};
        use crate::value::Value;
        use std::borrow::Cow;

        let ret = RuntimeError::return_signal(Value::NIL);
        assert!(matches!(ret.message, Cow::Borrowed("CX::Return")));
        assert_eq!(ret.control, Some(Control::Return));

        // A literal message passed to the ordinary constructor is borrowed too.
        let plain = RuntimeError::new("Attempt to return outside of any Routine");
        assert!(matches!(plain.message, Cow::Borrowed(_)));

        // A computed message still works, as an owned variant.
        let computed = RuntimeError::new(format!("no such thing: {}", "x"));
        assert!(matches!(computed.message, Cow::Owned(_)));
        assert_eq!(computed.message, "no such thing: x");
    }
}
