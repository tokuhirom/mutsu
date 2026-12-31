//! The `control` subsystem of ADR-10779: control-flow and lifecycle state --
//! the CONTROL/CATCH handler stacks, `let`/`temp` saves, END/LEAVE/CHECK/BEGIN
//! phaser bookkeeping, `once` blocks, and the program's halt/exit status and
//! uncaught-exception reporting.

use super::*;

#[derive(Default)]
pub(crate) struct ControlState {
    pub(crate) halted: bool,
    /// Set only on the main program's interpreter (`main.rs`, through
    /// `Interpreter::adopt_worker_exits`): a worker thread's `exit` is handed
    /// over to this interpreter, which unwinds as if it had called `exit`
    /// itself and runs the END phasers (ADR-11617, `crate::exit_handover`).
    pub(crate) adopts_worker_exits: bool,
    /// Prints an uncaught mainline exception; `run` calls it before the END
    /// phasers, as rakudo's top-level handler does. See [`Interpreter::set_uncaught_reporter`].
    pub(crate) uncaught_reporter: Option<UncaughtReporter>,
    /// Set once `uncaught_reporter` has printed the error `run` returns.
    pub(crate) uncaught_reported: bool,
    pub(crate) exit_code: i64,
    /// Set while the END phasers run for a program that is already exiting, and
    /// once any END phaser has itself called `exit`. A further `exit` still
    /// unwinds but leaves [`Self::exit_code`] alone — rakudo latches the process
    /// status at the first `exit` (`the-end-is-nigh`), so `exit 42; END { exit 7 }`
    /// exits 42. See `Interpreter::finish` and `builtin_exit`.
    pub(crate) exit_status_locked: bool,
    /// Set by `nqp::exit`, which ends the process without running the END
    /// phasers (MoarVM's `exit` op; Rakudo's `exit` runs them first).
    pub(crate) skip_end_phasers: bool,
    /// True while the main compilation unit's BEGIN prologue (ADR-0134) is
    /// still running: `run` raises it before the mainline starts and the
    /// `EndBeginPrologue` opcode lowers it once the prologue and its
    /// undeclared-routine guards are done. An error that escapes the mainline
    /// while it is still raised is a compile-time failure, so `run` skips the
    /// END phasers for it (#10977).
    pub(crate) begin_prologue_pending: bool,
    /// True while the running unit has END phasers and has not reached its
    /// `MainlineStart` yet. A unit that ends in this state (an `exit` or an
    /// exception in an INIT) runs none of them (#23640).
    pub(crate) mainline_unstarted: bool,
    /// Number of active CONTROL handlers in the current VM stack. Tracked
    /// on the interpreter (rather than per-VM) so that nested VMs (e.g.
    /// EVAL) can observe handlers installed by the outer VM and propagate
    /// warn/control signals appropriately.
    pub(crate) control_handler_depth: u32,
    /// Registered END phasers, in registration order (they run in reverse).
    pub(crate) end_phasers: Vec<EndPhaser>,
    /// Monotonic tie-breaker for [`EndPhaser::order`], so phasers within one
    /// [`end_order`] class keep the order they were registered in.
    pub(crate) end_phaser_seq: u64,
    /// One entry per module body currently executing, holding the [`end_order`]
    /// class the END phasers it registers belong to. Empty while the main
    /// compunit runs. See `load_module` for why a `use` reached from an `EVAL`
    /// is not `end_order::MODULE`.
    pub(crate) module_load_order: Vec<u64>,
    /// END install positions reserved at parse time for a main-unit `use`
    /// the compile-time loader leaves to run time (`Test`, a `use` with a
    /// `:if` or an argument list), keyed by module (#18183). rakudo installs
    /// every `use` at compile time in source order, so such a module's ENDs
    /// belong where its `use` is, not where its run-time load happens to
    /// register them: after every module the parse loaded ahead of it.
    pub(crate) reserved_module_end_slots: rustc_hash::FxHashMap<String, u64>,
    /// While a module with a reserved slot loads: the reserved position and
    /// the number of ENDs installed under it so far.
    pub(crate) module_end_reservation: Option<(u64, u64)>,
    /// Tracks END phaser site_ids to ensure each is registered only once.
    /// Only consulted for phasers that were NOT pre-installed by
    /// `preregister_main_end_phasers` (a module's, an `EVAL`'s, an rvalue
    /// `END`): a pre-installed one owns a fixed slot in `end_phasers`, so
    /// re-reaching its declaration re-captures into that slot rather than
    /// adding a phaser.
    pub(crate) end_phaser_sites: HashSet<u64>,
    /// `ast::Stmt::Phaser::end_index` -> position in `end_phasers`, for the
    /// main compunit's ENDs, which `preregister_main_end_phasers` installs in
    /// source order before the body runs. Reaching such a declaration updates the slot's
    /// captured env instead of installing a second phaser; never reaching it
    /// still leaves the phaser installed, which is what makes an END inside a
    /// never-entered block (or a never-called sub) run at exit, as it does in
    /// rakudo.
    pub(crate) main_end_slots: HashMap<u32, usize>,
    /// Raised once a CHECK-time rewrite of `$*CU` made the unit run its
    /// rewritten tree in place of its compiled program (#17501), until that
    /// program's mainline returns: the program's own LEAVE phasers do not run
    /// (the rewritten tree ran its own).
    pub(crate) mainline_superseded: bool,
    /// Monotonic counter stamped into `EndPhaser::capture_seq` each time a
    /// phaser captures its declaring scope's env. See that field.
    pub(crate) end_phaser_capture_seq: u64,
    /// One frame per module body currently being loaded, innermost last; the
    /// main program is the implicit frame below them
    /// (`mainline_leave_phasers`). See `runtime::attach_target`.
    pub(crate) compunit_leave_frames: Vec<attach_target::CompunitLeaveFrame>,
    /// LEAVE phasers a `use` attached to the main program's compunit, run when
    /// the mainline finishes (`Interpreter::finish`).
    pub(crate) mainline_leave_phasers: Vec<Value>,
    /// The declaration site whose lifted variable trait is running now
    /// (`Variable.block.add_phaser` files its phaser under it), or `None`
    /// when the trait runs at the declaration itself.
    pub(crate) var_trait_site: Option<crate::ast::VarTraitSite>,
    /// Phasers variable traits added through `Variable.block`, as
    /// `(kind, code)` by declaration site; the block's own ENTER/LEAVE/KEEP/UNDO
    /// queues replay them on every entry.
    pub(crate) var_trait_phasers: HashMap<String, Vec<(String, Value)>>,
    /// Fired `once { ... }` results, keyed by `(routine-clone-id, op-position)`.
    /// Shared by `Arc` handle into every spawned thread's clone so a `once` in a
    /// sub run from multiple `start` blocks fires exactly once across threads
    /// (see [`once_store::OnceStore`]).
    pub(crate) once_values: Arc<once_store::OnceStore>,
    pub(crate) once_scope_stack: Vec<u64>,
    pub(crate) next_once_scope_id: u64,
    /// `let`/`temp` save stack; see [`LetSaveEntry`].
    pub(crate) let_saves: Vec<LetSaveEntry>,
    /// Active CONTROL handlers on the dynamic call stack (one per executing
    /// `CONTROL { }` block). Kept in lock-step with `control_handler_depth` so
    /// a `warn` raised deep inside a protected body can find the innermost
    /// handler via `.last()` and, if it is `resume_safe`, run it inline at the
    /// raise site (cross-frame resumable warn). See `vm::ControlHandlerEntry`.
    pub(crate) control_handlers: Vec<crate::vm::ControlHandlerEntry>,
    /// The frames where the last `proceed`, `succeed` or `done` was raised
    /// under a CONTROL handler, which runs after they have ended.
    pub(crate) raised_at: Option<Arc<crate::vm::BacktraceCapture>>,
    /// The chunk and the op after the `proceed`, `succeed` or `done` op that
    /// raised last under a CONTROL handler: where its `.resume` goes on.
    pub(crate) raised_before: Option<(usize, usize)>,
    /// ADR-0072: active exception-absorbing regions on the dynamic call stack —
    /// every `try` and every block with a `CATCH { }`. A `die` raised deep inside
    /// a protected body consults `.last()`: when that innermost region's CATCH is
    /// resume-capable, the handler runs INLINE at the throw site so `.resume`
    /// returns to the `die`'s own call site with every intervening Rust frame
    /// still live. See `vm::CatchHandlerEntry`.
    pub(crate) catch_handlers: Vec<crate::vm::CatchHandlerEntry>,
    /// ADR-19969: the call frames of each run a nested VM run
    /// (`with_nested_registers`) suspended, outermost first: entry `k` holds
    /// the frames of the run at nesting level `k`. An inline `CATCH` handler
    /// installed at level `k` and reached from a deeper throw runs with them
    /// swapped back in (`try_catch_inline`).
    pub(crate) nested_run_frames: Vec<Vec<crate::vm::VmCallFrame>>,
    /// The regions whose inline `CATCH` handler was left by a control signal,
    /// or took an exception thrown in another routine, and the exception each
    /// had last: its scope's `$!` once the signal or the resumed body gets
    /// there. At most one entry per open region.
    pub(crate) left_catches: Vec<(u64, Value)>,
    /// Monotonic id source for `CatchHandlerEntry::token`.
    pub(crate) catch_handler_seq: u64,
    /// `:catch` callables of the `$*SCHEDULER.cue` tasks running on this thread,
    /// innermost last. Rakudo runs a cue's `:catch` in the dynamic scope of the
    /// `die` (so its `.resume` continues the dying code); `try_catch_inline`
    /// offers an exception no `CATCH` region took to the last entry.
    pub(crate) cue_catch: Vec<Value>,
    /// The exception each CATCH/CONTROL handler currently executing on the
    /// dynamic call stack is handling, innermost last: what `nqp::exception()`
    /// answers. MoarVM keeps the same thing as the thread's active-handler
    /// chain, so a routine called from a handler sees it too. Pushed and
    /// popped around every handler run by [`Interpreter::run_handler_range`].
    pub(crate) handled_exceptions: Vec<Value>,
    pub(crate) check_phaser_depth: u32,
    /// Phaser word (`BEGIN`/`CHECK`) of each open `CheckPhaserStart`, aligned
    /// with `check_phaser_depth`; names the phaser in X::Comp::BeginTime.
    pub(crate) check_phaser_kinds: Vec<&'static str>,
    /// `catch_handlers.len()` when each open BEGIN/CHECK region was entered,
    /// aligned with `check_phaser_kinds`. The region registers a catch marker
    /// there: it turns what escapes the phaser body into `X::Comp::BeginTime`,
    /// so no `CATCH` outside it may see the raw exception at its throw site
    /// (ADR-19969).
    pub(crate) check_phaser_catch_marks: Vec<usize>,
    /// The caller's `$!` at each BEGIN/CHECK entry. A phaser has its own
    /// exception variable even when its bytecode is inlined into the unit.
    pub(crate) check_phaser_error_values: Vec<Option<Value>>,
    /// The `$*PROGRAM` / `$*PROGRAM-NAME` each BEGIN/CHECK entry replaced,
    /// aligned with `check_phaser_kinds`: `Some` only for a region of a module
    /// unit, whose compile-time code sees the module's own file (#21922).
    pub(crate) check_phaser_program_values: Vec<Option<(Value, Value)>>,
    /// The block id (`CheckPhaserStart::scope`) of each open BEGIN-time
    /// region, aligned with `check_phaser_kinds`.
    pub(crate) check_phaser_scopes: Vec<u32>,
    /// One frame per open BEGIN-time region: the registry entries that region
    /// hid, and the defs to put back when it closes. Depth-aligned with
    /// `check_phaser_depth`.
    pub(crate) begin_time_hidden: Vec<Vec<(Symbol, Option<Arc<FunctionDef>>)>>,
    /// The registry entries hidden while one of the unit's own trait handlers
    /// runs (`Interpreter::at_trait_time`).
    pub(crate) trait_time_hidden: Vec<(Symbol, Option<Arc<FunctionDef>>)>,
    /// How many trait handlers are running for a declaration
    /// (`Interpreter::at_trait_time`).
    pub(crate) trait_handlers_running: u32,
    /// The program's first use of a routine in a BEGIN-time expression before
    /// the routine's declaration, found before the program runs: what its
    /// `BEGIN` reports when it gets there.
    pub(crate) early_routine_use: Option<crate::runtime::undeclared_routines::EarlyUse>,
    /// Bumped every time a resume-safe `CONTROL` handler run INLINE at a warn
    /// raise site (`try_control_inline`) writes one of the installing frame's
    /// lexicals into `env`.
    ///
    /// That write is an outward mutation made *without* a call opcode, which is
    /// exactly the invariant a leaf closure's return path relies on when it
    /// skips the caller-writeback env scan (`needs_caller_writeback` in
    /// `call_compiled_closure_with_topic`: "no calls were made, so nothing the
    /// caller cares about can have changed"). A closure like `warns-like`'s
    /// `{ 'x' x Int }` makes no calls at all — the warning comes straight out of
    /// an arithmetic opcode — so without this the handler's `$did-warn = True`
    /// is discarded with the frame's env (`roast/S03-operators/repeat.t` test
    /// 56). A closure call reads the generation on entry; when it moved, the
    /// return path runs the scan and does not narrow its END-phaser refresh to
    /// the names the frame itself wrote.
    pub(crate) inline_env_write_gen: u64,
    /// Last inline handler write to each absolute lexical slot. A block that
    /// shadows a slot can distinguish a handler's write to its enclosing
    /// binding from the block's own same-named declaration at exit.
    pub(crate) inline_slot_writes: HashMap<usize, u64>,
    pub(crate) inline_slot_write_gen: u64,
}

/// The token of the `CATCH` handler of the region whose `CONTROL` handler has
/// the token `control` ([`ControlState::reserve_region_tokens`]).
// Cost: O(1).
pub(crate) fn catch_token_beside(control: u64) -> u64 {
    control + 1
}

/// A handler that is set aside while the other one of its region runs, and the
/// place it goes back to.
pub(crate) type SetAside<T> = Option<(usize, T)>;

impl ControlState {
    /// The token of the `CONTROL` handler of a new region. The next token is
    /// kept for the region's `CATCH` ([`catch_token_beside`]), so each of the
    /// two names the other.
    // Cost: O(1).
    pub(crate) fn reserve_region_tokens(&mut self) -> u64 {
        let token = self.catch_handler_seq + 1;
        self.catch_handler_seq = catch_token_beside(token);
        token
    }

    /// The exception that waits for the scope of region `token`
    /// ([`Self::left_catches`]).
    // Cost: O(w), w = exceptions waiting, at most one per open region.
    pub(crate) fn take_caught_by(&mut self, token: Option<u64>) -> Option<Value> {
        let at = self
            .left_catches
            .iter()
            .position(|(left, _)| Some(*left) == token)?;
        Some(self.left_catches.swap_remove(at).1)
    }

    /// Keep `caught` for the scope of region `token`, and forget what waited
    /// for regions that are closed.
    // Cost: O(w * r), w = exceptions waiting, r = open regions.
    pub(crate) fn leave_caught(&mut self, token: u64, caught: Value) {
        let open = &self.catch_handlers;
        self.left_catches
            .retain(|(left, _)| *left != token && open.iter().any(|entry| entry.token == *left));
        self.left_catches.push((token, caught));
    }

    /// Whether `token` is a handler of the innermost region that has one: its
    /// `CATCH` or the `CONTROL` beside it.
    // Cost: O(1).
    pub(crate) fn is_innermost_region(&self, token: u64) -> bool {
        let control = self.control_handlers.last().map_or(0, |entry| entry.token);
        let catch = self.catch_handlers.last().map_or(0, |entry| entry.token);
        token == catch && catch > control
            || token == control && catch_token_beside(control) >= catch
    }

    /// Take out the `CONTROL` handler of the region whose `CATCH` is about to
    /// run: it does not see the signals that block raises.
    // Cost: O(h), h = active CONTROL handlers.
    pub(crate) fn take_control_of_catch(
        &mut self,
        catch: u64,
    ) -> SetAside<crate::vm::ControlHandlerEntry> {
        let at = self
            .control_handlers
            .iter()
            .rposition(|entry| catch_token_beside(entry.token) == catch)?;
        Some((at, self.control_handlers.remove(at)))
    }

    // Cost: O(h), h = active CONTROL handlers.
    pub(crate) fn put_control_handler(&mut self, entry: SetAside<crate::vm::ControlHandlerEntry>) {
        if let Some((at, entry)) = entry {
            self.control_handlers.insert(at, entry);
        }
    }

    /// Take out the `CATCH` handler of the region whose `CONTROL` is about to
    /// run: it does not see what that block throws. A `try` without a `CATCH`
    /// stays, because it does stop the exception.
    // Cost: O(h), h = active CATCH handlers.
    pub(crate) fn take_catch_of_control(
        &mut self,
        control: u64,
    ) -> SetAside<crate::vm::CatchHandlerEntry> {
        let at = self.catch_handlers.iter().rposition(|entry| {
            entry.handler.is_some() && entry.token == catch_token_beside(control)
        })?;
        Some((at, self.catch_handlers.remove(at)))
    }

    // Cost: O(h), h = active CATCH handlers.
    pub(crate) fn put_catch_handler(&mut self, entry: SetAside<crate::vm::CatchHandlerEntry>) {
        if let Some((at, entry)) = entry {
            self.catch_handlers.insert(at, entry);
        }
    }

    /// The main interpreter's state: everything empty, `once` scope ids
    /// starting at 1.
    // Cost: O(1).
    pub(crate) fn new() -> Self {
        Self {
            next_once_scope_id: 1,
            ..Default::default()
        }
    }

    /// The state a spawned thread starts with: nothing in progress, but the
    /// same `once` store.
    // Cost: O(1).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self {
            // Share the store by handle (not a per-thread copy) so a `once` in a
            // sub run from several `start` blocks fires once across all threads.
            once_values: Arc::clone(&self.once_values),
            next_once_scope_id: self.next_once_scope_id,
            ..Default::default()
        }
    }
}
