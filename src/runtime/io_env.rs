use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;
use std::sync::OnceLock;

/// The built-in dynamic variables that live in the **per-interpreter base
/// tier** rather than in any env's own map — see
/// [`Interpreter::hoist_builtin_dynamics`] and ADR-0086.
///
/// Each dynamic is seeded under both its `$*X` and its sigil-less `*X`
/// spelling (mutsu stores scalars sigil-less, and different read paths reach
/// for different spellings), so both are listed.
///
/// Not listed, deliberately:
///
/// * `$*PID` / `$*TZ` / `$*INIT-INSTANT` / `$*EXECUTABLE` / `$*EXECUTABLE-NAME`
///   / `$*SPEC` — already hoisted further, into the process-wide `GLOBAL_BASE`
///   (`IMMUTABLE_BASE_DYNAMICS`), because they are process constants.
/// * `$*VM` / `$*PERL` / `$*RAKU` / `$*KERNEL` / `$*DISTRO` / `$*COLLATION` /
///   `$*TOLERANCE` / `$*USER` / `$*GROUP` — never in an env at all; they
///   materialize on first read through [`Interpreter::lazy_magic_dynamic_var`].
/// * `=pod` and `?FILE` — not dynamics. `?FILE` in particular is mirrored on
///   the `Env` itself (`source_file_sym`), so it must stay in the env's map.
pub(crate) const BASE_TIER_DYNAMICS: &[&str] = &[
    "$*OUT",
    "*OUT",
    "$*ERR",
    "*ERR",
    "$*IN",
    "*IN",
    "$*ARGFILES",
    "*ARGFILES",
    "$*CWD",
    "*CWD",
    "$*TMPDIR",
    "*TMPDIR",
    "$*HOME",
    "*HOME",
    "%*ENV",
    "@*ARGS",
    "*PROGRAM",
    "*PROGRAM-NAME",
    "*REPO",
    "*SCHEDULER",
    "%*COMPILING",
];

/// [`BASE_TIER_DYNAMICS`] interned once per process. `hoist_builtin_dynamics`
/// runs on every thread clone, and interning the ~21 keys each time was its
/// own measurable cost (#17337).
// Cost: O(1) after the first call (one `OnceLock` read).
fn base_tier_dynamic_syms() -> &'static [Symbol] {
    static SYMS: std::sync::OnceLock<Vec<Symbol>> = std::sync::OnceLock::new();
    SYMS.get_or_init(|| BASE_TIER_DYNAMICS.iter().map(|k| Symbol::intern(k)).collect())
}

/// The error for an empty string where a path is needed (`"".IO`).
// Cost: O(1).
pub(crate) fn empty_path_error() -> RuntimeError {
    RuntimeError::new("Must specify a non-empty string as a path")
}

/// Which positionals of the file function `name` are paths: how many come
/// before the first one, and how many there are.
// Cost: O(1).
pub(super) fn path_argument_range(name: &str) -> Option<(usize, usize)> {
    Some(match name {
        "slurp" | "spurt" | "open" | "dir" | "mkdir" | "indir" => (0, 1),
        super::coerced_paths::DESTINATION => (0, 1),
        "copy" | "rename" | "move" | "link" | "symlink" => (0, 2),
        "unlink" | "rmdir" => (0, usize::MAX),
        "chmod" => (1, usize::MAX),
        _ => return None,
    })
}

/// Refuse an empty string among the paths that the file function `name` takes.
// Cost: O(a), a = arguments and the elements of a list of paths.
pub(crate) fn refuse_empty_paths(name: &str, args: &[Value]) -> Result<(), RuntimeError> {
    let Some((skipped, paths)) = path_argument_range(name) else {
        return Ok(());
    };
    let is_empty = |value: &Value| {
        value.with_deref(|value| matches!(value.view(), ValueView::Str(s) if s.is_empty()))
    };
    let empty = args
        .iter()
        .filter(|arg| !arg.is_string_pair_value())
        .skip(skipped)
        .take(paths)
        .any(|arg| match arg.as_list_items() {
            Some(items) if paths == usize::MAX => items.iter().any(is_empty),
            _ => is_empty(arg),
        });
    if empty {
        return Err(empty_path_error());
    }
    Ok(())
}

impl Interpreter {
    /// Rebuild the per-interpreter IO/dynamic-var environment. Called from
    /// `Interpreter::new()`; every `spawn_clone` spawn uses the
    /// [`Self::init_io_environment_for_thread_clone`] variant, which inherits
    /// already-present dynamic IO handle vars instead of clobbering them.
    ///
    /// `$*CWD` is rebuilt from a real `current_dir()` syscall here, for the
    /// process's own interpreter. A thread clone instead INHERITS the value
    /// its spawner had, like every other dynamic variable: rakudo prints
    /// `/tmp` for `indir "/tmp", { await start { say $*CWD } }`, where a
    /// rebuild printed the process directory (#17337).
    ///
    /// The historical reason for rebuilding on a clone too was a `start`
    /// block that both READS and WRITES a dynamic var inside itself (e.g.
    /// `start indir $dir, { $*CWD.basename; $*CWD = ...; }`): such a var
    /// could be boxed into a captured `ContainerRef` cell at closure-creation
    /// time (`box_captured_lexicals`), snapshotting whatever was in `env`
    /// then, and a later `indir` rebind that only does `self.env.insert(...)`
    /// does not reach an already-captured cell. The rebuild made that
    /// snapshot a fresh `IO::Path` rather than an outer `my $*CWD = ...`
    /// override's value. That is no longer what keeps the read correct —
    /// a dynamic variable is excluded from the spawn's name lane and read
    /// through the live dynamic frame (`t/vm/start-dynamic-var-indir.t`
    /// covers both shapes and passes with the inheritance).
    ///
    /// See docs/per-task-clone-slimming.md slice 3 for the caching this
    /// function does apply (the process-constant dynamic vars).
    pub(super) fn init_io_environment(&mut self) {
        self.init_io_environment_impl(false)
    }

    /// Move the built-in dynamic variables out of `self.env`'s own map and into
    /// the per-interpreter base tier ([`crate::env::Env::set_dyn_base`],
    /// ADR-0086). Idempotent, and a no-op for a scoped env (there is no frame
    /// tier to hoist *from*: the base belongs to the chain's tail).
    ///
    /// Why they leave the env. A closure capture keeps every key that is not a
    /// plain user lexical, so all of [`BASE_TIER_DYNAMICS`] — ~20 entries, the
    /// bulk of every capture — were re-inserted and `Value`-cloned on *each*
    /// closure creation, and `call_compiled_closure_in_unit`'s merge then
    /// discarded all of them, because it never overwrites what the live chain
    /// already has and the live chain bottoms out at this same interpreter.
    /// They are read through the base tier now, so an ordinary capture holds a
    /// dynamic's key only when the *program* bound one (`my $*CWD = …`,
    /// `indir`) — which is the only case the capture was ever read for.
    ///
    /// A later write is promoted into the writer's overlay by
    /// [`crate::env::Env::get_mut_sym`] / `insert`, where it shadows the base
    /// exactly as an overlay entry shadows `GLOBAL_BASE` today; the base map
    /// itself never changes after this call, which is what lets every env share
    /// it by `Arc`.
    pub(crate) fn hoist_builtin_dynamics(&mut self) {
        if self.env.is_scoped() {
            return;
        }
        // `set_dyn_base` absorbs `GLOBAL_BASE` into the tier it installs, so
        // the process-wide constants must already be there; they are installed
        // by `Interpreter::new` (non-scratch), which always precedes a `run()`.
        if !crate::env::global_base_installed() {
            return;
        }
        // Take the entries out of the overlay FIRST, before cloning the base.
        // A thread clone inherits every one of these dynamics, so its overlay
        // usually holds none of them; cloning the base map (the bulk of this
        // function) only to find nothing moved and drop the clone was ~8% of
        // the per-task spawn (#17337). The symbols are interned once per
        // process rather than on every call.
        let mut moved: Vec<(Symbol, Value)> = Vec::new();
        for &sym in base_tier_dynamic_syms() {
            // `remove_overlay_sym`, not `remove_sym`: the entry is being moved
            // one tier DOWN, not deleted, so it must not leave a tombstone.
            if let Some(v) = self.env.remove_overlay_sym(sym) {
                moved.push((sym, v));
            }
        }
        // Nothing to move and a base is already installed: re-installing would
        // hand out a fresh `Arc` that no already-captured env shares. A hoist
        // that only overwrites an existing base entry still has `moved`
        // non-empty, so it installs as before.
        if moved.is_empty() && self.env.dyn_base().is_some() {
            return;
        }
        let mut base: crate::env::DynBase = match self.env.dyn_base() {
            Some(existing) => (**existing).clone(),
            None => crate::env::DynBase::default(),
        };
        for (sym, v) in moved {
            base.insert(sym, v);
        }
        self.env.set_dyn_base(base);
    }

    /// [`Self::init_io_environment`] for a `spawn_clone` spawn
    /// (docs/per-task-clone-slimming.md slice 6): dynamic IO handle vars
    /// (`$*OUT`/`$*ERR`/`$*IN`/`$*ARGFILES`) the cloned env already carries are
    /// INHERITED instead of clobbered with fresh default handles — in Raku a
    /// `start` block sees the spawning scope's `my $*OUT = ...` redirection
    /// (pin: `t/start-inherits-dynamic-out.t`). The path-valued dynamics
    /// (`$*SPEC`/`$*CWD`/`$*TMPDIR`/`$*HOME`/`$*EXECUTABLE`/
    /// `$*EXECUTABLE-NAME`) are inherited for the same reason: they are
    /// ordinary dynamic variables, so a thread sees the spawning scope's
    /// value -- rakudo prints `/tmp` for `indir "/tmp", { await start { say
    /// $*CWD } }`, where rebuilding from the process `getcwd` printed the
    /// process directory (#17337).
    pub(super) fn init_io_environment_for_thread_clone(&mut self) {
        self.init_io_environment_impl(true)
    }

    /// Whether the cloned env carries a usable inherited entry for the dynamic
    /// IO var `name` (or its bare `alias`): a user object (the output-capture
    /// redirection idiom), or a default handle registered in the process-wide
    /// handle table (ADR-17216 §2.4). A handle id the table does not know
    /// reports unusable so the caller rebuilds the default.
    fn inherited_io_entry_usable(&self, name: &str, alias: &str) -> bool {
        let Some(v) = self.env.get(name).or_else(|| self.env.get(alias)) else {
            return false;
        };
        match crate::runtime::handle_io::handle_id_from_value(v) {
            Some(id) => self.io.io_handles().contains(id),
            None => !v.is_nil(),
        }
    }

    fn init_io_environment_impl(&mut self, for_thread_clone: bool) {
        if !(for_thread_clone && self.inherited_io_entry_usable("$*OUT", "*OUT")) {
            let stdout = self.create_handle(
                IoHandleTarget::Stdout,
                IoHandleMode::Write,
                Some("STDOUT".to_string()),
            );
            self.env.insert("$*OUT".to_string(), stdout.clone());
            self.env.insert("*OUT".to_string(), stdout);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*ERR", "*ERR")) {
            let stderr = self.create_handle(
                IoHandleTarget::Stderr,
                IoHandleMode::Write,
                Some("STDERR".to_string()),
            );
            self.env.insert("$*ERR".to_string(), stderr.clone());
            self.env.insert("*ERR".to_string(), stderr);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*IN", "*IN")) {
            let stdin = self.create_handle(
                IoHandleTarget::Stdin,
                IoHandleMode::Read,
                Some("STDIN".to_string()),
            );
            self.env.insert("$*IN".to_string(), stdin.clone());
            self.env.insert("*IN".to_string(), stdin);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*ARGFILES", "*ARGFILES")) {
            let argfiles = self.default_argfiles_handle();
            self.env.insert("$*ARGFILES".to_string(), argfiles.clone());
            self.env.insert("*ARGFILES".to_string(), argfiles);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*SPEC", "*SPEC")) {
            let spec = self.make_io_spec_instance();
            self.env.insert("$*SPEC".to_string(), spec.clone());
            self.env.insert("*SPEC".to_string(), spec);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*CWD", "*CWD")) {
            #[cfg(not(target_arch = "wasm32"))]
            let cwd_str = env::current_dir()
                .unwrap_or_else(|_| PathBuf::from("."))
                .to_string_lossy()
                .to_string();
            #[cfg(target_arch = "wasm32")]
            let cwd_str = "/".to_string();
            let cwd_val = self.make_io_path_instance(&cwd_str);
            self.env.insert("$*CWD".to_string(), cwd_val.clone());
            self.env.insert("*CWD".to_string(), cwd_val);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*TMPDIR", "*TMPDIR")) {
            let tmpdir_val = self.make_io_path_instance(cached_tmpdir_string());
            self.env.insert("$*TMPDIR".to_string(), tmpdir_val.clone());
            self.env.insert("*TMPDIR".to_string(), tmpdir_val);
        }
        if !(for_thread_clone && self.inherited_io_entry_usable("$*HOME", "*HOME")) {
            let home_val = match cached_home_string() {
                Some(home) => self.make_io_path_instance(home),
                None => Value::NIL,
            };
            self.env.insert("$*HOME".to_string(), home_val.clone());
            self.env.insert("*HOME".to_string(), home_val);
        }
        // $*EXECUTABLE - path to the interpreter binary
        if !(for_thread_clone && self.inherited_io_entry_usable("$*EXECUTABLE", "*EXECUTABLE")) {
            let exe_path = cached_executable_path_string();
            let exe_io = self.make_io_path_instance(exe_path);
            self.env.insert("$*EXECUTABLE".to_string(), exe_io.clone());
            self.env.insert("*EXECUTABLE".to_string(), exe_io);
        }
        if !(for_thread_clone
            && self.inherited_io_entry_usable("$*EXECUTABLE-NAME", "*EXECUTABLE-NAME"))
        {
            let exe_path = cached_executable_path_string();
            self.env.insert(
                "$*EXECUTABLE-NAME".to_string(),
                Value::str(
                    std::path::Path::new(exe_path)
                        .file_name()
                        .map(|f| f.to_string_lossy().to_string())
                        .unwrap_or_else(|| exe_path.to_string()),
                ),
            );
            let exec_name = self.env.get("$*EXECUTABLE-NAME").cloned().unwrap();
            self.env.insert("*EXECUTABLE-NAME".to_string(), exec_name);
        }
        // $*DISTRO/$*PERL/$*RAKU/$*VM/$*KERNEL are intentionally NOT built or
        // inserted here (todo/tickets/magic-vars-should-be-built-lazily.md
        // Slice 2). They materialize on first read via
        // `lazy_magic_dynamic_var`, called from the general dynamic-var read
        // miss path (`Interpreter::get_env_with_main_alias_inner`), and are
        // cached process-wide the same way as before (see the
        // `cached_*_instance` OnceLocks below).
    }

    /// Construct-on-first-read for the five process-constant magic vars whose
    /// `Instance` building (Version parses, a 32-element signal array, the
    /// `vm_config` hash) is real CPU work: `$*DISTRO`/`$*PERL`/`$*RAKU`/
    /// `$*VM`/`$*KERNEL` (todo/tickets/magic-vars-should-be-built-lazily.md
    /// Slice 2). `name` is the env key exactly as compiled (sigil-and-twigil
    /// forms: bare `*NAME` for a `$*NAME` read, `?NAME` for the rarer `$?NAME`
    /// compile-time-twigil spelling, plus the literal `$*VM` key that a couple
    /// of call sites still probe directly).
    ///
    /// Called from `Interpreter::get_env_with_main_alias_inner`'s final
    /// fallback (`src/vm/vm_env_helpers.rs`) — the one chokepoint every other
    /// per-instance/dynamic-var read path (the VM's `GetGlobal` fast path,
    /// `get_dynamic_handle`, ...) already falls through to on a genuine miss,
    /// so a single check here covers every reader without touching each of
    /// them individually. Each underlying `Value` is still built at most once
    /// per process (the `cached_*_instance` `OnceLock`s below do that part);
    /// this only decides *when* that first build happens.
    pub(crate) fn lazy_magic_dynamic_var(name: &str) -> Option<Value> {
        Some(match name {
            "*DISTRO" | "?DISTRO" => cached_distro_instance(),
            "*PERL" | "?PERL" => cached_perl_instance(),
            "*RAKU" | "?RAKU" => cached_raku_instance(),
            "$*VM" | "*VM" | "?VM" => cached_vm_instance(),
            "*KERNEL" | "?KERNEL" => cached_kernel_instance(),
            // `$?NL`: the newline a `\n` stands for. `use newline :crlf` binds
            // its own value in the scope that runs it; everywhere else it is
            // the default line feed.
            "?NL" => Value::str_from("\n"),
            "$*COLLATION" | "*COLLATION" => cached_collation_instance(),
            // `$*TOLERANCE` is a plain `Num` constant, not an expensive instance,
            // but it belongs here rather than in the `Interpreter::new` env seed
            // for the same reason: a program that never compares with `=~=`
            // shouldn't carry the entry in every per-frame env overlay. A
            // `my $*TOLERANCE = ...` still shadows it — the env hit is checked
            // before this fallback.
            "$*TOLERANCE" | "*TOLERANCE" => Value::num(crate::runtime::DEFAULT_TOLERANCE),
            // `$*DEFAULT-READ-ELEMS` is the setting's default byte count for
            // `IO::Handle.read` (and for user IO implementations such as
            // IO::Blob). Keep it lazy like the other process defaults so an
            // ordinary program that never reads from a handle pays nothing.
            "$*DEFAULT-READ-ELEMS" | "*DEFAULT-READ-ELEMS" => {
                Value::int(crate::runtime::DEFAULT_READ_ELEMS)
            }
            // `$*RAT-OVERFLOW` selects what a `Rat` whose denominator
            // overflows uint64 precision becomes; the default is the `Num`
            // type object (meaning: degrade to a lossy float, rakudo's
            // documented default). Setting it to `FatRat` is honored by
            // `Interpreter::rat_overflow_scope_for` (`src/vm/vm_arith_ops.rs`),
            // which relays the resolved value into `make_big_rat_arith`'s
            // overflow decision (`src/value/mod.rs`).
            "$*RAT-OVERFLOW" | "*RAT-OVERFLOW" => Value::package(crate::sym!("Num")),
            // `$*STACK-ID`: per stack, so read fresh every time, never cached.
            "$*STACK-ID" | "*STACK-ID" => {
                Value::int(crate::runtime::stack_id::current_stack_id() as i64)
            }
            // `$*CU`: the unit being compiled, for BEGIN-time code and what
            // `use` runs while it compiles (`unit_source_text`).
            // `$*CU` is answered by the caller (`get_env_with_main_alias_inner`),
            // which can tell the routines the unit has imported.
            // `$*AWAITER`: what `await` asks. Read fresh, never cached: it is
            // the pool's awaiter inside a pool task and the process's elsewhere.
            "$*AWAITER" | "*AWAITER" => crate::runtime::awaiter::default_awaiter(),
            "*USER" => cached_user_instance(),
            "*GROUP" => cached_group_instance(),
            _ => return None,
        })
    }












    /// `$*ARGFILES`: an `IO::ArgFiles` cat that reads `@*ARGS` when it first
    /// opens a source, so a program that sets `@*ARGS` before reading sees
    /// its own list, as rakudo's first-access binding does (#17754). With
    /// no arguments then, its one source is `$*IN`.
    // TODO: rakudo binds `$*ARGFILES` to `$*IN` itself when `@*ARGS` is empty
    // at first access (`.^name` is `IO::Handle`). That needs a dynamic built
    // on its first read; the cat reads the same input meanwhile.
    // Cost: O(1).
    pub(crate) fn default_argfiles_handle(&mut self) -> Value {
        self.build_argfiles_handle()
    }

    /// Rebind `$*ARGFILES` for a new `@*ARGS` (the command line's, set after
    /// the IO environment is built).
    // Cost: O(1).
    pub(crate) fn rebind_argfiles(&mut self) {
        let argfiles = self.default_argfiles_handle();
        self.env.insert("$*ARGFILES".to_string(), argfiles.clone());
        self.env.insert("*ARGFILES".to_string(), argfiles);
    }

    pub(super) fn get_dynamic_handle(&self, name: &str) -> Option<Value> {
        // A handle written to the process binding (`$PROCESS::OUT = $fh`, on
        // any thread) lives only in the process stash (ADR-11318).
        if let Some(v) = self.process_dynamic_read(name) {
            return Some(v);
        }
        self.env.get(name).cloned().or_else(|| {
            crate::runtime::utils::twigil_dynamic_alias(name)
                .and_then(|alias| self.env.get(&alias).cloned())
        })
    }

    pub(super) fn default_input_handle(&self) -> Option<Value> {
        self.get_dynamic_handle("$*ARGFILES")
            .or_else(|| self.get_dynamic_handle("$*IN"))
    }

    pub(crate) fn write_to_named_handle(
        &mut self,
        name: &str,
        text: &str,
        newline: bool,
    ) -> Result<(), RuntimeError> {
        // #11217: `text` was rendered by a renderer that ran out of native
        // stack and truncated it; raise instead of printing it.
        if crate::value::render_guard::take_render_overflow() {
            return Err(crate::value::render_guard::render_overflow_error());
        }
        self.io.output_sink_mut().last_handle_result = None;
        if let Some(handle) = self.get_dynamic_handle(name) {
            // `$*OUT = $handle` leaves the handle in a Scalar cell; the
            // dispatch below is on the handle itself (#15647).
            let handle = handle.into_deref();
            // `print` is `$*OUT.print(...)`, so a wrapped `IO::Handle.print`
            // sees it (the `say`/`put`/`note` routines have methods of their own).
            if !newline
                && matches!(handle.view(), ValueView::Instance { class_name, .. } if class_name == crate::sym!("IO::Handle"))
                && let Some(wrapped) = self.try_builtin_method_wrap(
                    "IO::Handle",
                    &handle,
                    "print",
                    &[Value::str(text.to_string())],
                )
            {
                return wrapped.map(|_| ());
            }
            if crate::runtime::handle_io::handle_id_from_value(&handle).is_some() {
                return self.write_to_handle_value(&handle, text, newline);
            }
            let mut payload = text.to_string();
            if newline {
                // `say` and `put` end the text with the handle's own `nl-out`.
                match self.call_method_with_values(handle.clone(), "nl-out", Vec::new()) {
                    Ok(nl) => payload.push_str(&nl.to_string_value()),
                    Err(e) if e.is_dispatch_miss("nl-out") => payload.push('\n'),
                    Err(e) => return Err(e),
                }
            }
            // A user `$*OUT`/`$*ERR` handle's `print` method can mutate a
            // captured-outer caller lexical (the classic output-capture idiom:
            // `my $out; my $*OUT = class { method print(*@a) { $out ~= @a.join } }`).
            // This internal dispatch has no surrounding `CallMethod` op to drain
            // the writeback, so across successive `say`/`print` calls the earlier
            // mutations were lost (only the last write survived). Reconcile the
            // caller frame afterwards so the accumulation persists (Slice F).
            let caller_code = self.current_code;
            let printed =
                self.call_method_with_values(handle, "print", vec![Value::str(payload.clone())]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            match printed {
                Ok(answer) => {
                    // The routine's value is what the handle's `print` answered.
                    self.io.output_sink_mut().last_handle_result = Some(answer);
                    return Ok(());
                }
                // The handle has no usable `print` at all: the text goes to
                // the real stream. An exception the handle's own `print` threw
                // propagates (`my $*OUT = class { method print(|) { die ... } }`
                // is how Red forbids output inside a `map` block).
                Err(e) if e.is_dispatch_miss("print") => {}
                Err(e) => return Err(e),
            }
            if name == "$*ERR" {
                self.io.output_sink_mut().stderr_output.push_str(&payload);
            }
            self.io.emit_output(&payload);
            return Ok(());
        }
        let payload = if newline {
            format!("{}\n", text)
        } else {
            text.to_string()
        };
        if name == "$*ERR" {
            self.io.output_sink_mut().stderr_output.push_str(&payload);
        }
        self.io.emit_output(&payload);
        Ok(())
    }

    /// Stringify a value by calling .gist. Only a *dispatch* failure (no
    /// `.gist` candidate — X::Method::NotFound / X::Multi::NoMatch) falls
    /// back to the native gist; any other error is the user's code throwing
    /// from inside `.gist` (typically while it forces a lazy Seq: `say f()`
    /// where `f`'s gather dies mid-force must die like rakudo, not silently
    /// print the fallback gist). A `return` control signal keeps its
    /// dedicated re-wrap (integration/error-reporting.t test 21).
    /// TODO: `render_str_value` (put/print) still swallows these signals.
    pub(crate) fn render_gist_value(&mut self, value: &Value) -> Result<String, RuntimeError> {
        // #11217: raise when a renderer below ran out of native stack.
        crate::value::render_guard::check_render(self.render_gist_value_unchecked(value))
    }

    fn render_gist_value_unchecked(&mut self, value: &Value) -> Result<String, RuntimeError> {
        // A container is transparent to rendering: `say` shows what it holds.
        // `call_method_with_values` takes the target by value and does not
        // decontainerize (only the `CallMethod` opcode does), so a
        // `ContainerRef` reached `.gist` as itself and rendered as the pure
        // `TypeName()` placeholder -- `sub f(\x) is raw { x }; say f($obj)`.
        let deref;
        let value = if value.is_container_ref() {
            deref = value.deref_container();
            &deref
        } else {
            value
        };
        // A plain `Str` gists as itself. Answered here unless the program has
        // augmented `Str` (or an ancestor) with its own `gist` -- the same
        // memoized gate the native method fast paths use -- because the
        // general dispatch below is a ~7k-instruction walk of every
        // qualified/mixin/proxy/format/collection probe before it reaches the
        // native `Str` row, and `say $str` is what every TAP line the vendored
        // `Test.rakumod` prints comes down to (`$output.say: $tap`).
        if let ValueView::Str(s) = value.view()
            && !self.native_lever_a_user_override_sym(value, crate::symbol::wk::gist())
        {
            return Ok(s.to_string());
        }
        // The pure native `.gist` fast path cannot reproduce the base method's
        // virtual `.Str` call on a role Mixin. Enter mixin dispatch directly so
        // a role-provided `gist`, or its inherited-gist/provided-Str fallback,
        // runs before ordinary native dispatch.
        let result = if value.is_mixin_value() {
            self.dispatch_mixin_method_call(value, "gist", vec![])
                .unwrap_or_else(|| self.call_method_with_values(value.clone(), "gist", vec![]))
        } else {
            self.call_method_with_values(value.clone(), "gist", vec![])
        };
        match result {
            Ok(result) => Ok(result.to_string_value()),
            Err(e) if e.return_value.is_some() => Err(self.dead_return_error()),
            // A `LazyList` always has a `.gist` route (either the lazy
            // placeholder or force-and-redispatch onto the resulting `Seq`,
            // which always has one) -- so a `X::Method::NotFound`/no-match
            // error surfacing here did NOT come from ".gist itself has no
            // candidate"; it came from running the gather body during the
            // force, e.g. `say gather { "u".nosuchmethod }`. Swallowing it
            // as "no .gist" printed an empty line instead of propagating
            // the user's own exception (#8159).
            Err(e)
                if e.is_dispatch_miss("gist")
                    && !matches!(value.view(), ValueView::LazyList(_)) =>
            {
                Ok(crate::runtime::gist_value(value))
            }
            Err(e) => Err(e),
        }
    }

    /// Emit rakudo's `Use of uninitialized value[ element] of type X in string
    /// context.` warning for a bare type object used in string context, and
    /// resume with the empty string. `element` selects the interpolation
    /// wording (`... value element of type ...`) that Rakudo uses inside `"$x"`;
    /// prefix/infix `~` and the string comparators use the non-`element` form.
    ///
    /// Callers must first rule out a user-defined `.Str`/`.Stringy` (a type
    /// object whose class defines one dispatches it and is NOT warned) and any
    /// operator-specific hard error (e.g. `prefix:<~>(Mu:U)`). The warning
    /// handler can run user code that mutates a captured-outer caller lexical,
    /// so its writeback is reconciled here (Slice 1b render pattern).
    pub(crate) fn warn_type_object_string_context(
        &mut self,
        type_name: &str,
        element: bool,
    ) -> Result<Value, RuntimeError> {
        self.warn_type_object_string_context_named(type_name, None, element)
    }

    /// Warn when a bare type object in a collection is stringified, preserving
    /// the collection variable's name when its container descriptor has one.
    pub(crate) fn warn_type_object_string_context_named(
        &mut self,
        type_name: &str,
        variable_name: Option<&str>,
        element: bool,
    ) -> Result<Value, RuntimeError> {
        let noted = match variable_name {
            None if !element => self.noted_operand_name(),
            _ => None,
        };
        let variable_name = variable_name.or(noted.as_deref());
        // A lexically-scoped or role-candidate type carries a mangled storage
        // name (ADR-0047 P1: `Foo\u{0}<decl-id>`) — show the user-facing bare
        // name in the message.
        let msg = format!(
            "Use of uninitialized value{}{} of type {} in string context.\nMethods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.",
            if element { " element" } else { "" },
            variable_name.map(|name| format!(" {name}")).unwrap_or_default(),
            crate::value::user_facing_type_name(type_name),
        );
        let caller_code = self.current_code;
        let resumed = self.raise_resumable_warning(&msg, Value::str(String::new()))?;
        self.reconcile_caller_after_internal_dispatch(caller_code);
        Ok(resumed)
    }

    /// Emit rakudo's "Use of uninitialized value of type X in numeric context"
    /// warning for a bare type object used in numeric context, and resume with
    /// integer `0` (Rakudo's `Mu.Numeric` coercion). The numeric wording has no
    /// `Methods .^name...` suffix (that is string-context only). Like its string
    /// sibling, the warning handler can run user code that mutates a
    /// captured-outer caller lexical, so its writeback is reconciled here.
    pub(crate) fn warn_type_object_numeric_context(
        &mut self,
        type_name: &str,
    ) -> Result<Value, RuntimeError> {
        self.warn_type_object_numeric_context_resume(type_name, Value::int(0))
    }

    /// Like [`Self::warn_type_object_numeric_context`], but resumes with an
    /// explicit value instead of the default integer `0`. Prefix `+`/`-` on a
    /// bare numeric type object resumes with the type's own numeric *zero*
    /// (`+Num` → `0e0`, `+Rat` → `0.0`, `+Complex` → `0+0i`), not a bare `Int 0`.
    pub(crate) fn warn_type_object_numeric_context_resume(
        &mut self,
        type_name: &str,
        resume: Value,
    ) -> Result<Value, RuntimeError> {
        let msg = self.numeric_uninit_message(type_name);
        let caller_code = self.current_code;
        let resumed = self.raise_resumable_warning(&msg, resume)?;
        self.reconcile_caller_after_internal_dispatch(caller_code);
        Ok(resumed)
    }

    /// What `method` (`Numeric`, `Int` or `Real`) of the type object
    /// `type_name` answers: the warning about the undefined value, resumed
    /// with `zero`. `Bool` declares `Numeric` and `Int` for its values only,
    /// and an enum of numbers coerces through `self.new`, which it has not:
    /// both die (#23062). So do the types whose number is counted.
    // Cost: one warning, plus the user code a `CONTROL` handler runs.
    pub(crate) fn numify_type_object(
        &mut self,
        type_name: &str,
        method: &str,
        zero: Value,
    ) -> Result<Value, RuntimeError> {
        // `Blob.Int` wants a defined buffer; `Blob.Real` is `Mu`'s.
        let is_buffer = crate::runtime::utils::is_buf_or_blob_class(type_name);
        if is_buffer && method == "Int" {
            return Err(super::undefined_numeric::wants_defined("Blob", type_name, "Int"));
        }
        if !(is_buffer && method == "Real")
            && let Some(refusal) = super::undefined_numeric::uncounted_type_refusal(type_name)
        {
            return Err(refusal);
        }
        if type_name == "Bool" && matches!(method, "Numeric" | "Int") {
            return Err(crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                method,
                "Bool",
                false,
                "",
                &["(Bool:D $:: *%_)".to_string()],
            ));
        }
        if let Some(refusal) = self.failure_type_refusal(type_name, method) {
            return Err(refusal);
        }
        let resumed = self.warn_type_object_numeric_context_resume(type_name, zero)?;
        super::undefined_numeric::refuse_made_number(type_name)?;
        let of_numbers = type_name == "Bool"
            || self
                .types
                .registry()
                .enum_types
                .get(type_name)
                .and_then(|values| values.first())
                .is_some_and(|(_, value)| matches!(value, crate::value::EnumValue::Int(_)));
        if of_numbers {
            return Err(crate::runtime::enum_not_instantiable_error(type_name));
        }
        Ok(resumed)
    }

    /// The numeric *zero* a bare type object of `type_name` resumes with when
    /// used in numeric context (prefix `+`/`-`, `.Numeric` on the type object):
    /// `Num` → `0e0`, `Rat` → `0.0`, `FatRat` → `FatRat.new(0, 1)`, `Complex` →
    /// `0+0i`, and every other type (`Int`, `Real`, `Cool`, `Str`, user classes,
    /// ...) → `Int 0`. Mirrors rakudo's `Mu.Numeric` per-type coercion.
    pub(crate) fn type_object_numeric_zero(type_name: &str) -> Value {
        match type_name {
            "Num" | "NumStr" => Value::num(0.0),
            "Rat" | "RatStr" => crate::value::make_rat(0, 1),
            "FatRat" => crate::value::make_big_fat_rat(0.into(), 1.into()),
            "Complex" | "ComplexStr" => Value::complex(0.0, 0.0),
            "Duration" => crate::builtins::arith::make_duration_real(&Value::int(0)),
            _ => Value::int(0),
        }
    }

    /// Coerce a value used as a plain (`Str`-keyed) hash subscript key into its
    /// string key, matching Rakudo. A bare type object stringifies to the empty
    /// string with the "uninitialized value of type X in string context"
    /// warning — unless its class defines a user `.Str`/`.Stringy`, which
    /// dispatches (`%h{Foo}` where `Foo` defines `method Str` keys as its
    /// result, no warning). All other values use the ordinary
    /// `to_string_value` encoding. Object hashes (typed keys) do NOT reach here
    /// — they key by `.WHICH` and keep the type object. `Nil` and a code object
    /// warn too: the first is the empty string, the second its name. An object
    /// whose class or role has a `Str` of its own is named by that.
    // Cost: O(n), n = chars of the key, plus the user's `.Str`.
    pub(crate) fn plain_hash_key(
        &mut self,
        val: &Value,
    ) -> Result<String, RuntimeError> {
        Ok(match self.coerced_hash_key(val)? {
            Some(word) => word,
            None => {
                self.reify_for_pure_text(val)?;
                val.to_string_value()
            }
        })
    }

    /// [`Self::plain_hash_key`] for the key `held`, which may come in the
    /// container of the variable it was read from: a warning names that
    /// variable, or else `spelled`.
    // Cost: as `plain_hash_key`.
    pub(crate) fn plain_hash_key_of(
        &mut self,
        held: &Value,
        spelled: Option<&str>,
    ) -> Result<String, RuntimeError> {
        let key = held.deref_container();
        if let ValueView::Package(class) = key.view()
            && !self.has_user_method(class.as_str(), "Stringy")
            && !self.has_user_method(class.as_str(), "Str")
        {
            let declared =
                super::scalar_container_name::declared_name(held).map(|name| name.resolve());
            let name = declared.as_deref().or(spelled);
            return Ok(self
                .warn_type_object_string_context_named(class.as_str(), name, false)?
                .to_string_value());
        }
        self.plain_hash_key(&key)
    }

    /// [`Self::plain_hash_key`] for a key whose `.Str` runs code or warns;
    /// `None` for one that renders as any value does.
    // Cost: O(n), n = chars of the key, plus the user's `.Str`.
    pub(crate) fn coerced_hash_key(
        &mut self,
        val: &Value,
    ) -> Result<Option<String>, RuntimeError> {
        if let ValueView::Package(name) = val.view() {
            let cn = name.resolve();
            if self.has_user_method(&cn, "Stringy")
                && let Ok(r) = self.call_method_with_values(val.clone(), "Stringy", vec![])
            {
                return Ok(Some(r.to_string_value()));
            }
            if self.has_user_method(&cn, "Str")
                && let Ok(r) = self.call_method_with_values(val.clone(), "Str", vec![])
            {
                return Ok(Some(r.to_string_value()));
            }
            return Ok(Some(
                self.warn_type_object_string_context(&cn, false)?
                    .to_string_value(),
            ));
        }
        if val.is_nil() {
            let word = self.raise_resumable_warning(
                "Use of Nil in string context",
                Value::str_from(""),
            )?;
            return Ok(Some(word.to_string_value()));
        }
        if Self::key_is_code(val)
            && let Some(word) = self.code_str(val)
        {
            return Ok(Some(word?.to_string_value()));
        }
        Ok(self.object_key_str(val)?.map(|word| word.to_string_value()))
    }

    /// Whether a hash key is a code object, a regex included.
    // Cost: O(1).
    pub(crate) fn key_is_code(key: &Value) -> bool {
        matches!(key.view(), ValueView::Sub(_) | ValueView::Routine { .. }) || key.is_regex_shape()
    }

    /// Whether naming a plain hash's entry by `key` needs `plain_hash_key`:
    /// its `.Str` may run code or warn.
    // Cost: O(1).
    pub(crate) fn key_runs_str(key: &Value) -> bool {
        matches!(
            key.view(),
            ValueView::Package(_) | ValueView::Instance { .. } | ValueView::Mixin(..)
        ) || key.is_nil()
            || Self::key_is_code(key)
    }

    /// Build a `Hash` from a flat item list (`my %h = (...)`, `%(...)`, `Hash(...)`),
    /// coercing a bare type-object key to `""` with the Rakudo
    /// "uninitialized value of type X in string context" warning (or dispatching
    /// a user `.Str`/`.Stringy`). This is the interpreter-aware counterpart of the
    /// silent `build_hash_from_items`; the warning requires `&mut self`, so the
    /// no-interpreter `.hash`/`.Hash` list path only coerces silently.
    pub(crate) fn build_hash_from_items_warning(
        &mut self,
        items: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.build_hash_from_items_warning_or(items, None)
    }

    /// [`Self::build_hash_from_items_warning`] for a hash whose elements reset
    /// to `nil_value`, which a `Nil` value becomes.
    // Cost: as `build_hash_from_items_warning`.
    pub(crate) fn build_hash_from_items_warning_or(
        &mut self,
        items: Vec<Value>,
        nil_value: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        let items = Self::expand_hash_subclasses(items);
        if let [only] = items.as_slice()
            && matches!(only.view(), ValueView::Instance { .. })
        {
            return Err(self.odd_object_error(only));
        }
        // A key that is an unread Seq (`my %h = [@a.map(&f), 1]`).
        for item in items.iter().filter(|item| item.with_deref(Value::holds_seq_body)) {
            self.pull_argument_seq(&item.deref_container(), true)?;
        }
        let mut keys = items.iter();
        while let Some(item) = keys.next() {
            match item.view() {
                ValueView::Pair(..) => {}
                ValueView::ValuePair(key, _) => self.reify_for_pure_text(key)?,
                _ => {
                    self.reify_for_pure_text(item)?;
                    keys.next();
                }
            }
        }
        crate::runtime::utils::build_hash_from_items_with_key_coercion(items, nil_value, |kk| {
            if Self::key_runs_str(kk)
                && let Some(word) = self.coerced_hash_key(kk)?
            {
                return Ok((word, false));
            }
            Ok((
                Value::hash_key_encode(kk),
                !matches!(kk.view(), ValueView::Str(_)),
            ))
        })
    }

    /// Stringify a value by calling .Str method (used by put/print).
    /// Falls back to to_string_value() if .Str method dispatch fails.
    pub(crate) fn render_str_value(&mut self, value: &Value) -> String {
        self.render_str_value_checked(value)
            .unwrap_or_else(|_| value.to_string_value())
    }

    /// [`Self::render_str_value`] that reports a user `Str` answering an
    /// object it cannot unbox to a native string (#15117), as `print`/`put`
    /// do in rakudo.
    // Cost: as the `Str` call it makes.
    pub(crate) fn render_str_value_checked(
        &mut self,
        value: &Value,
    ) -> Result<String, RuntimeError> {
        // See `render_gist_value`: a container renders as what it holds.
        let deref;
        let value = if value.is_container_ref() {
            deref = value.deref_container();
            &deref
        } else {
            value
        };
        // A user `^find_method` answers `.Str` (`find_method_intercept`).
        if let Some(Ok(r)) = self.user_find_method_stringify(value, "Str") {
            return crate::runtime::unbox_str_answer(&r);
        }
        // Printing a type object stringifies to "" with rakudo's
        // uninitialized-value warning suggesting .^name/.raku/.gist/.say —
        // unless its class defines a user `.Str`, which dispatches instead
        // (`class A { method Str {"foo"} }` then `print A` renders "foo",
        // matching Rakudo). Unlike prefix `~`, print/put do not use `.Stringy`.
        if let ValueView::Package(name) = value.view() {
            let n = name.resolve();
            if self.has_user_method(&n, "Str")
                && let Ok(r) = self.call_method_with_values(value.clone(), "Str", vec![])
            {
                return crate::runtime::unbox_str_answer(&r);
            }
            return Ok(self
                .warn_type_object_string_context(&n, false)
                .map(|v| v.to_string_value())
                .unwrap_or_default());
        }
        match self.call_method_with_values(value.clone(), "Str", vec![]) {
            Ok(result) => crate::runtime::unbox_str_answer(&result),
            Err(e) if e.is_dispatch_miss("Str") => {
                Ok(value.to_string_value())
            }
            // The value's `Str` died, or it holds an unhandled Failure.
            Err(e) => Err(e),
        }
    }

    pub(super) fn get_dynamic_string(&self, name: &str) -> Option<String> {
        self.get_dynamic_handle(name)
            .and_then(|value| match value.view() {
                ValueView::Str(s) => Some(s.to_string()),
                ValueView::Instance { attributes, .. } => {
                    // Support IO::Path instances (e.g., $*CWD)
                    attributes.as_map().get(crate::sym!("path")).map(|v| v.to_string_value())
                }
                _ => None,
            })
    }

    pub(crate) fn get_cwd_path(&self) -> PathBuf {
        if let Some(cwd) = self.get_dynamic_string("$*CWD") {
            return PathBuf::from(cwd);
        }
        env::current_dir().unwrap_or_else(|_| PathBuf::from("."))
    }

    /// The file that `path` names, seen from `$*CWD`, as `IO::Path.absolute`
    /// writes it: no `.`, no repeated or closing `/`. Rakudo opens and stats
    /// that path, so `"/etc/hostname/"` is the file, and error messages name it.
    // Cost: O(p), p = length of the paths.
    pub(super) fn resolve_path(&self, path: &str) -> PathBuf {
        self.resolve_path_from(&self.get_cwd_path(), path)
    }

    /// [`Self::resolve_path`] seen from the directory `cwd`.
    // Cost: O(p), p = length of the paths.
    pub(super) fn resolve_path_from(&self, cwd: &Path, path: &str) -> PathBuf {
        self.io.apply_chroot(plain_path(cwd.join(path)))
    }

    /// The file that `path` names for an `nqp::` op, which hands the text to
    /// the system as it is.
    // Cost: O(p), p = length of the paths.
    pub(super) fn resolve_path_as_written(&self, path: &str) -> PathBuf {
        self.io.apply_chroot(self.get_cwd_path().join(path))
    }



    pub(crate) fn make_io_path_instance(&self, path: &str) -> Value {
        self.make_io_path_instance_with(path, false)
    }

    /// A `%?RESOURCES` entry: a `Distribution::Resource` instance that shares
    /// the `IO::Path` rows (through its dispatch shape) but is not an
    /// `IO::Path` (`~~ IO::Path` is False, as in raku); its `split` operates
    /// on the file CONTENT.
    pub(crate) fn make_resource_instance(&self, path: &str) -> Value {
        self.make_io_path_instance_with(path, true)
    }

    /// The `Distribution::Resource` a `%?RESOURCES` key the distribution does
    /// not declare answers: rakudo's `Distribution::Resources.AT-KEY` makes one
    /// for every key, path-less when unknown, so the value is a defined,
    /// truthy object whose `.IO` is `Empty` and whose `.Str` is `""`.
    // Cost: O(1).
    pub(crate) fn make_pathless_resource_instance(&self) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("pathless".to_string(), Value::TRUE);
        attrs.insert("path".to_string(), Value::str(String::new()));
        Value::make_instance(crate::sym!("Distribution::Resource"), attrs)
    }

    fn make_io_path_instance_with(&self, path: &str, resource: bool) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("path".to_string(), Value::str(path.to_string()));
        // Inherit $*SPEC if set (check both env lookup styles)
        let spec = self
            .env
            .get("$*SPEC")
            .or_else(|| self.env.get("*SPEC"))
            .map(Value::deref_container)
            .or_else(|| self.get_dynamic_var("*SPEC").ok());
        if let Some(spec) = spec
            && !spec.is_nil()
        {
            attrs.insert("SPEC".to_string(), spec);
        }
        // Set CWD from $*CWD if available
        if let Some(cwd) = self.get_dynamic_string("$*CWD") {
            attrs.insert("cwd".to_string(), Value::str(cwd));
        }
        let class = if resource {
            "Distribution::Resource"
        } else {
            "IO::Path"
        };
        Value::make_instance(Symbol::intern(class), attrs)
    }
}

/// The process-wide `$*COLLATION` singleton, materialized on first read.
///
/// Rakudo declares `$*COLLATION` in `PROCESS::` as one mutable `Collation`
/// object with every level enabled (`collation-level => 85`), and
/// `Collation.set` mutates *that* object and returns it — so a `.set` made
/// anywhere is observed everywhere afterwards, including inside a called sub
/// and by the `coll`/`unicmp` operators. Handing out clones of one cached
/// `Value` reproduces exactly that: an instance's attributes live in a shared
/// `Gc<InstanceAttrs>` cell that `Value::write_back_sharing` (the `set` arm in
/// `collation_temporal.rs`) commits into in place, so every holder — and every
/// later read of the magic var — sees the update. A `my $*COLLATION =
/// Collation.new` still shadows it lexically, exactly as in rakudo.
fn cached_collation_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE
        .get_or_init(|| crate::runtime::Interpreter::make_collation_instance(1, 1, 1, 1))
        .clone()
}

/// Process-constant `Distro` instance (docs/per-task-clone-slimming.md
/// slice 3; built lazily since Slice 2 of
/// todo/tickets/magic-vars-should-be-built-lazily.md — see
/// `lazy_magic_dynamic_var`): built once, on first read, via
/// `make_distro_instance` (which shells out to `sw_vers` on macOS and
/// reads `/etc/os-release` on Linux) and shared by `Value` clone (a cheap
/// handle copy, see `Value`'s internal `Arc`/`Gc` reprs) into every
/// interpreter/thread that reads it thereafter.
pub(in crate::runtime) fn cached_distro_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::io_sysinfo::make_distro_instance).clone()
}

/// Process-constant `$*PERL` instance. Cached separately from
/// [`cached_raku_instance`] even though both build from the same
/// `make_perl_instance()` body: `$*PERL` and `$*RAKU` are historically
/// distinct objects (`$*PERL !=== $*RAKU`), so they get their own cache
/// slot rather than aliasing one shared instance.
fn cached_perl_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::Interpreter::make_perl_instance).clone()
}

/// Process-constant `$*RAKU` instance (see [`cached_perl_instance`]).
/// `make_perl_instance`'s "version" attribute is read from
/// `current_language_version()` at construction time, so the first read
/// (whenever it happens, always after its compile unit's own parse)
/// already reflects that unit's `use v6.x`. `update_raku_version_from_parser`
/// additionally mutates an ALREADY-materialized instance in place via
/// `Value::write_back_sharing` (commits into the same shared attrs cell,
/// does not rebind to a new object) for a later parse in the same process
/// (e.g. a nested `EVAL` with a different version) — matching the
/// long-standing assumption that `$*RAKU`/`$*PERL` hold one process-wide
/// value.
fn cached_raku_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::Interpreter::make_perl_instance).clone()
}

/// Process-constant `$*VM` instance.
pub(in crate::runtime) fn cached_vm_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::io_sysinfo::make_vm_instance).clone()
}

/// Process-constant `$*KERNEL` instance.
pub(in crate::runtime) fn cached_kernel_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::io_sysinfo_kernel::make_kernel_instance).clone()
}

/// Process-constant `$*USER` instance (see
/// `Interpreter::make_user_instance` in `io_sysinfo_user.rs`).
fn cached_user_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::io_sysinfo_user::make_user_instance).clone()
}

/// Process-constant `$*GROUP` instance (see
/// `Interpreter::make_group_instance` in `io_sysinfo_user.rs`).
fn cached_group_instance() -> Value {
    static CACHE: OnceLock<Value> = OnceLock::new();
    CACHE.get_or_init(crate::runtime::io_sysinfo_user::make_group_instance).clone()
}

/// Process-constant interpreter-executable path string, computed once via
/// `resolved_current_executable_path()` (a `current_exe()` syscall). The
/// `IO::Path` `Value` itself is still built fresh per call
/// (`make_io_path_instance` embeds the CURRENT `$*SPEC`/`$*CWD`), only the
/// expensive path string is cached.
pub(super) fn cached_executable_path_string() -> &'static str {
    static CACHE: OnceLock<String> = OnceLock::new();
    CACHE.get_or_init(|| {
        #[cfg(not(target_arch = "wasm32"))]
        {
            crate::runtime::io::resolved_current_executable_path()
                .to_string_lossy()
                .to_string()
        }
        #[cfg(target_arch = "wasm32")]
        {
            "mutsu".to_string()
        }
    })
}

/// Process-constant temp-dir path string, computed once via
/// `env::temp_dir()`. See [`cached_executable_path_string`] for why
/// only the string (not the `IO::Path` `Value`) is cached.
fn cached_tmpdir_string() -> &'static str {
    static CACHE: OnceLock<String> = OnceLock::new();
    CACHE.get_or_init(|| {
        #[cfg(not(target_arch = "wasm32"))]
        {
            env::temp_dir().to_string_lossy().to_string()
        }
        #[cfg(target_arch = "wasm32")]
        {
            "/tmp".to_string()
        }
    })
}

/// Process-constant `$HOME` path string, computed once via `env::var`.
/// `None` when the process has no `HOME` (matches the prior per-call
/// behavior of falling back to `Value::NIL`).
fn cached_home_string() -> Option<&'static str> {
    static CACHE: OnceLock<Option<String>> = OnceLock::new();
    CACHE
        .get_or_init(|| {
            #[cfg(not(target_arch = "wasm32"))]
            {
                env::var("HOME").ok()
            }
            #[cfg(target_arch = "wasm32")]
            {
                None
            }
        })
        .as_deref()
}

/// `path` without `.` segments and without repeated or closing separators. A
/// path that is not UTF-8 stays as it is.
// Cost: O(n), n = length of the path.
pub(super) fn plain_path(path: PathBuf) -> PathBuf {
    use super::native_io::{io_spec_kind::SpecKind, io_spec_lexical::canonpath};
    // Nearly every path is plain already: one look at the bytes says so.
    let bytes = path.as_os_str().as_encoded_bytes();
    let is_plain = bytes.last() != Some(&b'/')
        && !bytes.windows(2).any(|pair| pair[0] == b'/' && matches!(pair[1], b'/' | b'.'));
    if is_plain {
        return path;
    }
    match path.to_str() {
        Some(text) => PathBuf::from(canonpath(SpecKind::Unix, text, false)),
        None => path,
    }
}

pub(super) fn stringify_path(path: &Path) -> String {
    path.to_string_lossy().to_string()
}

impl crate::runtime::io_state::IoState {
    pub(super) fn apply_chroot(&self, path: PathBuf) -> PathBuf {
        if let Some(root) = &self.chroot_root {
            if path.starts_with(root) {
                return path;
            }
            if path.is_absolute() {
                if let Ok(stripped_root) = path.strip_prefix(root) {
                    return root.join(stripped_root);
                }
                if let Ok(stripped_slash) = path.strip_prefix("/") {
                    return root.join(stripped_slash);
                }
                return root.join(path);
            }
        }
        path
    }
}
