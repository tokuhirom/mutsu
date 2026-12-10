pub(crate) mod adverb_name;
pub(crate) mod alias_key_log;
pub mod alloc_stats;
pub mod analysis;
pub mod anon_names;
mod ast;
pub(crate) mod ast_visit;
pub(crate) mod binding_desc;
pub(crate) mod builtin_enum_consts;
pub(crate) mod builtin_functions;
mod builtin_types;
mod builtins;
pub(crate) mod bundle_paths;
pub(crate) mod c_types;
pub(crate) mod chain_compare;
pub(crate) mod closure_entry_params;
pub(crate) mod codepoint;
mod compile_session;
pub(crate) mod compile_time_loader;
mod compiled_lazy;
mod compiled_operator;
mod compiler;
pub(crate) mod const_pool_stats;
pub(crate) mod core_infix_names;
pub(crate) mod core_type_names;
pub(crate) mod coverage_log;
pub mod crash_report;
pub(crate) mod decl_doc;
pub mod doc_mode;
pub(crate) mod env;
pub(crate) mod env_capture_view;
pub(crate) mod env_dyn_base;
pub(crate) mod env_tier;
pub mod error_render;
pub(crate) mod exit_handover;
mod frame_write_log;
pub(crate) mod gc;
pub(crate) mod grapheme_break;
mod grapheme_break_data;
mod interpreter;
pub(crate) mod known_compound_types;
pub(crate) mod known_types;
mod lex_scope;
mod lexical_builtin_op;
mod light_closure_shape;
pub(crate) mod lvalue_call;
pub(crate) mod map_grep_plan_data;
pub(crate) mod meta_ns;
pub(crate) mod method_signature_shared;
pub(crate) mod module_display_files;
pub mod native_exit_gate;
pub(crate) mod native_stack;
pub(crate) mod native_types;
pub(crate) mod nqp_istype_site;
pub(crate) mod nqp_op_ids;
pub(crate) mod op_names;
mod op_prec;
mod op_scan_index;
mod op_scan_routine_state;
mod opcode;
mod opcode_native_int_step;
mod opcode_param_fills;
pub(crate) mod opcode_sites;
mod outer_frame_vars;
pub(crate) mod packed_strs;
pub(crate) mod param_bind_shape;
mod param_destructure;
mod parse_dispatch;
mod parser;
mod placeholder_order;
pub(crate) mod precomp;
pub(crate) mod precomp_codec;
pub(crate) mod predicate_shape;
pub(crate) mod profile;
pub(crate) mod qualified;
pub(crate) mod qualified_tail_index;
mod rakuast;
pub(crate) mod regex_assertion_scan;
pub(crate) mod regex_code_nested;
pub(crate) mod regex_diagnostics;
pub(crate) mod regex_named_lookup;
pub(crate) mod regex_qq_atoms;
pub(crate) mod regex_source_scan;
pub(crate) mod regex_syntax;
pub(crate) mod regex_tree;
#[cfg(feature = "native")]
pub mod repl;
pub(crate) mod repl_core;
pub(crate) mod routine_scans;
mod runtime;
pub(crate) mod scan_cache;
pub(crate) mod scheduler_host;
mod scope;
pub(crate) mod sigilless_alias_index;
pub(crate) mod signal_table;
pub(crate) mod slang_link;
pub(crate) mod slang_replay;
pub(crate) mod source_comments;
pub(crate) mod source_excerpt;
pub(crate) mod spec_gate;
mod state_scope;
pub(crate) mod static_str;
mod static_str_set;
mod stats_gate;
mod str_scan;
pub(crate) mod supply_serialize;
pub mod symbol;
pub(crate) mod term_names;
pub(crate) mod thread_compat;
mod token_kind;
mod trace;
pub(crate) mod trir;
pub(crate) mod trir_ir;
pub(crate) mod type_captures;
pub(crate) mod type_id;
pub(crate) mod type_smiley;
mod ucd;
pub(crate) mod unit_diagnostics;
pub(crate) mod unit_source_file;
pub(crate) mod unit_source_text;
mod value;
mod vm;
/// Cooperative scheduler standing in for OS threads in the browser.
#[cfg(target_arch = "wasm32")]
pub(crate) mod wasm_sched;
pub(crate) mod whatever_curry;
pub(crate) mod with_desugar;
pub(crate) mod word_wrap;

pub use interpreter::{Entry, Interpreter};
#[doc(hidden)]
pub use runtime::utils::translate_nl_in;
pub use value::{HashKey, RuntimeError, RuntimeErrorCode, Value};

/// Arm the deep-recursion guard (ADR-0100) for the calling thread, which must
/// have `stack_size` bytes of stack and must call this near the *top* of it.
///
/// mutsu runs a Raku call as a Rust call, so Raku recursion is native
/// recursion; once armed, a call made with too little stack left raises an
/// ordinary catchable exception instead of letting the guard page abort the
/// process. The `mutsu` binary and the `start`/Promise workers arm themselves;
/// an embedder driving an [`Interpreter`] on its own thread opts in here.
/// A thread that never calls this keeps the unguarded behaviour.
pub fn arm_stack_guard(stack_size: usize) {
    vm::vm_stack_guard::init_thread_stack_floor(stack_size);
}

/// Cap the C allocator's per-thread arenas when the process runs under an
/// address-space limit (`ulimit -v`), so the arenas' reservations cannot crowd
/// out the heap and thread stacks (ADR-0123 §5). A no-op without a limit.
/// Call once at startup, before any interpreter thread is spawned.
pub fn cap_malloc_arenas() {
    runtime::stack_budget::cap_malloc_arenas();
}

/// Configure the Raku-level profiler from the command line (ADR-0106 D8).
///
/// `mutsu`'s own CLI calls this once, before the program runs, with whatever
/// `--profile*` flags it parsed; an embedder may call it to arm the profiler
/// without an environment variable. An `Err` carries the message to report for
/// a value mutsu does not implement — the caller owns the stream and the exit
/// status, which for the `mutsu` binary is rakudo's (stderr, status 1).
///
/// Ignored once the profiler's options have already been resolved, which for
/// the CLI cannot happen: option parsing runs before the first VM poll.
pub fn profile_configure(options: ProfileCliOptions) -> Result<(), String> {
    alloc_stats::configure_line_attribution();
    profile::configure(options)
}

pub use profile::options::CliOptions as ProfileCliOptions;

/// Force the JIT on or off for this process, overriding `MUTSU_JIT`.
///
/// This is `--profile-jit`'s A/B knob (ADR-0106 D6: the profiled program is the
/// program, so profiling does not change JIT eligibility by itself). It must be
/// called before the first chunk becomes hot; the CLI calls it while parsing
/// options. In a build without the `jit` feature there is no JIT to switch on,
/// and `jit_enabled()` keeps reporting `false`.
pub fn set_jit_enabled(enabled: bool) {
    vm::vm_jit::set_cli_override(enabled);
}

/// Print VM -> interpreter fallback statistics to stderr.
///
/// No-op unless the `MUTSU_VM_STATS` environment variable is set. Used to track
/// progress on decoupling the bytecode VM from the tree-walking interpreter.
pub fn dump_vm_stats() {
    vm::vm_stats::dump();
    alloc_stats::dump();
    profile::flush_at_exit();
}

/// Count every allocation the process makes, so `alloc_scope!` regions can
/// report exact per-scope allocation counts. Only compiled in under the
/// measurement-only `alloc-stats` feature; a default `mutsu` binary installs
/// jemalloc instead (`src/main.rs`). See `src/alloc_stats.rs`.
#[cfg(feature = "alloc-stats")]
#[global_allocator]
static ALLOC: alloc_stats::CountingAllocator = alloc_stats::CountingAllocator;

/// Register the calling thread as the interpreter's main mutator thread for
/// the GC's cooperative stop-the-world accounting (`gc::stw`). The CLI entry
/// point calls this once on its big-stack main thread; its quiescence
/// (blocked in `await`/`.finish`/`sleep`) then counts toward — and is
/// required by — a collector's rendezvous, exactly like a `spawn_user_thread`
/// worker's. Any other thread is registered automatically by its first
/// `Interpreter::new` (#11714), so embedders need not call this.
pub fn gc_register_main_thread() {
    // Initialize the process-local mutsu thread identity before any worker can
    // ask for its fallback OS-thread-derived id.
    let _ = runtime::current_mutsu_thread_id();
    // Idempotent: an `Interpreter::new` on this thread may already have
    // registered it (`gc::register_interpreter_thread`), and counting one
    // thread twice would leave every collector waiting for a phantom.
    if gc::thread_is_registered() {
        return;
    }
    gc::enter_mutator_worker();
    gc::mark_thread_registered(true);
}

/// Where `source`'s leading language-version pragma (`use v6.c;`) ends, or
/// `0` when it has none: the place a program prologue such as `-MModule`'s
/// `use` goes, so the pragma stays the unit's first statement.
// Cost: O(p), p = the length of the leading blanks and pragma.
pub fn leading_version_pragma_end(source: &str) -> usize {
    parser::leading_version_pragma_end(source)
}

/// Parse source code and return a pretty-printed AST string.
pub fn dump_ast(input: &str) -> Result<String, RuntimeError> {
    // Dumping does not execute: no parse-time probe may run a `use`d module.
    let _no_execute = parser::no_execute::NoExecuteGuard::enter();
    let (stmts, _) = parse_dispatch::parse_source_unfinalized(input)?;
    // The dump is the tree the unit would run as: the finalized unit,
    // as `rakuast::frontend::finish_unit` hands it to the compiler.
    let stmts = rakuast::frontend::finish_unit(stmts)?;
    Ok(format!("{:#?}", stmts))
}

/// Parse source code without executing it and render its RakuAST tree (the
/// tree `Str.AST` builds) as JSON, for static analysis tools. See
/// `rakuast::json_dump` for the schema. A parser panic becomes an error.
pub fn dump_rakuast_json(input: &str) -> Result<String, RuntimeError> {
    let _no_execute = parser::no_execute::NoExecuteGuard::enter();
    let rendered = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        rakuast::json_dump::render(input)
    }))
    .map_err(|_| RuntimeError::new("mutsu panicked while parsing"))?;
    Ok(rendered.to_string())
}

/// Parse and compile source code, returning a disassembly of the compiled
/// bytecode: the mainline followed by each compiled function. Used for
/// compiler/JIT debugging (`--dump-bytecode`).
///
/// `source_file` names the compilation unit the listing belongs to, which is
/// stamped onto every chunk it produces (ADR-0106 Slice 0) and annotated onto
/// each instruction whose location differs from the one before it.
pub fn dump_bytecode(input: &str, source_file: Option<&str>) -> Result<String, RuntimeError> {
    use std::fmt::Write;
    // Dumping does not execute: no parse-time probe may run a `use`d module.
    let _no_execute = parser::no_execute::NoExecuteGuard::enter();
    let (stmts, _) = parse_dispatch::parse_source_unfinalized(input)?;
    let stmts = rakuast::frontend::finish_unit(stmts)?;
    let _unit_file = unit_source_file::UnitSourceFileGuard::enter(
        source_file.map(crate::symbol::Symbol::intern),
    );
    let mut compiler = compiler::Compiler::new();
    compiler.is_mainline = true;
    // As `run.rs` (a program) and `compile_module_mainline` (a module file)
    // declare the unit's own top-level `use` sets.
    let module_unit = source_file.is_some_and(|f| {
        [".rakumod", ".pm6", ".pm"]
            .iter()
            .any(|ext| f.ends_with(ext))
    });
    compiler.defer_unit_lexical_use_sets(&stmts, module_unit);
    let (code, compiled_fns) = compiler.compile(&stmts);
    let mut out = String::new();
    let disasm = |out: &mut String, code: &opcode::CompiledCode| {
        let mut shown: Option<(crate::symbol::Symbol, u32)> = None;
        for (i, op) in code.ops.iter().enumerate() {
            // `location_at` answers "where is this instruction" from the chunk
            // alone -- the static ip -> line table plus the unit the chunk was
            // compiled for. Only printed when it changes, so a listing stays
            // readable instead of repeating one path per op.
            match code.location_at(i) {
                Some(loc) if Some(loc) != shown => {
                    shown = Some(loc);
                    let _ = writeln!(out, "  {:4}: {:?}    ; {}:{}", i, op, loc.0.as_str(), loc.1);
                }
                _ => {
                    let _ = writeln!(out, "  {:4}: {:?}", i, op);
                }
            }
        }
        if !code.constants.is_empty() {
            let _ = writeln!(out, "  constants:");
            for (i, c) in code.constants.iter().enumerate() {
                let _ = writeln!(out, "    {:4}: {:?}", i, c);
            }
        }
        if !code.locals.is_empty() {
            let _ = writeln!(out, "  locals: {:?}", code.locals);
        }
    };
    // A chunk's closure bodies are listed after it, labelled by their path
    // (`mainline / closure 0 / closure 1`) and whether they escape the frame
    // that creates them.
    fn disasm_tree(
        out: &mut String,
        code: &opcode::CompiledCode,
        label: &str,
        disasm: &dyn Fn(&mut String, &opcode::CompiledCode),
    ) {
        let _ = writeln!(out, "== {} ==", label);
        disasm(out, code);
        for (i, cc) in code.closure_compiled_codes.iter().enumerate() {
            let escapes = code.closure_escapes.get(i).copied().unwrap_or(false);
            let child = format!(
                "{} / closure {}{}",
                label,
                i,
                if escapes { " (escaping)" } else { "" }
            );
            disasm_tree(out, cc, &child, disasm);
        }
    }
    disasm_tree(&mut out, &code, "mainline", &disasm);
    let mut names: Vec<crate::symbol::Symbol> = compiled_fns.keys().copied().collect();
    names.sort_by_key(|s| s.resolve());
    for name in names {
        let Some(cf) = compiled_fns.get(&name) else {
            continue;
        };
        disasm_tree(
            &mut out,
            &cf.code,
            &format!("sub {}", name.as_str()),
            &disasm,
        );
    }
    Ok(out)
}

#[cfg(feature = "wasm")]
use wasm_bindgen::prelude::*;

/// Evaluate Raku code and return the output as a string.
/// This is the main entry point for the WASM build.
#[cfg(feature = "wasm")]
#[wasm_bindgen]
pub fn evaluate(code: &str) -> String {
    console_error_panic_hook::set_once();
    let mut interpreter = Interpreter::for_entry(Entry::Library);
    match interpreter.run(code) {
        Ok(output) => output,
        Err(err) => format!("Error: {}", err.message),
    }
}

/// A stateful REPL session for the WASM site.
///
/// Unlike [`evaluate`], which spins up a fresh [`Interpreter`] per call, a
/// `Repl` keeps one interpreter alive so declarations persist across lines —
/// which is what the REPL page is built around. [`Repl::eval_block`] runs a
/// whole program against that same interpreter; the playground drives it
/// through a session it resets before every run, so each run is its own.
///
/// Line handling (bracket-continuation, last-value gist display) is delegated
/// to [`repl_core::process_line`], the same core the CLI REPL drives.
#[cfg(feature = "wasm")]
#[wasm_bindgen]
pub struct Repl {
    interpreter: Interpreter,
    accumulated: String,
}

#[cfg(feature = "wasm")]
#[wasm_bindgen]
impl Repl {
    #[wasm_bindgen(constructor)]
    pub fn new() -> Repl {
        console_error_panic_hook::set_once();
        let interpreter = Interpreter::for_entry(Entry::ReplSession);
        Repl {
            interpreter,
            accumulated: String::new(),
        }
    }

    /// Feed one line to the session.
    ///
    /// Returns a JSON object string: `{"output": String, "incomplete": bool}`.
    /// When `incomplete` is true the line was buffered (unbalanced brackets)
    /// and the caller should show a continuation prompt.
    #[wasm_bindgen(js_name = evalLine)]
    pub fn eval_line(&mut self, line: &str) -> String {
        let (result, display) =
            repl_core::process_line(&mut self.interpreter, &mut self.accumulated, line);
        let incomplete = matches!(result, repl_core::LineResult::Continue);
        json_result(&display.unwrap_or_default(), incomplete)
    }

    /// Run a whole script against the session's interpreter (the editor pane's
    /// Run button). Returns the same JSON shape as [`Repl::eval_line`], with
    /// `incomplete` always false.
    #[wasm_bindgen(js_name = evalBlock)]
    pub fn eval_block(&mut self, code: &str) -> String {
        self.accumulated.clear();
        self.interpreter.clear_output();
        let out = match self.interpreter.run(code) {
            Ok(_) => {
                let output = self.interpreter.output().to_string();
                self.interpreter.clear_output();
                self.interpreter.last_value.take();
                output
            }
            Err(err) => {
                let partial = self.interpreter.output().to_string();
                self.interpreter.clear_output();
                format!("{}Error: {}\n", partial, err.message)
            }
        };
        json_result(&out, false)
    }

    /// Drop all session state and start over with a fresh interpreter.
    pub fn reset(&mut self) {
        *self = Repl::new();
    }

    /// True when a previous line is still buffered awaiting its closing
    /// bracket (used to pick the `>` vs `*` prompt).
    #[wasm_bindgen(js_name = isPending)]
    pub fn is_pending(&self) -> bool {
        !self.accumulated.is_empty()
    }
}

#[cfg(feature = "wasm")]
impl Default for Repl {
    fn default() -> Self {
        Repl::new()
    }
}

/// Serialize a REPL step as `{"output": ..., "incomplete": ...}`. Hand-rolled
/// to keep the wasm bundle free of a serde derive for two fields.
#[cfg(feature = "wasm")]
fn json_result(output: &str, incomplete: bool) -> String {
    format!(
        "{{\"output\":{},\"incomplete\":{}}}",
        serde_json::Value::String(output.to_string()),
        incomplete
    )
}
