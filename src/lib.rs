//! mutsu, a Raku interpreter, as a library.
//!
//! The supported API is [`embed`] ([`Raku`], [`RakuBuilder`], [`RakuValue`]),
//! which follows semver (ADR-22524 D8, D9). Every other public item exists for
//! mutsu's own binaries, is hidden from these docs and may change in any
//! release.
//!
//! The sources in the published archive carry no `//` comments, to stay under
//! the size limit of crates.io; [the repository](https://github.com/tokuhirom/mutsu)
//! has them, on the same lines.

// The auto-trait check of the syntax tree (`Expr` -> `RegexLit` -> `RegexTree`
// -> `Expr` ...) that rustdoc runs on this crate's types nests deeper than the
// default limit of 128.
#![recursion_limit = "256"]

#[doc(hidden)]
pub use mutsu_core::alloc_stats;
pub(crate) use mutsu_syntax::adverb_name;
pub(crate) use mutsu_syntax::alias_key_log;
#[doc(hidden)]
pub mod analysis;
pub(crate) use mutsu_core::binding_desc;
pub(crate) use mutsu_core::builtin_enum_values;
#[doc(hidden)]
pub use mutsu_syntax::anon_names;
use mutsu_syntax::ast;
pub(crate) use mutsu_syntax::ast_visit;
pub(crate) use mutsu_syntax::builtin_enum_consts;
pub(crate) use mutsu_syntax::builtin_functions;
use mutsu_syntax::builtin_types;
mod builtins;
use mutsu_compiler::compiler;
pub(crate) use mutsu_compiler::coverage_log;
pub(crate) use mutsu_core::closure_entry_params;
use mutsu_core::compiled_lazy;
use mutsu_core::compiled_operator;
pub(crate) use mutsu_core::const_pool_stats;
pub(crate) use mutsu_syntax::bundle_paths;
pub(crate) use mutsu_syntax::c_types;
pub(crate) use mutsu_syntax::cache_files;
pub(crate) use mutsu_syntax::codepoint;
use mutsu_syntax::compile_session;
pub(crate) use mutsu_syntax::compile_time_loader;
pub(crate) use mutsu_syntax::core_infix_names;
pub(crate) use mutsu_syntax::core_type_names;
#[doc(hidden)]
pub mod crash_report;
pub(crate) use mutsu_syntax::decl_doc;
mod builtin_core;
#[doc(hidden)]
mod doc_mode;
pub mod embed;
pub use embed::{Raku, RakuBuilder, RakuValue};
pub(crate) use mutsu_core::env;
pub(crate) use mutsu_core::env_capture_view;
pub(crate) use mutsu_core::env_tier;
pub(crate) use mutsu_syntax::env_key_names;
#[doc(hidden)]
pub mod error_render;
pub(crate) use mutsu_core::exit_handover;
pub(crate) use mutsu_core::gc;
pub(crate) use mutsu_syntax::grapheme_break;
mod interpreter;
use mutsu_compiler::lexical_builtin_op;
pub(crate) use mutsu_core::jit_flag;
use mutsu_core::light_closure_shape;
use mutsu_core::light_closure_topic;
pub(crate) use mutsu_syntax::known_compound_types;
pub(crate) use mutsu_syntax::known_types;
pub(crate) use mutsu_syntax::lvalue_call;
pub(crate) use mutsu_syntax::unpack_check;
pub(crate) mod lvalue_call_values;
#[doc(hidden)]
pub use mutsu_core::long_run;
pub(crate) use mutsu_core::map_grep_plan_data;
pub(crate) use mutsu_core::method_signature_shared;
pub(crate) use mutsu_syntax::meta_ns;
pub(crate) use mutsu_syntax::module_display_files;
#[doc(hidden)]
pub mod native_exit_gate;
#[doc(hidden)]
pub mod program_stack;
use mutsu_compiler::outer_frame_vars;
pub(crate) use mutsu_core::block_operator_set_id;
pub(crate) use mutsu_core::compile_hooks;
pub(crate) use mutsu_core::compile_shared;
pub(crate) use mutsu_core::lexical_import_marks;
pub(crate) use mutsu_core::native_values;
pub(crate) use mutsu_core::nqp_istype_site;
pub(crate) use mutsu_core::nqp_op_ids;
pub(crate) use mutsu_core::nqp_pure;
use mutsu_core::opcode;
use mutsu_core::opcode_native_int_step;
pub(crate) use mutsu_core::opcode_sites;
pub(crate) use mutsu_core::param_bind_shape;
pub(crate) use mutsu_core::param_code;
pub(crate) use mutsu_core::param_fill_shape;
pub(crate) use mutsu_core::param_parts_shape;
pub(crate) use mutsu_core::param_slurpy_shape;
pub(crate) use mutsu_core::poll_state;
pub(crate) use mutsu_syntax::native_stack;
pub(crate) use mutsu_syntax::native_types;
use mutsu_syntax::op_prec;
pub(crate) use mutsu_syntax::packed_strs;
use mutsu_syntax::parse_dispatch;
use mutsu_syntax::parser;
pub(crate) mod precomp;
pub(crate) use mutsu_core::precomp_codec;
pub(crate) use mutsu_core::profile;
pub(crate) use mutsu_syntax::predicate_shape;
pub(crate) use mutsu_syntax::qualified;
pub(crate) mod qualified_tail_index;
use mutsu_core::rakuast_model;
pub(crate) use mutsu_core::regex_sym;
pub(crate) use mutsu_core::regex_syntax;
use mutsu_syntax::rakuast;
pub(crate) use mutsu_syntax::regex_code_nested;
pub(crate) use mutsu_syntax::regex_named_lookup;
pub(crate) use mutsu_syntax::regex_qq_atoms;
pub(crate) use mutsu_syntax::regex_source_scan;
pub(crate) use mutsu_syntax::regex_tree;
#[doc(hidden)]
#[cfg(feature = "native")]
pub mod repl;
pub(crate) mod repl_core;
#[doc(hidden)]
pub mod repl_session;
pub(crate) use mutsu_core::routine_frame;
pub(crate) use mutsu_core::routine_scans;
mod runtime;
pub(crate) use mutsu_core::local_read_names;
pub(crate) use mutsu_core::scheduler_host;
pub(crate) use mutsu_core::sigilless_alias_index;
pub(crate) use mutsu_core::spec_gate;
use mutsu_syntax::scope;
pub(crate) use mutsu_syntax::signal_table;
pub(crate) use mutsu_syntax::slang_link;
pub(crate) use mutsu_syntax::source_excerpt;
pub(crate) use mutsu_syntax::stack_budget;
mod state_scope;
pub(crate) use mutsu_core::static_code_info;
use mutsu_core::stats_gate;
pub(crate) use mutsu_core::supply_serialize;
pub(crate) use mutsu_core::thread_compat;
use mutsu_syntax::static_str_set;
use mutsu_syntax::str_scan;
#[doc(hidden)]
pub use mutsu_syntax::symbol;
pub(crate) use mutsu_syntax::symbol_set;
pub(crate) use mutsu_syntax::term_names;
use mutsu_syntax::token_kind;
use mutsu_syntax::trace;
pub(crate) mod trir;
#[cfg(test)]
use mutsu_compiler::trir_compile;
pub(crate) use mutsu_core::trir_ir;
pub(crate) use mutsu_core::unit_diagnostics;
pub(crate) use mutsu_syntax::type_captures;
pub(crate) use mutsu_syntax::type_id;
pub(crate) use mutsu_syntax::type_smiley;
use mutsu_syntax::ucd;
pub(crate) use mutsu_syntax::unit_source_file;
#[cfg(test)]
#[path = "scan_cache_tests.rs"]
mod scan_cache_tests;
#[cfg(test)]
#[path = "unit_source_file_tests.rs"]
mod unit_source_file_tests;
pub(crate) use mutsu_syntax::unit_source_text;
pub(crate) mod unit_values;
use mutsu_core::value;
pub(crate) use mutsu_syntax::var_trait_lift;
mod vm;
#[cfg(target_arch = "wasm32")]
pub(crate) use mutsu_core::wasm_sched;
pub(crate) use mutsu_syntax::whatever_curry;
pub(crate) use mutsu_syntax::with_desugar;
pub(crate) use mutsu_syntax::word_wrap;

#[doc(hidden)]
pub use interpreter::{Entry, Interpreter};

// Tests of `mutsu-core` modules that need the compiler or the interpreter,
// which that crate cannot name (ADR-22524).
#[cfg(test)]
#[path = "core_tests/gc_soundness_smoke.rs"]
mod core_test_gc_soundness_smoke;
#[cfg(test)]
#[path = "core_tests/nqp_op_ids.rs"]
mod core_test_nqp_op_ids;
#[cfg(test)]
#[path = "core_tests/opcode_lexsub_free_slots.rs"]
mod core_test_opcode_lexsub_free_slots;
#[cfg(test)]
#[path = "core_tests/precomp_codec.rs"]
mod core_test_precomp_codec;
#[cfg(test)]
#[path = "core_tests/regex_syntax_grapheme.rs"]
mod core_test_regex_syntax_grapheme;
#[cfg(test)]
#[path = "core_tests/value_seq_body_gather_source.rs"]
mod core_test_value_seq_body_gather_source;

// Tests of `mutsu-compiler` modules that need the interpreter (ADR-22524).
#[cfg(test)]
#[path = "compiler_tests/class_def_guard.rs"]
mod compiler_test_class_def_guard;
#[cfg(test)]
#[path = "compiler_tests/const_fold.rs"]
mod compiler_test_const_fold;
#[cfg(test)]
#[path = "compiler_tests/method_body_byte_parity.rs"]
mod compiler_test_method_body_byte_parity;

/// The methods the layers here define on `mutsu-core` types (ADR-22524 D2).
/// An inherent method has to live in its type's crate, so these are traits;
/// a caller imports the one it needs from here.
pub(crate) mod core_ext {
    pub(crate) use crate::runtime::LazyListLazyPipeCtorsExt;
    pub(crate) use crate::runtime::map_grep_plan::MapGrepPlanSlotMapGrepPlanExt;
    pub(crate) use crate::runtime::map_grep_plan::MapGrepPlanSlotSourceExt;
    pub(crate) use crate::runtime::methods_collection_ops::DistinctStateUniqueSquishExt;
    pub(crate) use crate::runtime::nqp_attr::NqpAttrCSiteNqpAttrExt;
    pub(crate) use crate::runtime::nqp_attr::NqpAttrConvNqpAttrExt;
    pub(crate) use crate::runtime::nqp_attr::NqpAttrSiteNqpAttrExt;
    pub(crate) use crate::runtime::regex::RegexCapturesRegexBackrefScopeExt;
    pub(crate) use crate::runtime::regex::RegexCapturesRegexSpanFinishExt;
    pub(crate) use crate::runtime::regex::regex_engine_caches::RegexPatternRegexEngineCachesExt;
    pub(crate) use crate::runtime::registration_class_site::CompiledClassDeclPlanRegistrationClassSiteExt;
    pub(crate) use crate::trir::forward::TrForwardForwardExt;
}

#[doc(hidden)]
pub use mutsu_core::{HashKey, RuntimeError, RuntimeErrorCode, Value};
pub(crate) use mutsu_core::{alloc_scope, alloc_scope_dyn, alloc_scope_end, alloc_scope_named};
pub(crate) use mutsu_syntax::grow_and_reenter;
#[doc(hidden)]
pub use mutsu_syntax::{sym, sym_in};
#[doc(hidden)]
pub use runtime::utils::translate_nl_in;

/// Arm the deep-recursion guard (ADR-0100) for the calling thread, which must
/// have `stack_size` bytes of stack and must call this near the *top* of it.
///
/// mutsu runs a Raku call as a Rust call, so Raku recursion is native
/// recursion; once armed, a call made with too little stack left raises an
/// ordinary catchable exception instead of letting the guard page abort the
/// process. The `mutsu` binary and the `start`/Promise workers arm themselves;
/// an embedder driving an [`Interpreter`] on its own thread opts in here.
/// A thread that never calls this keeps the unguarded behaviour.
#[doc(hidden)]
pub fn arm_stack_guard(stack_size: usize) {
    vm::vm_stack_guard::init_thread_stack_floor(stack_size);
}

/// Cap the C allocator's per-thread arenas when the process runs under an
/// address-space limit (`ulimit -v`), so the arenas' reservations cannot crowd
/// out the heap and thread stacks (ADR-0123 §5). A no-op without a limit.
/// Call once at startup, before any interpreter thread is spawned.
#[doc(hidden)]
pub fn cap_malloc_arenas() {
    stack_budget::cap_malloc_arenas();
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
#[doc(hidden)]
pub fn profile_configure(options: ProfileCliOptions) -> Result<(), String> {
    alloc_stats::configure_line_attribution();
    profile::configure(options)
}

#[doc(hidden)]
pub use profile::options::CliOptions as ProfileCliOptions;

/// Force the JIT on or off for this process, overriding `MUTSU_JIT`.
///
/// This is `--profile-jit`'s A/B knob (ADR-0106 D6: the profiled program is the
/// program, so profiling does not change JIT eligibility by itself). It must be
/// called before the first chunk becomes hot; the CLI calls it while parsing
/// options. In a build without the `jit` feature there is no JIT to switch on,
/// and `jit_enabled()` keeps reporting `false`.
#[doc(hidden)]
pub fn set_jit_enabled(enabled: bool) {
    jit_flag::set_cli_override(enabled);
}

/// Print VM -> interpreter fallback statistics to stderr.
///
/// No-op unless the `MUTSU_VM_STATS` environment variable is set. Used to track
/// progress on decoupling the bytecode VM from the tree-walking interpreter.
#[doc(hidden)]
pub fn dump_vm_stats() {
    vm::vm_stats::dump();
    alloc_stats::dump();
    profile::flush_at_exit();
}

/// Count every allocation the process makes, so `alloc_scope!` regions can
/// report exact per-scope allocation counts. Only compiled in under the
/// measurement-only `alloc-stats` feature; a default `mutsu` binary installs
/// jemalloc instead (`crates/mutsu-cli/src/main.rs`). See `src/alloc_stats.rs`.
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
#[doc(hidden)]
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
#[doc(hidden)]
pub fn leading_version_pragma_end(source: &str) -> usize {
    parser::leading_version_pragma_end(source)
}

/// Parse source code and return a pretty-printed AST string.
#[doc(hidden)]
pub fn dump_ast(input: &str) -> Result<String, RuntimeError> {
    // Dumping does not execute: no parse-time probe may run a `use`d module.
    let _no_execute = parser::no_execute::NoExecuteGuard::enter();
    let (stmts, _) = parse_dispatch::parse_source_unfinalized(input)?;
    // The dump is the tree the unit would run as: the finalized unit,
    // as `rakuast::frontend::finish_unit` hands it to the compiler.
    let stmts = rakuast::frontend::finish_unit(stmts)?;
    Ok(format!("{:#?}", stmts))
}

/// Parse and compile source code, returning a disassembly of the compiled
/// bytecode: the mainline followed by each compiled function. Used for
/// compiler/JIT debugging (`--dump-bytecode`).
///
/// `source_file` names the compilation unit the listing belongs to, which is
/// stamped onto every chunk it produces (ADR-0106 Slice 0) and annotated onto
/// each instruction whose location differs from the one before it.
#[doc(hidden)]
pub fn dump_bytecode(input: &str, source_file: Option<&str>) -> Result<String, RuntimeError> {
    use std::fmt::Write;
    // Dumping does not execute: no parse-time probe may run a `use`d module.
    let _no_execute = parser::no_execute::NoExecuteGuard::enter();
    // Without it the compiler folds no constant, and the listing differs from
    // the code a run executes.
    runtime::install_value_layer_compiler();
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
