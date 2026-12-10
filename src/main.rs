use std::env;
use std::fs;
#[cfg(feature = "native")]
use std::io::IsTerminal;
use std::io::{self, Read};

use mutsu::{Interpreter, RuntimeError, Value};

/// jemalloc serves every Rust allocation of the `mutsu` binary (ADR-19198).
/// It is the binary's choice, not the library's, so the crate's own tests and
/// embedders keep their allocator (`tests/alloc_budget.rs` installs a counting
/// one). jemalloc's symbols are `_rjem_`-prefixed, so C libraries -- and the
/// memory NativeCall hands to C to `free()`, which goes through `libc::malloc`
/// on purpose -- keep the platform malloc. Not under `alloc-stats`, whose
/// counting allocator (in the library) wraps `System`: an allocation count
/// does not depend on which allocator serves it. Never on wasm32 (no binary).
#[cfg(all(feature = "jemalloc", not(feature = "alloc-stats")))]
#[global_allocator]
static JEMALLOC: tikv_jemallocator::Jemalloc = tikv_jemallocator::Jemalloc;

mod cli_options;

// The linker reads the startup text layout (see `build.rs`, #19197), so cargo
// would not notice an edit to it. Including it here makes the file a source
// dependency of the binary alone: regenerating it relinks `mutsu` without
// rebuilding the library. The bytes are never used, so nothing is emitted.
const _: &[u8] = include_bytes!("../linker/startup-text.ld");

use cli_options::{
    handle_negated_long_option, handle_negated_short_option, illegal_option, include_spec,
    print_help, print_negation_error,
};

fn print_error(prefix: &str, err: &RuntimeError, source: Option<&str>, program_name: Option<&str>) {
    eprintln!(
        "{}",
        mutsu::error_render::render_error(prefix, err, source, program_name)
    );
}

/// Print an uncaught exception the way rakudo's top-level handler does.
fn report_uncaught(
    interpreter: &mut mutsu::Interpreter,
    err: &RuntimeError,
    input: &str,
    program_name: &str,
) {
    // When `%*ENV<RAKU_EXCEPTIONS_HANDLER>` selects the JSON handler,
    // print uncaught exceptions as a JSON document instead of the
    // human-readable backtrace.
    if interpreter.exceptions_handler().as_deref() == Some("JSON") {
        eprintln!("{}", err.to_json_exception());
    } else if let Some(gist) = interpreter.render_uncaught(err) {
        // rakudo renders an uncaught exception by calling `.gist` on
        // it, so a `method gist` override decides what stderr shows.
        // `render_uncaught` declines for a parse diagnosis or an error
        // with no exception object, which the pure renderer handles.
        eprintln!("{}", gist);
    } else {
        let message = interpreter
            .resolved_message(err)
            .unwrap_or_else(|| err.message.to_string());
        eprintln!(
            "{}",
            mutsu::error_render::render_error_with_message(
                "Runtime error",
                err,
                &message,
                Some(input),
                Some(program_name)
            )
        );
    }
}

/// Stack for the `mutsu-main` thread the interpreter actually runs on. Matches
/// the logical stack a `start`/Promise worker may recurse through
/// (`native_stack::LOGICAL_STACK_BYTES`, ADR-17392), so the ADR-0100 recursion
/// guard fires at a comparable depth wherever user code runs.
const MAIN_THREAD_STACK_SIZE: usize = 256 * 1024 * 1024;

fn main() {
    // Before anything else: a fatal signal from here on writes a crash report
    // (to stderr, or $MUTSU_CRASH_DIR/<pid>.txt) naming the signal, fault
    // address, pid and argv, then re-raises. Two syscalls now, no files created until a crash.
    mutsu::crash_report::install();
    // Before any thread exists: under `ulimit -v`, bound glibc's per-thread
    // malloc arenas so they cannot eat the address space the heap and the
    // worker stacks share (ADR-0123 §5).
    mutsu::cap_malloc_arenas();

    // Spawn the real entry point on a thread with a larger stack to avoid
    // stack overflows during deeply-recursive grammar matching and deep user
    // recursion (each Raku-level call consumes a sizeable native frame, so
    // realistic recursive code — e.g. File::Directory::Tree's rmtree over a
    // 120-deep directory tree — needs far more than the default 8MB).
    let builder = std::thread::Builder::new()
        .name("mutsu-main".to_string())
        .stack_size(MAIN_THREAD_STACK_SIZE);
    let handler = builder
        .spawn(run_main)
        .expect("failed to spawn main thread");
    match handler.join() {
        Ok(()) => {}
        Err(payload) => std::panic::resume_unwind(payload),
    }
}

fn run_main() {
    // ADR-0100: arm the deep-recursion guard for this thread, from the top of
    // its stack and with the size the spawn above asked for. Without it, deep
    // Raku recursion walks off the end of the stack and the Rust runtime
    // aborts, which no `try` can contain and no `END` phaser survives.
    mutsu::arm_stack_guard(MAIN_THREAD_STACK_SIZE);
    // GC STW accounting: this big-stack thread is the interpreter's main
    // mutator; register it so a worker-side collector can count its
    // quiescence (blocked in await/.finish/sleep) toward the rendezvous.
    mutsu::gc_register_main_thread();
    // The alternate signal stack is per-thread, and this — not the OS main
    // thread — is where the interpreter actually runs.
    mutsu::crash_report::install();
    mutsu::crash_report::selftest_if_requested();
    let args: Vec<String> = env::args().collect();

    let mut dump_ast = false;
    let mut dump_bytecode = false;
    let mut dump_rakuast_json = false;
    let mut compile_only = false;
    let mut doc_mode = false;
    let mut repl_flag = false;
    let mut no_precomp = false;
    let mut auto_print = false;
    let mut auto_loop = false;
    let mut lib_paths: Vec<String> = Vec::new();
    let mut preload_modules: Vec<String> = Vec::new();
    let mut profile_options = mutsu::ProfileCliOptions::default();
    let mut filtered_args: Vec<String> = Vec::new();
    let mut iter = args[1..].iter();
    let mut seen_source = false; // true once -e CODE or a filename is consumed
    while let Some(arg) = iter.next() {
        // Once we've seen the source (code or filename), remaining args are
        // script arguments passed to @*ARGS / MAIN, not mutsu flags.
        if seen_source {
            filtered_args.push(arg.clone());
            continue;
        }
        if let Some(result) = handle_negated_short_option(arg, &mut auto_print, &mut auto_loop) {
            if result.is_ok() {
                continue;
            }
            print_negation_error(arg);
        }
        if let Some(result) = handle_negated_long_option(
            arg,
            &mut dump_ast,
            &mut doc_mode,
            &mut repl_flag,
            &mut no_precomp,
        ) {
            if result.is_ok() {
                continue;
            }
            print_negation_error(arg);
        }
        if arg == "--help" || arg == "-h" {
            print_help(&args[0]);
            return;
        } else if arg == "--version" || arg == "-v" {
            println!("mutsu {}", env!("CARGO_PKG_VERSION"));
            return;
        } else if arg == "--dump-ast" {
            dump_ast = true;
        } else if arg == "--dump-rakuast-json" {
            dump_rakuast_json = true;
        } else if arg == "--dump-bytecode" {
            dump_bytecode = true;
        } else if arg == "-c" {
            compile_only = true;
        } else if arg == "--doc" {
            doc_mode = true;
        } else if let Some(renderer) = arg.strip_prefix("--doc=") {
            // `--doc=module` selects `Pod::To::[module]` (rakudo's spelling).
            // mutsu's `--doc` renderer *is* Pod::To::Text, so `Text` is the one
            // name it can honour; anything else names a module it does not
            // have, which rakudo reports as a compile-time "Could not find".
            // Without this arm the whole `--doc=Text` token was taken for the
            // program file ("Could not open --doc=Text").
            if renderer == "Text" {
                doc_mode = true;
            } else {
                eprintln!("===SORRY!===");
                eprintln!("Could not find Pod::To::{}", renderer);
                return;
            }
        } else if arg == "--repl" {
            repl_flag = true;
        } else if arg == "--no-precomp" {
            no_precomp = true;
        } else if arg == "-p" {
            auto_print = true;
        } else if arg == "-n" {
            auto_loop = true;
        } else if arg == "-e" {
            if let Some(code) = iter.next() {
                filtered_args.push("-e".to_string());
                filtered_args.push(code.clone());
                seen_source = true;
            } else {
                eprintln!("Usage: {} -e <code>", args[0]);
                std::process::exit(1);
            }
        } else if arg == "-ne" {
            // Combined -n -e: enable auto-loop and treat the next arg as code
            auto_loop = true;
            if let Some(code) = iter.next() {
                filtered_args.push("-e".to_string());
                filtered_args.push(code.clone());
                seen_source = true;
            } else {
                eprintln!("Usage: {} -ne <code>", args[0]);
                std::process::exit(1);
            }
        } else if arg == "-pe" {
            // Combined -p -e: enable auto-print and treat the next arg as code
            auto_print = true;
            if let Some(code) = iter.next() {
                filtered_args.push("-e".to_string());
                filtered_args.push(code.clone());
                seen_source = true;
            } else {
                eprintln!("Usage: {} -pe <code>", args[0]);
                std::process::exit(1);
            }
        } else if let Some(result) = profile_options.take_arg(arg) {
            // A profiler flag whose *value* names something mutsu does not
            // implement is rakudo's error, not an option-list error: stderr and
            // exit 1, where an unknown option is stdout-free usage and exit 0
            // (ADR-0017).
            if let Err(message) = result {
                eprintln!("{}", message);
                std::process::exit(1);
            }
        } else if arg.starts_with("--parser=") {
            eprintln!("--parser option is no longer supported");
            std::process::exit(1);
        } else if arg == "-I" {
            if let Some(path) = iter.next() {
                lib_paths.push(include_spec(path));
            } else {
                eprintln!("Usage: {} -I <path>", args[0]);
                std::process::exit(1);
            }
        } else if let Some(path_suffix) = arg.strip_prefix("-I") {
            lib_paths.push(include_spec(path_suffix));
        } else if arg == "-M" {
            if let Some(module) = iter.next() {
                preload_modules.push(module.clone());
            } else {
                eprintln!("Usage: {} -M <module>", args[0]);
                std::process::exit(1);
            }
        } else if let Some(module) = arg.strip_prefix("-M") {
            if module.is_empty() {
                eprintln!("Usage: {} -M <module>", args[0]);
                std::process::exit(1);
            }
            preload_modules.push(module.to_string());
        } else if arg == "--" {
            // End of switches: whatever follows is the program file (and then
            // its own arguments), even if it starts with a dash.
            if let Some(file) = iter.next() {
                filtered_args.push(file.clone());
                seen_source = true;
            }
        } else if arg.starts_with('-') && arg != "-" {
            illegal_option(&args[0], arg);
        } else {
            filtered_args.push(arg.clone());
            seen_source = true;
        }
    }

    // Arm the profiler before anything runs: the sampler's tick thread, the
    // per-thread buffers and the JIT's helper ABI are all chosen from these
    // options at the first VM poll (ADR-0106 §8 gate 1b).
    if let Err(message) = mutsu::profile_configure(profile_options) {
        eprintln!("{}", message);
        std::process::exit(1);
    }

    // `%*COMPILING<%?OPTIONS><I>` (and so `Rakudo::Internals.INCLUDE`) holds
    // the command-line `-I` paths only, as rakudo's does: RAKULIB is not a
    // command-line option.
    let cli_include_count = lib_paths.len();
    // MUTSULIB env var: colon-separated paths appended AFTER the -I paths.
    // Search order is first-listed-first, so this is what makes an explicit
    // `-I` win over an inherited MUTSULIB entry, as raku's -I does over RAKULIB.
    if let Ok(mutsulib) = env::var("MUTSULIB") {
        lib_paths.extend(
            mutsulib
                .split(':')
                .filter(|s| !s.is_empty())
                .map(|s| s.to_string()),
        );
    }

    // RAKULIB: the comma-separated repository specs Rakudo-targeting tools
    // (Pakku's test/build children, `zef look`) hand to a child interpreter.
    // Named by the invoking environment like MUTSULIB and searched right
    // after it, so `-I` and MUTSULIB entries win (docs/security.md).
    if let Ok(rakulib) = env::var("RAKULIB") {
        lib_paths.extend(Interpreter::rakulib_specs(&rakulib));
    }

    #[cfg(feature = "native")]
    if repl_flag || (filtered_args.is_empty() && io::stdin().is_terminal()) {
        mutsu::repl::run_repl();
        return;
    }
    #[cfg(not(feature = "native"))]
    if repl_flag {
        eprintln!("REPL is not available in this build");
        std::process::exit(1);
    }

    let (input, program_name, script_args) =
        if !filtered_args.is_empty() && filtered_args[0] == "-e" {
            if filtered_args.len() < 2 {
                eprintln!("Usage: {} -e <code>", args[0]);
                std::process::exit(1);
            }
            let rest = filtered_args[2..].to_vec();
            (filtered_args[1].clone(), "-e".to_string(), rest)
        } else if !filtered_args.is_empty() && filtered_args[0] == "-" {
            // `-` means read from STDIN
            let mut buf = String::new();
            io::stdin().read_to_string(&mut buf).unwrap_or_else(|err| {
                eprintln!("Failed to read stdin: {}", err);
                std::process::exit(1);
            });
            let rest = filtered_args[1..].to_vec();
            (mutsu::translate_nl_in(buf), "-".to_string(), rest)
        } else if !filtered_args.is_empty() {
            let path = std::path::Path::new(&filtered_args[0]);
            if path.is_dir() {
                eprintln!("Can not run directory {}: is a directory", filtered_args[0]);
                std::process::exit(1);
            }
            let content = fs::read_to_string(&filtered_args[0]).unwrap_or_else(|_err| {
                eprintln!(
                    "Could not open {}. Failed to stat file: no such file or directory",
                    filtered_args[0]
                );
                std::process::exit(1);
            });
            let rest = filtered_args[1..].to_vec();
            (
                mutsu::translate_nl_in(content),
                filtered_args[0].clone(),
                rest,
            )
        } else {
            let mut buf = String::new();
            io::stdin().read_to_string(&mut buf).unwrap_or_else(|err| {
                eprintln!("Failed to read stdin: {}", err);
                std::process::exit(1);
            });
            (
                mutsu::translate_nl_in(buf),
                "<stdin>".to_string(),
                Vec::new(),
            )
        };

    // Each line is a fresh copy the code may change (`-pe '.=uc'`), as in
    // rakudo: the lines `lines()` yields are immutable.
    let input = if auto_print {
        format!("for lines() -> $_ is copy {{ {};\n.say;\n}}", input)
    } else if auto_loop {
        format!("for lines() -> $_ is copy {{ {};\n}}", input)
    } else {
        input
    };

    // `-M'Module args'` (and a bare `-MModule`) is `use Module args;` in the
    // program's own unit (so the module's `EXPORT` addresses it through `$*CU`,
    // and what it does to a dynamic variable such as `$*ARGFILES` survives into
    // the program): written on the program's first line, which keeps every line
    // number, after a leading language-version pragma if there is one.
    let (with_args, preload_modules): (Vec<String>, Vec<String>) = (preload_modules, Vec::new());
    let input = if with_args.is_empty() {
        input
    } else {
        let uses: String = with_args.iter().map(|m| format!(" use {m};")).collect();
        // After a leading `use v6.x;`, which must stay the first statement.
        let at = mutsu::leading_version_pragma_end(&input);
        format!("{}{uses} {}", &input[..at], &input[at..])
    };

    if dump_ast {
        match mutsu::dump_ast(&input) {
            Ok(ast) => println!("{}", ast),
            Err(err) => {
                print_error("Parse error", &err, Some(&input), Some(&program_name));
                std::process::exit(1);
            }
        }
        return;
    }

    if dump_rakuast_json {
        match mutsu::dump_rakuast_json(&input) {
            Ok(json) => println!("{}", json),
            Err(err) => {
                print_error("Parse error", &err, Some(&input), Some(&program_name));
                std::process::exit(1);
            }
        }
        return;
    }

    if dump_bytecode {
        match mutsu::dump_bytecode(&input, Some(&program_name)) {
            Ok(listing) => println!("{}", listing),
            Err(err) => {
                print_error("Parse error", &err, Some(&input), Some(&program_name));
                std::process::exit(1);
            }
        }
        return;
    }

    if doc_mode {
        match mutsu::doc_mode::run_doc_mode(&input) {
            Ok(result) => {
                print!("{}", result.output);
                if result.status != 0 {
                    std::process::exit(result.status as i32);
                }
                return;
            }
            Err(err) => {
                print_error("Runtime error", &err, Some(&input), Some(&program_name));
                std::process::exit(1);
            }
        }
    }

    let mut interpreter = Interpreter::for_entry(mutsu::Entry::Program);
    if no_precomp {
        interpreter.set_precomp_enabled(false);
    }
    let e_source = (program_name == "-e").then_some(input.as_str());
    interpreter.set_compiling_options(e_source, &lib_paths[..cli_include_count], &preload_modules);
    // `-I` and `MUTSULIB` repositories head `$*REPO`'s chain in search order,
    // as Rakudo's `-I` and `RAKULIB` do, so `$*REPO.repo-chain` reports them
    // (a test forwards `$*REPO.repo-chain.map(*.path-spec)` to a child `-I`).
    for path in lib_paths.iter().rev() {
        interpreter.chain_repo_in_front(&Interpreter::strip_file_repo_spec(path.clone()));
    }
    for path in lib_paths {
        interpreter.add_lib_path(path);
    }
    for module in preload_modules {
        if let Err(err) = interpreter.use_module(&module) {
            print_error("Runtime error", &err, Some(&input), Some(&program_name));
            std::process::exit(1);
        }
    }
    interpreter.set_program_path(&program_name);
    if !script_args.is_empty() {
        interpreter.set_args(script_args.into_iter().map(Value::str).collect());
    }
    {
        // Report an uncaught mainline exception before the END phasers run
        // (rakudo's order); `run` calls this ahead of `finish()`.
        let (input, program_name) = (input.clone(), program_name.clone());
        interpreter.set_uncaught_reporter(Box::new(move |interp, err| {
            report_uncaught(interp, err, &input, &program_name);
        }));
    }
    let outcome = if compile_only {
        interpreter.run_compile_only(&input)
    } else {
        interpreter.run(&input)
    };
    if compile_only && outcome.is_ok() && !interpreter.exit_requested() {
        // Rakudo's `-c`: the compile-time phase ran and nothing else did.
        println!("Syntax OK");
        interpreter.flush_all_handles();
        mutsu::native_exit_gate::exit_process(0);
    }
    match outcome {
        Ok(_output) => {
            // A `Thread` created without `:app_lifetime` keeps the process
            // alive until it finishes (`Type/Thread.rakudoc`), so the mainline
            // running out of statements is not the end of the program. Only on
            // the normal-completion path: rakudo's `exit` (and an uncaught
            // exception, handled in the Err arm below) terminates immediately.
            if !interpreter.exit_requested() {
                interpreter.join_outstanding_threads();
            }
            interpreter.settle_threads_at_exit();
            // Output is written directly to stdout during execution.
            // Subtest-indented output is also flushed here.
            interpreter.flush_all_handles();
            interpreter.flush_stderr_buffer();
            mutsu::dump_vm_stats();
            let code = interpreter.exit_code();
            // Always call process::exit to terminate any lingering background
            // threads (e.g. TCP accept loops for IO::Socket::Async listeners).
            mutsu::native_exit_gate::exit_process(code as i32);
        }
        Err(err) => {
            if !interpreter.uncaught_reported() {
                report_uncaught(&mut interpreter, &err, &input, &program_name);
            }
            interpreter.settle_threads_at_exit();
            interpreter.flush_all_handles();
            interpreter.flush_stderr_buffer();
            mutsu::dump_vm_stats();
            let code = interpreter.exit_code();
            mutsu::native_exit_gate::exit_process(if code != 0 { code as i32 } else { 1 });
        }
    }
}
