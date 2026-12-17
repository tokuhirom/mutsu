//! Parse a Raku file and print its RakuAST tree as JSON, linking only the
//! parser crate (ADR-21905 Amendment 1).
//!
//! ```text
//! cargo run -p mutsu-syntax --example rakuast_json -- FILE
//! ```

const STACK: usize = 256 * 1024 * 1024;

fn main() -> std::process::ExitCode {
    let Some(path) = std::env::args().nth(1) else {
        eprintln!("usage: rakuast_json FILE");
        return std::process::ExitCode::FAILURE;
    };
    let source = match std::fs::read_to_string(&path) {
        Ok(source) => source,
        Err(e) => {
            eprintln!("rakuast_json: {path}: {e}");
            return std::process::ExitCode::FAILURE;
        }
    };
    // Parse on a thread with a large stack, its guard armed, and a panic
    // caught: the parser is neither stack- nor panic-safe on every input.
    let parsed = std::thread::Builder::new()
        .stack_size(STACK)
        .spawn(move || {
            mutsu_syntax::arm_stack_guard(STACK);
            std::panic::catch_unwind(|| {
                mutsu_syntax::parse(&source, &mutsu_syntax::ParseOptions::default()).to_json()
            })
        })
        .map(|thread| thread.join());
    match parsed {
        Ok(Ok(Ok(json))) => {
            println!("{json}");
            std::process::ExitCode::SUCCESS
        }
        _ => {
            eprintln!("rakuast_json: the parser failed on {path}");
            std::process::ExitCode::FAILURE
        }
    }
}
