//! Run Raku from Rust through `mutsu::embed` (ADR-22524 D9).
//!
//! `cargo run --example embed -- 'say 6 * 7'`

use mutsu::embed::{Raku, RakuValue};

fn main() {
    let source = std::env::args()
        .nth(1)
        .unwrap_or_else(|| "sub greet($who) { \"hello, $who\" }; say greet('world')".into());
    let mut raku = Raku::builder().build();
    match raku.run(&source) {
        Ok(out) => {
            print!("{}", out.stdout);
            eprint!("{}", out.stderr);
            if let Ok(RakuValue::Str(s)) = raku.call("greet", &[RakuValue::Str("Rust".into())]) {
                println!("{s}");
            }
            std::process::exit(out.exit_code);
        }
        Err(err) => {
            eprintln!(
                "{} error: {err}",
                if err.kind() == mutsu::embed::ErrorKind::Compile {
                    "compile"
                } else {
                    "runtime"
                }
            );
            std::process::exit(1);
        }
    }
}
