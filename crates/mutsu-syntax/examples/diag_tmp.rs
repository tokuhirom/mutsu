const STACK: usize = 256 * 1024 * 1024;
fn main() {
    let path = std::env::args().nth(1).unwrap();
    let source = std::fs::read_to_string(&path).unwrap();
    let out = std::thread::Builder::new()
        .stack_size(STACK)
        .spawn(move || {
            mutsu_syntax::arm_stack_guard(STACK);
            let parsed = mutsu_syntax::parse(&source, &mutsu_syntax::ParseOptions::default());
            parsed.diagnostics.iter().map(|d| format!("{:?}", d)).collect::<Vec<_>>().join(" | ")
        })
        .unwrap()
        .join()
        .unwrap();
    println!("{out}");
}
