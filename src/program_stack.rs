//! The stack a program's interpreter runs on.
//!
//! mutsu runs a Raku call as a Rust call, so a program needs far more stack
//! than the 8 MiB the process starts with. The `mutsu` binary switches its
//! first thread to a mapping of its own instead of starting a second thread
//! for it: a thread costs its creation, a second set of thread-local storage
//! and a second allocator arena, a quarter of the time of `say "hello"`
//! (#19197).

pub use crate::native_stack::LOGICAL_STACK_BYTES;

/// Run `program` with [`LOGICAL_STACK_BYTES`] of stack, the depth a `start`
/// worker may reach as well (ADR-17392), and with the deep-recursion guard
/// (ADR-0100) armed for it. An inaccessible page lies below the stack.
///
/// The build without the `native` feature cannot switch stacks and runs
/// `program` on a thread that has one of that size.
// Cost: O(1) plus `program`; maps one stack, whose pages are taken on use.
pub fn run(program: impl FnOnce() + Send + 'static) {
    #[cfg(all(feature = "native", not(target_arch = "wasm32")))]
    stacker::grow(LOGICAL_STACK_BYTES, || {
        crate::crash_report::note_program_stack(LOGICAL_STACK_BYTES);
        crate::arm_stack_guard(LOGICAL_STACK_BYTES);
        program();
    });
    #[cfg(not(all(feature = "native", not(target_arch = "wasm32"))))]
    {
        let thread = std::thread::Builder::new()
            .name("mutsu-main".to_string())
            .stack_size(LOGICAL_STACK_BYTES)
            .spawn(|| {
                crate::arm_stack_guard(LOGICAL_STACK_BYTES);
                program();
            });
        let thread = match thread {
            Ok(thread) => thread,
            Err(err) => {
                eprintln!("mutsu: cannot start the program's thread: {err}");
                std::process::exit(1);
            }
        };
        if let Err(payload) = thread.join() {
            std::panic::resume_unwind(payload);
        }
    }
}
