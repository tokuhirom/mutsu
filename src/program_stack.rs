//! The stack a program's interpreter runs on.
//!
//! mutsu runs a Raku call as a Rust call, so a program needs far more stack
//! than the 8 MiB the process starts with. The `mutsu` binary switches its
//! first thread to a mapping of its own instead of starting a second thread
//! for it: a thread costs its creation, a second set of thread-local storage
//! and a second allocator arena, about a tenth of the time of `say "hello"`
//! (#19197).

pub use crate::native_stack::LOGICAL_STACK_BYTES;

/// Run `program` with [`LOGICAL_STACK_BYTES`] of stack, the depth a `start`
/// worker may reach as well (ADR-17392), and with the deep-recursion guard
/// (ADR-0100) armed for it. An inaccessible page lies below the stack.
///
/// A build without the `native` feature, not for Unix, or for Miri (where `psm`
/// has no switch) runs `program` on a thread that has a stack of that size.
// Cost: O(1) plus `program`; maps one stack, whose pages are taken on use.
pub fn run(program: impl FnOnce() + Send + 'static) {
    #[cfg(all(feature = "native", unix, not(miri)))]
    switched::run(|| {
        crate::crash_report::note_program_stack(LOGICAL_STACK_BYTES);
        crate::arm_stack_guard(LOGICAL_STACK_BYTES);
        program();
    });
    #[cfg(not(all(feature = "native", unix, not(miri))))]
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

#[cfg(all(feature = "native", unix, not(miri)))]
mod switched {
    use super::LOGICAL_STACK_BYTES;
    use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};

    /// A stack with an inaccessible page below it, unmapped on drop.
    struct Mapping {
        base: *mut libc::c_void,
        guard: usize,
    }

    impl Mapping {
        // Cost: O(1).
        fn new() -> std::io::Result<Self> {
            // SAFETY: a query without pointers.
            let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
            let guard = usize::try_from(page).map_err(std::io::Error::other)?;
            // SAFETY: a new anonymous mapping, at an address the kernel picks.
            let base = unsafe {
                libc::mmap(
                    std::ptr::null_mut(),
                    guard + LOGICAL_STACK_BYTES,
                    libc::PROT_NONE,
                    libc::MAP_PRIVATE | libc::MAP_ANON,
                    -1,
                    0,
                )
            };
            if base == libc::MAP_FAILED {
                return Err(std::io::Error::last_os_error());
            }
            let mapping = Mapping { base, guard };
            // SAFETY: all of the mapping made above but its first page.
            let opened = unsafe {
                libc::mprotect(
                    mapping.bottom().cast(),
                    LOGICAL_STACK_BYTES,
                    libc::PROT_READ | libc::PROT_WRITE,
                )
            };
            if opened != 0 {
                return Err(std::io::Error::last_os_error());
            }
            Ok(mapping)
        }

        /// The lowest usable address.
        fn bottom(&self) -> *mut u8 {
            self.base.cast::<u8>().wrapping_add(self.guard)
        }
    }

    impl Drop for Mapping {
        fn drop(&mut self) {
            // SAFETY: the mapping `new` made; nothing runs on it any more.
            unsafe { libc::munmap(self.base, self.guard + LOGICAL_STACK_BYTES) };
        }
    }

    // Cost: O(1) plus `program`.
    pub(super) fn run(program: impl FnOnce()) {
        let stack = match Mapping::new() {
            Ok(stack) => stack,
            Err(err) => {
                eprintln!("mutsu: cannot map the program's stack: {err}");
                std::process::exit(1);
            }
        };
        // SAFETY: `bottom` starts `LOGICAL_STACK_BYTES` of readable and
        // writable memory that nothing else uses and that outlives the call.
        // It is page-aligned, and its size a multiple of any page size. The
        // closure does not unwind out of the switched stack: a panic is caught
        // on it and raised again on the old one.
        let result = unsafe {
            psm::on_stack(stack.bottom(), LOGICAL_STACK_BYTES, || {
                catch_unwind(AssertUnwindSafe(program))
            })
        };
        drop(stack);
        if let Err(payload) = result {
            resume_unwind(payload);
        }
    }
}
