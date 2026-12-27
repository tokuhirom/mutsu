//! Runs a long-lived `mutsu` from 2 MiB pages (ADR-24071).
//!
//! Programs that spread their time over many modules wait on address
//! translation for code. The process's first thread copies the first [`TEXT_BYTES`] of the
//! executable's code into anonymous memory backed by huge pages, and moves the
//! copy over the original addresses with one `mremap`. It does so
//! [`START_DELAY`] after start, so a short program does not pay for it.
//!
//! Only the `mutsu` binary does this: the code of a program that embeds the
//! library is not ours to replace. `MUTSU_HUGE_TEXT=off` turns it off.

use std::path::{Component, Path};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

const HUGE_PAGE: usize = 2 << 20;

/// How much of the code moves: most of the gain of moving all of it, for half
/// of the memory (ADR-24071 D2).
const TEXT_BYTES: usize = 32 << 20;

/// A program that ends before this keeps its file pages.
const START_DELAY: Duration = Duration::from_millis(300);

/// Below this much available memory the pages stay shared with the file. It
/// also keeps the kernel's own allocations inside `mremap` from failing after
/// the old mapping is gone (ADR-24071 D4).
const MIN_AVAILABLE: u64 = 2 << 30;

/// Wakes the thread that waits in [`wait_and_move`] when the program is over,
/// also when it is over because of a panic.
pub(crate) struct ProgramEnd {
    waiter: std::thread::Thread,
    over: Arc<AtomicBool>,
}

impl ProgramEnd {
    /// For a program whose end the calling thread will wait for.
    pub(crate) fn new() -> Self {
        Self {
            waiter: std::thread::current(),
            over: Arc::default(),
        }
    }

    pub(crate) fn flag(&self) -> Arc<AtomicBool> {
        self.over.clone()
    }
}

impl Drop for ProgramEnd {
    fn drop(&mut self) {
        self.over.store(true, Ordering::Release);
        self.waiter.unpark();
    }
}

/// Wait for [`START_DELAY`] and move the code, unless the program is `over`
/// before that or the move is turned off. For the process's first thread, which
/// has nothing to do while the interpreter runs on another one: a thread of its
/// own cost every short program its creation (#19197).
// Cost: O(1) for a program that ends within `START_DELAY`.
pub(crate) fn wait_and_move(over: &AtomicBool) {
    let off =
        std::env::var("MUTSU_HUGE_TEXT").is_ok_and(|v| v == "0" || v.eq_ignore_ascii_case("off"));
    if off {
        return;
    }
    let start = Instant::now();
    while let Some(left) = START_DELAY.checked_sub(start.elapsed()) {
        if over.load(Ordering::Acquire) {
            return;
        }
        std::thread::park_timeout(left);
    }
    let _blocked = BlockedSignals::new();
    if system_allows()
        && let Some((start, len)) = text_range()
    {
        move_to_huge_pages(start, len);
    }
}

/// Whether the machine is one where the move helps and cannot fail half-way.
// Cost: O(d) small file reads, d = depth of the process's cgroup.
fn system_allows() -> bool {
    let thp = read(Path::new("/sys/kernel/mm/transparent_hugepage/enabled"));
    let overcommit = read(Path::new("/proc/sys/vm/overcommit_memory"));
    thp.is_some_and(|v| !v.contains("[never]"))
        // Strict accounting can refuse the move after the unmap.
        && overcommit.is_some_and(|v| v.trim() != "2")
        && !merges_memory()
        && enough_memory()
}

fn read(path: &Path) -> Option<String> {
    std::fs::read_to_string(path).ok()
}

fn enough_memory() -> bool {
    available_memory(read).is_some_and(|bytes| bytes >= MIN_AVAILABLE)
}

/// The smaller of the host's `MemAvailable` and what is left under each memory
/// limit from the process's cgroup up to the visible root. `None` when the host
/// does not say.
// Cost: O(d) small file reads, d = depth of the process's cgroup.
fn available_memory(read: impl Fn(&Path) -> Option<String>) -> Option<u64> {
    let meminfo = read(Path::new("/proc/meminfo"))?;
    let kib: u64 = meminfo
        .lines()
        .find_map(|line| line.strip_prefix("MemAvailable:"))?
        .trim()
        .strip_suffix("kB")?
        .trim()
        .parse()
        .ok()?;
    let mut available = kib * 1024;
    for line in read(Path::new("/proc/self/cgroup"))
        .unwrap_or_default()
        .lines()
    {
        // `id:controllers:path`; version 2 has one line, with no controllers.
        let mut fields = line.splitn(3, ':');
        let (Some(_), Some(controllers), Some(group)) =
            (fields.next(), fields.next(), fields.next())
        else {
            continue;
        };
        let (root, limit_file, usage_file) = if controllers.is_empty() {
            ("/sys/fs/cgroup", "memory.max", "memory.current")
        } else if controllers.split(',').any(|c| c == "memory") {
            (
                "/sys/fs/cgroup/memory",
                "memory.limit_in_bytes",
                "memory.usage_in_bytes",
            )
        } else {
            continue;
        };
        // A path above the visible root starts with `..`: only the root is left.
        let inside = !Path::new(group)
            .components()
            .any(|c| c == Component::ParentDir);
        let group = if inside {
            group.trim_start_matches('/')
        } else {
            ""
        };
        let leaf = Path::new(root).join(group);
        for dir in leaf.ancestors().take_while(|dir| dir.starts_with(root)) {
            let number = |file: &str| read(&dir.join(file))?.trim().parse::<u64>().ok();
            // No limit reads as `max`, or a number beyond any memory.
            if let (Some(limit), Some(usage)) = (number(limit_file), number(usage_file)) {
                available = available.min(limit.saturating_sub(usage));
            }
        }
    }
    Some(available)
}

/// This thread's signals, blocked until the value is dropped: one could
/// interrupt `mremap` between the unmap and the move.
struct BlockedSignals {
    before: libc::sigset_t,
}

impl BlockedSignals {
    // Cost: O(1).
    fn new() -> Self {
        // SAFETY: `all` is initialized by `sigfillset` before it is read, and
        // `before` by `pthread_sigmask`, which cannot fail with a valid `how`.
        // The mask changes for this thread only.
        unsafe {
            let mut all = std::mem::MaybeUninit::<libc::sigset_t>::uninit();
            let mut before = std::mem::MaybeUninit::<libc::sigset_t>::zeroed();
            libc::sigfillset(all.as_mut_ptr());
            libc::pthread_sigmask(libc::SIG_BLOCK, all.as_ptr(), before.as_mut_ptr());
            Self {
                before: before.assume_init(),
            }
        }
    }
}

impl Drop for BlockedSignals {
    fn drop(&mut self) {
        // SAFETY: `before` is the mask `new` read.
        unsafe {
            libc::pthread_sigmask(libc::SIG_SETMASK, &self.before, std::ptr::null_mut());
        }
    }
}

/// Whether the process asked for page merging (KSM), whose undoing can fail
/// inside `mremap`.
// Cost: O(1).
fn merges_memory() -> bool {
    const PR_GET_MEMORY_MERGE: libc::c_int = 68;
    let unused: libc::c_ulong = 0;
    // SAFETY: a query that takes no pointer. A kernel that does not know it
    // answers -1.
    unsafe { libc::prctl(PR_GET_MEMORY_MERGE, unused, unused, unused, unused) > 0 }
}

/// The whole 2 MiB pages within the first `TEXT_BYTES` of the main program's
/// code, as they are placed in this run.
// Cost: O(s), s = segments of the main program.
fn text_range() -> Option<(usize, usize)> {
    unsafe extern "C" fn first_object(
        info: *mut libc::dl_phdr_info,
        _size: libc::size_t,
        out: *mut libc::c_void,
    ) -> libc::c_int {
        // SAFETY: the loader passes a valid `info` whose `dlpi_phdr` holds
        // `dlpi_phnum` headers, and `out` is the `Option` passed below.
        let (info, out) = unsafe { (&*info, &mut *out.cast::<Option<(usize, usize)>>()) };
        if info.dlpi_phdr.is_null() {
            return 1;
        }
        // SAFETY: as above.
        let headers =
            unsafe { std::slice::from_raw_parts(info.dlpi_phdr, usize::from(info.dlpi_phnum)) };
        *out = headers
            .iter()
            .find(|h| h.p_type == libc::PT_LOAD && h.p_flags & libc::PF_X != 0)
            .map(|h| {
                let start = info.dlpi_addr as usize + h.p_vaddr as usize;
                (start, start + h.p_memsz as usize)
            });
        // The main program comes first, and nothing else is wanted.
        1
    }
    let mut segment: Option<(usize, usize)> = None;
    // SAFETY: the callback matches the signature the loader calls, and
    // `segment` outlives the call.
    unsafe { libc::dl_iterate_phdr(Some(first_object), (&raw mut segment).cast()) };
    let (start, end) = segment?;
    whole_pages(start, end)
}

/// The part of `start..end` that whole 2 MiB pages cover, at most `TEXT_BYTES`.
// Cost: O(1).
fn whole_pages(start: usize, end: usize) -> Option<(usize, usize)> {
    let first = start.checked_next_multiple_of(HUGE_PAGE)?;
    let last = end / HUGE_PAGE * HUGE_PAGE;
    let len = last.checked_sub(first)?.min(TEXT_BYTES);
    (len > 0).then_some((first, len))
}

/// Replace `len` bytes of code at `start` by a copy on huge pages.
// Cost: O(len), once per process.
fn move_to_huge_pages(start: usize, len: usize) {
    let room = len + HUGE_PAGE;
    // SAFETY: a new anonymous mapping, at an address the kernel picks.
    let base = unsafe {
        libc::mmap(
            std::ptr::null_mut(),
            room,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_PRIVATE | libc::MAP_ANONYMOUS,
            -1,
            0,
        )
    };
    if base == libc::MAP_FAILED {
        return;
    }
    let skew = (base as usize).next_multiple_of(HUGE_PAGE) - base as usize;
    // SAFETY: `skew < HUGE_PAGE`, so `copy..copy + len` is inside the mapping
    // of `len + HUGE_PAGE` bytes, which nothing else knows of. The source is
    // `len` bytes of a loaded read-and-execute segment that nobody writes.
    let ready = unsafe {
        let copy = base.byte_add(skew);
        libc::madvise(copy, len, libc::MADV_HUGEPAGE);
        std::ptr::copy_nonoverlapping(start as *const u8, copy.cast::<u8>(), len);
        // Refused under W^X policies (SELinux, `MemoryDenyWriteExecute=`).
        libc::mprotect(copy, len, libc::PROT_READ | libc::PROT_EXEC) == 0
    };
    // Asked again: the copy itself used memory, and time has passed.
    if !ready || !enough_memory() {
        // SAFETY: the mapping made above, which nothing refers to.
        unsafe { libc::munmap(base, room) };
        return;
    }
    // SAFETY: `start..start + len` is code of this program that other threads,
    // and this one, may be running. It is replaced by the same bytes at the
    // same addresses, readable and executable as before, so every return
    // address, function pointer and unwind table stays valid. The kernel holds
    // the address-space lock from the unmap to the move: a thread that fetches
    // code in between faults, waits for the lock and finds the new page. The
    // failures that could leave the range unmapped are excluded by
    // `system_allows`, `BlockedSignals` and the check above, but for the kernel
    // running out of memory for its own records (ADR-24071 D4).
    unsafe {
        libc::mremap(
            base.byte_add(skew),
            len,
            len,
            libc::MREMAP_MAYMOVE | libc::MREMAP_FIXED,
            start as *mut libc::c_void,
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashMap;

    const GIB: u64 = 1 << 30;

    fn available(files: &[(&str, &str)]) -> Option<u64> {
        let files: HashMap<&str, &str> = files.iter().copied().collect();
        available_memory(|path| files.get(path.to_str()?).map(|s| s.to_string()))
    }

    const MEMINFO: (&str, &str) = (
        "/proc/meminfo",
        "MemTotal:       16777216 kB\nMemAvailable:    8388608 kB\n",
    );

    #[test]
    fn the_host_answers_without_a_cgroup() {
        assert_eq!(available(&[MEMINFO]), Some(8 * GIB));
        assert_eq!(available(&[]), None);
        assert_eq!(available(&[("/proc/meminfo", "MemTotal: 1 kB\n")]), None);
    }

    #[test]
    fn every_version_2_limit_up_to_the_root_counts() {
        let files = [
            MEMINFO,
            ("/proc/self/cgroup", "0::/a/b\n"),
            ("/sys/fs/cgroup/a/b/memory.max", "max\n"),
            ("/sys/fs/cgroup/a/b/memory.current", "1073741824\n"),
            ("/sys/fs/cgroup/a/memory.max", "4294967296\n"),
            ("/sys/fs/cgroup/a/memory.current", "3221225472\n"),
        ];
        assert_eq!(available(&files), Some(GIB));
    }

    #[test]
    fn a_version_1_limit_counts() {
        let files = [
            MEMINFO,
            (
                "/proc/self/cgroup",
                "3:cpu:/x\n2:cpuset,memory:/docker/id\n",
            ),
            // Not visible under the path the host uses: only the root is.
            (
                "/sys/fs/cgroup/memory/memory.limit_in_bytes",
                "3221225472\n",
            ),
            (
                "/sys/fs/cgroup/memory/memory.usage_in_bytes",
                "1073741824\n",
            ),
        ];
        assert_eq!(available(&files), Some(2 * GIB));
        // "No limit" is a number near 2^63.
        let mut unlimited = files;
        unlimited[2].1 = "9223372036854771712\n";
        assert_eq!(available(&unlimited), Some(8 * GIB));
    }

    #[test]
    fn a_group_above_the_visible_root_leaves_the_root() {
        let files = [
            MEMINFO,
            ("/proc/self/cgroup", "0::/../other\n"),
            ("/sys/fs/cgroup/memory.max", "1000\n"),
            ("/sys/fs/cgroup/memory.current", "2000\n"),
        ];
        assert_eq!(available(&files), Some(0));
    }

    #[test]
    fn only_whole_pages_move() {
        const H: usize = HUGE_PAGE;
        assert_eq!(whole_pages(H + 1, 4 * H + 5), Some((2 * H, 2 * H)));
        assert_eq!(whole_pages(H, 2 * H), Some((H, H)));
        assert_eq!(whole_pages(H + 1, 3 * H - 1), None);
        assert_eq!(whole_pages(H + 1, H + 2), None);
        assert_eq!(whole_pages(0, 1 << 30), Some((0, TEXT_BYTES)));
    }

    #[test]
    fn this_program_has_code_to_find() {
        let here = this_program_has_code_to_find as *const () as usize;
        if let Some((start, len)) = text_range() {
            assert_eq!(start % HUGE_PAGE, 0);
            assert!(start < here + (1 << 30) && here < start + len + (1 << 30));
        }
    }
}
