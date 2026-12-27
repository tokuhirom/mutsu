# ADR-24071: Long-running programs run their code from 2 MiB pages

- **Status**: Accepted (2026-12-25, tokuhirom)
- **Timing**: approved to go into `main` after the `release/v2.1.0` branch was cut; on 2026-12-26 tokuhirom moved it ahead of the cut, so 2.1.0 has it.
- **Issue**: [#24071](https://github.com/tokuhirom/mutsu/issues/24071)
- **Related**: [ADR-22730](22730-code-layout-for-module-style-workloads.md) (its D4 left huge pages
  out of scope until D3, BOLT, had a result; D3 could not be measured on the machines we have)

## 1. Context

Programs that spread their time over many modules lose to rakupp on time per instruction, not on
instruction count (#23053). In `Math::NIntegrate`, `eval` costs 10 us when called in a loop and
40 us right after `transform`. callgrind counts 87k instructions for the first and 61k for the
second, so the extra time is waiting, and simulated L1i misses are similar too. Resolver caches,
registry generations and shared cells were each ruled out.

A preload library that moves the executable's text onto 2 MiB pages separates the page size from
the copy. On a non-PGO build, 1D-integrals takes 5.55 s, and 4.83 s with 2 MiB pages. In a
harness inside the module, the same copy on 4 KiB pages gains nothing. So address translation
for code (iTLB misses and page walks) is a real part of the wait. The VM has no hardware counters,
so this is inferred from the experiment and not read from a counter.

PGO binary (12-22 build), 4-core Xeon VM, wall time in ms, runs interleaved, all 66 MiB moved
0.3 s after start:

| program | 4 KiB pages | 2 MiB pages |
| --- | --- | --- |
| 1D-integrals | 5176, 5182, 5264 | 4809, 4674, 4750 |
| File-imports | 1115, 1176, 1114 | 1081, 1053, 1059 |
| Quantile | 4314, 4231, 4279 | 4164, 4066, 4090 |
| nD-integrals | 879, 774, 819 | 764, 797, 927 (noise) |
| Grid 50x50, Armenian, Trie 5k | | no difference beyond noise |
| `-e 1` | 6 | 6 |

Moving only the first part of the text, 1D-integrals, three rounds (one 16 MiB run of 7174 ms, an
outlier, left out):

| moved | 0 | 8 MiB | 16 MiB | 32 MiB | 66 MiB |
| --- | --- | --- | --- | --- | --- |
| mean ms | 5265 | 5101 | 5024 | 4773 | 4704 |

## 2. Decision

### D1. Move the text once, from a helper thread, 0.3 s after start

(Amended on 2026-12-27, #19197: the interpreter now runs on the process's first thread, so there is
no idle thread to wait on. The helper starts at the first slow step, a native compilation or a cycle
collection, that ends later than 30 ms after start (`mutsu_core::long_run`), and sleeps for the rest
of the 0.3 s. A program shorter than that starts no thread. Memory: a program that never takes such
a step, for example one that only sleeps or waits for input, no longer pays the 32 MiB of section 3,
and does not gain either. A program that spreads its time over many modules, the case this ADR is
for, compiles and collects all the time.)

A detached OS thread sleeps 300 ms, then:

1. maps an anonymous region aligned to 2 MiB, asks for huge pages (`MADV_HUGEPAGE`), and copies
   the 2 MiB-aligned part of the main program's executable segment into it (16 ms for 66 MiB);
2. makes the copy read and execute only;
3. moves it over the original addresses with one `mremap(MREMAP_MAYMOVE | MREMAP_FIXED)` (1.7 ms).

The range is cut to whole 2 MiB pages of the *running* addresses: its start is the segment's start
rounded up, its end the segment's end rounded down. Position-independent executables load at a
random 4 KiB page, so the offset within a 2 MiB page differs from run to run, but nothing has to
line up with the file. The new pages are anonymous copies of bytes, not mappings of the file, so no
linker option is needed. Up to 2 MiB at each end stays on 4 KiB pages. If less than one whole
2 MiB page is left, there is nothing to move.

#### Why other threads may run in the range meanwhile

- The bytes and the addresses are the same before and after. Return addresses, function pointers
  and unwind tables stay valid, and an instruction already decoded from the old page is the
  instruction in the new one.
- `mremap` holds the process's mapping lock for writing from before the old range is unmapped until
  the new one is in place. A thread that fetches code in between takes a page fault, waits for that
  lock, and then finds the new page. It never sees the gap. (Read in Linux 6.18 `mm/mremap.c`:
  `do_mremap` to `move_vma`; the lock is only dropped early for a shrink. 5.10 has the same shape.)
- The helper's own code, and the return address it goes back to after the call, may lie inside the
  range. The same argument covers them: the call returns after the new pages are in place. The
  kernel does the replacing, so no user code has to stay reachable while the range is unmapped.
- No page is writable and executable at once.

The experiment ran four threads that call builtins and throw exceptions across the move, 40 times
with different delays: 40 correct results.

A program that ends within 0.3 s pays for starting one thread and nothing else. Doing the move at
startup instead costs 35 ms on each run, which rules it out.

### D2. Move the first 32 MiB

32 MiB gives most of the gain for half of the memory. The size is one constant. The implementation
measures 16, 32 and all again on a current PGO build and keeps the smallest size within 1% of the
best, because PGO decides which functions come first.

Measured with the implementation (PGO build of 2026-12-25, 7 or 6 interleaved runs, median wall
seconds, peak memory in MB):

| program | off | 16 MiB | 32 MiB | all (72 MiB) |
| --- | --- | --- | --- | --- |
| 1D-integrals | 3.678 (160) | 3.490 (161) | 3.432 (161) | 3.429 (190) |
| File-imports | 0.965 (114) | 0.888 (130) | 0.887 (147) | 0.886 (192) |
| Quantile | 3.391 (246) | 3.207 (248) | 3.202 (248) | 3.209 (271) |
| nD-integrals | 0.814 (126) | 0.814 (127) | 0.804 (143) | 0.811 (191) |
| `1` | 0.003 (37) | 0.003 (37) | 0.003 (37) | 0.003 (37) |

16 MiB is 1.8% behind the best on 1D-integrals, so the size stays at 32 MiB.

### D3. When it does nothing

- Not Linux on x86_64 (aarch64 can follow once it is measured there), or a wasm or library build:
  only the `mutsu` binary's `main` asks for the move, because a host program's text is not ours.
- `/sys/kernel/mm/transparent_hugepage/enabled` is `never`: small pages would cost memory for
  nothing.
- Less than 2 GiB of memory is available: the smaller of `MemAvailable` and what is left under every
  cgroup limit from the process's own cgroup up to the visible root (v2 `memory.max` and
  `memory.current`, v1 `memory.limit_in_bytes` and `memory.usage_in_bytes`). `MemAvailable` alone is
  the host's value inside a container. A limit set above the visible root cannot be seen.
- `/proc/sys/vm/overcommit_memory` is `2` (see D4).
- `MUTSU_HUGE_TEXT=off`.
- Mapping the copy or making it executable fails. SELinux without `execmem`, systemd's
  `MemoryDenyWriteExecute=` and `prctl(PR_SET_MDWE)` refuse the `mprotect` that turns the written
  copy into code. That is step 2, before the text is touched: the copy is unmapped and the program
  goes on with its old pages. Checked with `PR_SET_MDWE`: `mprotect` returns `EACCES`, and the
  program finishes normally.

### D4. When the last step fails

`mremap` with `MREMAP_FIXED` unmaps the target before it moves the copy there. A failure in between
leaves a hole where the code was, and the process crashes. It cannot be repaired from user space:
another thread may fetch from the hole first. What can fail, from the 6.18 source:

| cause | when | handling |
| --- | --- | --- |
| bad arguments, overlap, sealed copy, too many mappings, a kill while waiting for the lock | before the unmap | the call fails, the old text is intact |
| splitting the old mapping (`do_munmap` itself fails) | before anything is unmapped | same |
| strict overcommit accounting (`vrm_calc_charge`) | after | excluded: D3 skips when `overcommit_memory` is `2` |
| KSM un-merging interrupted by a signal (only with `PR_SET_MEMORY_MERGE`) | after | excluded: the helper blocks all signals, and skips when `prctl(PR_GET_MEMORY_MERGE)` is on |
| the kernel cannot allocate its own small objects: the mapping record, page-table pages | after | **remains** |

The remaining case needs a few pages at the moment of the call. Such small kernel allocations
reclaim memory and invoke the OOM killer before they fail, so they fail in practice only when the
process is already being killed, or when a cgroup has reached its limit and the OOM killer is
switched off or finds nothing to kill. The 2 GiB condition, checked again right before the call,
keeps us far from that. What is left is a limit hidden above the visible root, or a neighbour that
uses up 2 GiB between the check and the call. A process in that state is about to be killed anyway,
but the risk is not zero, and accepting it is part of accepting this ADR.

When the call does fail, no message can be promised, because the code that would print it may be
in the hole.

## 3. Consequences

- **Memory.** A process that runs longer than 0.3 s has up to 32 MiB more resident memory, private
  to it. This is the main cost. A parent that starts many mutsu children pays it once per child
  that lives longer than 0.3 s: 100 of them take 3.2 GiB that they shared before. The 2 GiB condition
  bounds this: once the children have used the memory up to that point, later ones keep the shared
  pages. A machine or container with less than 2 GiB free never pays, and never gains.
- **Tools.** `perf record` started with the program still names the functions (checked: 96% of the
  samples resolve to the binary, as before). A profiler attached after the move sees anonymous
  memory and loses the names; `MUTSU_HUGE_TEXT=off` is for that case and for gdb.
- **`fork`.** A child inherits the mapping copy-on-write. Nobody writes to it.
- **Unsafe code.** One small module with four system calls. It needs a `// SAFETY:` argument for
  replacing the mapping of code that is running (D1, D4).
- The time that remains on 1D-integrals is not explained by this. The specializing tier's work
  goes on independently.

## 4. Alternatives

- **`madvise` on the file mapping, no copy.** Shares the pages between processes. It needs a kernel
  built with `CONFIG_READ_ONLY_THP_FOR_FS`; the VM's 6.18 kernel is not.
- **Remap at startup.** Costs 35 ms per run (6 ms becomes about 40).
- **BOLT (ADR-22730 D3).** Attacks the same waits by packing hot code. Still open, needs a machine
  with 32 GB. The two combine: packed code needs fewer huge pages.
- **`mmap` a huge-page `memfd` over the text.** Shares the copy between threads only, like this one,
  and depends on the separate shmem huge-page settings. Not tried.
- **Do nothing.** Leaves 4 to 9% on three of the benchmarks that lose to rakupp.

## 5. Checks

- A test runs a program for more than 0.3 s with threads calling into many builtins and throwing
  exceptions across the move, and compares its output with `MUTSU_HUGE_TEXT=off`.
- A test forbids W-to-X with `prctl(PR_SET_MDWE)` and checks that the program runs on.
- A test covers the cgroup and `MemAvailable` arithmetic on fixture files, v1 and v2.
- A test reads `/proc/self/smaps` after the move and skips when huge pages are not available.
- The Anton programs and the startup time are measured again with a current PGO build, interleaved,
  with peak memory in the same table.
