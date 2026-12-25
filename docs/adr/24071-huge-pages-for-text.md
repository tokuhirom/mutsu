# ADR-24071: Long-running programs run their code from 2 MiB pages

- **Status**: Proposed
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

A detached OS thread sleeps 300 ms, then:

1. maps an anonymous region aligned to 2 MiB, asks for huge pages (`MADV_HUGEPAGE`), and copies
   the 2 MiB-aligned part of the main program's executable segment into it (16 ms for 66 MiB);
2. makes the copy read and execute only;
3. moves it over the original addresses with one `mremap(MREMAP_MAYMOVE | MREMAP_FIXED)` (1.7 ms).

The bytes and the addresses are the same before and after, so return addresses, function pointers
and unwind tables stay valid. The kernel replaces the mapping under its address-space lock: a
thread that fetches code meanwhile waits in its page fault and then finds the new page. There is
no moment at which the range is unmapped, and no page is writable and executable at once.

A program that ends within 0.3 s pays for starting one thread and nothing else. Doing the move at
startup instead costs 35 ms on each run, which rules it out.

### D2. Move the first 32 MiB

32 MiB gives most of the gain for half of the memory. The size is one constant. The implementation
measures 16, 32 and all again on a current PGO build and keeps the smallest size within 1% of the
best, because PGO decides which functions come first.

### D3. When it does nothing

- not Linux on x86_64 (aarch64 can follow once it is measured there), or a wasm or library build:
  only the `mutsu` binary's `main` starts the thread, because a host program's text is not ours;
- `/sys/kernel/mm/transparent_hugepage/enabled` is `never`: small pages would cost memory for
  nothing;
- available memory (`MemAvailable`, and the cgroup limit when there is one) is under 512 MiB;
- `MUTSU_HUGE_TEXT=off`;
- any call fails, for example under a policy that forbids executable anonymous memory. The copy is
  unmapped and the program goes on with the pages it had. A failed `mremap` needs care: the
  implementation has to establish from the kernel's documentation and source which failures can
  come after the old mapping is gone, and rule them out before the call.

## 3. Consequences

- **Memory.** A process that runs longer than 0.3 s has up to 32 MiB more resident memory, private
  to it. Many mutsu processes side by side no longer share that part of the text. This is the main
  cost.
- **Tools.** `perf record` started with the program still names the functions (checked: 96% of the
  samples resolve to the binary, as before). A profiler attached after the move sees anonymous
  memory and loses the names; `MUTSU_HUGE_TEXT=off` is for that case and for gdb.
- **`fork`.** A child inherits the mapping copy-on-write. Nobody writes to it.
- **Unsafe code.** One small module with four system calls. It needs a `// SAFETY:` argument for
  replacing the mapping of code that is running.
- The time that remains on 1D-integrals is not explained by this. The specializing tier's work
  goes on independently.

## 4. Alternatives

- **`madvise` on the file mapping, no copy.** Shares the pages between processes. It needs a kernel
  built with `CONFIG_READ_ONLY_THP_FOR_FS`; the VM's 6.18 kernel is not.
- **Remap at startup.** Costs 35 ms per run (6 ms becomes about 40).
- **BOLT (ADR-22730 D3).** Attacks the same waits by packing hot code. Still open, needs a machine
  with 32 GB. The two combine: packed code needs fewer huge pages.
- **Do nothing.** Leaves 4 to 9% on three of the benchmarks that lose to rakupp.

## 5. Checks

- A test runs a program for more than 0.3 s with threads calling into many builtins and throwing
  exceptions across the move, and compares its output with `MUTSU_HUGE_TEXT=off`.
- A test reads `/proc/self/smaps` after the move and skips when huge pages are not available.
- The Anton programs and the startup time are measured again with a current PGO build, interleaved,
  with peak memory in the same table.
