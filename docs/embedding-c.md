# Embedding mutsu from C

mutsu can be linked into any program that can call C: C and C++ themselves, and through
their FFIs Python (`ctypes`), Julia (`ccall`), Node, the Wolfram Language
(`ForeignFunctionLoad`) and others. The interface is `crates/mutsu-capi/include/mutsu.h`
(ADR-20336). Its comments are the reference. This page is the walkthrough.

Rust programs should use [`mutsu::embed`](../src/embed.rs) directly. The C ABI is a thin
layer over it.

## Building

```sh
cargo build -p mutsu-capi --release
```

This produces `target/release/libmutsu_capi.so` (`.dylib` on macOS, `mutsu_capi.dll` on
Windows) and the static `libmutsu_capi.a`. Copy the library and
`crates/mutsu-capi/include/mutsu.h` wherever your build looks for them. The release tarballs
do not ship them yet (ADR-20336 D9, a later slice).

```sh
cc -I crates/mutsu-capi/include host.c -L target/release -lmutsu_capi \
   -Wl,-rpath,$PWD/target/release -o host
```

The core modules (`Test`, `NativeCall`, ...) are built into the library. Other modules are
found through `MutsuConfig.lib_paths` (`-I`) and `bundle_dir`.

## A first program

```c
#include <stdio.h>
#include "mutsu.h"

int main(void) {
    if (mutsu_abi_version() != MUTSU_ABI_VERSION) return 1;

    MutsuConfig config = {0};
    config.size = sizeof config;
    config.stack_size = 64u << 20;  /* run Raku on its own 64 MiB stack */
    MutsuInterp *m = mutsu_new(&config);

    MutsuValue *v = NULL;
    mutsu_eval(m, "my @primes = (1..50).grep(*.is-prime)", NULL);
    if (mutsu_eval(m, "@primes.sum", &v) == MUTSU_OK)
        printf("%lld\n", (long long)mutsu_value_int(v));  /* 328 */
    mutsu_value_free(v);

    if (mutsu_eval(m, "die 'no'", &v) != MUTSU_OK)
        fprintf(stderr, "error: %s\n", mutsu_last_error(m));

    mutsu_free(m);
    return 0;
}
```

## What to know

- **State persists.** `mutsu_eval` runs code in the interpreter's mainline scope, as the REPL
  does, so variables, routines and classes from one call are there in the next. `mutsu_run`
  runs a whole program instead, with `MAIN`, phasers and `exit`. An `exit` ends the run, never
  your process. `mutsu_call` calls a routine that earlier code declared.
- **Values are copies you own.** Every `MutsuValue *` you receive through an `out` parameter
  is yours to `mutsu_value_free`. It stays valid after later calls and after the interpreter
  is freed.
  - Elements reached with `mutsu_value_list_at` / `_hash_value_at` belong to their parent.
  - A value with no plain form (an object, a `Range`, a `Pair`) comes back as `MUTSU_OTHER`,
    with its type name and its `.raku` (`mutsu_value_raku`).
  - Lists and hashes you build with `mutsu_value_new_list` / `_new_hash` take ownership of
    their elements.
- **Errors are values, not crashes.** A status of `MUTSU_ERROR` means the Raku code failed to
  compile or threw. `mutsu_last_error*` describe it until your next call.
  - `MUTSU_FATAL` means a bad argument (NULL, invalid UTF-8) or a panic inside mutsu.
  - Panics never unwind into your program. After one, that interpreter refuses further calls,
    and you should free it.
- **Output.** By default each call collects what the program printed, for
  `mutsu_last_stdout` / `mutsu_last_stderr`. Use `mutsu_set_output` to receive it as it is
  written instead. The function is called on your thread, during your call, even when the
  interpreter has its own stack thread. `mutsu_set_input` gives the program a `$*IN`.
- **Threads.** Use one interpreter from one thread at a time. You may move it between threads,
  and you may run several interpreters at once.
  - With `MutsuConfig.stack_size` set, mutsu runs your interpreter's Raku code on a thread
    with that stack. Deep recursion then ends in a catchable error, not a crash. Set it unless
    you know your own stack is large.
- **Compatibility.** `MutsuConfig` begins with its own `size`, so a program built against an
  older header keeps working with a newer library. `MUTSU_ABI_VERSION` changes only when the
  ABI changes incompatibly. Compare it with `mutsu_abi_version()` when you load the library.
