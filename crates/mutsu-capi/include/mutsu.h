/*
 * mutsu.h -- the C ABI of the mutsu Raku interpreter (ADR-20336).
 *
 * Build the library with `cargo build -p mutsu-capi --release`; it is
 * `libmutsu_capi.so` (`.dylib` on macOS, `mutsu_capi.dll` on Windows) plus a
 * static `libmutsu_capi.a`. See docs/embedding-c.md for a walkthrough.
 *
 * Conventions
 *
 * - Every name starts with `mutsu_` / `Mutsu` / `MUTSU_`.
 * - Strings passed in are UTF-8 and NUL-terminated, unless a length is given.
 *   Strings coming out are UTF-8 and come with a length where they can
 *   contain NUL (Raku strings can).
 * - A function that takes an interpreter returns a status: MUTSU_OK,
 *   MUTSU_ERROR (the Raku code failed to compile or threw; see
 *   mutsu_last_error) or MUTSU_FATAL (a NULL or non-UTF-8 argument, or a
 *   panic inside mutsu). After a panic the interpreter is poisoned: every
 *   later call on it returns MUTSU_FATAL until mutsu_free.
 * - On any failure a `MutsuValue **out` parameter is set to NULL.
 * - Strings and values an interpreter hands out by pointer ("borrowed") stay
 *   valid until the next call on that interpreter. Values returned through
 *   `MutsuValue **out` are owned by the caller: free them with
 *   mutsu_value_free. They stay valid after later calls and after the
 *   interpreter is freed.
 *
 * Threads
 *
 * - Use an interpreter from one thread at a time. Calling one interpreter
 *   from two threads at once is undefined behaviour. Moving it between
 *   threads is fine.
 * - Several interpreters may live in one process, on different threads.
 * - Raku code may start threads of its own (`start`, `hyper`).
 */
#ifndef MUTSU_H
#define MUTSU_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* The ABI version this header describes. Bumped on any change that is not
 * purely additive. Compare it with mutsu_abi_version() at load time. */
#define MUTSU_ABI_VERSION 1

/* Statuses. */
#define MUTSU_OK 0
#define MUTSU_ERROR 1
#define MUTSU_FATAL 2

/* Kinds of the last error (mutsu_last_error_kind). */
#define MUTSU_ERROR_NONE 0
#define MUTSU_ERROR_COMPILE 1 /* the code did not compile; nothing ran */
#define MUTSU_ERROR_RUNTIME 2 /* an exception nothing caught */
#define MUTSU_ERROR_FATAL 3   /* a bad argument or a panic (MUTSU_FATAL) */

/* Kinds of values (mutsu_value_kind). */
#define MUTSU_NIL 0    /* Nil, or an undefined value (a type object) */
#define MUTSU_BOOL 1
#define MUTSU_INT 2    /* an Int that fits in int64_t */
#define MUTSU_BIGINT 3 /* any other Int, as decimal digits */
#define MUTSU_NUM 4
#define MUTSU_RAT 5    /* numerator / denominator, in lowest terms */
#define MUTSU_STR 6
#define MUTSU_LIST 7   /* a List, Array or Seq */
#define MUTSU_HASH 8   /* a Hash or Map, keyed by the keys' string form */
#define MUTSU_OTHER 9  /* anything else: its type name and its .raku */

typedef struct MutsuInterp MutsuInterp;
typedef struct MutsuValue MutsuValue;

/* Receives what the program writes: `len` bytes of UTF-8 at `text` (not
 * NUL-terminated), `is_err` 1 for $*ERR and 0 for $*OUT. Called on the
 * thread that made the call into mutsu, during that call. */
typedef void (*MutsuOutputFn)(const char *text, size_t len, int is_err, void *userdata);

/* Options for mutsu_new. Set `size` to sizeof(MutsuConfig); fields added in
 * later versions are read only when `size` covers them. Zero / NULL fields
 * take their defaults, and a NULL config means all defaults. */
typedef struct MutsuConfig {
    uint32_t size;
    /* When nonzero, the interpreter runs on a thread of its own with a stack
     * of this many bytes, and deep Raku recursion ends in a catchable
     * "too deep recursion" error rather than a crash. Recommended for hosts
     * whose own stack is small or unknown (64 MiB is a good value). Output
     * callbacks still run on the calling thread. When 0, Raku runs on the
     * calling thread, unguarded. */
    size_t stack_size;
    /* Module search directories (`-I`), a NULL-terminated array. */
    const char *const *lib_paths;
    /* A directory of bundled distributions (<dir>/<Dist>/lib). */
    const char *bundle_dir;
    /* Nonzero to cache compiled modules on disk. Off by default, so the
     * interpreter writes no files unless asked to. */
    int precompile_modules;
    /* The program's arguments (@*ARGS), a NULL-terminated array. */
    const char *const *args;
    /* The program's name ($*PROGRAM-NAME); "-e" when NULL. */
    const char *program_name;
} MutsuConfig;

/* ---- Lifetime ---------------------------------------------------------- */

/* A new interpreter, or NULL when it could not be made (a bad config). */
MutsuInterp *mutsu_new(const MutsuConfig *config);
/* Free an interpreter. NULL is ignored. */
void mutsu_free(MutsuInterp *interp);
/* The library's version, e.g. "1.0.0". Static. */
const char *mutsu_version(void);
/* The library's ABI version (MUTSU_ABI_VERSION of the header it was built
 * with). */
uint32_t mutsu_abi_version(void);

/* ---- Running code ------------------------------------------------------ */

/* Evaluate `src` in the interpreter's mainline scope, as the REPL does, and
 * return the value of its last statement in `*out` (Nil when it has none).
 * State persists: after `my $x = 41`, evaluating `$x + 1` gives 42. `out`
 * may be NULL to drop the value. */
int mutsu_eval(MutsuInterp *interp, const char *src, MutsuValue **out);
/* mutsu_eval on the contents of a file. */
int mutsu_eval_file(MutsuInterp *interp, const char *path, MutsuValue **out);
/* Run `src` as a whole program (MAIN, phasers, exit). `file_name` (may be
 * NULL) becomes $*PROGRAM-NAME. `*exit_code` (may be NULL) gets the status
 * `exit` set, or 0. An `exit` ends the run, never the host process. */
int mutsu_run(MutsuInterp *interp, const char *src, const char *file_name, int *exit_code);
/* Call the routine `name` that earlier code declared, with `n` positional
 * arguments (borrowed), and return its result in `*out` (may be NULL). */
int mutsu_call(MutsuInterp *interp, const char *name, const MutsuValue *const *args, size_t n,
               MutsuValue **out);

/* ---- Output and input -------------------------------------------------- */

/* Hand everything the program writes to `fn` as it is written. A NULL `fn`
 * goes back to collecting it for mutsu_last_stdout / mutsu_last_stderr. */
void mutsu_set_output(MutsuInterp *interp, MutsuOutputFn fn, void *userdata);
/* What the last call wrote to $*OUT / $*ERR, when no output function is
 * set. Borrowed; `*len` gets the length. */
const char *mutsu_last_stdout(MutsuInterp *interp, size_t *len);
const char *mutsu_last_stderr(MutsuInterp *interp, size_t *len);
/* Make $*IN read `len` bytes of `text` and then reach end of file, instead of
 * the process's standard input. Replaces what is left of an earlier one. */
int mutsu_set_input(MutsuInterp *interp, const char *text, size_t len);

/* ---- Errors (of the last call; borrowed) --------------------------------- */

/* The message, or NULL when the last call succeeded. */
const char *mutsu_last_error(MutsuInterp *interp);
/* MUTSU_ERROR_NONE, _COMPILE, _RUNTIME or _FATAL. */
int mutsu_last_error_kind(MutsuInterp *interp);
/* The Raku exception's type name (e.g. "X::AdHoc"), or NULL. */
const char *mutsu_last_error_type(MutsuInterp *interp);
/* Where it happened, or -1 when unknown. */
int mutsu_last_error_line(MutsuInterp *interp);
int mutsu_last_error_column(MutsuInterp *interp);

/* ---- Values ------------------------------------------------------------ */

/* MUTSU_NIL ... MUTSU_OTHER; -1 for NULL. */
int mutsu_value_kind(const MutsuValue *v);
/* Getters. A getter of the wrong kind returns 0 / NULL. */
int mutsu_value_bool(const MutsuValue *v);
int64_t mutsu_value_int(const MutsuValue *v);
double mutsu_value_num(const MutsuValue *v);
/* Sets `*numerator` and `*denominator` (either may be NULL); returns 1 for a
 * Rat, 0 otherwise. */
int mutsu_value_rat(const MutsuValue *v, int64_t *numerator, int64_t *denominator);
/* A Str's bytes and length (NUL-terminated as well, but may contain NUL). */
const char *mutsu_value_str(const MutsuValue *v, size_t *len);
/* A big Int's decimal digits, NUL-terminated. */
const char *mutsu_value_bigint(const MutsuValue *v);
size_t mutsu_value_list_len(const MutsuValue *v);
/* Element `i` of a list, borrowed from it; NULL when out of range. */
const MutsuValue *mutsu_value_list_at(const MutsuValue *v, size_t i);
size_t mutsu_value_hash_len(const MutsuValue *v);
/* Key `i` of a hash (in sorted order) and its length; NULL when out of
 * range. */
const char *mutsu_value_hash_key_at(const MutsuValue *v, size_t i, size_t *len);
/* Value `i` of a hash, borrowed from it; NULL when out of range. */
const MutsuValue *mutsu_value_hash_value_at(const MutsuValue *v, size_t i);
/* A MUTSU_OTHER value's type name, NUL-terminated. */
const char *mutsu_value_other_type(const MutsuValue *v);
/* Any value's .raku, as a new Str value in `*out`. */
int mutsu_value_raku(MutsuInterp *interp, const MutsuValue *v, MutsuValue **out);

/* Constructors, for arguments. Each returns a new value (NULL on a bad
 * argument) that the caller owns. */
MutsuValue *mutsu_value_new_nil(void);
MutsuValue *mutsu_value_new_bool(int b);
MutsuValue *mutsu_value_new_int(int64_t n);
/* `digits`: an optional '-' and decimal digits. */
MutsuValue *mutsu_value_new_bigint(const char *digits);
MutsuValue *mutsu_value_new_num(double n);
/* NULL when the denominator is 0. */
MutsuValue *mutsu_value_new_rat(int64_t numerator, int64_t denominator);
MutsuValue *mutsu_value_new_str(const char *text, size_t len);
/* Take ownership of `items[0..n]` (the array itself stays the caller's). */
MutsuValue *mutsu_value_new_list(MutsuValue *const *items, size_t n);
/* Take ownership of `values[0..n]`; `keys` are NUL-terminated and copied. */
MutsuValue *mutsu_value_new_hash(const char *const *keys, MutsuValue *const *values, size_t n);
/* Free a value the caller owns. NULL is ignored. */
void mutsu_value_free(MutsuValue *v);

#ifdef __cplusplus
}
#endif

#endif /* MUTSU_H */
