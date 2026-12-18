/* Calls every function of mutsu.h once; run by tests/capi.rs. Prints one line
 * per check and exits nonzero on the first failure. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "mutsu.h"

#define CHECK(cond)                                                    \
    do {                                                               \
        if (!(cond)) {                                                 \
            fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
            return 1;                                                  \
        }                                                              \
    } while (0)

static char captured[256];
static size_t captured_len;

static void on_output(const char *text, size_t len, int is_err, void *userdata) {
    (void)userdata;
    if (is_err) return;
    if (captured_len + len < sizeof captured) {
        memcpy(captured + captured_len, text, len);
        captured_len += len;
    }
}

int main(void) {
    CHECK(mutsu_abi_version() == MUTSU_ABI_VERSION);
    CHECK(strlen(mutsu_version()) > 0);

    const char *args[] = {"a1", NULL};
    MutsuConfig config;
    memset(&config, 0, sizeof config);
    config.size = sizeof config;
    config.stack_size = 64u << 20;
    config.args = args;
    MutsuInterp *m = mutsu_new(&config);
    CHECK(m != NULL);

    MutsuValue *v = NULL;
    CHECK(mutsu_eval(m, "my $x = 41", &v) == MUTSU_OK);
    mutsu_value_free(v);
    CHECK(mutsu_eval(m, "$x + 1", &v) == MUTSU_OK);
    CHECK(mutsu_value_kind(v) == MUTSU_INT && mutsu_value_int(v) == 42);
    mutsu_value_free(v);

    /* Collected output, then a callback. */
    int code = -1;
    CHECK(mutsu_run(m, "say 'hi'; note 'oops'; say @*ARGS[0]", "prog.raku", &code) == MUTSU_OK);
    CHECK(code == 0);
    size_t len = 0;
    const char *out = mutsu_last_stdout(m, &len);
    CHECK(len == 6 && memcmp(out, "hi\na1\n", 6) == 0);
    out = mutsu_last_stderr(m, &len);
    CHECK(len == 5 && memcmp(out, "oops\n", 5) == 0);
    mutsu_set_output(m, on_output, NULL);
    CHECK(mutsu_run(m, "print 'cb'; exit 3", NULL, &code) == MUTSU_OK);
    CHECK(code == 3);
    CHECK(captured_len == 2 && memcmp(captured, "cb", 2) == 0);
    mutsu_set_output(m, NULL, NULL);

    /* Errors. */
    CHECK(mutsu_eval(m, "die 'boom'", &v) == MUTSU_ERROR);
    CHECK(v == NULL);
    CHECK(strstr(mutsu_last_error(m), "boom") != NULL);
    CHECK(mutsu_last_error_kind(m) == MUTSU_ERROR_RUNTIME);
    CHECK(mutsu_last_error_type(m) != NULL);
    (void)mutsu_last_error_line(m);
    (void)mutsu_last_error_column(m);
    CHECK(mutsu_eval(m, "1 +* +", &v) == MUTSU_ERROR);
    CHECK(mutsu_last_error_kind(m) == MUTSU_ERROR_COMPILE);
    CHECK(mutsu_eval(m, NULL, &v) == MUTSU_FATAL);
    CHECK(mutsu_last_error_kind(m) == MUTSU_ERROR_FATAL);
    CHECK(mutsu_eval(m, "1", NULL) == MUTSU_OK);
    CHECK(mutsu_last_error(m) == NULL);

    /* Input. */
    CHECK(mutsu_set_input(m, "line1\nline2\n", 12) == MUTSU_OK);
    /* `$*IN`, not `get`: with @*ARGS set, `get` reads the files they name. */
    CHECK(mutsu_eval(m, "$*IN.get", &v) == MUTSU_OK);
    len = 0;
    const char *s = mutsu_value_str(v, &len);
    CHECK(len == 5 && memcmp(s, "line1", 5) == 0);
    mutsu_value_free(v);

    /* Calls, constructors and getters. */
    CHECK(mutsu_eval(m, "sub echo(**@a) { @a }; sub pick-b(%h) { %h<b> }", NULL) == MUTSU_OK);
    MutsuValue *items[2] = {mutsu_value_new_int(1), mutsu_value_new_str("two", 3)};
    MutsuValue *list = mutsu_value_new_list(items, 2);
    MutsuValue *call_args[9];
    call_args[0] = list;
    call_args[1] = mutsu_value_new_nil();
    call_args[2] = mutsu_value_new_bool(1);
    call_args[3] = mutsu_value_new_bigint("123456789012345678901234567890");
    call_args[4] = mutsu_value_new_num(1.5);
    call_args[5] = mutsu_value_new_rat(1, 3);
    const char *keys[] = {"a", "b"};
    MutsuValue *vals[] = {mutsu_value_new_int(1), mutsu_value_new_int(2)};
    call_args[6] = mutsu_value_new_hash(keys, vals, 2);
    CHECK(mutsu_value_new_rat(1, 0) == NULL);
    CHECK(mutsu_value_new_bigint("12x") == NULL);
    CHECK(mutsu_call(m, "echo", (const MutsuValue *const *)call_args, 7, &v) == MUTSU_OK);
    CHECK(mutsu_value_kind(v) == MUTSU_LIST && mutsu_value_list_len(v) == 7);
    const MutsuValue *e0 = mutsu_value_list_at(v, 0);
    CHECK(mutsu_value_kind(e0) == MUTSU_LIST && mutsu_value_list_len(e0) == 2);
    CHECK(mutsu_value_kind(mutsu_value_list_at(v, 1)) == MUTSU_NIL);
    CHECK(mutsu_value_bool(mutsu_value_list_at(v, 2)) == 1);
    CHECK(strcmp(mutsu_value_bigint(mutsu_value_list_at(v, 3)), "123456789012345678901234567890") == 0);
    CHECK(mutsu_value_num(mutsu_value_list_at(v, 4)) == 1.5);
    int64_t num = 0, den = 0;
    CHECK(mutsu_value_rat(mutsu_value_list_at(v, 5), &num, &den) == 1 && num == 1 && den == 3);
    const MutsuValue *h = mutsu_value_list_at(v, 6);
    CHECK(mutsu_value_kind(h) == MUTSU_HASH && mutsu_value_hash_len(h) == 2);
    const char *k = mutsu_value_hash_key_at(h, 1, &len);
    CHECK(len == 1 && k[0] == 'b');
    CHECK(mutsu_value_int(mutsu_value_hash_value_at(h, 1)) == 2);
    CHECK(mutsu_value_list_at(v, 99) == NULL);
    mutsu_value_free(v);
    CHECK(mutsu_call(m, "pick-b", (const MutsuValue *const *)&call_args[6], 1, &v) == MUTSU_OK);
    CHECK(mutsu_value_int(v) == 2);
    mutsu_value_free(v);
    for (int i = 0; i < 7; i++) mutsu_value_free(call_args[i]);

    /* Other values and .raku. */
    CHECK(mutsu_eval(m, "1..3", &v) == MUTSU_OK);
    MutsuValue *r = NULL;
    CHECK(mutsu_value_raku(m, v, &r) == MUTSU_OK);
    s = mutsu_value_str(r, &len);
    CHECK(len == 4 && memcmp(s, "1..3", 4) == 0);
    mutsu_value_free(r);
    mutsu_value_free(v);
    CHECK(mutsu_eval(m, "class Point { has $.x }; Point.new(x => 1)", &v) == MUTSU_OK);
    CHECK(mutsu_value_kind(v) == MUTSU_OTHER);
    CHECK(strcmp(mutsu_value_other_type(v), "Point") == 0);
    mutsu_value_free(v);

    /* Deep recursion is caught on the interpreter's own stack. */
    CHECK(mutsu_eval(m, "sub f($n) { f($n + 1) }; f(0)", &v) == MUTSU_ERROR);

    /* A second interpreter, on the calling thread. */
    MutsuInterp *m2 = mutsu_new(NULL);
    CHECK(m2 != NULL);
    CHECK(mutsu_eval(m2, "$x", &v) == MUTSU_ERROR); /* m's state is not here */
    CHECK(mutsu_eval_file(m2, "/nonexistent/file.raku", &v) == MUTSU_ERROR);
    mutsu_free(m2);

    mutsu_free(m);
    mutsu_free(NULL);
    mutsu_value_free(NULL);
    printf("ok\n");
    return 0;
}
