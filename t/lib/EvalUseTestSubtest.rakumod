unit module EvalUseTestSubtest;
# EVALs code that `use`s Test again and runs a `subtest`, from a module sub
# (as Pod::Test::Code's `test-code-snippets` does).
sub run-it is export {
    use MONKEY-SEE-NO-EVAL;
    EVAL q[use Test; subtest { ok 1, "in" }, "evsub";];
}
