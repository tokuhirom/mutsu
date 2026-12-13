use lib 't/lib';
use Test;
use EvalUseTestSubtest;

# An EVAL that re-`use`s Test and runs a `subtest`, called from a module sub
# while the script's own `subtest` is running, still resolves Test's private
# helpers (`_diag`). The re-import once left the routine registry's base-name
# index stale, so the inner `subtest` died with "Unknown function: _diag"
# (JSON::Stream's t/00-meta.t through Pod::Test::Code, #21462).

plan 2;

subtest { run-it }, 'EVAL subtest inside a running subtest';
run-it;
