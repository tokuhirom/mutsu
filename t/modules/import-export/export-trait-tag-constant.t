use v6;
use lib 't/lib';
use Test;

# An `is export(...)` trait may name a constant whose value is a list of colon
# pairs: its pair keys are export tags (`constant OPTION-TAGS = |(:resolve,
# :verbose)`). It used to be "Undeclared routine: &OPTION-TAGS", which kept
# FindBin (and so FindBin::libs and ProcStats) from loading.

plan 4;

is EVAL(q[use ExportTagConstant; probe()]), 42, 'the routine exports under DEFAULT';
is EVAL(q[use ExportTagConstant :verbose; probe()]), 42, 'and under a tag the constant names';
is EVAL(q[use ExportTagConstant :resolve; probe()]), 42, 'and under its other tag';
throws-like q[sub f() is export(:DEFAULT, NOT-DECLARED) { }], X::Undeclared::Symbols,
    'an undeclared name in the trait is still an error';
