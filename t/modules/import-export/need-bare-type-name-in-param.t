use Test;

# #19978: `need M` loads M without importing anything, so a parameter may
# name M's types only qualified. A bare name is an invalid typename at
# compile time, as in rakudo; after `use M` it is fine.
plan 4;

use lib 't/lib';

throws-like q[need NeedTypeExport; sub f(Plain $p) { }], X::Parameter::InvalidType,
    'after need, a bare exported type name is not a parameter type';
throws-like q[need NeedTypeExport; sub f(Tagged $p) { }], X::Parameter::InvalidType,
    'nor is a tag-exported one';
is EVAL(q[need NeedTypeExport; sub f(NeedTypeExport::Plain $p) { $p.who }; f(NeedTypeExport::Plain.new)]),
    'plain', 'the qualified name is';
is EVAL(q[use NeedTypeExport; sub f(Plain $p) { $p.who }; f(Plain.new)]),
    'plain', 'and after use, the bare name is';
