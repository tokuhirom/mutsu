use Test;
use lib $?FILE.IO.parent(3).add('lib-file-scalars').absolute;
use UnitNamedClasses;

# `UNIT::errno` in a module's sub names the module's own lexical class, however
# the call binds its arguments.
plan 6;

my class errno { method answer { 'wrong' } }

is (^3).map({ zero-args().answer }), (42, 42, 42), 'no parameter';
is (^3).map({ one-arg($_).answer }), (42, 42, 42), 'a positional parameter';
is (^3).map({ named(x => $_).answer }), (42, 42, 42), 'a named parameter';
is (^3).map({ upper().answer }), (43, 43, 43), 'a capitalized class';
is (^3).map({ upper-one($_).answer }), (43, 43, 43), 'a capitalized class, with a parameter';
is bare().answer, 42, 'the bare name';
