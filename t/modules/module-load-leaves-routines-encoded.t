use Test;
use lib 't/lib';
use EncodedRoutines;

plan 14;

is enc-kind(1), 'int:2', 'an imported multi reads the module lexical';
is enc-kind('a'), 'str:a', 'the second candidate';
is enc-kind(1, 2, 3), 'rest:3', 'the slurpy candidate';
enc-bump();
is enc-kind(1), 'int:3', 'a candidate called later sees the written lexical';

is enc-bound(), 'first', 'a module lexical before it is rebound';
is enc-rebind('second'), 'second', 'a module sub rebinds it';
is enc-bound(), 'second', 'another sub of the module sees the new binding';

is EncHolder.add(2), 2, 'a class body sub reached through a method';
is EncHolder::shared(3), 5, 'and through an our sub: the same lexical';
is EncHolder.made, 5, 'and read back';

is enc-nested(0), 'zero', 'a multi declared inside a candidate';
is enc-nested(4), 'inner:4', 'and its other candidate';

is &enc-kind.candidates.elems, 3, 'every candidate is there';
throws-like { EVAL 'enc-nested("x")' }, Exception, 'no candidate takes a Str';
