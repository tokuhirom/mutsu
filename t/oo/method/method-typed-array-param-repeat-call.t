use Test;

plan 6;

# A method with a typed `@`/`%` parameter checks the argument's element type
# on every call, the cached second call too (Getopt::Kinoko's
# `method process(Argument @arg, $opts)` called from `P.new.process(...)`).

class A { }
class P {
    method take(A @arg) { @arg.elems }
    method take-hash(Int %h) { %h.elems }
}

my A @noa = A.new, A.new;
is P.new.take(@noa), 2, 'first call binds a typed array';
is P.new.take(@noa), 2, 'a repeated call binds it again';
is P.take(@noa), 2, 'on the type object too';

my Int %h = a => 1;
is P.new.take-hash(%h), 1, 'a typed hash parameter, first call';
is P.new.take-hash(%h), 1, '... and a repeated call';

my @untyped = A.new;
throws-like { P.new.take(@untyped) }, X::TypeCheck::Binding,
    'an untyped array still fails the typed parameter';
