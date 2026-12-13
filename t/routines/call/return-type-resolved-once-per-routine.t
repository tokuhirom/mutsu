use Test;

plan 9;

# A routine whose return type names nothing an activation binds caches the
# resolved type per registry generation (ADR-21102). Every shape where the
# same compiled routine must check against a different type on another call
# keeps answering per call.

# A type capture of an enclosing pointy block: one compiled sub, two types.
my @r = (Int, Str).map(-> ::T { sub (--> T) { 42 } });
is @r[0](), 42, 'the first capture accepts its value';
throws-like { @r[1]() }, X::TypeCheck::Return,
    'the second capture of the same sub rejects it';

# The routine's own capture.
sub own(::T $x --> T) { $x }
is own(1), 1, 'its own capture, first type';
is own('a'), 'a', 'its own capture, second type';

# Two lexical classes of one name, each with its own routine.
sub g1 { my class Foo { }; sub (--> Foo) { Foo.new } }
sub g2 { my class Foo { }; sub (--> Foo) { Foo.new } }
is g1()().^name ~ g2()().^name, 'FooFoo', 'each lexical class checks its own';

# The cached answer repeats, a mismatch included.
sub bad(--> Str) { 42 }
throws-like { bad() }, X::TypeCheck::Return, 'a mismatch fails';
throws-like { bad() }, X::TypeCheck::Return, 'and fails again';

# A type capture reached through EVAL is never cached.
sub outer(::T $x) { EVAL 'sub (--> T) { 42 }' }
is outer(1)(), 42, 'an EVAL routine with an outer capture, first type';
throws-like { outer('a')() }, X::TypeCheck::Return,
    'an EVAL routine with an outer capture, second type';
