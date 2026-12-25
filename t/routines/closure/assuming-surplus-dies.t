use Test;

# `.assuming` dies when the code cannot take what it is given (RakuLaws,
# S06-currying). It used to answer a code object with a `Failure` mixed in, or
# to accept the arguments.

plan 24;

sub message(&code) {
    code();
    CATCH { default { return .message } }
    'lives'
}

is message({ (sub ($a, $b) { }).assuming(1, 2, 3) }), 'Too many positionals', 'a third value for two parameters';
is message({ (sub ($a, *%h) { }).assuming(1, 2) }), 'Too many positionals', 'a slurpy hash takes no positional';
is message({ (-> $x { }).assuming(1, 2) }), 'Too many positionals', 'a pointy block';
is message({ { $^a }.assuming(1, 2) }), 'Too many positionals', 'a placeholder block';
is message({ (sub { 1 }).assuming(1) }), 'Too many positionals', 'a sub without a signature';
my &next = * + 1;
is message({ &next.assuming(1, 2) }), 'Too many positionals', 'a WhateverCode';
is message({ (sub () { }).assuming(:a) }), 'Unexpected a', 'a named argument nothing takes';
is message({ (sub (:$b) { }).assuming(:a) }), 'Unexpected a', 'another named argument than the declared one';
is message({ { $:a }.assuming(:b) }), 'Unexpected b', 'another named placeholder';

throws-like { (sub (Int $x) { }).assuming('a') }, X::TypeCheck::Binding::Parameter,
    'a positional of the wrong type', symbol => '$x', expected => Int, got => 'a';
throws-like { (sub (Int :$x) { }).assuming(:x('a')) }, X::TypeCheck::Binding::Parameter,
    'a named argument of the wrong type', symbol => '$x', expected => Int, got => 'a';

# What the code does take.
is { $^a }.assuming(1)(), 1, 'a placeholder parameter';
is { $_ }.assuming(1)(), 1, 'the topic of a bare block';
is { $:a }.assuming(:a(3))(), 3, 'a named placeholder';
is-deeply { @_ }.assuming(1, 2)(3).List, (1, 2, 3), '@_ takes any number';
is (-> |c { c.raku }).assuming(1, :a)(2), '\(1, 2, :a)', 'a capture takes both';
is-deeply (sub ($a, *@b) { @b }).assuming(1, 2, 3)(4), [2, 3, 4], 'a slurpy array';
is (sub (:$a, :b(:$c)) { "$a$c" }).assuming(:a(1), :b(2))(), '12', 'a named argument under its alias';
is &infix:<+>.assuming(1)(2), 3, 'an operator';

multi pick-one(Str $a) { "one $a" }
multi pick-one(Int $a, $b) { "two $a $b" }
is &pick-one.assuming(1)(2), 'two 1 2', 'a multi is resolved at the call';

# A second `.assuming` fills the places that `*` left open first.
sub three($a, $b, $c) { "$a$b$c" }
my &middle = &three.assuming(*, 2);
is middle(1, 3), '123', 'one place left open';
is &middle.assuming(1)(3), '123', 'filled by the next .assuming';
is &middle.assuming(1, 3)(), '123', 'filled, and a value after it';
is message({ &middle.assuming(1, 3, 4) }), 'Too many positionals', 'one value too many after that';
