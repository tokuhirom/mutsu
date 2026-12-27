use v6;
use Test;

# Programs of rakudo's own tests (t/02-rakudo) that mutsu answered differently
# (#25046).

plan 47;

# `xx` repeats a bare `*` or a finished `(* > 1)` as it is.
{
    my &finished = (* > 1) xx * - 1;
    is &finished.arity, 1, '(* > 1) xx * - 1 has one parameter';
    is finished(3)».(2).join(' '), 'True True', 'the repeated code is not called';
    my &open = *.succ xx * - 1;
    is &open.arity, 2, '*.succ xx * - 1 has two';
    my &stars = * xx * - 1;
    is stars(3).raku, '(*, *).Seq', '* xx * - 1 repeats a *';
    my &endless = * - 1 xx *;
    is endless(3)[^2].join(' '), '2 2', '* - 1 xx * repeats without end';
    isa-ok (* - 1) xx *, Seq, '(* - 1) xx * repeats the finished code';
}

# `$_` in a block with a parameter of its own is the outer one.
is ((*.map(-> $x { $x + $_ }) if 1 for 10, 20)[1]((1, 2))).join(' '), '21 22',
    '$_ in a pointy block inside a WhateverCode is the outer topic';

# A supply block that only emits quits on a Failure.
{
    sub failing { fail 'no' }
    my @seen;
    my $only = supply { emit failing() };
    $only.tap({ @seen.push('value') }, quit => { @seen.push("quit " ~ .message) });
    is @seen.join(' '), 'quit no', 'a sole emit of a Failure quits the supply';
}

# A QUIT phaser called by hand.
{
    no worries;
    my $handled = { ; QUIT { default { 42 } } };
    is-deeply $handled.phasers('QUIT')[0](X::AdHoc.new(payload => 'x')), Nil,
        'a QUIT phaser that handled the exception answers Nil';
    my $passed = { ; QUIT { when Int { 42 } } };
    isa-ok $passed.phasers('QUIT')[0](X::AdHoc.new(payload => 'x')), X::AdHoc,
        'one that did not answers the exception';
}

# A routine of the program shadows a statement keyword.
is EVAL('my sub take($x) { "mine $x" }; take 1'), 'mine 1', 'my sub take';
is EVAL('my sub return($x) { "mine $x" }; my $r = do { return 3 }; $r'), 'mine 3', 'my sub return';
is (gather { take 1; take 2 }).join(' '), '1 2', 'the take of the language still takes';

# Smartmatches against a plain value.
{
    my class Dies is Int { method Numeric { die 'no' } }
    my class Seven { method Numeric { 7 } }
    my class Counts is Int { method Numeric { 7 } }
    nok Dies.new(42) ~~ 42e0, 'a Numeric that dies does not match';
    ok Seven.new ~~ 7, 'an object matches through its Numeric';
    nok Seven.new ~~ 8, 'and only the number it answers';
    ok Counts.new(42) ~~ 42, 'two Ints are compared as they are';
    nok Counts.new(42) ~~ 7, 'without a call of Numeric';
}
ok ('abc' but 'shown') ~~ 'abc', 'Str.ACCEPTS reads the string, not a mixed-in Str';
nok ('abc' but 'shown') ~~ 'shown', 'the text of the role is not looked at';
is (given 'abc' but 'shown' { when 'abc' { 'abc' }; default { 'other' } }), 'abc', 'the same in when';
ok <5.0> ~~ '5.0', 'an allomorph matches its text';

# A counted quantifier of a code block gives back.
{
    my grammar Counted {
        rule TOP { <word> ** {0..1} <val> }
        token word { \w+ }
        token val { FALSE }
    }
    is ~Counted.parse('FALSE'), 'FALSE', '** {0..1} in a rule backtracks';
}

# A hash is no regex assertion.
{
    my $h = { a => 1 };
    my @a = 'b', { a => 1 };
    throws-like { 'a' ~~ / <$h> / }, X::Syntax::Reserved, 'a hash in <$h>',
        message => 'The use of a hash as a regex assertion is reserved';
    throws-like { 'b' ~~ / <@a> / }, X::Syntax::Reserved, 'a hash in the array of <@a>';
    my @plain = 'b', 'c';
    is ~('c' ~~ / <@plain> /), 'c', 'an array of strings matches';
}

# A call refuted at compile time through a subset.
{
    throws-like 'my subset S of Str; my sub g(Int $x) { }; my sub f(S $s) { g($s) }', X::TypeCheck::Argument,
        'a parameter typed by a subset of Str', message => /'Calling g(Str) will never work'/;
    throws-like 'my subset S of Str; my subset T of S where *.chars; my sub g(Int $x) { }; my sub f(T $s) { g($s) }',
        X::TypeCheck::Argument, 'through a second subset';
    lives-ok { EVAL 'my subset S of Int; my sub g(Int $x) { }; my sub f(S $s) { g($s) }' }, 'a subset of Int binds';
    lives-ok { EVAL 'my subset S of Any; my sub g(Int $x) { }; my sub f(S $s) { g($s) }' }, 'a subset of Any may bind';
    throws-like 'my subset S of Str; my S $s = "a"; my sub g(Int $x) { }; g($s)', X::TypeCheck::Binding::Parameter,
        'a variable typed by a subset is judged when the call runs';
}

# The classes of the metamodel are types.
for <ClassHOW CoercionHOW DefiniteHOW NativeHOW GenericHOW SubsetHOW EnumHOW Primitives> -> $name {
    lives-ok { EVAL "my Metamodel::$name \$x; my sub f(Metamodel::$name \$y) \{ }; 1" }, "Metamodel::$name types a variable and a parameter";
}
throws-like 'my Metamodel::Nope $x', Exception, 'an unknown one does not';

# `DefiniteHOW.new_type` makes a type with a smiley.
{
    my \defined = Metamodel::DefiniteHOW.new_type(base_type => Int, definite => True);
    my \undefined = Metamodel::DefiniteHOW.new_type(base_type => Int, definite => False);
    is defined.^name, 'Int:D', 'the name of the definite type';
    ok 3 ~~ defined, 'a value matches it';
    nok Int ~~ defined, 'a type object does not';
    ok defined === Int:D, 'it is the type Int:D';
    ok Int ~~ undefined && 3 !~~ undefined, 'and Int:U';
}

# `callsame` in a method called as a function.
{
    my class P { method m($x = 0) { "P$x" } }
    my class C is P { }
    my $m = method (C: $x = 0) { 'C>' ~ (callsame() // 'none') };
    $m.set_name('m');
    is $m(C, 3), 'C>none', 'without a method of the name in the class there is nothing to defer to';
    C.^add_method('m', $m);
    C.^compose;
    is $m(C, 3), 'C>P3', 'the class of the invocant leads to the next method';
}
