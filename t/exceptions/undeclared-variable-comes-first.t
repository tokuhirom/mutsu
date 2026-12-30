use v6;
use Test;

# Rakudo judges a variable as it reads it, so an undeclared one is reported
# ahead of what is wrong behind it, also in the same statement (#25039).

plan 63;

sub error-of(Str $code --> Str) {
    try EVAL $code;
    ($! // return '').message.lines.head
}

sub undeclared(Str $code, Str $name) {
    ok error-of($code).starts-with("Variable '$name' is not declared"), $code;
}

undeclared 'my $y = $zz + ; 1', '$zz';
undeclared 'say $zz, 1 +', '$zz';
undeclared 'if $zz { say 1', '$zz';
undeclared 'if 1 { $zz } els { 1 2 }', '$zz';
undeclared 'for @zz -> $x { $x + }', '@zz';
undeclared 'for 1..3 -> $x { $zz + $x + }', '$zz';
undeclared 'while $zz { 1 + }', '$zz';
undeclared 'my $h = { a => 1, b => $zz + }', '$zz';
undeclared '{ my $k = 1; $k + $j 5 }', '$j';
undeclared 'my \t = 5; t + $zz +', '$zz';
undeclared '$zz ?? 1 !!', '$zz';
undeclared 'my $s = "x"; $s.map: -> $a { $a + $b + }', '$b';

# Also ahead of what is found when the whole unit has been read.
undeclared '$zz; sub f(Int $x) { }; f("a")', '$zz';
for '$zz; my Foo $x', '$zz; class A { has Foo $.x }' -> $code {
    my $proc = run $*EXECUTABLE, '-e', $code, :err, :!out;
    ok $proc.err.slurp(:close).contains(q[Variable '$zz' is not declared]), $code;
}
undeclared 'class A is Bar { }; $zz', '$zz';
undeclared 'last FOO; $zz', '$zz';
undeclared 'class A { method q { $!foo } }; $zz', '$zz';
undeclared '$zz; $*x; my $*x = 1', '$zz';
undeclared '$zz; role R { our $x = 1 }', '$zz';

# A type its grammar needs stops the parse as well.
is error-of('my Foo $x; $zz'), "Type 'Foo' is not declared", 'an undeclared type ahead of it';

# It is judged behind its postfixes.
for '$zz[0 +', '$zz[0 + ]', '%zz{1 +', '$zz.foo(1 +', '$zz(1 +' -> $code {
    is error-of($code), 'Missing required term after infix', $code;
}

# The names of these are declared.
for 'sub q2($x, :$y) { $x + $y + }',
    'multi q2($x) { 1 + }',
    'proto q2($x) { 1 + }',
    'proto q2($x) { 1; {*} + }',
    'class A2 { method q2($x) { $x + } }',
    'class A3 { submethod BUILD(:$x) { $x + } }',
    'my $f = sub ($x) { $x + }',
    'my $f = -> ($x, $y) { $x + $y + }',
    'if 5 -> $x { $x + }',
    'loop (my $i = 0; $i < 3; $i++) { $i + }',
    'my $x = my $y = 5; $x + $y +',
    '(my $x = 5) + $x +',
    '{ my $k = 1; { $k + } }',
    'if my $x = 5 { } else { $x + }',
    'my sub f($x where { $x > 1 }) { $x + }',
    'my &f = { 1 }; &f + f() +',
    'sub f { @_[0] + %_<a> + }',
    '{ $^a + $^b + }',
    '{ $:a + $:b + }',
    'my @a = 1, 2; @a.map({ $_ + $^a.foo + })',
    'start { $*OUT + $/ + $0 + $<a> + $! + }',
    '%*ENV<A> + $?FILE + $=pod +' -> $code {
    is error-of($code), 'Missing required term after infix', $code;
}
for 'my ($x, $y', 'my ($x, $y = 5', 'sub f(Int $x' -> $code {
    is error-of($code), 'Malformed parameter', $code;
}
is error-of('proto q2($x) { 1 2 }'), 'Two terms in a row', 'the body of a proto is parsed';
is error-of('my $x = 5; $x + 1'), '', 'a program without an error';

# The type of a declaration is read ahead of what the variable is set to.
for 'my Nope $x = $zz;', 'my Nope @x = $zz, 1;', 'class A { has Nope $.x = $zz }',
    'for 1 { my Nope $x = $zz }', 'my Array[Nope] $x = $zz;', 'my ($a, Nope $x) = $zz, 1;',
    'sub f(Nope $x = $zz) { }' -> $code {
    my $error = '';
    { EVAL $code; CATCH { default { $error = .message } } }
    ok $error.contains('Nope') && !$error.contains('$zz'), $code;
}
undeclared '$zz; my Nope $x = 1;', '$zz';
undeclared 'my $y = $zz; my Nope $x = 1;', '$zz';
undeclared 'say $zz; my Array[Nope] $x;', '$zz';
