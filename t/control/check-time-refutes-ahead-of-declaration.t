use Test;

# #24356: calls and terms rakudo refuses before the program runs, which mutsu
# used to refuse at run time or accept: a call in a class body, a call ahead
# of a nested declaration, and a term used ahead of the modifier that declares
# it. Every expectation is rakudo 2026.11's.

plan 24;

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    ($out, $err, $p.exitcode)
}

sub refused(Str $code, Str $want, Str $desc, Str :$ran = '') {
    my ($out, $err, $exit) = run-code($code);
    is-deeply ($out, $err.lines.head, $err.contains($want), $exit),
        ($ran, '===SORRY!=== Error while compiling -e', True, 1), $desc;
}

sub runs(Str $code, Str $want, Str $desc) {
    my ($out, $err, $exit) = run-code($code);
    is-deeply ($out, $exit), ($want, 0), $desc;
}

my $never = 'Calling f(Str) will never work with declared signature (Int $x)';

# A class body.
refused 'say 1; class A { sub f(Int $x) { }; say 2; f("a") }', $never, 'a call in a class body';
refused 'say 1; grammar A { sub f(Int $x) { }; f("a") }', $never, 'in a grammar body';
refused 'say 1; module A { sub f(Int $x) { }; f("a") }', $never, 'in a module body';
refused 'BEGIN print 0; class A { sub f(Int $x) { }; print 2; f("a") }', $never,
    'BEGIN effects come first', :ran('0');
refused 'say 1; class A { sub f(Int $x) { }; try f("a") }', $never, '`try` does not catch it';

# A call ahead of the nested declaration.
refused 'say 1; { f("a"); sub f(Int $x) { } }', $never, 'ahead of the declaration in a block';
refused 'say 1; class A { method m { f("a") }; sub f(Int $x) { } }', $never, 'in a class';
refused 'say 1; class A { has $.x = f("a"); sub f(Int $x) { } }', $never, 'in an attribute default';
refused 'say 1; { { f("a") }; sub f(Int $x) { } }', $never, 'from a block inside';
refused 'say 1; { f("a"); multi f(Int $x) { }; multi f(Num $x) { } }',
    'Calling f(Str) will never work with any of these multi signatures', 'multi candidates';
refused 'say 1; { { f("a"); sub f(Int $x) { } }; sub f(Str $x) { } }', $never,
    'the nearest of two later declarations';
refused 'say 1; { lc("a"); sub lc(Int $x) { } }',
    'Calling lc(Str) will never work with declared signature (Int $x)',
    'a core routine of the name does not count';
runs '{ f("a"); multi f(Int $x) { }; multi f(Str $x) { say $x } }', "a\n", 'a candidate fits';
runs 'sub f(Str $x) { }; class A { f("a"); sub g { sub f(Int $x) { } } }; say 1', "1\n",
    'a declaration that is not around the call';
runs '{ f(1); sub f(Int $x) { say $x } }', "1\n", 'a call that binds';

# A term a modifier declares.
sub undeclared(Str $code, Str $desc) {
    refused $code, "Undeclared routine:\n    x used at line 1", $desc;
}
undeclared 'say x if my \x = 5', 'if';
undeclared 'say x unless my \x = 0', 'unless';
undeclared 'say x for my \x = 5', 'for';
undeclared 'say x while my \x = 5', 'while';
undeclared 'say x given my \x = 5', 'given';
undeclared 'say x with my \x = 5', 'with';
runs '.say for my \x = 5; say x', "5\n5\n", 'the term is in sight after the statement';
runs 'my \x = 3; say x for 1..2', "3\n3\n", 'a term declared before';
runs '{ multi f(@l) { "array" }; multi f(Int $x) { "Int" }; my buf8 $b .= new: 1; say f($b) }', "array\n",
    'a sized buffer is Positional';
