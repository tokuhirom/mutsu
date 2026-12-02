use Test;

# #18874: rakudo's optimizer judges a call against the declaration its scope
# sees. A `sub` in a nested scope shadows the unit's for the calls after it
# there, and is judged itself; it does not reach a call outside that scope.
# A nested declaration that comes after the call is not the one the
# optimizer sees. Inner `multi` candidates join the outer ones where they are
# in scope, and a method of the name is no routine a call reaches. Every
# expectation is rakudo 2026.11's, up to the position snippet, whose marker
# mutsu draws as a caret line.

plan 10;

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close).trim-trailing;
    ($out, $err, $p.exitcode)
}

sub refuted(Str $code, Str $want, Str $desc) {
    my ($out, $err, $exit) = run-code($code);
    subtest $desc => {
        plan 4;
        is $out, '', 'nothing ran';
        is $err.lines[0], '===SORRY!=== Error while compiling -e', 'a compile-time error';
        is $err.lines[1], $want, 'the refutation';
        is $exit, 1, 'exit code 1';
    }
}

sub runs(Str $code, Str $desc) {
    my ($out, $err, $exit) = run-code($code);
    is-deeply ($out, $exit), ("1\n", 0), $desc;
}

refuted 'say 1; sub f(Int $x) {}; { sub f(Str $x) {}; }; f("a")',
    'Calling f(Str) will never work with declared signature (Int $x)',
    'a sub in a nested block does not reach a call outside it';

refuted 'say 1; sub f(Int $x) {}; { sub f(Str $x) {}; f(1) }',
    'Calling f(Int) will never work with declared signature (Str $x)',
    'a call in the nested block is judged against the inner sub';

runs 'say 1; sub f(Int $x) {}; { sub f(Str $x) {}; f("b") }; f(2)',
    'each call matches the sub its scope sees';

refuted 'say 1; sub g { sub f(Str $x) {}; f(1) }; sub f(Int $x) {}; f(2)',
    'Calling f(Int) will never work with declared signature (Str $x)',
    'a sub declared in a routine body is judged for the calls in it';

refuted 'say 1; class A { method f(Str $x) {} }; sub f(Int $x) {}; f("a")',
    'Calling f(Str) will never work with declared signature (Int $x)',
    'a method of the name does not shadow the sub';

refuted 'say 1; sub f(Int $x) {}; { f("a"); sub f(Str $x) {} }',
    'Calling f(Str) will never work with declared signature (Int $x)',
    'a nested sub declared after the call is not the one judged';

runs 'say 1; multi f(Int $x) {}; { multi f(Str $x) {}; f("a") }; f(1)',
    'an inner multi candidate joins the outer ones where it is in scope';

refuted 'say 1; multi f(Int $x) {}; { multi f(Str $x) {}; }; f("a")',
    'Calling f(Str) will never work with any of these multi signatures:',
    'an inner multi candidate does not reach a call outside its scope';

refuted 'say 1; sub f(Int $x) {}; package P { our sub f(Str $x) {} }; f("a")',
    'Calling f(Str) will never work with declared signature (Int $x)',
    'an our sub in a package does not shadow the unit sub';

refuted 'say 1; sub f(Int $x) {}; if True { sub f(Str $x) {} }; f("a")',
    'Calling f(Str) will never work with declared signature (Int $x)',
    'a sub in an if branch does not reach a call outside it';
