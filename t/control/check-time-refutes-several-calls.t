use Test;

# #18874: rakudo's optimizer reports every call it can prove will never bind,
# under one `===SORRY!===` (an X::Comp::Group), not only the first. Each one
# keeps its own `at FILE:LINE` and snippet. The texts are rakudo 2026.11's
# up to the snippets, whose marker mutsu draws as a caret line.

plan 2;

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close).trim-trailing;
    ($out, $err, $p.exitcode)
}

sub reported(Str $code, @want, Str $desc) {
    my ($out, $err, $exit) = run-code($code);
    my @got = $err.lines;
    subtest $desc => {
        plan 4;
        is $out, '', 'nothing ran';
        is @got[0], '===SORRY!===', 'one grouped report';
        is-deeply @got.grep({ .starts-with('Calling') || .starts-with('at ') }).List, @want.List,
            'every refuted call, in source order, with its position';
        is $exit, 1, 'exit code 1';
    }
}

reported 'say 1; sub f(Int $x) {}; sub g(Int $y) {}; f("a"); g("b")',
    ('Calling f(Str) will never work with declared signature (Int $x)', 'at -e:1',
     'Calling g(Str) will never work with declared signature (Int $y)', 'at -e:1'),
    'two refuted calls of two subs';

reported "sub f(Int \$x) \{}; f(\"a\");\nf(\"b\")",
    ('Calling f(Str) will never work with declared signature (Int $x)', 'at -e:1',
     'Calling f(Str) will never work with declared signature (Int $x)', 'at -e:2'),
    'the same sub refuted on two lines';
