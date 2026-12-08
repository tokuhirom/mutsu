use v6;
use Test;

# ADR-20414: a program's top-level `use lib` of folded paths registers them in
# `$*REPO` when the parser reaches it (A2), and a top-level term constant of a
# literal value is in the unit pad (B1). A `BEGIN` after either runs at parse
# time and reads what the unit's run reads. Every expectation is what rakudo
# prints.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'use lib "t/lib"; BEGIN say $*REPO.repo-chain.head.Str.ends-with("t/lib"); 1 +;', "True\n",
        'a BEGIN reads $*REPO after a use lib',
    'constant C = 1; BEGIN say C + 1; 1 +;', "2\n", 'a BEGIN reads a literal constant',
    'constant C = "a"; sub f { C }; BEGIN say f(); 1 +;', "a\n",
        'a routine the BEGIN calls reads a literal constant',
    'constant C = 5; BEGIN say EVAL q[C]; 1 +;', "5\n", 'an EVAL in a BEGIN reads a literal constant',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

{
    my %r = run-code 'use lib "t/lib"; use lib "t/lib"; BEGIN say $*REPO.repo-chain.head(2).map(*.Str.ends-with("t/lib")).join(","); say $*REPO.repo-chain.head(2).map(*.Str.ends-with("t/lib")).join(",")';
    is %r<out>.lines[0], %r<out>.lines[1], 'the BEGIN and the run see one $*REPO chain';
    is %r<out>.lines[1], 'True,False', 'a repeated use lib adds no second copy';
}

use lib 't/lib';
my $head;
BEGIN $head = $*REPO.repo-chain.head.Str;
ok $head.ends-with('t/lib'), 'the BEGIN saw the use lib';
is $*REPO.repo-chain.head.Str, $head, '... and the run has the same chain head';

constant PK = 3;
my $k;
BEGIN $k = PK;
is $k, 3, 'a BEGIN stores what a literal constant holds';
