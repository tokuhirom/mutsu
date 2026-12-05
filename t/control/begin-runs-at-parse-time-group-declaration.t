use v6;
use Test;

# ADR-18342 D5 / ADR-20166: a bare `BEGIN my ($a, @b) = EXPR` of the program
# runs at parse time and declares each of its variables in the unit, with the
# value the `BEGIN` left in it. Every expectation is what rakudo prints.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGINs: their output precedes it only if they ran
# at parse time.
{
    my %r = run-code 'BEGIN my ($x, $y) = 1, 2; BEGIN say $x + $y; 1 +;';
    is %r<out>, "3\n", 'a later BEGIN sees the variables, at parse time';
}

BEGIN my ($a, @b) = 1, 2, 3;
is $a, 1, 'the scalar element is declared with its value';
is-deeply @b, [2, 3], 'the array element takes the rest';

BEGIN my ($first, $second) = <p q>;
is "$first$second", 'pq', 'a word list';

# A code element runs at parse time too.
BEGIN my (&p, &o) = (&uc, &lc);
is p('x'), 'X', 'a code element';
is o('Y'), 'y', '... each of them';

{
    my %r = run-code 'BEGIN my (&twice, $n) = sub ($x) { $x * 2 }, 21; BEGIN say $n; 1 +;';
    is %r<out>, "21\n", 'a group with a code element runs at parse time';
}

# Routines a BEGIN fetches from a module it uses itself, as roast's
# S32-list/skip.t does: the module's imports stay in the BEGIN's block.
BEGIN my (&t-plan-name, &t-ok-name) = do { use Test; (&plan, &ok) };
is (&t-plan-name.name, &t-ok-name.name).join(','), 'plan,ok', 'code elements from a used module';
