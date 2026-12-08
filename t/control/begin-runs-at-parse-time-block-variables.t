use v6;
use Test;

# ADR-20414: a BEGIN in a block, a routine or a loop body of the program runs
# at parse time when it reaches the plain variables of the scopes around it.
# What it leaves in one is that variable's static value: every fresh clone of
# the scope starts from it, as on rakudo. Every expectation is what rakudo
# prints.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    '{ my $a; BEGIN { $a = 3; say "early" } }; 1 +;', "early\n", 'a BEGIN writing a block variable',
    'sub f { my $x; BEGIN { $x = 5; say "early" } }; 1 +;', "early\n",
        'a BEGIN writing a routine variable',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

{
    my $a;
    BEGIN $a = 3;
    is $a, 3, 'a block variable holds what the BEGIN left';
}

{
    my @na;
    BEGIN @na = 1, 2;
    is @na, [1, 2], 'so does a block array';
}

sub f { my $x; BEGIN $x = 5; $x }
is f(), 5, 'a routine variable holds it on the first call';
is f(), 5, '... and on every later one';

my @seen;
for 1, 2 { my $c; BEGIN $c = 7; @seen.push: $c; $c = 0 }
is @seen, [7, 7], 'every loop iteration starts from the static value';

{
    my $a = 1;
    my $seen;
    BEGIN $seen = $a.raku;
    is $seen, 'Any', 'a BEGIN sees the block variable in its static state';
}

{
    my $str;
    BEGIN { $str ~= "a " }
    BEGIN { $str ~= "b " }
    is $str, 'a b ', 'a later BEGIN in the scope starts from what the earlier one left';
}
