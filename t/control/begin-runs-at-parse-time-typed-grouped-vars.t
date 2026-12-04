use v6;
use Test;

# ADR-20166: a top-level `BEGIN` of the program runs at parse time also over
# a unit scalar with a core type (`my Channel $c`) and the elements of a
# grouped declaration (`my ($a, @b)`), each through its unit-pad container.
# A typed one starts as its type object and keeps its type check. Every
# expectation is what rakudo prints.

plan 12;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my Channel $C; BEGIN { $C .= new; say $C.^name }; 1 +;', "Channel\n", 'a typed scalar and .=',
    'my Int $n; BEGIN { say $n.^name }; 1 +;', "Int\n", 'a typed scalar in its static state',
    'my ($a, @b); BEGIN { $a = 1; @b.push(2); say "begin" }; 1 +;', "begin\n", 'a grouped declaration',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

{
    my %r = run-code 'my Str $s; BEGIN { $s = 5 };';
    like %r<err>, /'expected Str but got Int'/, 'the type check holds at BEGIN time';
    isnt %r<exitcode>, 0, '... and fails the compile';
}

my Int $n;
BEGIN $n = 3;
is $n, 3, 'the unit sees what the BEGIN stored in a typed scalar';
throws-like { $n = 'x' }, X::TypeCheck::Assignment, 'and its type check holds at run time';

my Channel $c;
BEGIN $c .= new;
isa-ok $c, Channel, '.= at BEGIN time builds the value the unit sees';

my ($g, @h, %k);
BEGIN { $g = 'g'; @h.push(1); %k<x> = 2 }
is $g, 'g', 'a grouped scalar';
is @h.join(','), '1', 'a grouped array';
is %k<x>, 2, 'a grouped hash';

my (@empty, $untouched);
BEGIN { @empty.push(5) }
is $untouched.raku, 'Any', 'an element the BEGIN does not touch is as declared';
