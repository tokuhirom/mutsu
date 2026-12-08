use v6;
use Test;

# ADR-20414 B1: the unit pad extends to the unit's plain dynamic variables
# (`my $*d`) and its `GLOBAL` `our` variables. A top-level `BEGIN` after one
# runs at parse time and sees it in its static state; the unit's declaration
# adopts the container, and an `our` scalar's container is its stash entry.
# Every expectation is what rakudo prints.

plan 16;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my $*d = 5; BEGIN say $*d.raku; 1 +;', "Any\n", 'a dynamic scalar in its static state',
    'my @*d; BEGIN say @*d.elems; 1 +;', "0\n", 'a dynamic array',
    'our $x = 5; BEGIN say $x.raku; 1 +;', "Any\n", 'an our scalar in its static state',
    'our @a; BEGIN say @a.elems; 1 +;', "0\n", 'an our array',
    'our $y; BEGIN say $GLOBAL::y.raku; 1 +;', "Any\n", 'an our scalar through its stash entry',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

# What the BEGIN did is the unit's.
my $*dyn = 5;
BEGIN $*dyn = 3;
is $*dyn, 5, 'a dynamic variable initialized at run time keeps its initializer';

my $*bare;
BEGIN $*bare = 3;
is $*bare, 3, 'a dynamic variable with no initializer keeps the BEGIN value';

my @*darr;
BEGIN @*darr.push: 1;
is @*darr, [1], 'a dynamic array keeps the BEGIN push';

our $o;
BEGIN $o = 9;
is $o, 9, 'an our scalar keeps the BEGIN value';
is $GLOBAL::o, 9, '... which is its stash entry';
is GLOBAL::<$o>, 9, '... through the stash too';

our $oi = 5;
BEGIN $oi = 9;
is $oi, 5, 'an our scalar initialized at run time keeps its initializer';

our $os;
BEGIN { GLOBAL::<$os> = 1 }
is $os, 1, 'a stash write after the declaration is the variable';

our @oa;
BEGIN @oa.push: 2;
is @oa, [2], 'an our array keeps the BEGIN push';
is @GLOBAL::oa, [2], '... through its stash entry';

our $viaf;
sub reads-viaf { $GLOBAL::viaf }
BEGIN $viaf = 7;
is reads-viaf(), 7, 'a routine reads the stash entry the BEGIN wrote';
