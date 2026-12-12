use Test;

# ADR-21132 D3: `.Bool`, `.so` and `.not` on a sequence that may not end pull
# at most one element, through an inline receiver, a named variable and an
# internal dispatch alike.

plan 14;

# A lazy pipe: its truth is whether the stage yields, not whether its source
# has an element.
ok (1..Inf).map(* + 1).Bool, 'Bool of an infinite map pipe (inline)';
my $m = (1..Inf).grep(* > 5);
ok $m.so, 'so of an infinite grep pipe (named variable)';
nok (1..3).grep(* > 5).lazy.map(* + 1).Bool, 'Bool of a pipe that yields nothing';
ok (1..3).grep(* > 5).lazy.map(* + 1).not, 'not of a pipe that yields nothing';
ok ((1..Inf).map(* + 1),).map(*.Bool).head, 'Bool through a callable';

# A gather runs to its first take.
my $runs = 0;
my $g = gather { $runs++; take 1; loop { take 2 } };
ok $g.Bool, 'Bool of an infinite gather (named variable)';
is $runs, 1, 'the gather ran once, to its first take';
ok gather { take 1; loop { take 2 } }.so, 'so of an infinite gather (inline)';
nok gather { }.Bool, 'Bool of an empty gather';
ok gather { }.not, 'not of an empty gather';
nok gather { take 1; loop { take 2 } }.not, 'not of an infinite gather';

# A gather that dies before its first take dies from `.Bool`.
throws-like { gather { die 'boom'; take 1 }.Bool }, X::AdHoc, message => 'boom',
    'Bool runs the gather and its error';

# An argument is not a truth call.
throws-like { (1..Inf).map(* + 1).Bool(1) }, Exception, 'Bool takes no positional';

# A lazy List.
my @l = lazy 1..Inf;
ok @l.Bool, 'Bool of a lazy Array';
