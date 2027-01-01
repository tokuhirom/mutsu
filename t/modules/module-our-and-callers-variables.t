use lib 't/lib';
use Test;
use OurBesideCallers;

# A module's routine stores to the module's `our` variables, also when the
# program has variables of the same names that a closure of its own changes
# (#26062).

plan 15;

my $n = 1;
my @n = 5, 6;
my %n = b => 2;
my &change = { $n++; @n.push(1); %n<b>++ };
change();

is-deeply stores(), ((3, 4, 5), 1, 51), 'assignments and mutators in the routine';
is-deeply from-closure(), ((9, 4, 5, 6), 2, 61), 'in a nested sub and a closure';
is-deeply from-gather(), (5, 2), 'in a gather';
is from-thread(), 4, 'in a start block';
is-deeply inner-my(), (4, 5, 3, 4, 4, 5, 3, 4, 8), 'beside an inner `my` of the name';

is-deeply @n, [5, 6, 1], "the program's array is untouched";
is-deeply %n, { b => 3 }, "the program's hash is untouched";
is $n, 2, "the program's scalar is untouched";

sub add($x) { $n += $x }
is calls-back(&add), 64, 'a closure around a call of a sub of the program counts in the module';
is $n, 5, '... and the sub in the program';

change();
is-deeply (@n, %n<b>, $n), ([5, 6, 1, 1], 4, 6), 'the closure still changes the variables of the program';
is-deeply @OurBesideCallers::n.List, (4, 5, 3, 4, 8), "the module's array by its full name";
is $OurBesideCallers::n, 64, "the module's scalar by its full name";

# The module's variables are gone from the program's scope when the routine
# returns, and the program's are still there.
{
    our %m = b => 3;
    my $seen = { (%m,) };
    binds-element(3);
    %m<b> = 70;
    is-deeply %m, { b => 70 }, "the program's hash takes the store after the call";
    is-deeply $seen()[0], { b => 70 }, '... which a closure sees too';
}
