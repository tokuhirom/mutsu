use Test;

# A setting routine takes the value of an element argument; a routine of the
# program under the same name takes what its own signature says.

plan 34;

my @a = -4, 5;
my %h = k => 9, m => { n => -2 };

is abs(@a[0]), 4, 'abs of an element';
is abs(%h<m><n>), 2, 'abs of a nested element';
is sqrt(%h<k>), 3, 'sqrt of a hash value';
is max(@a[0], 2), 2, 'max of an element and a literal';
is max(|@a), 5, 'max of a slipped array';
is min(|@a, -9), -9, 'min of a slip and a literal';
is max(|@a, :by(-*)), -4, 'max of a slip with an adverb';
is join('|', |@a, @a[1]), '-4|5|5', 'join of a slip and an element';
is elems(@a), 2, 'elems of an array';
nok %h<none>:exists, 'the key is not there';
nok defined(%h<none>), 'defined of a missing value';
nok %h<none>:exists, 'defined made no value';
nok defined(@a[7]), 'defined of a missing element';
is @a.elems, 2, 'defined made no element';

{
    my $p = pair('x', @a[0]);
    is $p.value, -4, 'pair holds the value';
    $p.value = 11;
    is @a[0], 11, 'pair holds the container of the element';
    @a[0] = -4;
}
{
    $_[0] = 7 for zip(@a[0], 5);
    is @a[0], 7, 'the rows of zip hold the container of the element';
    @a[0] = -4;
}
{
    my @l = 3, 1;
    push(@l[2], 4, 5);
    is-deeply @l[2], [4, 5], 'push into a missing element makes an array';
}

# Routines of the program under the name of a setting routine.
sub element-of(&c) { my @b = 1, 2; c(@b); @b.join(',') }

is element-of(-> @b { my sub floor($x is rw) { $x = 7 }; floor(@b[0]) }), '7,2',
    'a block sub with an is rw parameter';
is element-of(-> @b { my &ceiling = sub ($x is rw) { $x = 8 }; ceiling(@b[0]) }), '8,2',
    'a code variable with an is rw parameter';
is element-of(-> @b { floor(@b[0]) }), '1,2', 'the setting routine is back outside';

sub with-param(&round) { my @b = 1, 2; round(@b[1]); @b.join(',') }
is with-param(sub ($x is rw) { $x = 6 }), '1,6', 'a code parameter with an is rw parameter';

{
    my multi sub sign(Int $x is rw) { $x = 5 }
    my multi sub sign(Str $x) { 'str' }
    my @b = 1, 2;
    sign(@b[0]);
    is @b[0], 5, 'a multi candidate with an is rw parameter';
}
sub outer-sub { my sub truncate($x is raw) { $x = 3 }; -> @b { truncate(@b[0]) } }
is element-of(outer-sub()), '3,2', 'a sub of a scope that has returned';

# The same call site, before and after the name is taken.
sub at-site(@b) { chars(@b[0]) }
is at-site(['abc']), 3, 'the setting routine at a site';
is EVAL('my sub chars($x is rw) { $x = "z" }; my @b = "q"; chars(@b[0]); @b[0]'), 'z',
    'a routine of an EVAL';
is at-site(['abcd']), 4, 'the site again';

module Shout {
    sub uc($x is rw) is export { $x = 'SHOUT' }
}
{
    import Shout;
    my @b = 'a', 'b';
    uc(@b[0]);
    is @b.join(','), 'SHOUT,b', 'an imported routine with an is rw parameter';
}
{
    my @b = 'a', 'b';
    is uc(@b[0]), 'A', 'the setting routine outside the import';
    is @b.join(','), 'a,b', 'which leaves the element alone';
}

# A sleep takes a duration, and a missing element is one.
{
    my @d = 0;
    sleep(@d[0]);
    is @d.elems, 1, 'sleep of an element';
}

# Elements that are calls and expressions.
is abs(@a[@a.end] - 9), 4, 'abs of an expression over an element';
is (^3).map({ abs(@a[0]) + $_ }).join(','), '4,5,6', 'in a block';
is @a.map({ max($_, |@a) }).join(','), '5,5', 'a slip in a block';
