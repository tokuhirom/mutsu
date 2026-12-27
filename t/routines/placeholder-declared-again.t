use v6;
use Test;

# A `my` that names a placeholder parameter without its twigil is that
# parameter (#24983).

no worries;
plan 11;

is { $:a; my $a; $a }(:a(7)), 7, 'a named placeholder';
is { @:a; my @a; @a }(:a[1, 2]), [1, 2], 'a named array placeholder';
is { @^a; my @a; @a }([1, 2]), [1, 2], 'an array placeholder';
is { %^h; my %h; %h<k> }({ k => 3 }), 3, 'a hash placeholder';
is { $^a; my $a; $a }(7), 7, 'a scalar placeholder';
sub named { $:a; my $a; $a }
is named(:a(7)), 7, 'a named placeholder of a sub';
sub list { @^a; my @a; @a.push(3); @a }
is list([1, 2]), [1, 2, 3], 'an array placeholder of a sub';
{
    my @given = 1, 2;
    list(@given);
    is @given, [1, 2, 3], 'the variable is the argument';
}
is { @^a; my @a; @a.map({ @a.elems }) }([1, 2]), (2, 2), 'read in a closure';
is { @^a; my @b; @b.elems }([1, 2]), 0, 'another name is another variable';
my @a = 9, 9, 9;
is { @^a; my @a; @a }([1, 2]), [1, 2], 'not the variable around the block';
