use v6;
use Test;

# A scope makes a variable with an `is default` before its ENTER phasers run,
# so a phaser may assign it.

plan 8;

my @top is default(1) will enter { .push(42) };
is-deeply @top, [42], 'an array of the mainline';

my $count is default(3);
ENTER { $count++ }
is $count, 4, 'an ENTER reads the default';

{
    my @a is default(1) will enter { .push(42) };
    is-deeply @a, [42], 'an array of a block';
    is @a[5], 1, 'has its default';
}
{
    my $s is default(1 + 1) will enter { $_ = 42 };
    is $s, 42, 'a scalar of a block';
    $s = Nil;
    is $s, 2, 'has its default';
}
sub entered {
    my %h is default(3);
    ENTER { %h<a> = 1 }
    (%h<a>, %h<z>, %h.elems)
}
is-deeply entered(), (1, 3, 1), 'a hash of a routine';
is-deeply entered(), (1, 3, 1), 'and of its next call';
