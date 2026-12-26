use v6;
use Test;

# An endless range among the indices of a slice assignment names the elements
# up to the end of the array.

plan 13;

sub t($code, $expected) { my @a = 1 .. 5; $code(@a); is-deeply @a, $expected, $++ }

t -> @a { @a[0, 2 .. *] = 7, 8, 9 }, [7, 2, 8, 9, Any];
t -> @a { @a[2 .. *, 0] = 7, 8, 9, 10 }, [10, 2, 7, 8, 9];
t -> @a { @a[0, 2 ^.. *] = 7, 8, 9 }, [7, 2, 3, 8, 9];
t -> @a { @a[0, 2 .. Inf] = 7, 8, 9 }, [7, 2, 8, 9, Any];
t -> @a { @a[0, 9 .. *] = 7, 8, 9 }, [7, 2, 3, 4, 5];
t -> @a { @a[2 .. *] = 7, 8, 9, 10 }, [1, 2, 7, 8, 9];
t -> @a { @a[(0, 2 .. *), 1] = (7, 8, 9), 3 }, [(7, 8, 9), Any, 3, Any, Any];

{
    my @a;
    @a[0, 2 .. *] = 7, 8, 9;
    is-deeply @a, [7], 'an empty array';
    my $s = [1, 2, 3];
    $s[0, 1 .. *] = 7, 8, 9;
    is-deeply $s, $[7, 8, 9], 'an Array in a scalar';
}
{
    my %h = k => [1 .. 5];
    %h<k>[0, 3 .. *] = 7, 8, 9;
    is-deeply %h, {k => [7, 2, 3, 8, 9]}, 'an Array in a hash';
    my @a = [[1, 2, 3],],;
    @a[0][0][0, 1 .. *] = 7, 8, 9;
    is-deeply @a, [[[7, 8, 9],],], 'three levels down';
}
{
    my class A {
        has @.v = 1 .. 5;
        method m { @!v[0, 2 .. *] = 7, 8, 9 }
    }
    my $o = A.new;
    $o.m;
    is-deeply $o.v, [7, 2, 8, 9, Any], 'an attribute';
    $o.v[0, 3 .. *] = 5, 6, 7;
    is-deeply $o.v, [5, 2, 8, 6, 7], 'through its accessor';
}
