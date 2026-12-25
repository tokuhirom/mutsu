use v6;
use Test;

# A type object that an element read or a block hands over without a container
# subscripts as the type itself: index 0 is the type, not a missing element.

plan 11;

{
    my %m := Map.new((a => Int));
    is-deeply %m<a>[0], Int, 'a value of a Map';
}
{
    sub f(*@a) { @a[0][0] }
    is-deeply f(Int), Int, 'an element of a slurpy filled from a bare type object';
}
{
    sub f { @_[0][0] }
    is-deeply f(Int), Int, 'an element of @_';
}
{
    my \c = \(Int);
    is-deeply c[0][0], Int, 'a positional of a Capture';
}
is-deeply (do if True { Int })[0], Int, 'the value of a do if';
is-deeply (do given 1 { Int })[0], Int, 'the value of a do given';
is-deeply (try Int)[0], Int, 'the value of a try';
{
    my $x = Int;
    is-deeply $x[0], Any, 'a variable holding a type object has a missing element';
    my @a = Int, Str;
    is-deeply @a[0][0], Any, 'so has an element of an Array';
}
is-deeply Hash[Int]<a>, Int, 'a key of a parameterized Hash type is its value type';
is-deeply Hash[Int]<a b>, (Int, Int), 'and so is every key of a slice';
