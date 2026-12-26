use v6;
use Test;

# A store through two or more subscripts whose last container is an instance of
# a class that `is Hash` or `is Array`, or an object hash, is the store that
# container makes for one subscript (#24476).

plan 27;

class K is Hash[Int, Int] { }
class A is Array[Int] { }

{
    my %k = a => K.new;
    %k<a>{3} = 1;
    is %k<a>{3}, 1, "a typed key is found after a nested store";
    isa-ok %k<a>.keys[0], Int, "... and is the key object";
    %k<a>{3}++;
    %k<a>{3} += 4;
    is %k<a>{3}, 6, "++ and += store under the same key";
    is %k<a>.elems, 1, "... which stays one";
    %k<a>{4} //= 7;
    is %k<a>{4}, 7, "//= on a new key";
    %k<a>{4}:delete;
    nok %k<a>{4}:exists, ":delete finds it";
    dies-ok { %k<a>{3} = "x" }, "the type of the value is checked";
    dies-ok { %k<a><z> = 1 }, "... and the type of the key";
    is %k<a>{3}, 6, "nothing was stored";
    %k<a>{3} = Nil;
    is-deeply %k<a>{3}, Int, "Nil stores the element type";
    %k<a>{3} := my $x = 4;
    $x = 9;
    is %k<a>{3}, 9, "a bound variable is seen through the element";
    isa-ok %k<a>, K, "the instance is still there";
}
{
    my @k = K.new,;
    @k[0]{3} = 1;
    is @k[0]{3}, 1, "in an array";
    my %d = a => { b => K.new };
    %d<a><b>{3} = 2;
    is %d<a><b>{3}, 2, "three levels deep";
    dies-ok { %d<a><b>{3} = "x" }, "... with the type of the value checked";
    dies-ok { %d<a><b><z> = 2 }, "... and of the key";
}
{
    class C { has %.h = a => K.new; method store { %!h<a>{4} = 5 } }
    my $c = C.new;
    $c.h<a>{3} = 1;
    is $c.h<a>{3}, 1, "through an accessor";
    $c.store;
    is $c.h<a>{4}, 5, "in an attribute";
}
{
    class Any-Key is Hash[Any, Any] { }
    my %k = a => Any-Key.new;
    %k<a>{3} = 1;
    %k<a>{"3"} = 2;
    is %k<a>.elems, 2, "3 and \"3\" are two keys";
}
{
    my %k = a => A.new;
    %k<a>[2] = 1;
    is-deeply %k<a>.map({ $_ }).List, (Int, Int, 1), "a gap holds the element type";
    dies-ok { %k<a>[0] = "x" }, "the element type is checked";
    %k<a>[0, 1] = 4, 5;
    is %k<a>, "4 5 1", "a slice";
    %k<a>[*-1] = 7;
    is %k<a>, "4 5 7", "an index from the end";
    isa-ok %k<a>, A, "the instance is still there";
}
{
    my %k = a => (my Int %{Int});
    %k<a>{1} = 3;
    is %k<a>{1}, 3, "an object hash";
    dies-ok { %k<a>{1} = "x" }, "... checks the value";
    dies-ok { %k<a><x> = 1 }, "... and the key";
}
