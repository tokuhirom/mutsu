use Test;

# A store into a container of a coercion type converts the value, and the
# container holds what the conversion built as one item.

plan 17;

{
    my Array() $x = (1, 2);
    $x = "6";
    is $x.raku, '$["6"]', 'an Array the conversion built is one item';
    my @b = $x;
    is @b.elems, 1, 'and one element of a list';
    $x = (3, 4);
    is ($x,).flat.elems, 1, 'flat leaves it alone';
}
{
    my Hash() $x = a => 1;
    $x = (b => 2);
    my @b = $x;
    is @b.elems, 1, 'the same for a Hash';
}
{
    my class C { has Array() $.s is rw }
    my $o = C.new;
    $o.s = 5, 6;
    my @b = $o.s;
    is @b.elems, 1, 'an attribute';
}
{
    my sub f(Array() $x is copy) { $x = "6"; my @b = $x; @b.elems }
    is f((1, 2)), 1, 'a parameter that is a copy';
}
{
    my Array() @a;
    my $y := @a[1];
    $y = (1, 2);
    my @b = @a[1];
    is @b.elems, 1, 'an element stored through its alias';
}

# `Even()` converts to Int and then checks the subset.
my subset Even of Int where * %% 2;

{
    my Even() $x = 4;
    throws-like { $x++ }, X::Coerce::Impossible, '++ out of the subset';
    throws-like { ++$x }, X::Coerce::Impossible, 'prefix ++';
    throws-like { $x-- }, X::Coerce::Impossible, '--';
    is $x, 4, 'and the variable keeps its value';
    $x = "6";
    is $x, 6, 'a value in the subset is converted';
}
{
    my Even() $x = 4;
    my $y := $x;
    throws-like { $y++ }, X::Coerce::Impossible, '++ through an alias';
    my &f = { $x++ };
    throws-like { f() }, X::Coerce::Impossible, '++ in a closure';
    is $x, 4, 'nothing was stored';
}
{
    my Int() $x = "4";
    $x++;
    ++$x;
    is $x, 6, 'a step of Int() works';
    my Str() $s = "a";
    $s++;
    is $s, "b", 'a step of Str() works';
}
