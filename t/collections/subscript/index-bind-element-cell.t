use Test;

# `my $x := @a[$i]` binds the element's own container. The bind names no
# variable of its own, so each bind must alias exactly the element it was
# given -- in a loop, after a rebind, through a typed declaration and through
# a further bind of the bound name.

plan 12;

{
    my @a = 1, 2, 3;
    my $x := @a[1];
    $x = 20;
    is @a[1], 20, 'assigning to the bound name writes the element';
    @a[1] = 21;
    is $x, 21, 'writing the element is seen through the bound name';
}

{
    my @a = <a b c>;
    for ^@a.elems -> $i {
        my $c := @a[$i];
        $c = $c.uc;
    }
    is @a.join, 'ABC', 'a per-iteration bind writes that iteration\'s element';
}

{
    my @a = 1, 2, 3;
    my $x := @a[0];
    $x := @a[2];
    $x = 30;
    is @a.join(','), '1,2,30', 'a rebind leaves the first element alone';
}

{
    my @a = <p q r>;
    loop (my Int $i = 0; $i < @a.elems; $i = $i + 1) {
        my Str $chunk := @a[$i];
        $chunk = $chunk ~ $i;
    }
    is @a.join(','), 'p0,q1,r2', 'a typed bind in a C-style loop aliases each element';
}

{
    my @a = 1, 2;
    throws-like { my Str $s := @a[0] }, X::TypeCheck::Binding,
        'a typed bind still checks the element\'s value';
}

{
    my @a = 5, 6;
    my $q := @a[1];
    my $n := $q;
    $n = 60;
    is @a[1], 60, 'a bind of the bound name reaches the element';
    is $q, 60, 'and the first bound name sees it';
}

{
    my %h = a => 1;
    my $v := %h<a>;
    $v = 10;
    is %h<a>, 10, 'a hash element bind writes through';
}

{
    my @a = 1, 2, 3;
    sub bump(@arr, $i) { my $e := @arr[$i]; $e++ }
    bump(@a, 0) for ^3;
    is @a[0], 4, 'a bind in a routine called repeatedly aliases its element';
}

{
    my @a = (1, 2), (3, 4);
    my $inner := @a[1];
    is $inner.elems, 2, 'binding an element that holds a list';
}

{
    my @a;
    my $x := @a[3];
    $x = 'z';
    is @a[3], 'z', 'a bind to a not-yet-existing element vivifies it on write';
}
