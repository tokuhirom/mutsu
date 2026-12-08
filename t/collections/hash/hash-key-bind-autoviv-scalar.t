use Test;

plan 6;

# `$d<k> := $e` on an undefined scalar autovivifies a Hash whose element IS
# `$e`'s container, as it is on an existing Hash (#20500).

{
    my $e = 1;
    my $d;
    $d<k> := $e;
    $e = 7;
    is $d<k>, 7, 'a write to the source shows through the element';
    $d<k> = 3;
    is $e, 3, 'a write to the element shows through the source';
}

{
    sub f { my $x; my $y = 2; $x<z> := $y; $y = 4; $x<z> }
    is f(), 4, 'inside a routine';
}

{
    my $o;
    $o<k> := 42;
    is $o<k>, 42, 'a bound literal';
}

{
    my $g = 1;
    my $s;
    $s<a><b> := $g;
    $g = 8;
    is $s<a><b>, 8, 'a nested autovivified hash';
}

{
    my $v = 1;
    my $w;
    $w{'x'} := $v;
    $v = 6;
    is $w<x>, 6, 'a braced key';
}
