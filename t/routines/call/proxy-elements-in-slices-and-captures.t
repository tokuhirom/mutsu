use Test;

# An element or an argument bound to a Proxy is stored through it by every form
# of element assignment, and a `|c` holds the Proxy itself.

plan 24;

my $v = 3;
my $p := Proxy.new(FETCH => { $v }, STORE => -> $, \n { $v = n });
sub reset() { $v = 3 }

{
    my @a = 1, 2;
    @a[1] := $p;
    @a[0, 1] = 5, 6;
    is $v, 6, 'a slice of two';
    is @a, (5, 6), '... and both elements hold their value';
    @a[0..1] = 7, 8;
    is $v, 8, 'a range';
    @a[*] = 9, 10;
    is $v, 10, 'all elements';
    @a[0, 1] = @a[1, 0];
    is @a, (10, 9), 'a swap reads both values first';
    @a[0, 1] = (4,);
    nok $v.defined, 'an element without a value is undefined';
    reset;
}
{
    my %h = a => 1;
    %h<b> := $p;
    %h<a b> = 5, 6;
    is $v, 6, 'a slice of a hash';
    is %h<a>, 5, '... and its plain entry';
    reset;
}
{
    my @a = [1, 2], [3, 4];
    @a[0][1] := $p;
    @a[0;1] = 5;
    is $v, 5, 'one element two dimensions deep';
    @a[0;0,1] = 7, 8;
    is $v, 8, 'a slice two dimensions deep';
    is @a[0], (7, 8), '... and the row';
    my %h;
    %h<a><b> := $p;
    %h{'a';'b'} = 5;
    is $v, 5, 'a hash two dimensions deep';
    my @s[2];
    @s[0] := $p;
    @s[0, 1] = 9, 6;
    is $v, 9, 'a slice of a shaped array';
    reset;
}
{
    my $c = \($p, a => $p);
    $c[0] = 9;
    is $v, 9, 'a positional of a Capture';
    $c<a> = 8;
    is $v, 8, 'a named argument of a Capture';
    is $c.raku, '\(8, :a(8))', '.raku of a Capture fetches';
    ok $c eqv \(8, a => 8), 'eqv of a Capture fetches';
    reset;
}
{
    sub store(|c) { c[0] = 9 }
    store($p);
    is $v, 9, 'a |c parameter holds the Proxy';
    sub inner($x is rw) { $x = 4 }
    sub outer(|c) { inner(|c) }
    outer($p);
    is $v, 4, 'and passes it on';
    sub late(|c) { $v = 6; c[0] }
    is late($p), 6, 'and is read late';
    sub value(|c($a, $b)) { $a + $b }
    is value($p, 5), 11, 'a sub-signature binds its value';
}
{
    my $x = 1;
    my $c = \($x);
    $c[0;0] = 5;
    is $x, 5, '$c[0;0] of a scalar';
    my @b = 1, 2;
    my $d = \(@b);
    $d[0;1] = 9;
    is @b, (1, 9), '$c[0;1] of an array';
    my @m[2;2] = (1, 2), (3, 4);
    my $e = \(@m);
    $e[0;1;0] = 7;
    is @m[1;0], 7, 'three subscripts, the array shaped';
}
