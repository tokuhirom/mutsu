use Test;

# Writes below an element that holds a type object, and writes to a container
# that is bound to an element that does not exist yet.

plan 20;

{
    my %b = q => Any;
    %b<q>[0] = 8;
    is-deeply %b, { q => [8] }, 'a positional store into an entry that holds Any';
    my %c = q => Any;
    %c<q><z> = 8;
    is-deeply %c, { q => { z => 8 } }, 'an associative store';
    my @a = Any, 1;
    @a[0][1] = 8;
    is @a[0][1], 8, 'a store into an array element that holds Any';
    my %m = q => Mu;
    dies-ok { %m<q>[0] = 8 }, 'an entry that holds Mu refuses it';
}

{
    my $x;
    my $l = ($x, 3);
    $l[0][0] = 8;
    is-deeply $x, [8], 'a store below a variable in a List creates its array';
}

{
    my (@a, @b);
    @a[0] = 1;
    @b[1] := @a[3];
    is @a.elems, 1, 'a bind to a missing element creates nothing';
    @b[1] = 7;
    is @a[3], 7, 'a store reaches the element';
    is @b[1], 7, '... and the bound one reads it';
    @a[3] = 9;
    is @b[1], 9, 'and so does a store on the other side';
}

{
    my (%h, @l);
    @l[1] := %h<z>;
    @l[1] ~= 'x';
    is %h<z>, 'x', '~= creates the hash entry';
    my @m;
    @m[0] := %h<y>;
    @m[0] //= 4;
    is %h<y>, 4, '//= does';
    my @n;
    @n[0] := %h<w>;
    @n[0]++;
    is %h<w>, 1, '++ does';
}

{
    my (@a, %l);
    %l<q> := @a[2];
    %l<q>[1] = 3;
    is @a[2][1], 3, 'a nested store through a bound entry';
    my %m;
    %m<q> := @a[4];
    %m<q>.push(3);
    is %m.gist, '{q => [3]}', 'the gist shows what a bound entry holds';
}

{
    my %h;
    my %b = q => %h<z>, r => 1;
    %b<q>[0] = 8;
    is-deeply %b<q>, [8], 'a hash initializer copies a missing element';
    nok %h<z>:exists, '... and does not write to its source';
    my %c = q => %h<z>;
    %c<q> = 8;
    nok %h<z>:exists, '... with one Pair either';
}

{
    my $v = 1;
    sub g is rw { $v }
    my @a = [g(), 3];
    @a[0] = 5;
    is $v, 1, 'a list assignment copies what an is rw routine answers';
    my $a = [g(), 3];
    $a[0] = 5;
    is $v, 1, '... and so does an array composer';
    g() = 2;
    is $v, 2, 'the routine itself is assignable';
}
