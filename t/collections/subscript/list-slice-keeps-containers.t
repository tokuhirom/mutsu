use Test;

# #19883: a positional slice of a List hands back the List's elements
# themselves, so an element that is a variable's container stays that
# container (rakudo), instead of the value it held at slice time.

plan 8;

{
    my $x = 1;
    my $c = ($x, 2, 3);
    my $s = $c[0..1];
    $x = 5;
    is $s[0], 5, 'a Range slice of a List keeps the container';
}
{
    my $y = 1;
    my $l = ($y, 2);
    my $u = $l[0, 1];
    $y = 9;
    is $u[0], 9, 'a list-index slice keeps it too';
}
{
    my $y = 1;
    my $l = ($y, 2, 3);
    my $u = $l[0..^2];
    $y = 4;
    is $u[0], 4, '... and an end-exclusive Range slice';
}
{
    my $r = 1;
    my $p = ($r, 2);
    my $sl = $p[0..0];
    $sl[0] = 8;
    is $r, 8, 'an assignment through the slice writes the variable';
}
{
    my $z = 1;
    my $m = ($z, 2);
    my $e = $m[0];
    $z = 4;
    is $e, 1, 'an element read assigned to a variable copies the value';
}
{
    my $c = (1, 2, 3);
    is-deeply $c[1..2], (2, 3), 'plain values slice as values';
}
{
    my @a = 1, 2;
    my $t = @a[0..1];
    @a[0] = 7;
    is $t[0], 7, 'an Array slice keeps its containers, as before';
}
{
    my $x = 1;
    my $c = ($x, 2);
    is-deeply $c[0..1].map(* + 1).List, (2, 3), 'the slice reads through its containers';
}
