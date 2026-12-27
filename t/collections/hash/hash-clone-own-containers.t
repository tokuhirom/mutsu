use Test;

# `.clone` of a hash, an array or a Pair holds its values in containers of its own, whatever wrote
# to or bound the elements of the source before.

plan 16;

{
    my %h = a => 1, b => 2;
    $_++ for %h.values;
    my $c := %h.clone;
    $c<a> = 9;
    is-deeply %h, {a => 2, b => 3}, 'after a loop that wrote to the values';
    is-deeply $c, {a => 9, b => 3}, '... the clone has the new value';
    $_++ for $c.values;
    is-deeply %h, {a => 2, b => 3}, '... and a loop over the clone stays there';
}
{
    my $h = {name => 'x'};
    my $r := $h<name>;
    my $c = $h.clone;
    $c<name> = 'y';
    is-deeply $h, {name => 'x'}, 'with a bound element';
    $r = 'z';
    is-deeply $h, {name => 'z'}, '... which stays the source\'s';
    is-deeply $c, {name => 'y'}, '... only';
}
{
    my $h = {name => 'x', list => [1]};
    $h.deepmap({ $_ });
    my $c = $h.clone;
    $c<name> = 'y';
    is $h<name>, 'x', 'after a deepmap';
    $c<list>.push: 2;
    is-deeply $h<list>, $[1, 2], '... the copy is a shallow one';
}
{
    my Int %h = a => 1;
    my $r := %h<a>;
    my $c := %h.clone;
    $c<a> = 2;
    is %h<a>, 1, 'a typed hash';
    dies-ok { $c<a> = 'x' }, '... whose clone keeps the type';
    my %o{Int} = 1 => 2;
    my $s := %o{1};
    my $d := %o.clone;
    $d{1} = 3;
    is %o{1}, 2, 'an object hash';
}
{
    my @a = 1, 2;
    $_++ for @a;
    my $c := @a.clone;
    $_++ for $c.values;
    is-deeply @a, [2, 3], 'an array';
    is-deeply $c, [3, 4], '... and its clone';
}
{
    my Int $x = 1;
    my $p = :$x;
    my $c = $p.clone;
    $c.value = 5;
    is-deeply ($p.value, $c.value, $x), (1, 5, 1), 'a Pair';
    dies-ok { $c.value = 'x' }, '... whose clone keeps the type';
    my $l = ($x, 2).clone;
    $x = 7;
    is $l[0], 7, 'a List keeps the containers it is made of';
}
