use Test;

# An Array or a Hash that a method answers is a container: a list assignment
# to the call replaces its contents.
plan 13;

{
    my $x = [1];
    my $p = $x => 2;
    $p.key = 3;
    is-deeply $x, [3], 'the key of a Pair is the Array itself';
    my $q = [1, 2] => 3;
    $q.key = 7, 8;
    is $q.gist, '[7 8] => 3', 'an Array literal as the key';
    my $h = { a => 1 };
    my $r = $h => 2;
    $r.key = (b => 2);
    is-deeply $h, { b => 2 }, 'a Hash as the key';
    my $n = 1;
    my $s = $n => 2;
    throws-like { $s.key = 3 }, X::Assignment::RO, 'a number is no container';
    is $n, 1, 'and stays as it is';
}
{
    my $l = ([1], { a => 1 }, 2, [4]);
    $l.head = 5;
    is-deeply $l[0], [5], 'the Array at the head of a List';
    $l.tail = 6, 7;
    is-deeply $l[3], [6, 7], 'the one at its tail';
    $l.first(Hash) = (b => 2);
    is-deeply $l[1], { b => 2 }, 'the Hash that .first finds';
    throws-like { $l.first(Int) = 0 }, X::Assignment::RO, 'a value in a List is refused';
}
{
    my @a = 1, 2;
    lives-ok { @a.Array = 5 }, 'a new Array takes the assignment';
    is-deeply @a, [1, 2], 'which does not reach the first one';
    my $m = Map.new((a => 1));
    throws-like { $m.self = 2 }, X::Assignment::RO, 'a Map is no container';
    is $m<a>, 1, 'and keeps its value';
}
