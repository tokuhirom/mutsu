use Test;

# A block over several elements a time that computes with a captured array's
# element and a call, and the forms whose value is an element itself.

my @c = 10, 20, 30;
my %h = a => 1, b => 2;
my @f = -> $n { $n + 1 }, -> $n { $n * 2 }, -> $n { $n - 3 };
my &spread = -> *@a { @a.sum };

plan 22;

sub twice(&code) { code(); code() }

is-deeply twice({ @f.kv.map(-> $i, &f { @c[$i] * f(2) }).List }), (30, 80, -30), 'element times call';
is-deeply twice({ @f.kv.map(-> $i, &f { f(2) * @c[$i] }).List }), (30, 80, -30), 'call times element';
is-deeply twice({ @f.kv.map(-> $i, $f { @c[$i] + $f(2) }).List }), (13, 24, 29), 'a code value in a scalar';
my @args = 5,;
is-deeply twice({ @f.kv.map(-> $i, &f { @c[$i] * f(|@args) }).List }), (60, 200, 60), 'a spread argument';
is ([+] @f.kv.map(-> $index, &f { @c[$index] * f(|@args) })), 320, 'reduced';
is-deeply <a x b y>.map(-> $k, $v { %h{$k} + $v.chars }).List, (2, 3), 'hash element';
is-deeply (0, 1, 1, 2).map(-> $a, $b { @c[$a] < @c[$b] ?? @c[$a] + 1 !! 0 }).List, (11, 21), 'compared in a condition';
is-deeply (0, 5, 5, 1).map(-> $a, $b { @c[$a] ?? $b !! -$b }).List, (5, -1), 'as a condition';
is-deeply (0, 1, 5, 0).map(-> $a, $b { @c[$a] && $b }).List, (1, Any), 'as the left of &&';

# The value is the element: the container is handed out.
{
    my @d = 1, 2, 3, 4;
    my @r := (0, 1, 1, 2).map(-> $a, $b { $b > 1 ?? @d[$a] !! @d[$b] }).cache;
    is-deeply @r.List, (2, 2), 'elements that end a branch';
    $_ = 50 for (0, 1, 2, 3).map(-> $a, $b { $a ?? @d[$a] !! @d[$b] });
    is-deeply @d, [1, 50, 50, 4], 'and are their containers';
}
{
    my @d = 1, 2, 3, 4;
    $_++ for (0, 1, 2, 3).map(-> $a, $b { @d[$a] });
    is-deeply @d, [2, 2, 4, 4], 'the element as the tail';
    $_++ for (0, 1, 2, 3).map(-> $a, $b { @d[$a] < 3 ?? @d[$b] !! @d[$a] });
    is-deeply @d, [2, 3, 5, 4], 'compared, then handed out';
}
{
    my @d = 1, 0, 3, 4;
    my @s = (0, 1, 1, 2).map(-> $a, $b { @d[$a] || @d[$b] });
    is-deeply @s, [1, 3], 'either of two elements';
    $_ = 9 for (0, 1, 1, 2).map(-> $a, $b { @d[$a] || @d[$b] });
    is-deeply @d, [9, 0, 9, 4], 'handed out from ||';
}
{
    my @d = 1, 0, 3, 4;
    $_ = 9 for (0, 2, 1, 2).map(-> $a, $b { @d[$a] && @d[$b] });
    is-deeply @d, [1, 9, 9, 4], 'handed out from &&';
    is-deeply (0, 3, 1, 2).map(-> $a, $b { @d[$a] andthen @d[$b] }).List, (4, 9), 'andthen';
}
{
    my @d = 1, 2, 3, 4;
    my @l = (0, 1, 2, 3).map(-> $a, $b { $a ?? (@d[$a], 1) !! (@d[$b], 2) });
    @d = 7, 7, 7, 7;
    is-deeply @l.map(*.elems).List, (2, 2), 'a list with an element in a branch';
}

# A failing element, and one that leaves the block.
is-deeply (0, 1, 9, 1).map(-> $a, $b { (@c[$a] // -1) * $b }).List, (10, -1), 'a missing element';
is-deeply (0, 1, 1, 2).map(-> $a, $b { next if @c[$a] == 20; @c[$b] + 0 }).List, (20,), 'next';
my $seen = 0;
is-deeply (0, 1, 1, 2).map(-> $a, $b { @c[$a] * ++$seen }).List, (10, 40), 'a captured counter';
is $seen, 2, 'which the block changes';
