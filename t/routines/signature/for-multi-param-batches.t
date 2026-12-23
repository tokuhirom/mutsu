use Test;

# A multi-parameter `for` binds each batch straight out of the item list.

plan 11;

{
    my @got;
    for <a b c>.kv -> $i, $x { @got.push("$i$x") }
    is @got.join(' '), '0a 1b 2c', '.kv binds index and value';
}
{
    my $n = 0;
    my @got;
    for <a b c d>.kv -> $i, $x {
        redo if $n++ == 1;
        @got.push("$i$x");
    }
    is @got.join(' '), '0a 1b 2c 3d', 'redo binds the same batch again';
}
{
    my @got;
    sub short() { for (1, 2, 3).list -> $a, $b { @got.push("$a$b") } }
    throws-like { short() }, Exception, message => /'Too few positionals'/,
        'a batch shorter than the parameters dies';
    is @got.join(' '), '12', '... after the full batches ran';
}
{
    my @subs;
    for (1, 2, 3, 4).list -> $a, $b { @subs.push({ $a * 10 + $b }) }
    is @subs.map({ .() }).join(' '), '12 34', 'a closure keeps its own batch';
}
{
    my @src = 1, 2, 3, 4;
    my @got;
    for @src.map(* + 0).eager -> $a, $b { @src = (); @got.push($a + $b) }
    is @got.join(' '), '3 7', 'the body emptying the source array does not touch the items';
}
{
    my @got;
    for (1..9).list -> $a, $b, $c { next if $a == 4; last if $a > 6; @got.push($a + $b + $c) }
    is @got.join(' '), '6', 'next and last';
}
{
    my @pulled = lazy gather { for (1..6).list -> $a, $b { take $a; take $b } }
    is @pulled[0], 1, 'a take in the body suspends the loop';
    is @pulled[3], 4, '... and it resumes in the next batch';
    is @pulled[^6].join(' '), '1 2 3 4 5 6', '... and loses nothing';
}
{
    my $l = (do for (1, 2, 3, 4).list -> $a, $b { $b, $a }).join('|');
    is $l, '2 1|4 3', 'a collecting loop';
}
