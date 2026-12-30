use Test;

# `next`, `last`, `redo` and `succeed` where a phaser, a statement prefix or a
# built-in's block is what they leave (#25675).

plan 36;

{
    my @r;
    for 1..3 { LAST { @r.push('L'); last; @r.push('no') }; @r.push($_) }
    is @r.join(' '), '1 2 3 L', '`last` in a LAST phaser ends the phaser';
}
is (do for 1..3 { NEXT { next }; $_ }).join(' '), '1 2 3', '`next` in a NEXT phaser keeps the value';
is (1..3).map({ NEXT { next }; $_ * 2 }).join(' '), '2 4 6', 'the same in a map';
is (1..4).map({ NEXT { last if $_ == 2 }; $_ }).join(' '), '1 2', '`last` in a NEXT phaser ends the map';
{
    my @r;
    (1..3).map({ LAST { @r.push('L'); last }; @r.push($_) }).eager;
    is @r.join(' '), '1 2 3 L', '`last` in the LAST phaser of a map';
}

is (do given 5 { when Int { succeed 'five'; 9 } }), 'five', '`succeed` in a `when`';
is (do given 5 { succeed 'early' if $_ == 5; when Int { 9 } }), 'early', '`succeed` beside a `when`';
{
    sub f($_) { when 5 { succeed 's'; 1 }; default { 2 } }
    is f(5), 's', '`succeed` in a sub with a `when`';
    is f(6), 2, 'its default';
}

is-deeply (once 5 for 1..3), (5, 5, 5), 'the value of `once ... for`';
is-deeply (try 5 for 1..3), (5, 5, 5), 'the value of `try ... for`';
{
    my $n = 0;
    is-deeply (try 5 while $n++ < 2), (5, 5), 'the value of `try ... while`';
    my @r;
    try @r.push($_) for 1..3;
    is @r.join(' '), '1 2 3', 'a sunk `try ... for` runs';
}

{
    my ($n, @r) = 0;
    for 1..4 -> $_, $y? { redo if $n++ < 1; @r.push($_) }
    is @r.join(' '), '1 3', '`redo` with `$_` among the parameters';
}
{
    my ($n, @r) = 0;
    for (1..4).lazy -> $_, $y? { redo if $n++ < 1; @r.push($_) }
    is @r.join(' '), '1 3', 'the same over a lazy list';
}

{
    my ($q, @r);
    for 1..3 -> $i { my $z = 1; $z = 7; $q := ($i == 2 and next); @r.push($z) }
    is @r.join(' '), '7 7', 'a `next` in the source of a `:=` leaves no mark behind';
    my $z = 1;
    my $b := do { for 1..3 { next if $_ == 2 }; $z };
    $b = 5;
    is $z, 5, 'a `next` in a loop inside the source leaves the binding alone';
}

is (1..4).classify({ last if $_ == 3; $_ %% 2 }).sort.gist, '(False => [1] True => [2])',
    '`last` ends a classify';
is (1..4).classify({ next if $_ == 3; $_ %% 2 }).sort.gist, '(False => [1] True => [2 3 4])',
    '`next` files the item where the one before went';
is (1..4).categorize({ last if $_ == 3; ($_ %% 2, 'all') })<all>.join(' '), '1 2', '`last` ends a categorize';
{
    my %h;
    %h.classify-list({ last if $_ == 3; $_ %% 2 ?? 'even' !! 'odd' }, 1..4);
    is-deeply %h, %( even => [2], odd => [1] ), '`last` ends a classify-list';
    my $n;
    is (1..4).classify({ $_ %% 2 }, :as({ last if $_ == 3; $n++; $_ })).elems, 2, '`last` in the :as block';
}
throws-like { (1..4).classify({ last; 1 }) }, Exception, message => /'last without loop construct'/,
    'the first item is asked before the loop starts';

{
    my $n = 0;
    is (3, 1, 2).sort({ $n++; |($_,) }).join(' '), '1 2 3', 'a key block that gives a Slip';
    is $n, 3, 'it runs once for each element';
    my @r;
    (3, 1, 2).sort({ NEXT @r.push('N'); LAST @r.push('L'); $_ }).eager;
    is @r.elems, 0, 'the loop phasers of a key block do not run';
}

ok Semaphore.new(<3>).try_acquire, 'Semaphore.new takes an IntStr';
{
    my class I is Int { }
    ok Semaphore.new(I.new(2)).try_acquire, 'an object of a subclass of Int';
    ok Semaphore.new(1 but role { }).try_acquire, 'an Int with a role';
}
is ThreadPoolScheduler.new(:max_threads(*)).max_threads, Inf, ':max_threads(*) sets no limit';

{
    my $again = 0;
    is-deeply (4, 1, 7).classify({ $_ > 2 }, :as({ redo if $again++ == 1; $_ * 10 })){True},
        [40, 70], '`redo` in the `:as` block of .classify runs it again';
}
{
    my @o;
    for 1..2 { LAST { @o.push("a") }; LAST { last }; LAST { @o.push("b") } }
    is @o.join, 'a', 'a `last` in a LAST phaser skips the ones after it';
}
{
    my @o;
    (1, 2).map({ LAST { @o.push("a") }; LAST { last }; LAST { @o.push("b") }; $_ }).eager;
    is @o.join, 'a', 'also in .map';
}
{
    my @o;
    for 1..2 { NEXT { @o.push("a") }; NEXT { next }; NEXT { @o.push("b") } }
    is @o.unique.join, 'b', 'a `next` in a NEXT phaser skips the ones that run after it';
}
{
    my @o;
    (1, 2).map({ NEXT { @o.push("a") }; NEXT { @o.push("b") }; $_ }).eager;
    is @o.join, 'baba', 'the NEXT phasers of a .map block run last to first';
}
{
    my $after = False;
    given 5 {
        try { given 5 { do { succeed 3 }; $after = True; when 6 { } } }
    }
    nok $after, 'a `succeed` in a `do` block does not go on in silence';
}
