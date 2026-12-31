use Test;

# A store into an item of a variable looks past the container that a `\h` bound
# to it, or a closure, reaches it through (#15786).

plan 30;

sub dies-as-it-was($what, $value, &store) {
    my $v = $value;
    throws-like { store($v) }, Exception, "$what dies";
    is-deeply $v, $value, '... and leaves the variable alone';
}

{
    my $p = (b => 5);
    dies-as-it-was 'h<a> = 9 on a Pair', $p, -> \v { my sub f(\h, :$n) { h<a> = 9 }; f(v, :n) };
    dies-as-it-was 'h<b> = 9 on a Pair', $p, -> \v { my sub f(\h, :$n) { h<b> = 9 }; f(v, :n) };
    dies-as-it-was 'h{"b"} += 2 on a Pair', $p, -> \v { my sub f(\h, :$n) { h{"b"} += 2 }; f(v, :n) };
    dies-as-it-was 'h[0] := 9 on a Pair', $p, -> \v { my sub f(\h, :$n) { h[0] := 9 }; f(v, :n) };
    dies-as-it-was 'h<a> := 9 on a Pair', $p, -> \v { my sub f(\h, :$n) { h<a> := 9 }; f(v, :n) };
    dies-as-it-was 'h<a b> = 7, 8 on a Pair', $p, -> \v { my sub f(\h, :$n) { h<a b> = 7, 8 }; f(v, :n) };
    dies-as-it-was 'h<a b> = 7, 8 on a Set', set(1), -> \v { my sub f(\h, :$n) { h<a b> = 7, 8 }; f(v, :n) };
}

sub pair-item(\h) { h<a> = 9 }
sub captured-pair($x) {
    my $v = $x;
    my $died = False;
    { pair-item($v); CATCH { default { $died = True } } }
    $died, $v
}
is-deeply captured-pair((b => 5)), (True, (b => 5)), 'without a named argument';
{
    my $v = (b => 5);
    my &c = { $v<a> = 9 };
    dies-ok { c() }, 'a Pair in a captured variable';
    is-deeply $v, (b => 5), '... which stays';
    $v = (b => [1, 2]);
    my &d = { $v<b> = [3, 4] };
    d();
    is-deeply $v, (b => [3, 4]), 'the array in a Pair takes the store';
}

sub from-end(\h) { h[*-1] = 9; 1 }
sub hash-slice(\h) { h<a b> = 7, 8; 1 }
sub array-in-block($x) { my $v = $x; { from-end($v) }; $v }
sub hash-in-block($x) { my $v = $x; { hash-slice($v) }; $v }
is-deeply array-in-block([1, 2]), [1, 9], 'the last item of an array from a parameter';
is-deeply hash-in-block({ a => 1 }), { a => 7, b => 8 }, 'a slice of a hash from a parameter';
is-deeply hash-in-block(Int), { a => 7, b => 8 }, 'a slice of an undefined value';
is-deeply hash-in-block(Any), { a => 7, b => 8 }, '... of Any';
{
    my $v = (b => 5);
    from-end($v);
    is-deeply $v, 9, 'the last item of a Pair is the variable';
}
{
    my $s = SetHash.new('a');
    my $t = $s;
    sub f(\h, :$n) { h<a b> = False, True }
    f($s, :n);
    is-deeply $s.keys.sort.List, ('b',), 'a slice of a SetHash';
    is-deeply $t.keys.sort.List, ('b',), '... which another variable holds too';
}
{
    my $b = BagHash.new('a');
    my $m = MixHash.new('a');
    sub f(\h) { h<a b> = 3, 2 }
    { f($b); f($m) }
    is-deeply $b.pairs.sort.List, (a => 3, b => 2), 'a slice of a BagHash';
    is-deeply $m.pairs.sort.List, (a => 3, b => 2), '... and of a MixHash';
}
{
    my %h = a => 1;
    my $alias = %h;
    sub f(\h) { h<a b> = 7, 8 }
    { f($alias) }
    is-deeply %h, { a => 7, b => 8 }, 'the hash itself takes the slice';
    is (|$alias,).elems, 2, 'the variable still holds a hash';
    my @l = $alias, 1;
    is @l.elems, 2, '... as one item';
}
