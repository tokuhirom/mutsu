use Test;

# A sigilless parameter given an `@` / `%` variable is that very aggregate.

{
    my @a = 1, 2, 3;
    my %h = a => 1;
    sub same(\h, \o) { h =:= o }
    sub what(\h) { h.VAR.^name ~ ' ' ~ h.^name }
    for ^3 {
        ok same(@a, @a), 'the array itself';
        ok same(%h, %h), 'the hash itself';
        is what(@a), 'Array Array', 'no Scalar around the array';
        is what(%h), 'Hash Hash', 'nor around the hash';
    }
}

{
    sub elem(\h, $i, $v) { h[$i] = $v; h.elems }
    sub key(\h, $k, $v) { h{$k} = $v; h.elems }
    sub push-it(\h, $v) { h.push($v) }
    sub del(\h, $k) { h{$k}:delete }
    my @a = 1, 2, 3;
    my %h = a => 1;
    for ^3 {
        elem(@a, $_, 'x'); push-it(@a, $_); key(%h, "k$_", $_);
    }
    is-deeply @a, ['x', 'x', 'x', 0, 1, 2], 'element stores and pushes reach the array';
    is-deeply %h, %(a => 1, k0 => 0, k1 => 1, k2 => 2), 'key stores reach the hash';
    is del(%h, 'k1'), 1, 'a deleted value is answered';
    is %h.keys.sort.join(','), 'a,k0,k2', 'and the key is gone';
}

{
    sub set(\h, $v) { h = $v, $v; h.elems }
    sub set-pair(\h, $v) { h = v => $v; h.elems }
    sub empty(\h) { h = (); h.elems }
    sub nil(\h) { h = Nil; h.elems }
    my @a = 1, 2, 3;
    my %h = a => 1;
    my @alias := @a;
    for 5, 6, 7 {
        is set(@a, $_), 2, 'an assignment answers the new contents';
        is-deeply @a, [$_, $_], 'and stores into the array';
        is-deeply @alias, [$_, $_], 'which its other names see';
        set-pair(%h, $_);
        is-deeply %h, %(v => $_), 'an assignment stores into the hash';
    }
    is empty(@a), 0, 'an empty list empties it';
    is-deeply @a, [], 'the array is empty';
    @a = 1, 2;
    is nil(@a), 1, 'Nil leaves one element';
    is @a.raku, '[Any]', 'as an assignment to the array does';
}

{
    sub set($h is raw) { $h = 3 }
    sub inc(\h) { h += 3; h }
    sub append(\h) { h ,= 4; h.elems }
    my @a = 1, 2, 3;
    for ^2 { dies-ok { set(@a) }, 'a raw $ parameter is not assignable' }
    inc(@a);
    is-deeply @a, [6], 'h += 3 stores into the array';
    append(@a);
    is @a.elems, 2, 'h ,= 4 too';
}

{
    sub inner(\h, $v) { h.push($v); h[0] = $v; h }
    sub outer(\h, $v) { inner(h, $v) }
    sub outer-same-node(\h) { inner(h, 9) =:= h }
    my @a = 1, 2;
    for 7, 8 { outer(@a, $_) }
    is-deeply @a, [8, 2, 7, 8], 'a relayed term is still the array';
    ok outer-same-node(@a), 'and comes back as the array';
    sub relay-set(\h) { sub (\g) { g = 1, 2, 3 }(h); h.elems }
    is relay-set(@a), 3, 'an assignment two calls down is seen in between';
    is-deeply @a, [1, 2, 3], 'and by the caller';
}

{
    sub relay-scalar(\h, $x) { my $s = h; $s.push($x); h.elems }
    sub relay-copy(\h) { my @c = h; @c.push(1); h.elems }
    sub relay-bind(\h) { my @c := h; @c.push(1); h.elems }
    sub param(@p) { @p.push(5); @p.elems }
    sub to-param(\h) { param(h) }
    sub rw($x is rw) { $x = 1 }
    sub to-rw(\h) { rw(h) }
    my @a = 1, 2;
    is relay-scalar(@a, 3), 3, 'a scalar assigned from the term shares it';
    is relay-copy(@a), 3, 'an array assigned from it is a copy';
    is relay-bind(@a), 4, 'an array bound to it is the array';
    is to-param(@a), 5, 'an @ parameter is bound to it';
    for ^2 { dies-ok { to-rw(@a) }, 'an rw parameter refuses it' }
    is @a.elems, 5, 'which changed nothing';
}

{
    sub loop-it(\h) { my @r; for h { @r.push($_ * 2) }; @r }
    sub loop-rw(\h) { for h { $_++ }; h }
    sub loop-arrow(\h) { my $n = 0; for h -> $x { $n += $x }; $n }
    sub map-it(\h) { h.map(* + 1).List }
    sub flat-it(\h) { (h, 1).flat.elems }
    sub list-it(\h) { (h, 1).elems }
    sub args(\h) { sub (*@x) { @x.elems }(h) }
    sub args1(\h) { sub (**@x) { @x.elems }(h) }
    sub slip(\h) { sub (*@x) { @x.elems }(|h) }
    sub to-str(\h) { "{h}" ~ h.Str }
    sub to-num(\h) { h + 0 }
    sub to-bool(\h) { h ?? 'y' !! 'n' }
    my @a = 1, 2, 3;
    my @e;
    for ^2 {
        is-deeply loop-it(@a), [2, 4, 6], 'for iterates the elements';
        is loop-arrow(@a), 6, 'with a parameter too';
        is-deeply map-it(@a), (2, 3, 4), 'map too';
        is flat-it(@a), 4, 'not itemized';
        is list-it(@a), 2, 'one item of a list';
        is args(@a), 3, 'flattened by *@';
        is args1(@a), 1, 'not by **@';
        is slip(@a), 3, 'slipped';
        is to-str(@a), '1 2 31 2 3', 'as a string';
        is to-num(@a), 3, 'as a number';
        is to-bool(@a), 'y', 'as a boolean';
        is to-bool(@e), 'n', 'as a boolean, empty';
    }
    loop-rw(@a);
    is-deeply @a, [2, 3, 4], 'a loop over the term writes the elements';
}

{
    sub closure(\h) { return { h.push(1); h.elems } }
    sub closure-set(\h) { return -> $v { h = $v, $v, $v; h.elems } }
    my @a;
    my @b;
    my &pa = closure(@a);
    my &pb = closure(@b);
    pa(); pa(); pb();
    is @a.elems, 2, 'a closure keeps the array it was made for';
    is @b.elems, 1, 'each its own';
    my &s = closure-set(@b);
    is s(4), 3, 'an assignment in a closure';
    is-deeply @b, [4, 4, 4], 'reaches the array';
    is @a.elems, 2, 'and only that one';
}

{
    sub rec(\h, $n) { return h.elems if $n == 0; h.push($n); rec(h, $n - 1) }
    sub rec-new(\h, $n) { return h.elems if $n == 0; my @x = $n xx $n; rec-new(@x, $n - 1) + h.elems }
    my @a;
    is rec(@a, 5), 5, 'the same term name at every depth';
    is-deeply @a, [5, 4, 3, 2, 1], 'one array';
    is rec-new(@a, 3), 11, 'another array at every depth';
}

{
    my @a = 1, 2;
    my @b = 3, 4, 5;
    sub outer-write(\h) { @a.push(9); @a = |@a, 10; h.elems }
    is outer-write(@a), 4, 'a store under the outer name is seen by the term';
    sub outer-bind(\h) { @a := @b; h.elems }
    is outer-bind(@a), 4, 'a bind of the outer name is not';
    sub both(\x, \y) { x.push(1); y.elems }
    is both(@b, @b), 4, 'two terms, one array';
    sub swap(\x, \y) { (x, y) = (y.List, x.List); }
    my @p = 1, 2;
    my @q = 3;
    sub cross(\p, \q) { p.push(q.elems); q.push(p.elems) }
    cross(@q, @p);
    is-deeply (@p, @q), ([1, 2, 2], [3, 2]), 'terms named as other variables of the caller';
}

{
    my Int @t = 1, 2;
    my Int %t = a => 1;
    my int @n = 1, 2;
    sub set(\h, $v) { h[0] = $v }
    sub all(\h, $v) { h = $v, $v }
    sub of(\h) { h.of.^name }
    for ^2 {
        set(@t, 5);
        is-deeply @t[0], 5, 'a typed array';
        throws-like { set(@t, 'x') }, X::TypeCheck::Assignment, 'refuses another type';
        throws-like { all(@t, 'x') }, X::TypeCheck::Assignment, 'an assignment too';
        is of(@t), 'Int', 'its type';
        is of(%t), 'Int', 'the type of a hash';
        set(@n, 7);
        is @n[0], 7, 'a native array';
    }
    my @s[2;2] = (1, 2), (3, 4);
    sub shape(\h) { h[1;1] = 9; h.shape }
    is-deeply shape(@s), (2, 2), 'a shaped array';
    is @s[1;1], 9, 'is written';
}

{
    sub typed(Positional \h) { h.elems }
    sub typed-hash(Associative \h) { h.elems }
    sub cool(Int \h) { h }
    multi m(@a) { 'array' }
    multi m(\h) { 'term ' ~ h.^name }
    multi n(\h, 1) { 'one' }
    multi n(\h, $x) { h.push($x); 'other' }
    my @a = 1, 2, 3;
    my %h = a => 1;
    for ^2 {
        is typed(@a), @a.elems, 'a Positional term';
        is typed-hash(%h), 1, 'an Associative term';
        dies-ok { &cool(@a) }, 'an Int term refuses it';
        is m(@a), 'array', 'a multi';
        is m(%h), 'term Hash', 'its other candidate';
        is n(@a, 1), 'one', 'a literal beside it';
        is n(@a, 2), 'other', 'or not';
    }
    is @a.elems, 5, 'pushed twice';
}

{
    my @o is default(7) = 1, 2;
    sub nil-elem(\h) { h[0] = Nil; h[5] }
    is nil-elem(@o), 7, 'the default of the array';
    is @o[0], 7, 'for a Nil store too';
    our @g = 1, 2;
    sub g(\h) { h.push(3); @g.elems }
    is g(@g), 3, 'a package array';
    my @d = 1, 2;
    sub dyn(\h) { h.push(1) }
    class K { has @.l; has %.m; method go { K::add(@!l, 1); K::add(%!m, (a => 1)); @!l.elems + %!m.elems }
        our sub add(\h, $v) { h.push($v) } }
    is K.new.go, 2, 'attributes';
    sub ret(\h) is rw { h }
    ret(@d) = 5, 6;
    is-deeply @d, [5, 6], 'an rw answer is the array';
    ret(@d)[0] = 1;
    is-deeply @d, [1, 6], 'so is its element';
}

{
    sub term(\h, $v) { h[0] = $v }
    sub raw($h is raw, $v) { $h[0] = $v }
    sub relay(\h, $v) { term(h, $v) }
    sub local(\h, $v) { my \g = h; g[0] = $v }
    my %h = k => 1;
    for &term, &raw, &relay, &local -> &store {
        store(%h, (a => 5));
        is-deeply %h, %(a => 5), "index 0 of a hash is the hash ({&store.name})";
        dies-ok { store(%h, 5) }, 'which takes no odd list';
        %h = k => 1;
    }
    my $bound := %h;
    $bound[0] = b => 2;
    is-deeply %h, %(b => 2), 'a bound variable';
    my $held = %h;
    $held[0] = 5;
    is $held, 5, 'a scalar that holds the hash is assigned itself';
    is-deeply %h, %(b => 2), 'and the hash is not';
}

{
    sub store(\h, $v) { h[0] = $v }
    sub push-it(\h) { h.push(1) }
    sub name(\h) { h.^name }
    sub all(\h) { h = 7, 8 }
    my $x = 1;
    my @list := (1, 2);
    my @cells := ($x, 2);
    my %map := Map.new((a => 1));
    my @range := 1..3;
    for ^2 {
        throws-like { store(@list, 5) }, Exception, 'an array variable bound to a list: no store';
        throws-like { push-it(@list) }, Exception, 'no push';
        throws-like { all(@list) }, Exception, 'no assignment';
        is name(@list), 'List', 'its type';
        is name(@range), 'Range', 'one bound to a range';
        is name(%map), 'Map', 'a hash variable bound to a map';
        throws-like { store(@range, 5) }, Exception, 'which takes no store either';
        store(@cells, 5 + $_);
        is $x, 5 + $_, 'a list of containers does';
    }
    is-deeply @list, (1, 2), 'the list is as it was';
}

done-testing;
