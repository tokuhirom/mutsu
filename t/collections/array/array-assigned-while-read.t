use Test;

# Rakudo's iterator holds the storage an Array had when the reading began, so
# code run in between that assigns the array wholesale does not change what is
# read next. A push or an element store is seen (#23222).

subtest 'a callback assigns the array during a partial pull', {
    my @a = 1, 2, 3;
    my $s = @a.map({ @a = 7, 8 if $_ == 1; $_ * 10 });
    is $s[0], 10, 'the first element';
    is-deeply $s.List, (10, 20, 30), 'the rest of the old elements';
    is-deeply @a, [7, 8], 'the array has the new ones';

    @a = 1, 2, 3;
    $s = @a.grep({ @a = 7, 8 if $_ == 1; True });
    is $s[0], 1, 'grep';
    is-deeply $s.List, (1, 2, 3), '... and its rest';

    @a = 1, 2, 3;
    my $i = @a.map({ @a = () if $_ == 1; $_ }).iterator;
    is-deeply ($i.pull-one xx 3).List, (1, 2, 3), 'an iterator';
    ok $i.pull-one =:= IterationEnd, '... which ends there';

    @a = 1, 2, 3;
    $s = @a.map(* + 1).grep({ @a = 7, 8, 9 if $_ == 2; True });
    is $s[0], 2, 'a chain';
    is-deeply $s.List, (2, 3, 4), '... and its rest';

    @a = 1, 2, 3;
    $s = @a.map({ @a.push(4) if $_ == 1; $_ });
    is $s[0], 1, 'a push';
    is-deeply $s.List, (1, 2, 3, 4), '... is seen';

    @a = 1, 2, 3;
    $s = gather { for @a { @a = 7, 8 if $_ == 1; take $_ } };
    is $s[0], 1, 'a gather';
    is-deeply $s.List, (1, 2, 3), '... and its rest';
}

subtest 'a write to $_ stays with the element the callback was called on', {
    my @a = 1, 2, 3;
    my $s = @a.map({ @a = 7, 8, 9 if $_ == 1; $_++; $_ });
    is $s[0], 2, 'a partial pull';
    is-deeply @a, [7, 8, 9], '... leaves the new contents alone';
    @a = 1, 2, 3;
    is-deeply @a.map({ @a = 7, 8, 9 if $_ == 1; $_++; $_ }).List, (2, 3, 4), 'a full one';
    is-deeply @a, [7, 8, 9], '... too';
}

subtest 'eager methods', {
    my @a = 1, 2, 3;
    is @a.first({ @a = 7, 8 if $_ == 1; $_ == 2 }), 2, 'first';
    @a = 1, 2, 3;
    is-deeply @a.deepmap({ @a = 7, 8 if $_ == 1; $_ * 10 }), [10, 20, 30], 'deepmap';
    @a = 1, 2, 3;
    is-deeply @a.duckmap({ @a = 7, 8 if $_ == 1; $_ * 10 }), [10, 20, 30], 'duckmap';
    @a = 1, 2, 3;
    is-deeply @a.nodemap({ @a = 7, 8 if $_ == 1; $_ * 10 }), (10, 20, 30), 'nodemap';
    @a = 1, 2, 3;
    is-deeply @a.deepmap({ @a.push(4) if $_ == 1; $_ }), [1, 2, 3, 4], 'deepmap sees a push';
    my %h = a => 1;
    is-deeply %h.deepmap({ %h = (b => 2); $_ + 1 }), {a => 2}, 'deepmap over a hash';
}

subtest 'for over a shaped array', {
    my @g[3] = 1, 2, 3;
    my @r;
    for @g { @g = 7, 8, 9 if $_ == 1; @r.push($_) }
    is-deeply @r, [1, 2, 3], 'the old elements';
    is @g.join(','), '7,8,9', 'the array has the new ones';
    $_++ for @g;
    is @g.join(','), '8,9,10', 'the topic still writes the array';
}

subtest 'for over a native array', {
    my int @n = 1, 2, 3;
    my @r;
    for @n { @n = 7, 8 if $_ == 1; @r.push($_ + 0) }
    is-deeply @r, [7, 8], 'the topic is a reference to the slot';
    @n = 1, 2, 3;
    @r = ();
    for @n { @n = () if $_ == 1; @r.push($_ + 0) }
    is-deeply @r, [0], 'a slot past the end reads as zero';
    @n = 1, 2, 3;
    $_++ for @n;
    @n = 7, 8;
    @n.push(9);
    is-deeply @n.List, (7, 8, 9), 'the array itself holds what was assigned';
    @n = 1, 2, 3;
    @r = ();
    for @n { @n.shift if $_ == 1; @r.push($_ + 0) }
    is-deeply @r, [2, 3], 'shift changes the value in the topic slot';
    @n = 1, 2, 3;
    for @n -> $v is rw { @n.shift if $v == 1; $v += 5 }
    is-deeply @n.List, (7, 8), 'rw writes back by position after a shift';
    my str @s = 'a', 'b';
    for @s { @s.unshift('z'); is $_, 'z', 'a native str topic sees unshift'; last }
    my num @f = 1e0, 2e0;
    for @f { @f.splice(0, 1); is $_, 2e0, 'a native num topic sees splice'; last }
    my uint8 @u = 1;
    for @u { @u.pop; is $_, 0, 'the removed slot reads as zero'; $_ = 257 }
    is @u[0], 1, 'recreating the slot observes its native width';
    my $alias := @n[0];
    for @n { $_ = 9; last }
    is $alias, 9, 'a positional write keeps an existing binding';
    my @read;
    for @n { @read.push({ $_ }) }
    @n.shift;
    is-deeply @read.map({ $_() }).List, (8, 0), 'captured topics keep their positions';
    my @boxed = 1, 2;
    for @boxed { @boxed.shift; is $_, 1, 'a boxed topic stays with its element'; last }
}

done-testing;
