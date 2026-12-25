use Test;

# A `when`/`default` that ends a block gives the block its value, whatever the
# block belongs to (#23983).

plan 36;

{
    my $x = do if 1 { when * { 4 } };
    is $x, 4, 'when ends the block of do if';
    $x = do if 1 { default { 4 }; 5 };
    is $x, 4, 'default ends it before the last statement';
    $x = do if 0 { 1 } else { default { 5 } };
    is $x, 5, 'else block';
    $x = do if 0 { 1 } elsif 1 { default { 6 } };
    is $x, 6, 'elsif block';
    $x = do unless 0 { default { 7 } };
    is $x, 7, 'do unless';
    $x = (if 1 { default { 8 } });
    is $x, 8, 'a parenthesized if';
    $x = do if 5 -> $v { when * { $v } };
    is $x, 5, 'a block with a parameter';
    $x = do if 1 { my $z = 4; when * { $z } };
    is $x, 4, "the block's own variable";
    my @a = 1, 2;
    my @r = do if 1 { when * { |@a } }, 3;
    is-deeply @r, [1, 2, 3], 'a slip';
}

{
    sub f($x) { if $x { when 5 { "five" }; default { "d" } } }
    given 5 { is f(1), 'd', "the topic of a sub is its own" }
    sub g { if 1 { if 1 { default { 3 } } } }
    is g(), 3, 'a nested if';
    sub h($_) { if 1 { when 5 { uc "w" } }; "tail" }
    is h(5), 'tail', 'a clause ends only its own block';
    is (do given 5 { if 1 { when 5 { "a" } } }), 'a', 'an if at the end of a given';
    is-deeply (1..3).map({ if $_ > 1 { when 2 { "b" }; default { "c" } } else { "a" } }).List,
        <a b c>, 'in a map block';
}

{
    my $i = 0;
    my @r = do while $i++ < 3 { when $i == 2 { "two" } };
    is-deeply @r, [Bool::False, "two", Bool::False], 'do while: a clause that does not match is False';
    $i = 0;
    @r = do while $i++ < 3 { when $i == 2 { "two" }; "other" };
    is-deeply @r, ["other", "two", "other"], 'do while goes on after a clause';
    $i = 0;
    @r = do loop { last if $i++ > 1; default { $i } };
    is-deeply @r, [1, 2], 'do loop';
    $i = 0;
    @r = do repeat { default { $i } } while $i++ < 2;
    is-deeply @r, [0, 1, 2], 'do repeat';
    @r = (lazy for 1..4 { next if $_ == 2; when 3 { "t" }; $_ })[^3];
    is-deeply @r, [1, "t", 4], 'lazy for, with next';
    $i = 0;
    @r = do while $i++ < 3 { state $n = 0; $n++; default { $n } };
    is-deeply @r, [1, 2, 3], 'a state variable of the loop body';
    $i = 0;
    my $seen = '';
    @r = do while $i++ < 3 { NEXT { $seen ~= 'n' }; default { $i } };
    is-deeply @r, [1, 2, 3], 'a loop body with a NEXT phaser';
    is $seen, 'nnn', 'NEXT ran each time';
    $i = 0;
    @r = do while $i++ < 2 { default { h() }; sub h { $i * 2 } };
    is-deeply @r, [2, 4], 'a sub declared after the clause';
}

{
    my $x = do { CATCH { default { } }; when * { 4 } };
    is $x, 4, 'a block with CATCH';
    $x = do if 1 { CATCH { default { } }; when * { 4 } };
    is $x, 4, 'an if block with CATCH';
    $x = try { when * { 4 } };
    is $x, 4, 'try';
    sub f { CATCH { default { } }; when * { 4 } }
    is f(), 4, 'a sub with CATCH';
    my @r = do for 1..2 { CATCH { default { } }; when * { 4 } };
    is-deeply @r, [4, 4], 'a for body with CATCH';
    my $seen = '';
    $x = do { CONTROL { default { $seen ~= 'c' } }; when * { 4 } };
    is $x, 4, 'a block with CONTROL';
    is $seen, '', 'CONTROL does not see a clause end';
    { CONTROL { default { $seen ~= 'c' } }; succeed 5 }
    is $seen, 'c', 'CONTROL sees a succeed statement';
}

{
    my $said = '';
    given 5 { if 1 { when 5 { $said ~= 'in ' } }; $said ~= 'after' }
    is $said, 'in after', 'a statement if goes on after its clause';
}

{
    my $n = 0;
    .++ for do { when True { $n } };
    is $n, 1, 'a clause of a do block hands out its variable';
    .++ for do if 1 { when True { $n } };
    is $n, 2, 'a clause of an if block';
    .++ for do { CATCH { default { } }; when True { $n } };
    is $n, 3, 'a clause of a block with CATCH';
    .++ for do if 1 { my $n = 7; when True { $n } };
    is $n, 3, "not the variable that the block's own hides";
}
