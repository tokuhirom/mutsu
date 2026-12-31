use Test;

# A regex that interpolates a list reads the results of `.map` in it first.

plan 18;

{
    my @a = 1, 2;
    my $s = @a.map({ $_ * 2 });
    is ("2 4" ~~ /$s/).gist, '｢2 4｣', '"2 4" ~~ /$s/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("2 4" ~~ /@x/).gist, '｢2 4｣', '"2 4" ~~ /@x/';
}

{
    my @a = 1, 2;
    my $x = [@a.map({ $_ * 2 }),];
    is ("2 4" ~~ /@$x/).gist, '｢2 4｣', '"2 4" ~~ /@$x/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }), 1];
    is ("2 4" ~~ /@x/).gist, '｢2 4｣', '"2 4" ~~ /@x/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    my $r = rx/@x/;
    is ("2 4".match($r)).gist, '｢2 4｣', '"2 4".match($r)';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("2 4".subst(/@x/,"c")).gist, 'c', '"2 4".subst(/@x/,"c")';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    $_ = "2 4";
    s/@x/c/;
    is ($_).gist, 'c', 'my @x = [@a.map({ $_ * 2 }),]; $_ = "2 4"; s/@x/c/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("2 4" ~~ /"@x[]"/).gist, '｢2 4｣', '"2 4" ~~ /"@x[]"/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("2 4" ~~ /"$@x"/).gist, '｢2 4｣', '"2 4" ~~ /"$@x"/';
}

{
    my @a = 1, 2;
    my $s = @a.map({ $_ * 2 });
    is ("2 4" ~~ /"$s"/).gist, '｢2 4｣', '"2 4" ~~ /"$s"/';
}

{
    my @a = 1, 2;
    my $s = @a.map({ $_ * 2 });
    is ("2 4" ~~ /$($s)/).gist, '｢2 4｣', '"2 4" ~~ /$($s)/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("2 4" ~~ /@(@x)/).gist, '｢2 4｣', '"2 4" ~~ /@(@x)/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("2 4" ~~ /$(@x[0])/).gist, '｢2 4｣', '"2 4" ~~ /$(@x[0])/';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("a2 4b".split(/@x/)).gist, '(a b)', '"a2 4b".split(/@x/)';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    is ("a2 4b".comb(/@x/)).gist, '(2 4)', '"a2 4b".comb(/@x/)';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    sub f { "2 4" ~~ /@x/ };
    is (f).gist, '｢2 4｣', 'my @x = [@a.map({ $_ * 2 }),]; sub f { "2 4" ~~ /@x/ }';
}

{
    my @a = 1, 2;
    my @x = [@a.map({ $_ * 2 }),];
    my $c = { m/@x/ };
    $_ = "2 4";
    is ($c("2 4")).gist, '｢2 4｣', '$c("2 4")';
}

{
    sub f(@x) { "2 4" ~~ /@x/ };
    my @a=1,2;
    is (f([@a.map({ $_ * 2 }),])).gist, '｢2 4｣', 'f([@a.map({ $_ * 2 }),])';
}
