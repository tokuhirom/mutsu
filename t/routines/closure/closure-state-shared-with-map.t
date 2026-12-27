use Test;

# A block has its `state` variables in common with every caller: a direct call,
# `.map`, `.grep` and `.first` count on together (#25017).

plan 13;

{
    my @r;
    my $c = -> $x { state $n = 0; @r.push: ++$n; $x };
    $c(1); (1,2,3).map($c).sink; (1,2).grep($c).sink; $c(1);
    is @r.join(' '), '1 2 3 4 5 6 7', 'a pointy block';
}
{
    my @r;
    my $c = { state $n = 0; @r.push: ++$n; $_ };
    $c(1); (1,2,3).map($c).sink; (1,2).first($c); $c(1);
    is @r.join(' '), '1 2 3 4 5 6', 'a bare block and .first';
}
{
    my @r;
    my $c = { @r.push: ++$; $_ };
    $c(1); (1,2,3).map($c).sink; $c(1);
    is @r.join(' '), '1 2 3 4 5', 'a bare $';
}
{
    my @r;
    my $c = -> $x { state @a; @a.push: $x; @r.push: +@a; $x };
    $c(1); (1,2,3).map($c).sink; $c(1);
    is @r.join(' '), '1 2 3 4 5', 'an array';
}
{
    my @r;
    my $c = -> $x { ENTER { state $n = 0; @r.push: ++$n }; $x };
    $c(1); (1,2,3).map($c).sink; $c(1);
    is @r.join(' '), '1 2 3 4 5', 'in an ENTER block';
}
{
    my @r;
    my $c = -> $x { { state $n = 0; @r.push: ++$n }; { state $n = 5; @r.push: ++$n }; $x };
    $c(1); (1,2).map($c).sink; $c(1);
    is @r.join(' '), '1 6 1 6 1 6 1 6', 'inner blocks still start afresh';
}
{
    my @r;
    sub mk { -> $x { state $n = 0; @r.push: ++$n; $x } }
    my $a = mk; my $b = mk;
    $a(1); (1,2).map($b).sink; (1,2).map($a).sink; $b(1);
    is @r.join(' '), '1 1 2 2 3 3', 'each clone has its own';
}
{
    my @r;
    my $c = -> $x { state $n = 0; LEAVE { @r.push: 'L' }; @r.push: ++$n; $x };
    $c(1); (1,2).map($c).sink; $c(1);
    is @r.join(' '), '1 L 2 L 3 L 4 L', 'a block with a LEAVE';
}
{
    my @r;
    (1,2,3).map({ state $n = 0; LEAVE { @r.push: 'L' }; @r.push: ++$n; $_ }).sink;
    is @r.join(' '), '1 L 2 L 3 L', 'a block literal with a LEAVE';
}
{
    my @r;
    (1,2,3).grep({ state $n = 0; KEEP { @r.push: 'K' }; @r.push: ++$n; True }).sink;
    is @r.join(' '), '1 K 2 K 3 K', '.grep with a KEEP';
}
{
    my @r;
    (1,2,3).map({ state $n = 5; my class Q { }; @r.push: ++$n; $_ }).sink;
    is @r.join(' '), '6 7 8', 'a block that declares a class';
}
{
    my @r;
    (1,2,3).map({ my enum E <a b>; state @a; @a.push: $_; @r.push: +@a; $_ }).sink;
    is @r.join(' '), '1 2 3', 'an array in a block that declares an enum';
}
{
    my @r;
    for 1..2 { (1,2).map({ state $n = 0; LEAVE { }; @r.push: ++$n; $_ }).sink }
    is @r.join(' '), '1 2 1 2', 'each .map statement clones its block';
}
