use Test;

# Nothing starts the `state` variables of an ENTER block afresh (#25014): the
# clones of a closure share them, and so do the clones of a nested routine. Two
# routines of one name do not.

plan 10;

{
    my @r;
    sub mk { return { ENTER { state $n = 0; @r.push: ++$n } } }
    my $a = mk; my $b = mk;
    $a(); $a(); $b(); $a();
    is @r.join(' '), '1 2 3 4', 'clones of a block share the variable';
}
{
    my @r;
    sub mk2 { return sub { ENTER { state @a; @a.push: 1; @r.push: +@a } } }
    my $a = mk2; my $b = mk2;
    $a(); $b(); $a();
    is @r.join(' '), '1 2 3', 'an array, in clones of an anonymous sub';
}
{
    my @r;
    sub mk3 { return { ENTER { once @r.push: 'o'; @r.push: ++$ } } }
    my $a = mk3; my $b = mk3;
    $a(); $b(); $a();
    is @r.join(' '), 'o 1 2 3', 'once and $';
}
{
    my @r;
    sub mk4 { return { my $x = ENTER { state $n = 0; ++$n }; @r.push: $x } }
    my $a = mk4; my $b = mk4;
    $a(); $b(); $a();
    is @r.join(' '), '1 2 3', 'an ENTER written as a term';
}
{
    my @r;
    sub mk5 { return { ENTER { state $n = 0; @r.push: ++$n }; state $m = 0; @r.push: ++$m } }
    my $a = mk5; my $b = mk5;
    $a(); $b(); $a();
    is @r.join(' '), '1 1 2 1 3 2', 'a state variable of the closure itself is its own';
}
{
    my @r;
    for 1..2 {
        my sub nested { ENTER { state $n = 0; @r.push: ++$n } }
        nested; nested;
    }
    is @r.join(' '), '1 2 3 4', 'clones of a nested routine';
}
{
    my @r;
    { my sub same { ENTER { state $n = 0; @r.push: ++$n } }; same }
    { my sub same { ENTER { state $n = 0; @r.push: ++$n } }; same }
    is @r.join(' '), '1 1', 'two routines of one name have a variable each';
}
{
    my @r;
    { my sub same { my $x = ENTER { state $n = 0; ++$n }; @r.push: $x }; same }
    { my sub same { my $x = ENTER { state $n = 0; ++$n }; @r.push: $x }; same }
    is @r.join(' '), '1 1', 'the same with an ENTER written as a term';
}
{
    my @r;
    my class C {
        method k { my $v = { ENTER { state $n = 0; @r.push: ++$n } }; $v() }
        method j { my $v = { ENTER { state $n = 0; @r.push: ++$n } }; $v() }
    }
    C.k; C.j; C.k;
    is @r.join(' '), '1 1 2', 'closures of two methods';
}
{
    my @r;
    sub gg { gather { ENTER { state $n = 0; @r.push: ++$n }; take 1 } }
    gg.elems; gg.elems;
    is @r.join(' '), '1 2', 'the block of a gather';
}
