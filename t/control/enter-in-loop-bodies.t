use Test;

# `ENTER my $t = ...` in a loop body declares the variable in the body, and a
# routine cannot return from its own ENTER or PRE phaser (#23760).

plan 33;

{
    my @r;
    for 1..3 { ENTER my $t = $_; @r.push($t) }
    is @r, '1 2 3', 'for: the variable of an ENTER is seen by the body';
    @r = ();
    for 1..3 -> $x { ENTER my $t = $x; @r.push($t) }
    is @r, '1 2 3', '... with a named parameter';
    @r = ();
    my $i = 0;
    while $i++ < 3 { ENTER my $t = $i; @r.push($t) }
    is @r, '1 2 3', '... in while';
    @r = ();
    loop (my $j = 0; $j < 3; $j++) { ENTER my $t = $j; @r.push($t) }
    is @r, '0 1 2', '... in loop';
    @r = ();
    $i = 0;
    repeat { ENTER my $t = $i; @r.push($t) } while $i++ < 2;
    is @r, '0 1 2', '... in repeat';
}
{
    my @r;
    for 1..2 { ENTER my @t = $_, 9; @r.push(@t.join('-')) }
    is @r, '1-9 2-9', 'an array';
    @r = ();
    for 1..2 { ENTER my ($a, $b) = $_, 9; @r.push("$a-$b") }
    is @r, '1-9 2-9', 'a list of variables';
    @r = ();
    for 1..2 { ENTER my $t := $_; @r.push($t) }
    is @r, '1 2', 'a bound variable';
    @r = ();
    for 1..2 { ENTER (my $t = $_); @r.push($t) }
    is @r, '1 2', 'a declaration in parentheses';
    @r = ();
    for 1..2 { ENTER state $t = $_; @r.push($t) }
    is @r, '1 1', 'a state variable is set once';
    my @c;
    for 1..3 { ENTER my $t = $_; @c.push: { $t } }
    is @c.map({ .() }), '1 2 3', 'each iteration has its own variable';
    my $t = 8;
    for 1..2 { ENTER my $t = $_ }
    is $t, 8, 'the outer variable is untouched';
    is (do for 1..3 { ENTER my $t = $_; $t * 2 }), '2 4 6', 'do for';
}
{
    my @r;
    for 1..3 { FIRST my $t = $_; @r.push($t // '-') }
    is @r, '1 - -', 'FIRST sets the variable in the first iteration only';
    @r = ();
    for 1..2 { FIRST my @t = $_, 9; @r.push(@t.elems) }
    is @r, '2 0', '... an array';
    @r = ();
    for 1..2 { FIRST my Int $t = 5; @r.push($t.raku) }
    is @r, '5 Int', '... a typed variable';
    @r = ();
    for 1..3 { NEXT my $t = $_; @r.push($t // '-') }
    is @r, '- - -', 'the variable of a NEXT is unset in the body';
    @r = ();
    for 1..2 { ENTER my $a = $_; LEAVE @r.push($a); NEXT @r.push($a * 2) }
    is @r, '1 2 2 4', 'the other phasers see the variable of an ENTER';
}

{
    sub block  { ENTER { return 4 }; 5 }
    sub plain  { ENTER return 4; 5 }
    sub nested { ENTER { if 1 { return 4 } }; 5 }
    sub term   { my $x = ENTER { return 4 }; 5 }
    sub typed(--> Int) { my $x = ENTER { return 4 }; 5 }
    sub handled { ENTER { return 4 }; CATCH { default { } }; 5 }
    sub pre    { PRE { return 4 }; 5 }
    my &anon = sub { ENTER { return 4 }; 5 };
    class C { method m { ENTER { return 4 }; 5 } }
    for (:&block, :&plain, :&nested, :&term, :&typed, :&handled, :&pre, :&anon) {
        try .value.();
        is $!.?message, 'Attempt to return outside of any Routine', "return in an ENTER or PRE: {.key}";
    }
    dies-ok { C.m }, '... of a method';
}
{
    my $left = 0;
    sub leaving { LEAVE $left++; ENTER { return 4 }; 5 }
    try leaving;
    is $left, 1, 'LEAVE runs after such a return';
    sub inner { for 1 { ENTER { return 4 } }; 5 }
    is inner, 4, 'an ENTER of an inner block can return';
    sub in-if { if 1 { ENTER return 4 }; 5 }
    is in-if, 4, '... of an if block too';
    sub own { ENTER { my &g = sub { return 3 }; $left = g }; 5 }
    is own, 5, 'a routine in an ENTER returns as usual';
    is $left, 3, '... with its value';
    sub failing { ENTER { fail 'no' }; 5 }
    dies-ok { failing; 1 }, 'a fail in an ENTER throws';
}
