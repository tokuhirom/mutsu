use Test;

# A routine written as an infix (`[&op]`) takes the metaoperators `R`, `X`,
# `Z`, `>>` and `=` as an operator does (#23821).

plan 47;

sub g($a, $b) { "<$a|$b>" }
my &op = &infix:<+>;
my &minus = &infix:<->;
my $code = &g;

# --- the comma lists around a list infix are its operands
is (1,2 Z[&op] 3,4).gist, '(4 6)', 'Z[&op] takes both comma lists';
my @cross = 1,2 X[&op] 3,4;
is-deeply @cross, [4, 5, 5, 6], 'X[&op] in a list initializer';
is-deeply [1,2 Z[&op] 3,4], [4, 6], 'Z[&op] in an array composer';
is ((1,2) Z[&($code)] (3,4)).gist, '(<1|3> <2|4>)', 'Z[&(...)] over a term';

# --- nested metaoperators
is (1,2 XR[&minus] 3,4).gist, '(2 3 1 2)', 'XR[&op]';
is (1,2 RX[&minus] 3,4).gist, '(2 1 3 2)', 'RX[&op]';
is (1,2 ZR[&minus] 3,4).gist, '(2 2)', 'ZR[&op]';
is (1,2 RZ[&minus] 3,4).gist, '(2 2)', 'RZ[&op]';
is 7 R[&minus] 3, -4, 'R[&op]';
is 7 RR[&minus] 3, 4, 'RR[&op]';

# --- a chain, a primed operand, a lazy operand
is ((1,2) Z[&op] (3,4) Z[&op] (5,6)).gist, '(9 12)', 'a chain of Z[&op]';
is (* R[&minus] 3)(10), -7, 'a primed left operand';
is ((1,2) X[&op] *)(5).gist, '(6 7)', 'a primed right operand';
is-deeply (1..Inf Z[&op] 1..Inf)[^3], (2, 4, 6), 'an infinite operand stays lazy';
{
    sub with-param(&f) { (1, 2).map({ (($_, 5) Z[&f] (1, 1)).List }).List }
    is with-param(&op).gist, '((2 6) (3 6))', 'the routine is a parameter an inner block captures';
}

# --- assignment
{
    my @a = 1, 2;
    @a X[&g]= 3, 4;
    is-deeply @a, ['<<1|3>|4>', '<<2|3>|4>'], 'X[&op]= assigns once per pair';
}
{
    my @a = 1, 2;
    @a Z[&g]= 3, 4, 5;
    is-deeply @a, ['<1|3>', '<2|4>'], 'Z[&op]=';
}
{
    my $x = 1;
    $x X[&g]= 3;
    is $x, '<1|3>', 'X[&op]= on a scalar';
}
{
    my ($p, $q) = 1, 2;
    ($p, $q) Z[&g]= 7, 8;
    is "$p $q", '<1|7> <2|8>', 'Z[&op]= on a list of variables';
}
{
    my %h = a => 1, b => 2;
    %h<a b> Z[&g]= 7, 8;
    is-deeply %h, %(a => '<1|7>', b => '<2|8>'), 'Z[&op]= on a slice';
}
{
    my $x = 5;
    2 R[&g]= $x;
    is $x, '<5|2>', 'R[&op]= stores in its right operand';
}
{
    my @a = 1, 2;
    (5, 6) ZR[&g]= @a;
    is-deeply @a, ['<1|5>', '<2|6>'], 'ZR[&op]= stores in its right operand';
}
{
    my @a = 1, 2;
    @a X[&($code)]= 3;
    is-deeply @a, ['<1|3>', '<2|3>'], 'X[&(...)]=';
}
{
    my $sum;
    $sum [&op]= 3;
    is $sum, 3, 'an undefined target starts from what the routine answers without arguments';
    my $x = 1;
    my $r = $x [&g]= 3;
    is $r, '<1|3>', '[&op]= as the source of a declaration';
}
throws-like { my %h = a => 1; %h X[&g]= 3 }, X::Assignment::RO, 'a pair is no target';
throws-like '1, 2 X[&g] 3 Z[&g] 4', X::Syntax::NonListAssociative, 'different list infixes do not mix';

# --- hyper
{
    my @a = 1, 2;
    @a >>[&infix:<~>]=>> 3;
    is-deeply @a, ['13', '23'], '>>[&infix:<~>]=>>';
    my @n = [1, 2], 3;
    is-deeply (@n >>[&g]>> 9), [['<1|9>', '<2|9>'], '<3|9>'], 'a hyper routine descends into nested lists';
    @n >>[&g]=>> 9;
    is-deeply @n, [['<1|9>', '<2|9>'], '<3|9>'], '... and so does its assignment';
    sub apply-with(&f) { my $c = { (1, 2) >>[&f]>> 5 }; $c() }
    is-deeply apply-with(&op), (6, 7), 'a hyper routine in a closure finds the parameter';
    sub assign-with(&f) { my @b = 1, 2; { @b >>[&f]=>> 5 }(); @b }
    is-deeply assign-with(&op), [6, 7], 'a hyper assignment in a closure finds the parameter';
}

# --- the callable of `zip` and `cross` gets the containers of the elements
{
    my @a = 1, 2;
    is cross(@a, 3, with => -> \a, \b { a = a + b }).gist, '(4 5)', 'cross with a routine that assigns';
    is-deeply @a, [4, 5], '... writes the elements';
    zip(@a, (3, 4), with => -> \a, \b { a = a + b }).sink;
    is-deeply @a, [7, 9], 'zip with a routine that assigns';
}

# --- `X+=` is as tight as the `=` before it
{
    my @m = 1, 2;
    my $r = @m X+= 3;
    is $r.gist, '(4 5)', 'my $r = @m X+= 3';
    my $s;
    $s = @m X+= 3;
    is $s.gist, '(7 8)', '$s = @m X+= 3';
    my $t = @m X[&op]= 1;
    is $t.gist, '(8 9)', 'my $t = @m X[&op]= 1';
}

# --- a routine that is no plain name (#23871)
{
    my @i = 1, 2;
    @i X[&($code)]= 3;
    is-deeply @i, ['<1|3>', '<2|3>'], 'X[&(...)]=';
    my @z = 1, 2;
    is (@z Z[&($code)] 3, 4).gist, '(<1|3> <2|4>)', 'Z[&(...)] over comma lists';
    my @h = 1, 2;
    @h >>[&($code)]=>> 3;
    is-deeply @h, ['<1|3>', '<2|3>'], '>>[&(...)]=>>';
    my @u = 1, 2;
    is-deeply (@u »[&g]=» 3).List, ('<1|3>', '<2|3>'), '»[&op]=» yields the new elements';
    is-deeply @u, ['<1|3>', '<2|3>'], '... and stores them';
    my $s = 1;
    $s [&($code)]= 3;
    is $s, '<1|3>', '[&(...)]=';
    my @e = 1, 2;
    my $i = 0;
    @e[$i++] [&g]= 3;
    is-deeply (@e, $i), (['<1|3>', 2], 1), 'the target of [&op]= is evaluated once';
    my @c = 1, 2;
    @c X[&g]= 3 if 1;
    is-deeply @c, ['<1|3>', '<2|3>'], 'X[&op]= before a statement modifier';
    my %h;
    %h<x> [&infix:<+>]= 3;
    is-deeply %h, { x => 3 }, '[&op]= on a new hash element';
}
