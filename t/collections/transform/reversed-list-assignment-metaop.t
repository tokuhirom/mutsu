use Test;

# `R` swaps the operands of the assignment under it, so `XR-=`, `ZR-=` and
# `»R-=«` store into their right operands; `X[+]=` is `X+=` (#23296).

plan 40;

{
    my @a = 1, 2; my @b = 5, 6;
    is-deeply (@a XR-= @b).List, (4, 5, 2, 3), 'XR-= answers each step, the left side slowest';
    is-deeply @b, [2, 3], 'and stores into the right side';
    is-deeply @a, [1, 2], 'not the left one';
}
{
    my @a = 1, 2; my @b = 5, 6;
    is-deeply (@a ZR-= @b).List, (4, 4), 'ZR-= answers each step';
    is-deeply @b, [4, 4], 'and stores into the right side';
    is-deeply @a, [1, 2], 'not the left one';
}
{
    my @a = 1, 2; my @b = 5, 6;
    @a »R-=« @b;
    is-deeply @b, [4, 4], '»R-=« stores into the right side';
    is-deeply @a, [1, 2], 'not the left one';
    5 «R-=» @b;
    is-deeply @b, [-1, -1], '«R-=» repeats the left side';
    throws-like { @a «R-=» 5 }, X::Assignment::RO, '«R-=» into a literal';
}
{
    my @b = 1, 2;
    5 XR~= @b;
    is-deeply @b, ['15', '25'], 'a literal on the left of XR~=';
    my ($x, $y) = 1, 2;
    (5, 6) ZR-= ($x, $y);
    is "$x $y", '-4 -4', 'a list of variables on the right';
    my %h = a => 1, b => 2;
    5 XR-= %h<a b>;
    is-deeply %h, %(a => -4, b => -3), 'a hash slice on the right';
    my $z = 9;
    3 ZR+= $z;
    is $z, 12, 'a scalar on the right';
    3 XR= @b;
    is-deeply @b, [3, 3], 'XR= stores the left value';
    3 XRmax= @b;
    is-deeply @b, [3, 3], 'a word operator';
    (3, 4) ZR[-]= @b;
    is-deeply @b, [0, -1], 'a bracketed operator under ZR';
    my @c = 1, 2;
    @c XRR+= 3;
    is-deeply @c, [4, 5], 'two Rs cancel out';
    my @u;
    5 XR+= @u;
    is-deeply @u, [], 'an empty right side stays empty';
    my $v;
    (5,) ZR*= $v;
    is $v, 5, 'an undefined target starts from the identity';
}
{
    class C { has @.v is rw = 1, 2 }
    my $o = C.new;
    5 XR-= $o.v;
    is-deeply $o.v, [-4, -3], 'an attribute on the right';
}
throws-like { my @a = 1, 2; @a XR-= 3 }, X::Assignment::RO, 'XR-= into a literal';
{
    my sub infix:<foo>($a, $b) { "$a-$b" }
    my @a = 1, 2;
    5 XRfoo= @a;
    is-deeply @a, ['1-5', '2-5'], 'a user-declared operator under XR';
    @a = 1, 2;
    @a X[foo]= 5;
    is-deeply @a, ['1-5', '2-5'], 'and in brackets under X';
}
{
    my @a = 1, 2;
    is-deeply (@a X[+]= 5).List, (6, 7), 'X[+]= answers each step';
    is-deeply @a, [6, 7], 'and stores into the left side';
    @a Z[+]= 5, 6;
    is-deeply @a, [11, 13], 'Z[+]=';
    @a = 1, 2;
    @a X[R-]= 5;
    is-deeply @a, [4, 3], 'X[R-]= reverses the operator, not the assignment';
    my ($x, $y) = 1, 2;
    ($x, $y) X[*]= 5;
    is "$x $y", '5 10', 'X[*]= on a list of variables';
    my %h = a => 1, b => 2;
    %h.values X[+]= 5;
    is-deeply %h, %(a => 6, b => 7), 'X[+]= on the values of a hash';
    my $z = 5;
    3 R[-]= $z;
    is $z, 2, 'R[-]= stores into the right side';
}
{
    my @a = 1, 2;
    is-deeply ((3, 4) XR== @a).List, (False, False, False, False), 'XR== is a comparison';
    is-deeply ((3, 4) XR<= @a).List, (True, True, True, True), 'and XR<=';
    is-deeply ((3, 4) ZR=> @a).List, (1 => 3, 2 => 4), 'ZR=> makes pairs';
}
for '@a RX-= 5', '5 RX-= @a', '5 RZ-= @a' -> $code {
    throws-like "my \@a = 1, 2; $code", X::Syntax::CannotMeta,
        message => /'Cannot reverse the args of = because list assignment operators are too fiddly'/,
        "$code does not compose";
}
is '@a XR-= 5'.&{ "my @a; $_".AST.statements[1].expression.infix.DEPARSE }, 'XR-=', 'the RakuAST node deparses';
is '@a X[+]= 5'.&{ "my @a; $_".AST.statements[1].expression.infix.DEPARSE }, 'X[+]=', 'and the bracketed one';
{
    my @a = 1, 2;
    EVAL Q{5 XR-= @a};
    is-deeply @a, [-4, -3], 'through EVAL';
}
