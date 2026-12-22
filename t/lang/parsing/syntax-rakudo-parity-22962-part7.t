use Test;

# #22962, part 7: more constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 27;

{
    sub term:<♥> { 1 }
    is -♥, -1, 'a prefix minus before a declared symbol term';
    is (- ♥), -1, 'with a space';
}
{
    sub prefix:<√>($a) is looser(&infix:<+>) { $a + 1 }
    is (√4 + 1), 6, 'a looser symbol prefix takes the whole sum';
    my $x = √4;
    is $x, 5, 'and works in an initializer';
}
{
    sub prefix:<√>($a) { $a + 1 }
    my @a = 1, 2;
    is-deeply √«@a, [2, 3], 'a hyper declared prefix';
    is-deeply √<<[3, [4]], [4, [5]], 'it descends into nested lists';
}
{
    my token enum { a }
    is ~("a" ~~ /<enum>/), 'a', 'my token enum declares a token named enum';
    my $r = my token b { b };
    isa-ok $r, Regex, 'my token as a value is its Regex';
    is ~("b" ~~ $r), 'b', 'and matches';
}
{
    my $v but True;
    is $v, Any, 'my $v but True leaves $v alone';
}
{
    my @a = -1, 2;
    is-deeply (@a».=abs), [1, 2], 'hyper .= as an argument';
    is-deeply @a, [1, 2], 'and writes back';
}
{
    sub infix:<is>($a, $b) { $a + $b }
    is (1 is 2), 3, 'a declared infix:<is>';
}
{
    sub f(--> “a”) { }
    is f(), 'a', 'a curly-quoted return value';
    sub g(q{a}) { 1 }
    is g('a'), 1, 'a q{} literal parameter';
    dies-ok { g('b') }, 'it constrains the argument';
}
{
    my (Int $?) = 1;
    pass 'my (Int $?) declares an anonymous optional';
}
is ~("ab" ~~ / <::alpha> /), 'a', '<::alpha> calls alpha';
{
    my token x { b }
    is ~("b" ~~ /<::x>/), 'b', '<::x> calls a lexical token';
}
is "{ ‘a}’ }", 'a}', 'a curly-quoted string in a closure interpolation';
{
    sub postcircumfix:<⟦ ⟧>($a, $b) { $b * 2 }
    my $x;
    is $x.⟦ 1 ⟧, 2, 'a declared postcircumfix after a dot';
}
{
    my $n = 0;
    qx-l: for 1, 2 { $n++; next qx-l }
    is $n, 2, 'a label that starts with qx';
}
is «a „b c“».elems, 2, 'a low-9 quote closed by a high one in «»';
is <<a „b c“>>.elems, 2, 'and in << >>';
{
    our $b = 6;
    is "x$::('b')y", 'x6y', 'a symbolic variable interpolates';
}
is qqx:!c/echo {1}/.chomp, '{1}', 'qqx:!c leaves braces alone';
{
    my $a = 5;
    is qx:s/echo $a/.chomp, '5', 'qx:s interpolates a scalar';
}
