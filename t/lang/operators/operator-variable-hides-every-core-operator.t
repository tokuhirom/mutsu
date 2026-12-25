use v6;
use Test;

# A `&infix:<op>` lexical or parameter is what the operator calls, for the
# operators that rakudo lets a routine replace (#23987).

plan 60;

sub mine($a, $b) { "$a,$b" }

{
    my &infix:<eq> = &mine;
    my &infix:<==> = &mine;
    my &infix:<lt> = &mine;
    my &infix:<eqv> = &mine;
    my &infix:<===> = &mine;
    my &infix:<=:=> = &mine;
    my &infix:<≤> = &mine;
    my $x = 1;
    is ($x eq 2), '1,2', 'eq';
    is ($x == 2), '1,2', '==';
    is ($x lt 2), '1,2', 'lt';
    is ($x eqv 2), '1,2', 'eqv';
    is ($x === 2), '1,2', '===';
    is ($x =:= 2), '1,2', '=:=';
    is ($x ≤ 2), '1,2', '≤';
}
ok 1 == 1, 'the core == outside the block';
{
    my &infix:<~> = &mine;
    my &infix:<?&> = &mine;
    my &infix:<+\<> = &mine;
    my &infix:<+\>> = &mine;
    my &infix:<\<=\>> = &mine;
    my &infix:<\>=> = &mine;
    my &infix:<\>> = &mine;
    my &infix:<−> = &mine;
    my &infix:<×> = &mine;
    my $x = 1;
    is ($x ~ 2), '1,2', '~';
    is ($x ?& 2), '1,2', '?&';
    is ($x +< 2), '1,2', '+<';
    is ($x +> 2), '1,2', '+>, whose name has an escaped >';
    is ($x <=> 2), '1,2', '<=>';
    is ($x >= 2), '1,2', '>=';
    is ($x > 2), '1,2', '>';
    is ($x − 2), '1,2', 'U+2212';
    is ($x - 2), -1, '... which is not the ASCII -';
    is ($x × 2), '1,2', '×';
}
{
    my &infix:<..> = &mine;
    my &infix:<but> = &mine;
    my &infix:<(|)> = &mine;
    my &infix:<(elem)> = &mine;
    is (1 + 2 .. 3 + 4), '3,7', '.. at its own precedence';
    is (1 + 2 but 3 + 4), '3,7', 'but at its own precedence';
    is (1 + 2 (|) 3 + 4), '3,7', '(|) at its own precedence';
    is (1 + 2 (elem) 3 + 4), '3,7', '(elem) at its own precedence';
}
{
    my &infix:<Z> = sub ($a, $b) { $a.raku ~ $b.raku };
    is (1, 2 Z 3, 4), '$(1, 2)$(3, 4)', 'Z takes the comma lists';
    is-deeply (1, 2 Z+ 3, 4), (4, 6), '... and Z+ is still the core one';
}
{
    my &infix:<andthen> = &mine;
    is (1 andthen 2), '1,2', 'andthen';
    my &infix:<and> = &mine;
    is (1 and 2), 2, '`and` cannot be replaced';
    my &infix:<||> = &mine;
    is (0 || 2), 2, '`||` cannot be replaced';
    my &infix:<//> = &mine;
    is (1 // 2), 1, '`//` cannot be replaced';
}
{
    my &infix:<=\>> = &mine;
    my $x = 1;
    is ($x => 2), '1,2', '=>';
    my %h = a => 1;
    is %h<a>, 1, '... but `a => 1` is a pair literal';
}

# metaoperators
{
    my &infix:<+> = &mine;
    my @a = 1, 2;
    is-deeply (@a >>+>> 3).List, ('1,3', '2,3'), 'a hyper operator';
    is-deeply (@a Z+ 3, 4).List, ('1,3', '2,4'), 'Z+';
    is-deeply (@a X+ 3).List, ('1,3', '2,3'), 'X+';
    is (1 R+ 2), '2,1', 'R+';
    is ([+] 1, 2, 3), '1,2,3', 'a reduction';
    is-deeply ([\+] 1, 2).List, (1, '1,2'), 'a triangular reduction';
    my $z = 1;
    $z += 4;
    is $z, '1,4', '+=';
    @a >>+=>> 1;
    is-deeply @a, ['1,1', '2,1'], 'a hyper assignment';
}
is ([+] 1, 2, 3), 6, 'the core reduction outside the block';

# parameters
{
    sub f(&infix:<eq>, @a) { @a.grep({ $_ eq 2 }).List }
    is-deeply f(-> $a, $b { $a > $b }, [1, 2, 3]), (3,), 'a parameter, in a grep block';
    sub g(&infix:<+>) { [+] 2, 3, 4 }
    is g(&infix:<*>), 24, 'a parameter, in a reduction';
    sub h(&infix:<X>) { 1, 2 X 3 }
    is h(sub ($a, $b) { "$a|$b" }), '1 2|3', 'a parameter named after a list operator';
    sub i(&infix:<=:=>) { my $x = 3; $x =:= 2 }
    is i(&mine), '3,2', 'a =:= parameter';
    sub j(&infix:<×>) { 1 + 2 × 3 }
    is j(sub ($a, $b) { $a ** $b }), 9, 'a parameter keeps the precedence';
    class A { method m(&infix:<cmp>, *@a) { @a.sort({ $^a cmp $^b }).List } }
    is-deeply A.m({ $^b <=> $^a }, 3, 1, 2), (3, 2, 1), 'a method parameter';
    sub k(&infix:«<») { 1 < 2 }
    is k(&mine), '1,2', 'a name in double angles';
}

# closures and routines
{
    my &infix:<eq> = &mine;
    sub f { 1 eq 2 }
    is f(), '1,2', 'from a routine';
    is-deeply (1, 2).map({ $_ eq 1 }).List, ('1,1', '2,1'), 'from a map block';
}

# routines declared with sub and multi
{
    multi sub infix:<..>(Str $a, Str $b) { "$a,$b" }
    is ('a' .. 'c'), 'a,c', 'a multi for ..';
    is-deeply (1..3).List, (1, 2, 3), '... leaves the core one';
    is (1..^5).elems, 4, '... and ..^';
    ok 1..2 eqv 1..2, '... and its precedence';
}
{
    multi sub infix:<X>(Str $a, Str $b) { "$a,$b" }
    is ('a' X 'b'), 'a,b', 'a multi for X';
    is-deeply (1, 2 X 3, 4).List, ((1, 3), (1, 4), (2, 3), (2, 4)), '... leaves the core one';
    is-deeply (1, 2 X 3 X 4, 5).List, ((1, 3, 4), (1, 3, 5), (2, 3, 4), (2, 3, 5)), '... of three lists';
}
{
    multi sub infix:<and>(Int $a, Int $b) { "$a,$b" }
    is (1 and 2), 2, 'a multi for `and` is not called';
}
{
    multi sub infix:<(|)>(Str $a, Str $b) { "$a,$b" }
    is ('a' (|) 'b'), 'a,b', 'a multi for (|)';
    is-deeply ('a' (|) 'b' (|) 'c'), Set.new('a', 'b', 'c'), '... is not asked for a chain of three';
}
{
    multi sub infix:<☃>(Int $a, Int $b) { $a * $b }
    constant &infix:<☄> := &infix:<☃>;
    multi sub infix:<☄>(Str $a, Int $b) { $a x $b }
    is (6 ☄ 6), 36, 'a constant operator calls the routine it is bound to';
    is ('A' ☄ 3), 'AAA', '... and the candidates a multi adds';
}
