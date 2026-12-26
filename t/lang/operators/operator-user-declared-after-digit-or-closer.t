use Test;

# The parser skips its probes for declared operators by the first byte they are
# spelled with; an operator that does start there is still found (#23291).

plan 13;

{
    sub postfix:<+++>($a) { $a * 100 }
    is 3+++, 300, 'a postfix spelled with +';
    is 3+ 4, 7, 'the infix + glued to its left operand';
    is 3+++ + 1, 301, 'both together';
}
{
    sub postfix:<*2>($a) { "p$a" }
    is 5*2, 'p5', 'a postfix that looks like an infix and its operand';
    is 5*3, 15, 'the infix itself';
}
{
    sub prefix:<4x>($a) { "four$a" }
    is 4x 5, 'four5', 'a prefix that starts with a digit';
    is 4 + 5, 9, 'the digit itself';
}
{
    sub postcircumfix:<-( )>($a, $b) { "$a sub $b" }
    is 7-( 3 ), '7 sub 3', 'a postcircumfix that opens with an infix';
}
{
    sub infix:<//+>($a, $b) { "$a or $b" }
    is (1 //+ 2), '1 or 2', 'an infix that starts as a core one';
}
{
    my @a = 1, 2;
    is-deeply [@a[0]*2, (3)-1, @a[1]/2, -@a[0]+5], [2, 2, 1.0, 4], 'glued arithmetic';
    is @a[1]--, 2, 'a postfix after a subscript';
    is @a[1]², 1, 'a superscript after a subscript';
}
{
    use MONKEY-SEE-NO-EVAL;
    sub postfix:<!>($n) { [*] 1 .. $n }
    is-deeply <3! 3!+4 (3)!/2 2*3! 2-1>.map({ .EVAL }).List, (6, 10, 3.0, 12, 1),
        'a declared postfix in an EVAL';
}
