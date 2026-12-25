use v6;
use Test;

# `::` is an operator name like any other (#23923).

plan 3;

{
    sub infix:<::>($a, $b) is tighter(&infix:<+>) { "$a-$b" }
    is (1 :: 2), '1-2', 'infix:<::> with a precedence trait';
}
{
    sub infix:<:::>($a, $b) is tighter(&infix:<+>) { "$a+$b" }
    is (1 ::: 2), '1+2', 'infix:<:::>';
}
{
    proto infix:<::>(|) is assoc<list> {*}
    multi infix:<::>($a, $b) { "$a/$b" }
    is (1 :: 2), '1/2', 'a proto with an associativity';
}
