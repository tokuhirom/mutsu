use Test;

plan 35;

# A pair constructor under an assignment metaoperator.
{
    my $x = 1;
    $x =>= 5;
    is-deeply $x, (1 => 5), '=>= builds a pair with the old value as key';
    my @a = 1, 2;
    @a X=>= 3;
    is-deeply @a, [1 => 3, 2 => 3], 'X=>= pairs each element';
}

# Negated Bool operators and negated reversed ones.
is (1 !?| 0), False, '!?|';
is (1 !?& 0), True, '!?&';
is (1 !?^ 1), True, '!?^';
is-deeply ((1, 0) X!?| (0, 0)).List, (False, False, True, True), 'X!?|';
is ([!R%%] 3, 7), True, '[!R%%]';
is ([!R==] 1, 2), True, '[!R==]';
is ([!R%%] 3, 6), False, '[!R%%] reverses the operands';

# A short-circuit operator takes a junction whole.
sub text(Mu $got) { $got.gist }
is text((0|2) X&& 5), '(5)', 'X&&';
is text((0|0) X|| 5), '(5)', 'X||';
is text((0|2) X^^ 1), '(Nil)', 'X^^';
is text((Any|1) X// 5), '(any((Any), 1))', 'X//';
is text((0 & 1) X&& 5), '(all(0, 1))', 'X&& with a false junction';
is text((0|1) Xor 5), '(any(0, 1))', 'Xor';
is text((0|2) Zand 5), '(5)', 'Zand';
is text(5 XR&& (0|2)), '(5)', 'XR&&';
is text((0|1) X?| 1), '(True)', 'X?|';
is text((1|2) Xxx 2), '((any(1, 2) any(1, 2)))', 'Xxx repeats the junction';
is text(infix:<&&>(0|2, 5)), '5', 'infix:<&&> as a routine';
is text(infix:<||>(0|2, 5)), 'any(0, 2)', 'infix:<||> as a routine';
is text(infix:<^^>(0|2, 1)), 'Nil', 'infix:<^^> as a routine';
is text(infix:<?|>(0|1, 1)), 'True', 'infix:<?|> as a routine';
is text((0|2) »&&» 5), 'any(0, 5)', 'a hyper threads the junction';

# Comparisons thread, and chain over a longer row.
is text((1|2) Xbefore "a"), '(any(True, True))', 'Xbefore threads';
is text((5,) Xbefore (1, 2) Xbefore 7), '(False False)', 'Xbefore chains';
is text(1 Z^^ 1 Z^^ 0), '(Nil)', 'two true values of Z^^ settle the row';

# What rakudo refuses while compiling.
for '1 !+ 2', '1 !min 2', '1 !=> 2', '1 !.. 2' -> $code {
    throws-like $code, X::Syntax::CannotMeta, "$code is refused";
}
for '(1, 2) »Z« (3, 4)', '(1, 2) »R« (3, 4)', '(1, 2) >>Z<< (3, 4)' -> $code {
    throws-like $code, X::Syntax::Missing, "$code is refused";
}
lives-ok { EVAL '(1, 2) »+« (3, 4)' }, 'a hyper with an infix is fine';
