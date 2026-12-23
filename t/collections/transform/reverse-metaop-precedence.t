use Test;

# `R` keeps the precedence level of the operator under it and reverses its
# associativity (#23347).

plan 58;

# Tighter than the operators below its level.
is 2 R** 3 * 4, 36, 'R** is tighter than *';
is 2 * 3 R** 2, 16, '... on both sides';
is -2 R** 3, -9, '... and than a prefix';
is 2 R** 3 R** 2, 512, 'R** groups to the left';
is 2 R** -3, 9, 'R** takes a signed exponent base';
is (4 Rdiv 9 + 1), 3, 'Rdiv is multiplicative';
is 1 R+< 3 + 1, 7, 'R+< is multiplicative';
is 1 R+| 2 + 1, 4, 'R+| is additive';
is 3 Rx "a" ~ "b", 'aaab', 'Rx is tighter than ~';
is "b" ~ 3 Rx "a", 'baaa', '... on both sides';
is 3 Rx 2 Rx "a", 'aaaaaa', 'Rx groups to the right';
is-deeply (3 Rxx 1 ~ 2), '1 1 12', 'Rxx is tighter than ~';
is 1 ~ 2 R~ 3, '132', 'R~ takes the nearest left operand';
is 1 R~ 2 ~ 3, '213', '~ after R~ groups to the left';
is 1 ~ 2 ~ 3 R~ 4 R~ 5, '12543', 'R~ groups to the right';
is 1 R~ 2 ~ 3 R~ 4, '2143', 'R~ and ~ mixed';
is 1 R~ 2 x 3, '2221', 'x is tighter than R~';
is-deeply 1 R~ 2 == 21, True, 'R~ is tighter than ==';
is-deeply 1 R~ 2 eq '21', True, '... and than eq';
is 3 R[~] 5 ~ 2, '532', 'R[~]';
is 3 [R~] 5 ~ 2, '532', '[R~]';

# Set operators, ranges and comparisons.
is-deeply set(1) R(<=) set(1, 2) && 5, False, 'R(<=) is tighter than &&';
is-deeply (1, 2) R(elem) 1 && 4, 4, 'R(elem)';
is-deeply (1, 2) R∈ 1 && 4, 4, 'R∈';
is-deeply (5 R.. 1 + 1), 2..5, 'R.. is looser than +';
is-deeply 1 Rcmp 2 == More, True, 'Rcmp is tighter than ==';
is 1 Rleg 2 && 7, 7, 'Rleg is tighter than &&';
is-deeply 1 R<=> 2 || 7, More, 'R<=> is tighter than ||';
is 1 R== 1 && 5, 5, 'R== is tighter than &&';
is-deeply 1 R== 1 ne 'x', True, 'R== and ne share a level';
is 1 !R== 2 && 5, 5, '!R==';
is 1 !R== 1 || 5, 5, '!R== is tighter than ||';
is 1 Reqv 1 && 2, 2, 'Reqv';
is Int R~~ 1 && 5, 5, 'R~~';
is 4 R%% 8 && 6, 6, 'R%%';
is-deeply 2 R+& 3 == 2, True, 'R+&';
is 3 R[<] 5 || 2, 2, 'R[<]';
is-deeply 10 R[&infix:<->] 3 == 1, False, 'R[&infix:<->]';

# The tight logical operators.
is 4 R|| 0 && 3, 4, 'R|| is looser than &&';
is 0 R|| 0 || 3, 3, 'R|| before ||';
is (1 || 0 R|| 3 R|| 4), 1, '|| before R||';
is 1 && 2 R&& 3 || 9, 2, 'R&& is tighter than ||';
is Any R// 1 // 2, 1, 'R//';
is 3 Rmax 2 == 1, 3, 'Rmax is looser than ==';

# The conditional, a loose prefix and a statement condition.
is (0 R|| 1 ?? 'a' !! 'b'), 'a', 'R|| is tighter than the conditional';
is-deeply (5, 1 R=== 1 ?? 2 !! 3), (5, 2), 'R=== in a list';
is-deeply (not 1 R== 2), True, 'not is looser than R==';
my $ok = 0;
if 3 R== 3 && 1 { $ok = 1 }
is $ok, 1, 'a condition';

# `R=>` is as loose as item assignment.
is-deeply (1 R=> 2 || 3), (2 => 1), 'R=> is looser than ||';
is-deeply (1 R=> 2 == 2).key, True, 'R=> is looser than ==';

# A declared operator is additive unless it says otherwise.
sub infix:<foo>($a, $b) { "$a-$b" }
is 1 Rfoo 2 ~ 3, '2-13', 'a declared operator is additive under R';
is 1 ~ 2 Rfoo 3, '13-2', '... on both sides';
sub infix:<lsr>($a, $b) is looser(&infix:<~>) { "$a-$b" }
is 1 ~ 2 Rlsr 3 ~ 4, '34-12', '... or at its own level';

# Reversed operators in the operands of the list infixes.
is-deeply (1, 2 Z 5, 6 R~ 7), ((1, 5), (2, '76')).Seq, 'R~ in an operand of Z';
is-deeply (1 R~ 2 Z 5, 6), (('21', 5),).Seq, 'R~ before Z';
is-deeply (1 X~ 2 R~ 3, 4), ('132', '14').Seq, 'R~ in an operand of X~';

# Currying still covers the whole expression.
is-deeply (1, 2, 3).map(* R- 2 == 1), (True, False, False).Seq, '* R- 2 == 1';
is-deeply (1, 2, 3).map({ $_ R~ 1 ~ 2 }), ('112', '122', '132').Seq, 'in a block';
