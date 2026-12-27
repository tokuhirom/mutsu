use Test;

# Declared operators next to the comma, the list infixes and the prefixes
# (#24834). Every expected value is what rakudo 2026.11 gives.

plan 6;

sub show($a, $b) { "{$a.raku}|{$b.raku}" }

subtest 'an infix looser than the list infixes' => {
    plan 11;
    sub infix:<xy>($a, $b) is looser(&infix:<X>) { show $a, $b }
    is (1, 2 X 3 xy 4), '$(((1, 3), (2, 3)).Seq)|4', 'X with a comma list on its left';
    is (3 xy 1, 2 X 4), '3|$(((1, 4), (2, 4)).Seq)', 'X with a comma list, on the right';
    is (1, 2 xy 3, 4), '$(1, 2)|$(3, 4)', 'comma lists on both sides';
    is (1, 2 ... 4 xy 4), '$((1, 2, 3, 4).Seq)|4', 'a sequence';
    is (1, 2 Z 3, 4 xy 4), '$(((1, 3), (2, 4)).Seq)|4', 'Z';
    is (1, 2 Z 3, 4 Z 5, 6 xy 4), '$(((1, 3, 5), (2, 4, 6)).Seq)|4', 'a chain of Z';
    my @a = 1, 2 X 3 xy 4;
    is-deeply @a, ['$(((1, 3), (2, 3)).Seq)|4'], 'in an initializer';
    is-deeply [1, 2 X+ 3, 4 xy 4], ['$((4, 5, 5, 6).Seq)|4'], 'in brackets';
    sub f(*@a) { @a.elems }
    is f(1, 2 X 3 xy 4), 1, 'as the one argument of a call';
    is (f 1, 2 X 3 xy 4), 1, 'and of a call without parentheses';
    is (1, 2 xy 3, 4 xy 5, 6), '"\$(1, 2)|\$(3, 4)"|$(5, 6)', 'groups to the left';
}

subtest 'an infix between the comma and the list infixes' => {
    plan 7;
    sub infix:<xy>($a, $b) is tighter(&infix:<X>) { show $a, $b }
    sub infix:<lc>($a, $b) is looser(&infix:<,>) { show $a, $b }
    is-deeply (1, 2 X 3, 4 xy 5).List, ((1, '$(3, 4)|5'), (2, '$(3, 4)|5')),
        'takes the list on the right of X';
    is-deeply (3 xy 4 X 1, 2).List, (('3|4', 1), ('3|4', 2)), 'on the left of X';
    is-deeply (1, 2 Z 3, 4 xy 5).List, ((1, '$(3, 4)|5'),), 'with Z';
    is-deeply (1, 2 lc 3 X 4).List, (('$(1, 2)|3', 4),), 'declared looser than the comma';
    is-deeply (1, 2 X 3 lc 4).List, ((1, '3|4'), (2, '3|4')), 'and on the right';
    is (1, 2 lc 3, 4 lc 5, 6), '"\$(1, 2)|\$(3, 4)"|$(5, 6)', 'groups to the left';
    my @a = 1, 2 lc 3, 4;
    is-deeply @a, ['$(1, 2)|$(3, 4)'], 'in an initializer';
}

subtest 'an infix of the level of X' => {
    plan 2;
    sub infix:<xy>($a, $b) is equiv(&infix:<X>) { show $a, $b }
    is (1, 2 xy 3, 4), '$(1, 2)|$(3, 4)', 'alone';
    is (1, 2 X 3 xy 4), '$(((1, 3), (2, 3)).Seq)|4', 'after X';
}

subtest 'a prefix looser than the comma' => {
    plan 14;
    sub prefix:<neg>($a) is looser(&infix:<,>) { "n:{$a.raku}" }
    sub prefix:<¬>($a) is looser(&infix:<X>) { "n:{$a.raku}" }
    is (neg 1, 2), 'n:$(1, 2)', 'takes the list';
    is-deeply (0, neg 1, 2), (0, 'n:$(1, 2)'), 'the rest of a list';
    is-deeply [neg 1, 2], ['n:$(1, 2)'], 'in brackets';
    my @a = neg 1, 2;
    is-deeply @a, ['n:$(1, 2)'], 'in an initializer of an array';
    is-deeply (neg 1, 2 X 3).List, (('n:$(1, 2)', 3),), 'but no X';
    is (¬1, 2 X 3), 'n:$(((1, 3), (2, 3)).Seq)', 'unless it is looser than X too';
    is (¬1, 2 ... 5), 'n:$((1, 2, 3, 4, 5).Seq)', 'and the sequence';
    is (5 ~ neg 1, 2), '5n:$(1, 2)', 'as an operand';
    is (neg neg 1), 'n:"n:1"', 'twice';
    sub f(*@a) { @a.elems }
    is f(neg 1, 2), 1, 'as an argument';
    is (f neg 1, 2), 1, 'and without parentheses';
    my @both = (my $item = neg 1, 2);
    is-deeply @both, ['n:1', 2], 'the initializer of a scalar ends at the comma';
    my $paren = (neg 1, 2);
    is $paren, 'n:$(1, 2)', 'unless it is in parentheses';
    is-deeply (a => neg 1, 2), (a => 'n:1', 2), 'so does the value of a pair';
}

subtest 'an infix next to a prefix or a postfix' => {
    plan 8;
    sub prefix:<ab>($a) { "ab$a" }
    sub postfix:<ba>($a) { "{$a}ba" }
    sub infix:<xy>($a, $b) is tighter(&prefix:<ab>) { "($a|$b)" }
    sub infix:<yx>($a, $b) is equiv(&postfix:<ba>) { "($a|$b)" }
    sub infix:<zz>($a, $b) is equiv(&prefix:<->) { $a * 10 + $b }
    sub infix:<ww>($a, $b) is tighter(&prefix:<->) { $a * 10 + $b }
    is (1 xy 2), '(1|2)', 'tighter than a declared prefix';
    is (ab 1 xy 2), 'ab(1|2)', 'inside its operand';
    is (1 yx 2), '(1|2)', 'of the level of a declared postfix';
    is (1 yx 2ba), '(1|2ba)', 'whose operand it is not';
    is (-1 ww 2), -12, 'tighter than the minus sign';
    is (2 ** 3 ww 4), 84, 'and looser than **';
    is (-1 zz 2), -8, 'of the level of the minus sign';
    is (2 * 3 zz 4), 68, 'and tighter than *';
}

subtest 'derived operators of a declared one, as routines' => {
    plan 9;
    sub infix:<xy>($a, $b) { "($a|$b)" }
    is &prefix:<[xy]>(1, 2, 3), '((1|2)|3)', 'its reduction';
    is-deeply &prefix:<[\xy]>(1, 2, 3).List, (1, '(1|2)', '((1|2)|3)'), 'its triangle';
    is ([Rxy] 1, 2, 3), '((3|2)|1)', 'the reversed reduction';
    is &infix:<Rxy>(1, 2), '(2|1)', 'R';
    is-deeply &infix:<Zxy>((1, 2), (3, 4)).List, ('(1|3)', '(2|4)'), 'Z';
    is-deeply &infix:<Xxy>((1, 2), (3, 4)).List, ('(1|3)', '(1|4)', '(2|3)', '(2|4)'), 'X';
    my &f = &prefix:<[xy]>;
    is f(1, 2), '(1|2)', 'the reduction from a variable';
    throws-like 'sub f($a) { 1 }; sub infix:<qq>($a, $b) is tighter(&f) { 1 }',
        X::Comp, message => 'No precedence found to be tighter for';
    throws-like 'sub f($a) { 1 }; sub infix:<qq>($a, $b) is looser(&f) { 1 }',
        X::Comp, message => 'No precedence found to be looser for';
}
