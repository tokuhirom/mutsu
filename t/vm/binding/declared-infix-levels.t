use Test;
use MONKEY-SEE-NO-EVAL;

# The precedence of a declared infix, relative to every level of the built-in
# ones, and the order of several operators of one level.

# `xy` shows how it groups: `[left right]`.
sub declaration(Str $trait) {
    "sub infix:<xy>(\$a, \$b) is $trait " ~ '{ "[$a $b]" }; '
}
sub grouped(Str $trait, Str $code, Str $expected) {
    is EVAL("{declaration $trait}($code)").gist, $expected, "is $trait: $code";
}
sub refused(Str $trait, Str $code, Str $type, Str $message) {
    my $error;
    { EVAL declaration($trait) ~ $code; CATCH { default { $error = $_ } } }
    is $error.^name, $type, "is $trait: $code";
    is $error.message, $message, 'its message';
}

# Between two built-in levels
grouped 'looser(&infix:<||>)', '(1, 2 xy 3, 4)', "(1 [2 3] 4)";
grouped 'looser(&infix:<||>)', '1 xy 0 || 5', "[1 5]";
grouped 'looser(&infix:<||>)', '1 xy 2 ?? "y" !! "n"', "y";
grouped 'looser(&infix:<||>)', '1 xy 2 xy 3', "[[1 2] 3]";
grouped 'looser(&infix:<&&>)', '1 xy 2 && 3', "[1 3]";
grouped 'looser(&infix:<&&>)', '0 || 2 xy 3', "[2 3]";
grouped 'tighter(&infix:<=>)', '0 || 1 xy 2', "[1 2]";
grouped 'tighter(&infix:<&&>)', '1 == 1 xy 2 == 2', "[True True]";
grouped 'tighter(&infix:<&&>)', '1 xy 2 && 3', "3";
grouped 'tighter(&infix:<|>)', '1 xy 2 ~ 3', "[1 23]";
grouped 'tighter(&infix:<|>)', '(1 | 2 xy 3).raku', "any(1, \"[2 3]\")";
grouped 'looser(&infix:<~>)', '1 xy 2 ~ 3', "[1 23]";
grouped 'tighter(&infix:<+>)', '1 xy 2 * 3', "[1 6]";
grouped 'tighter(&infix:<+>)', '5 + 6 ~ 1 xy 2', "11[1 2]";
grouped 'looser(&infix:<*>)', '1 xy 2 * 3', "[1 6]";
grouped 'tighter(&infix:<*>)', '1 xy 2 ** 3', "[1 8]";
grouped 'looser(&infix:<,>)', '(1, 2 xy 3, 4)', "[1 2 3 4]";
grouped 'tighter(&infix:<,>)', '(1, 2 xy 3, 4)', "(1 [2 3] 4)";

# At a built-in level
grouped 'equiv(&infix:<==>)', '1..2 xy 3', "[1 2 3]";
grouped 'equiv(&infix:<==>)', '1 xy 2 && 3', "3";
grouped 'equiv(&infix:<min>)', '1 xy 2 && 3', "[1 3]";
grouped 'equiv(&infix:<~~>)', '1 xy 2 + 3', "[1 5]";
grouped 'equiv(&infix:<eq>)', '1 xy 2 ~ 3', "[1 23]";
grouped 'equiv(&infix:<cmp>)', '1 xy 2 ~ 3', "[1 23]";
grouped 'equiv(&infix:<..>)', '1 + 2 xy 3', "[3 3]";
grouped 'equiv(&infix:<&>)', '1 xy 2 ~ 3', "[1 23]";
grouped 'equiv(&infix:<(|)>)', '1 xy 2 ~ 3', "[1 23]";
grouped 'equiv(&infix:<∈>)', '1 xy 2 + 3', "[1 5]";
grouped 'equiv(&infix:<o>)', '1 xy 2 + 3', "[1 5]";
grouped 'equiv(&infix:<+&>)', '1 ~ 2 xy 3', "1[2 3]";
grouped 'equiv(&infix:<%%>)', '1 xy 2 ~ 3', "[1 2]3";

# Several operators of one level: the next one decides
grouped 'equiv(&infix:<~>) is assoc<right>', '1 ~ 2 xy 3', "1[2 3]";
grouped 'equiv(&infix:<~>) is assoc<right>', '1 xy 2 xy 3', "[1 [2 3]]";
grouped 'equiv(&infix:<~>) is assoc<right>', '1 xy 2 ~ 3', "[1 2]3";
grouped 'equiv(&infix:<~>) is assoc<right>', '1 xy 2 xy 3 ~ 4', "[1 [2 3]4]";
grouped 'equiv(&infix:<~>) is assoc<right>', '1 ~ 2 xy 3 ~ 4', "1[2 3]4";
grouped 'equiv(&infix:<~>) is assoc<left>', '1 ~ 2 xy 3', "[12 3]";
grouped 'equiv(&infix:<x>) is assoc<right>', '"a" xy 2 x 3', "[a 2][a 2][a 2]";
grouped 'equiv(&infix:<**>) is assoc<left>', '2 xy 3 ** 2', "[2 9]";
grouped 'equiv(&infix:<**>) is assoc<left>', '2 xy 3 xy 2', "[[2 3] 2]";
grouped 'equiv(&infix:<**>) is assoc<left>', '2 ** 3 xy 2', "[8 2]";

# An operator that follows no other of its level
refused 'assoc<non>', '1 + 2 xy 3', 'X::Syntax::NonAssociative', "Operators '+' and 'xy' are non-associative and require parentheses";
refused 'assoc<non>', '1 xy 2 xy 3', 'X::Syntax::NonAssociative', "Operators 'xy' and 'xy' are non-associative and require parentheses";
refused 'equiv(&infix:<+>) is assoc<list>', '1 + 2 xy 3', 'X::Syntax::NonListAssociative', "Only identical operators may be list associative; since '+' and 'xy' differ, they are non-associative and you need to clarify with parentheses";

# Two declared operators in the same space
{
    sub infix:<aa>($a, $b) is tighter(&infix:<+>) { "($a a $b)" }
    sub infix:<bb>($a, $b) is tighter(&infix:<aa>) { "($a b $b)" }
    is (1 aa 2 bb 3 aa 4), '((1 a (2 b 3)) a 4)', 'the tighter of two';
    is (1 bb 2 aa 3 bb 4), '((1 b 2) a (3 b 4))', 'the looser of two';
}
{
    sub infix:<aa>($a, $b) is looser(&infix:<||>) { "($a a $b)" }
    sub infix:<bb>($a, $b) is looser(&infix:<aa>) { "($a b $b)" }
    is (1 bb 2 aa 0 || 7 bb 4), '((1 b (2 a 7)) b 4)', 'both looser than ||';
}

# A word prefix that is looser than an infix
{
    sub prefix:<neg>($a) is looser(&infix:<~>) { "n$a" }
    ok neg 1 ~ 2 eq "n12", 'looser than ~, tighter than eq';
    is (neg 1 ~ 2, 3), ('n12', 3), 'and tighter than the comma';
}
{
    sub prefix:<neg>($a) is looser(&infix:<==>) { "n$a" }
    is (neg 1 && 2), 2, 'looser than ==, tighter than &&';
}

# A core operator with one more candidate keeps its level
{
    multi infix:<==>(Str $a, Str $b) { "S" }
    is ("a" == "b" && 5), 5, '== and &&';
    is (1 + 1 == 2), True, '+ and ==';
}
{
    multi infix:<(|)>(Str $a, Str $b) { "U" }
    is ("a" (|) "b" ~ "c"), "U", '(|) and ~';
}

# An EVAL knows the level of the operators around it
{
    sub infix:<aa>($a, $b) is looser(&infix:<||>) { "($a a $b)" }
    sub infix:<bb>($a, $b) is tighter(&infix:<*>) is assoc<right> { "($a b $b)" }
    is EVAL('(1 aa 0 || 2)'), '(1 a 2)', 'looser than || in an EVAL';
    is EVAL('(1 bb 2 bb 3 ~ 4)'), '(1 b (2 b 3))4', 'tighter than * in an EVAL';
    is EVAL('sub infix:<cc>($a, $b) is looser(&infix:<aa>) { "($a c $b)" }; (1 cc 2 aa 3)'),
        '(1 c (2 a 3))', 'an operator relative to one around the EVAL';
}

done-testing;
