use Test;
use MONKEY-SEE-NO-EVAL;

# What is looser than `?? !!` cannot stand in its second part, whatever way the
# conditional is reached, and the error names it and points at the `??`.

plan 54;

sub too-loose($code, $operator) {
    my $died = False;
    {
        EVAL $code;
        CATCH {
            default {
                $died = True;
                is .^name, 'X::Syntax::ConditionalOperator::PrecedenceTooLoose', "$code is refused";
                is .operator, $operator, "and $operator is named";
            }
        }
    }
    unless $died { flunk "$code is refused"; flunk "and $operator is named" }
}

for qw{or and xor andthen orelse notandthen Z X Z+ minmax ... … ==> := => = ,} -> $operator {
    too-loose "my \$x; my \$y = 1 ?? \$x $operator 4 !! 5", $operator;
}
too-loose 'say 1 ?? 3 ... 4 !! 5', '...';
too-loose 'say(1 ?? 3 or 4 !! 5)', 'or';
too-loose 'my @a; push @a, 1 ?? 3 ... 4 !! 5', '...';

my $declared = 'sub prefix:<neg>(*@a) is looser(&infix:<,>) { @a.elems }; ';
too-loose $declared ~ 'my $x = 1 ?? neg 1, 2 !! 3', ',';
too-loose 'sub infix:<xy>($a, $b) is looser(&infix:<,>) { $b }; my $x = 1 ?? 3 xy 4 !! 3', 'xy';
is EVAL($declared ~ '1 ?? (neg 1, 2) !! 3'), 2, 'a looser prefix in parentheses takes the list';
is EVAL($declared ~ '1 ?? neg 1 !! 3'), 1, 'and one item without them';
is EVAL($declared ~ '0 ?? 3 !! neg 1, 2'), 2, 'the third part takes the list';

is (1 ?? (3 or 4) !! 5), 3, 'or in parentheses';
is (1 ?? [3, 4] !! 5).elems, 2, 'a comma in brackets';
is (1 ?? do { 4 or 5 } !! 6), 4, 'or in a block';
is (1 ?? 0 ?? 1 !! 2 !! 3), 2, 'a conditional in the second part';
is (1 ?? 3 max 4 !! 5), 4, 'max is tighter';

throws-like 'sub f($a) { 1 }; sub infix:<xy>($a, $b) is equiv(&f) { 1 }; 1 xy 2', X::Comp::AdHoc,
    'an operator with the level of a plain routine cannot be used',
    message => /'Missing infixish operator precedence'/;
lives-ok { EVAL 'sub f($a) { 1 }; sub infix:<xy>($a, $b) is equiv(&f) { 1 }; 5' },
    'its declaration alone is no error';
