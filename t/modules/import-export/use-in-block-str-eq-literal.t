use Test;

# `$local eq 'literal'` compiles to one fused op (ADR-18357). Inside a block
# whose `use` imports `eq`/`ne` candidates, the fused op still reaches them
# (#18211): a candidate that takes the operands answers, and the built-in
# answers the rest. Outside the block the candidates are not seen. Checked
# against rakudo.
plan 9;

use lib 't/lib';

my $outside-tag;
{
    use UseInBlockStrEqLiteral;
    my $t = Tag.new(s => 'a');
    is $t eq 'x', 'tag-eq:a:x', 'eq against a literal reaches the imported candidate';
    is $t ne 'x', 'tag-ne:a:x', 'ne against a literal reaches the imported candidate';
    my $s = 'abc';
    ok $s eq 'abc', 'a plain Str local still compares with the built-in';
    nok $s eq 'abd', '... and differs';
    ok $s ne 'abd', 'ne with the built-in';
    my $n = 0;
    for ^5 -> $i { my $v = $i == 3 ?? 'three' !! 'other'; $n++ if $v eq 'three' }
    is $n, 1, 'in a loop body';
    my $c = 0;
    for ^3 { $c++ if $t eq 'z' }
    is $c, 3, 'the candidate answers in a loop too (its Str result is true)';
    $outside-tag = $t;
}
sub outside($x) { $x eq 's' }
ok outside('s'), 'a sub outside the block uses the built-in';
nok outside($outside-tag), '... even given the Tag (no candidate in scope)';
