use Test;

plan 18;

# An instance of an `is Version` class compares as the version it carries,
# without a `Real` of its own (#23459, #23460, #23461).
class V is Version { }
my ($one, $two) = V.new('1.0'), V.new('2');

ok $one < $two, '<';
nok $two < $one, '< the other way';
ok $one <= $one, '<=';
ok $two > $one, '>';
ok $two >= $two, '>=';
ok $one == V.new('1.0'), '==';
ok $one != $two, '!=';
is $one <=> $two, Less, '<=>';
is $one cmp $two, Less, 'cmp';
ok v1 < $two, 'beside a plain Version';
ok $two > v1, 'on either side';
ok &[<]($one, $two), 'the routine form';
ok ([<] $one, $two, V.new('3')), 'a reduction';

BEGIN {
    V.^add_method: '<', &[<];
    V.^add_method: '>=', &[>=];
}
nok $one."<"($one), 'the operator as a method';
ok $two.">="($one), 'and another';

throws-like { $one < 2 }, X::Multi::NoMatch, 'a number is no version';
class Own is Version { }
multi sub infix:«<»(Own:D $a, Own:D $b) { 'own' }
is Own.new('1') < Own.new('2'), 'own', "the class's own operator comes first";
ok $one < $two, 'and leaves other classes alone';
