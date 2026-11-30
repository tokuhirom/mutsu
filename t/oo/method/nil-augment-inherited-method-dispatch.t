use Test;
use MONKEY-TYPING;

plan 8;

augment class Any {
    method mutsuNilInheritedProbe { 'from Any' }
}
augment class Cool {
    method mutsuNilCoolProbe { 'from Cool' }
}
augment class Mu {
    method mutsuNilMuProbe { 'from Mu' }
}

is Nil.mutsuNilInheritedProbe, 'from Any', 'a Nil invocant reaches an augmented Any method';
my $nil := Nil;
is $nil.mutsuNilInheritedProbe, 'from Any', 'a Nil-bound variable reaches the method';
is-deeply (Nil,)».mutsuNilInheritedProbe, ('from Any',), 'a Nil hyper-call reaches the method';
is Nil.mutsuNilCoolProbe, 'from Cool', 'a Nil invocant reaches an augmented Cool method';
is Nil.mutsuNilMuProbe, 'from Mu', 'a Nil invocant reaches an augmented Mu method';
is-deeply (Nil,)».mutsuNilCoolProbe, ('from Cool',), 'a Nil hyper-call reaches an augmented Cool method';
is Nil.mutsuNilUnrecognizedProbe, Nil, 'an unknown method still absorbs to Nil';
is-deeply (Nil,)».mutsuNilUnrecognizedProbe, (Nil,), 'an unknown hyper-method still absorbs';
