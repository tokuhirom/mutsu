use Test;

# A named routine's parameter type that names a constant *value* (a
# `^parameterize` that returns an instance) reflects that value as the
# parameter's post-constraint, resolved in the declaring scope (#21092).

plan 11;

class Criteria {
    has $.accepted-type;
    method ^parameterize($, $accepted-type) { Criteria.new(:$accepted-type) }
    method ACCEPTS($value) { $value ~~ $!accepted-type }
    method ^accepts_type(|capture) { capture[1].DEFINITE }
}
BEGIN Metamodel::Primitives.configure_type_checking(Criteria, (Criteria, Any, Mu), :call_accepts);

my constant Filter = Criteria[Str];
sub outer-f(Filter $value) { $value }
my $param = &outer-f.signature.params[0];
is $param.type.^name, 'Criteria', 'the nominal type is the constraint value class';
is $param.constraint_list[0].^name, 'Criteria', 'the first constraint is the constant value';
ok $param.constraint_list[0].?accepted-type.self =:= Str, 'the constraint is the constant itself';
is &outer-f('x'), 'x', 'a matching value binds';
dies-ok { &outer-f(5) }, 'a value the constraint rejects does not bind';

my &escaped;
{
    my constant Filter = Criteria[Int];
    sub inner-f(Filter $value where * > 2) { $value }
    &escaped = &inner-f;
}
my $inner = &escaped.signature.params[0];
is $inner.type.^name, 'Criteria', 'a block-scoped routine reflects the value class';
is $inner.constraint_list.elems, 2, 'the constant contributes a constraint alongside where';
ok $inner.constraint_list[0].?accepted-type.self =:= Int,
    'reflection from outside keeps the inner constant binding';
ok &escaped.signature.ACCEPTS(\(5)), 'the reflected signature uses the same matcher';
nok &escaped.signature.ACCEPTS(\('7')), 'the reflected signature retains its declaring scope';

# A routine called before its declaration is hoisted ahead of the constant's
# assignment; the in-sequence registration still records the value.
is hoisted-sig(), 'Criteria', 'a hoisted routine reflects the value after its declaration ran';
my constant Later = Criteria[Int];
sub hoisted-sig() { &later-f.signature.params[0].constraint_list[0].^name }
sub later-f(Later $value) { $value }
