use Test;

plan 10;

class Criteria {
    has $.accepted-type;
    method ^parameterize($, $accepted-type) { Criteria.new(:$accepted-type) }
    method ACCEPTS($value) { $value ~~ $!accepted-type }
    method ^accepts_type(|capture) { capture[1].DEFINITE }
}
BEGIN Metamodel::Primitives.configure_type_checking(Criteria, (Criteria, Any, Mu), :call_accepts);

my constant Filter = Criteria[Str];
my &escaped;
{
    my constant Filter = Criteria[Int];
    &escaped = -> Filter $value where * > 2 { $value };
}
my $param = &escaped.signature.params[0];
is $param.type.^name, 'Criteria', 'the nominal type is the constraint value class';
is $param.constraint_list.elems, 2, 'the constant contributes a constraint alongside where';
is $param.constraint_list[0].^name, 'Criteria', 'the first constraint is the stored value';
ok $param.constraint_list[0].?accepted-type.self =:= Int, 'reflection keeps the inner constant binding';
is escaped(5), 5, 'a matching value binds';
dies-ok { escaped(1) }, 'the explicit where clause also applies';
dies-ok { escaped('7') }, 'the stored constraint applies when called from another scope';
ok &escaped.signature.ACCEPTS(\(5)), 'the reflected signature uses the same matcher';
nok &escaped.signature.ACCEPTS(\('7')), 'the reflected signature retains its declaring scope';
ok Filter.accepted-type.self =:= Str, 'the outer constant has its own value';
