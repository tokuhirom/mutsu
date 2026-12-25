use Test;

# What a trait does to an `our` type declared in a block stays, and the traits
# of a module or package run in order with the `BEGIN`s, once (#23411).

plan 18;

my @log;
class Parent { method p { 'p' } }
role Extra { method e { 'e' } }

multi trait_mod:<is>(Mu:U $type, :$seen!) { @log.push: $type.^name }
multi trait_mod:<is>(Mu:U $type, :$kid!) { $type.^add_parent(Parent) }
multi trait_mod:<is>(Mu:U $type, :$extra!) { $type.^add_role(Extra) }
multi trait_mod:<is>(Mu:U $type, :$counted!) {
    $type.^add_attribute: Attribute.new:
        :name<$!count>, :type(Int), :package($type), :has_accessor;
}

{
    our class K1 is kid { has $.x = 3; method own { 'own' } }
    is K1.p, 'p', 'a method of the added parent';
}
is K1.p, 'p', '... outside the block too';
is K1.own, 'own', '... beside its own';
is K1.new.x, 3, '... and its attribute';
is K1.^mro.map(*.^name).head(2).join(' '), 'K1 Parent', 'the mro';

sub never-called { class K2 is kid { } }
is GLOBAL::K2.p, 'p', 'in a routine that never runs';

{ our class K3 is extra { } }
is K3.e, 'e', 'a method of the added role';
ok K3 ~~ Extra, 'the class does the added role';

{ our class K4 is counted { } }
is K4.new(count => 4).count, 4, 'an added attribute';

my $n = 1;
for ^2 {
    our class K5 is seen { has $.x = $n; method bump { $n++ } }
    K5.bump;
}
is K5.new.x, 3, 'the class reads the variable of the unit';

{
    our class K6 is seen { say-nothing(); our $z = 5; method m { $z } }
    is K6.m, 5, 'the body of the class runs';
}
sub say-nothing { }

{
    module M1 is seen { our sub f { 3 } }
    BEGIN @log.push: 'after module';
    is M1::f(), 3, 'the body of the module runs';
}
for ^2 {
    my module M2 is seen { our sub f { 4 } }
    is M2::f(), 4, 'a lexical module in a loop';
}
{
    package P1 is seen { our $v = 7 }
    BEGIN @log.push: 'after package';
    is $P1::v, 7, 'the body of the package runs';
}
sub never-called-either { module M3 is seen { } }

is-deeply @log.List, ('K5', 'K6', 'M1', 'after module', 'M2', 'P1',
    'after package', 'M3'), 'each trait ran once, in source order';

# The metaobject of a value is the one of its type.
is (enum :: < one two >).HOW.^name, Map.HOW.^name, 'the HOW of a nameless enum';
ok Map.new((a => 1)).HOW === Map.HOW, 'the HOW of a Map';
