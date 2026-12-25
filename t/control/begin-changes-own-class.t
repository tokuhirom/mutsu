use Test;

# #24315: what a BEGIN in a class body changes in that class stays.

plan 14;

class WithMethod {
    BEGIN WithMethod.^add_method('m', method { 7 });
    method k { self.m + 1 }
}
is WithMethod.new.m, 7, 'a method added by BEGIN';
is WithMethod.new.k, 8, "... is seen by the class's own methods";

class WithParent { BEGIN WithParent.^add_parent(Hash) }
is WithParent.^mro.head(3).map(*.^name).join(' '), 'WithParent Hash Map', 'a parent added by BEGIN';

class WithAttribute {
    BEGIN WithAttribute.^add_attribute(
        Attribute.new(name => '$!z', type => Int, package => WithAttribute, has_accessor => True));
}
is WithAttribute.new(z => 4).z, 4, 'an attribute added by BEGIN';

role Answer { method answer { 42 } }
class WithRole { BEGIN WithRole.^add_role(Answer) }
is WithRole.new.answer, 42, 'a role added by BEGIN';
ok WithRole ~~ Answer, '... is one the class does';

class Friend { ... }
class Trusting { method !secret { 9 }; BEGIN Trusting.^add_trustee(Friend) }
class Friend { method ask { Trusting.new!Trusting::secret } }
is Friend.ask, 9, 'a trustee added by BEGIN';

{
    my class Inner { BEGIN Inner.^add_method('m', method { 5 }) }
    is Inner.new.m, 5, 'a lexical class in a block';
    is Inner.m, 5, '... asked on the type object';

    sub entered { my class Again { BEGIN Again.^add_method('m', method { 6 }) }; Again.m }
    is (entered, entered, entered).join(' '), '6 6 6', '... in a routine called again';
}

# #24316
{
    my Mu $type := Metamodel::Primitives.create_type(Metamodel::ClassHOW.new, 'P6opaque');
    $type.^set_name('Named');
    is $type.^name, 'Named', '.^set_name on a type from create_type';
    dies-ok { $type.no-such-method }, '... which answers no unknown method';
}

# A `.?DEPRECATED` that finds nothing says nothing about another attribute.
{
    class Old { has $.fresh; has $.old is DEPRECATED('fresh') }
    my ($fresh, $old) = Old.^attributes;
    nok $fresh.?DEPRECATED.defined, 'an attribute without the trait';
    is $old.?DEPRECATED, 'fresh', '... and one with it, asked next';
}
