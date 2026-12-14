use v6;
use Test;

# A metaclass written from rakudo's metamodel roles names them in its `does`
# list; each is a composable role (#21795, from Inline::Perl5::ClassHOW's
# `does Metamodel::AttributeContainer does Metamodel::MultipleInheritance
#  does Metamodel::C3MRO does Metamodel::BUILDPLAN
#  does Metamodel::MultiMethodContainer does Metamodel::Naming
#  does Metamodel::REPRComposeProtocol does Metamodel::Stashing`).

plan 10;

class MyHOW
    does Metamodel::AttributeContainer
    does Metamodel::MultipleInheritance
    does Metamodel::C3MRO
    does Metamodel::BUILDPLAN
    does Metamodel::MultiMethodContainer
    does Metamodel::Naming
    does Metamodel::REPRComposeProtocol
    does Metamodel::Stashing
{
    method greet { 'hi' }

    # The roles' private attributes, which such a metaclass binds and reads
    # directly (rakudo declares them in the roles).
    method setup {
        use nqp;
        nqp::bindattr(self, $?CLASS, '@!parents', nqp::list());
        nqp::bindattr(self, $?CLASS, '@!attributes', nqp::list());
        nqp::bindattr(self, $?CLASS, '%!attribute_lookup', nqp::hash());
        nqp::bindattr(self, $?CLASS, '$!composed_repr', 1);
        nqp::bindattr(self, $?CLASS, '$!name', 'Named');
        self
    }
    method parent-count { use nqp; nqp::elems(@!parents) }
    method add-a-parent(Mu \p) { use nqp; nqp::push(@!parents, p); self }
    method repr-composed { $!composed_repr }
    method the-name { $!name }
}

is MyHOW.new.greet, 'hi', 'a metaclass composing the roles is usable';
ok MyHOW.^does(Metamodel::C3MRO), 'it does C3MRO';
ok MyHOW.^does(Metamodel::BUILDPLAN), 'it does BUILDPLAN';
ok MyHOW.^does(Metamodel::MultiMethodContainer), 'it does MultiMethodContainer';
ok MyHOW.^does(Metamodel::REPRComposeProtocol), 'it does REPRComposeProtocol';

my $how = MyHOW.new.setup;
is $how.parent-count, 0, 'a role attribute (@!parents) is bound and read';
is $how.add-a-parent(Int).parent-count, 1, 'and pushed to';
is $how.repr-composed, 1, '$!composed_repr is declared';
is $how.the-name, 'Named', '$!name is declared';

# `FLATTENABLE_LIST` answers a list's elements (Inline::Perl5::ClassHOW keeps
# `[ my method DESTROY ... ].FLATTENABLE_LIST` as its destroyers list).
is [1, 2, 3].FLATTENABLE_LIST.elems, 3, 'FLATTENABLE_LIST holds the elements';
