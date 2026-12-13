use v6;
use Test;

# A metaclass written from rakudo's metamodel roles names them in its `does`
# list; each is a composable role (#21795, from Inline::Perl5::ClassHOW's
# `does Metamodel::AttributeContainer does Metamodel::MultipleInheritance
#  does Metamodel::C3MRO does Metamodel::BUILDPLAN
#  does Metamodel::MultiMethodContainer does Metamodel::Naming
#  does Metamodel::REPRComposeProtocol does Metamodel::Stashing`).

plan 5;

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
}

is MyHOW.new.greet, 'hi', 'a metaclass composing the roles is usable';
ok MyHOW.^does(Metamodel::C3MRO), 'it does C3MRO';
ok MyHOW.^does(Metamodel::BUILDPLAN), 'it does BUILDPLAN';
ok MyHOW.^does(Metamodel::MultiMethodContainer), 'it does MultiMethodContainer';
ok MyHOW.^does(Metamodel::REPRComposeProtocol), 'it does REPRComposeProtocol';
