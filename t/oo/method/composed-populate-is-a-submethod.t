use Test;

# Composing a class adds a submethod POPULATE to it.

plan 10;

class Parent { has $.x }
class Child is Parent { has $.y }

my @local = Parent.^methods(:local);
is @local.map(*.name), <x POPULATE>, 'it is among the methods';
isa-ok @local[1], Submethod, 'a Submethod';
nok @local[1] ~~ Method, '... which is no Method';
ok @local[0] ~~ Method, 'an accessor is one';
is-deeply @local[1].package, Parent, 'its package is the class';
is @local[1].signature.gist, '(Parent:D $:: *%_)', 'its signature';
is-deeply Child.^methods.grep(*.name eq 'POPULATE').map(*.package).head(2).List,
    (Child, Parent), 'each class of the hierarchy has its own';
isa-ok Parent.^lookup('POPULATE'), Submethod, '.^lookup';
is-deeply Child.^find_method('POPULATE').package, Child, '.^find_method';

class Writes { has $.x; submethod POPULATE(*%) { self } }
is Writes.^methods(:local).grep(*.name eq 'POPULATE').elems, 1, 'one that the class writes is the only one';
