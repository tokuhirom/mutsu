use v6;
use Test;

# A multi declared in a role body ranks its candidates by the types that body
# declares. A `my role` there scored as unrelated to an argument that does it,
# so a wider candidate won (XML::Class recursed for ever, #24413).

plan 5;

my role Nested {
    my role Wide { }
    my role Narrow does Wide { }
    multi sub which(Wide $)   { 'wide' }
    multi sub which(Narrow $) { 'narrow' }
    method on-narrow { which(Any but Narrow) }
    method on-wide   { which(Any but Wide) }
}
my class DoesNested does Nested { }
is DoesNested.on-narrow, 'narrow', 'the role that does the other one is narrower';
is DoesNested.on-wide,   'wide',   'the wider role still takes what only it accepts';

my role BesideClass {
    my class Node { }
    my role Wrapped { }
    multi sub pick-one(Node $, $)        { 'custom' }
    multi sub pick-one(Wrapped $, Str $) { 'str' }
    method go { pick-one(Node.new but Wrapped, Str) }
}
my class DoesBesideClass does BesideClass { }
is DoesBesideClass.go, 'str',
    'a role unrelated to a class ties with it, and the second parameter decides';

my role Reader[:$name] {
    my class Node { }
    my role Wrapped { }
    my role Element { }
    my role Custom { }
    my subset Typed of Node where * ~~ Wrapped;
    multi sub read-it(Typed $e, Custom $a, $o)         { 'custom(' ~ read-it($e, $a, Str) ~ ')' }
    multi sub read-it(Wrapped $, Element $, Str $)     { 'str' }
    method go { read-it(Node.new but Wrapped, (Any.new but Element) but Custom, Version) }
}
my class DoesReader does Reader[name => 'song'] { }
is DoesReader.go, 'custom(str)', 'a custom reader reaches the plain one';

my role Methods {
    my role Wide { }
    my role Narrow does Wide { }
    multi method which(Wide $)   { 'wide' }
    multi method which(Narrow $) { 'narrow' }
    method go { self.which(Any but Narrow) ~ ' ' ~ self.which(Any but Wide) }
}
my class DoesMethods does Methods { }
is DoesMethods.go, 'narrow wide', 'multi methods over such types rank the same way';
