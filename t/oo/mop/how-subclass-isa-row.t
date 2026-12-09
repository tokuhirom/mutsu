use Test;

# `Metamodel::ClassHOW.isa($obj, $type)` on an instance of a user subclass of
# the metaclass is the HOW row, reached through the inherited meta-method
# fallback like every other ClassHOW method; the instance cascade's own `isa`
# arm is gone (ADR-11276 §9.238).

plan 8;

my class MyHOW is Metamodel::ClassHOW { }
my \p = MyHOW.new_type(:name<P>);
p.^compose;
my \c = MyHOW.new_type(:name<C>);
c.^add_parent(p);
c.^compose;

is c.^isa(p),   1, '.^isa of a parent';
is c.^isa(Int), 0, '.^isa of an unrelated type';
is c.HOW.isa(c, p), 1, 'the HOW method called directly';
my $m = 'isa';
is c.HOW."$m"(c, Any), 1, 'a dynamic name';

my class OHOW is Metamodel::ClassHOW { method isa($o, $t) { 'mine' } }
my \q = OHOW.new_type(:name<Q>);
q.^compose;
is q.^isa(Any), 'mine', 'an isa the HOW subclass declares wins';

class Plain { }
is Plain.^isa(Any), 1, 'a plain class';
is Plain.HOW.isa(Plain, Int), 0, 'a plain class, unrelated type';
ok c.isa(p), 'the type object itself isa its parent';
