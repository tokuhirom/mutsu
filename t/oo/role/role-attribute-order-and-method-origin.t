use Test;

# A type initializes its own attributes before those of its roles, and a method
# from a role belongs to the role (#23800).

plan 17;

my @order;
sub note-order($name) { @order.push($name); $name }
sub order-of($type) { @order = (); $type.new; @order.join(' ') }

role A { has $.a = note-order('a'); has $.a2 = note-order('a2') }
role B { has $.b = note-order('b') }
class One does A { has $.y = note-order('y') }
is order-of(One), 'y a a2', 'the own attribute first';
class Two does A does B { has $.y = note-order('y') }
is order-of(Two), 'y b a a2', 'then those of the role named last';
class Also { has $.x = note-order('x'); also does A; has $.y = note-order('y') }
is order-of(Also), 'x y a a2', '"also does" between two attributes';

role Both does A does B { has $.r = note-order('r') }
is order-of(Both), 'r a a2 b', 'a role has its own first, then its roles in order';
class Through does Both { has $.y = note-order('y') }
is order-of(Through), 'y r a a2 b', 'a class through such a role';

class Parent { has $.p = note-order('p') }
class Child is Parent does B { has $.y = note-order('y') }
is order-of(Child), 'p y b', 'a parent class comes before';
is Child.^attributes.map(*.name).join(' '), '$!y $!b $!p', '.^attributes';
is One.new.raku, 'One.new(y => "y", a => "a", a2 => "a2")', '.raku';
class Reads does B { has $.y = $!b // 'unset' }
is Reads.new.y, 'unset', 'an own default does not see the attribute of a role';

role M { method m { &?ROUTINE.package.^name }; multi method n(Int) { } }
role Fwd does M { }
role Arg[::T] { method g { } }
class C does Fwd does Arg[Int] {
    method own { &?ROUTINE.package.^name }
    multi method n(Str) { }
}
is C.m, 'M', '&?ROUTINE.package';
is C.own, 'C', 'of a method of the class itself';
is C.^find_method('m').package.^name, 'M', '.^find_method';
is C.^lookup('m').package.^name, 'M', '.^lookup';
is C.can('m')[0].package.^name, 'M', '.can';
is C.^find_method('g').package.^name, 'Arg', 'of a parameterized role';
is C.^find_method('own').package.^name, 'C', 'the own method';
is C.^find_method('n').candidates.map(*.package.^name).sort.join(' '), 'C M', 'candidates of a multi';
