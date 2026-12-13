# `::('P')` in a method finds a type the method's class body declares, by its
# short name, wherever the method is called from: rakudo installs a nested
# `our` class in the class body's lexical scope too (Build::Graph's
# `::(%value<type>.tclc)`, #21865).
use Test;

plan 6;

class G {
    class P { }
    role R { }
    enum Color <Red Green>;
    method class-name { ::('P').^name }
    method role-name { ::('R').^name }
    method enum-type { ::('Color') }
    method build(Str $type) { ::($type.tclc).new }
}
is G.new.class-name, 'G::P', 'a nested class';
is G.new.role-name, 'G::R', 'a nested role';
ok G.new.enum-type === G::Color, 'a nested enum';
isa-ok G.new.build('p'), G::P, 'a computed name builds the nested class';

class H {
    class Q { ... }
    method name { ::('Q').^name }
    class Q { }
}
is H.new.name, 'H::Q', 'a nested class completed after the method';

class Other { }
class K {
    method name { ::('Other').^name }
}
is K.new.name, 'Other', 'a global class is still found';
