use Test;

# A `.new` with only named arguments reaches the default constructor when every
# `new` of the class requires a positional argument, and one of the class's own
# otherwise, whatever the arguments of the calls before it (#23856).

plan 24;

class Pos {
    has $.k; has $.v;
    multi method new(Str $k) { self.bless(:$k, v => 'one') }
    multi method new(Str $k, $v) { self.bless(:$k, v => "two $v") }
}
for ^2 {
    is Pos.new(k => 'a', v => 1).v, 1, "round $_: named arguments fill the attributes";
    is Pos.new(k => 1).k, 1, "round $_: of any type";
    is Pos.new('a').v, 'one', "round $_: the class's own `new`";
    is Pos.new('a', 2).v, 'two 2', "round $_: and its other candidate";
}
class Sub is Pos { has $.w }
is Sub.new(k => 'a', w => 3).w, 3, 'a subclass inherits only positional candidates';

class Capture-all { has $.a; method new(|c) { self.bless(a => c.hash.elems) } }
is Capture-all.new(a => 'x', b => 1).a, 2, 'a capture takes named arguments';
class Slurpy { has $.a; method new(*@p, *%n) { self.bless(a => %n.elems) } }
is Slurpy.new(a => 'x').a, 1, 'so does a slurpy';
class Single { has $.a; method new(+@p) { self.bless(a => 'own') } }
is Single.new(a => 'x').a, 'own', 'a single-argument slurpy needs no argument';
class Optional { has $.a; method new($p?) { self.bless(a => 'own') } }
is Optional.new(a => 'x').a, 'own', 'nor does an optional parameter';
class Defaulted { has $.a; method new($p = 1) { self.bless(a => 'own') } }
is Defaulted.new(a => 'x').a, 'own', 'nor one with a default';

class Mixed {
    has $.a; has $.b;
    multi method new($p) { self.bless(a => 'positional') }
    multi method new(Int :$b!) { self.bless(a => 'named', :$b) }
}
for ^2 {
    is Mixed.new(b => 1).a, 'named', "round $_: a named candidate is reached";
    is Mixed.new(a => 1).a, 1, "round $_: and passed over without its argument";
}

class Late { has $.a; multi method new($p) { self.bless(a => 'positional') } }
is Late.new(a => 1).a, 1, 'before a candidate is added';
Late.^add_multi_method('new', my method new(:$a!) { self.bless(a => 'added') });
Late.^compose;
is Late.new(a => 1).a, 'added', 'the added candidate is reached';

role Named { multi method new(:$a!) { self.bless(a => 'role') } }
class FromRole does Named { has $.a; multi method new($p) { self.bless(a => $p) } }
is FromRole.new(a => 1).a, 'role', 'a candidate from a role is reached';
is FromRole.new(2).a, 2, 'beside the positional one';
class Child is Mixed { multi method new($p, $q) { self.bless(a => 'child') } }
is Child.new(b => 1).a, 'named', "an inherited named candidate is reached";
is Child.new(a => 5).a, 5, 'or passed over';
