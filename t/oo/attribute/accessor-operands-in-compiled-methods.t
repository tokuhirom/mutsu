use Test;

# Operators whose operands are accessors of one object, in methods that run
# often enough to be compiled.

plan 30;

class C {
    has $.w is rw = 1;
    has $.v is rw = 2;
    has $.u = 5;
    method inc { $!w = 10; 3 }
    method min { self.w min self.v }
    method max { self.w max self.u }
    method order { self.w <=> self.v }
    method cmp { self.w cmp self.v }
    method leg { self.w leg self.v }
    method plus { self.w + self.v }
    method cat { self.w ~ self.v }
    method eq { self.w eq self.v }
    method lt { self.w lt self.v }
    method late-min { self.w min self.inc }
    method late-order { self.w <=> self.inc }
    method late-plus { self.w + self.inc }
    method list { self.w, self.v }
}
class D is C { method v { $.w = 20; 7 } }

sub hot(&code) { my %seen; %seen{code().raku}++ for ^400; %seen.keys.sort.join(' ') }

my $c = C.new;
is hot({ $c.w = 1; $c.min }), '1', 'min';
is hot({ $c.w = 1; $c.max }), '5', 'max';
is hot({ $c.w = 1; $c.order }), 'Order::Less', '<=>';
is hot({ $c.w = 1; $c.cmp }), 'Order::Less', 'cmp';
is hot({ $c.w = 1; $c.leg }), 'Order::Less', 'leg';
is hot({ $c.w = 1; $c.plus }), '3', '+';
is hot({ $c.w = 1; $c.cat }), '"12"', '~';
is hot({ $c.w = 1; $c.eq }), 'Bool::False', 'eq';
is hot({ $c.w = 1; $c.lt }), 'Bool::True', 'lt';
is hot({ $c.w = 1; $c.late-min }), '3', 'min with an operand that writes the other';
is hot({ $c.w = 1; $c.late-order }), 'Order::More', '<=> with one';
is hot({ $c.w = 1; $c.late-plus }), '13', '+ with one';

my $d = D.new;
is hot({ $d.w = 1; $d.min }), '7', 'an accessor that a subclass replaces by a method: min';
is hot({ $d.w = 1; $d.order }), 'Order::More', '<=>';
is hot({ $d.w = 1; $d.plus }), '27', '+';
is hot({ $d.w = 1; $d.cat }), '"207"', '~';
is hot({ $c.w = 1; $c.min }), '1', 'and the class itself again';

{
    my $o = C.new;
    my $l = $o.list;
    $l[0] = 8;
    is $o.w, 8, 'a list of accessors holds their containers';
}

class S {
    has $.a is rw; has $.b is rw;
    method same { $!a eq $!b }
    method differ { $!a ne $!b }
    method before { $!a lt $!b }
    method after { $!a ge $!b }
}
for (10, 9), (3, 3), (1.5e0, '1.5'), ('a', 'b') -> ($a, $b) {
    my $s = S.new(:$a, :$b);
    my @want = $a.Str eq $b.Str, $a.Str ne $b.Str, $a.Str lt $b.Str, $a.Str ge $b.Str;
    is hot({ ($s.same, $s.differ, $s.before, $s.after) }), @want.List.raku, "strings of {$a.raku} and {$b.raku}";
}

class Named { has $.n; method Str { "n$!n" } }
is hot({ S.new(a => Named.new(n => 1), b => 'n1').same }), 'Bool::True', 'an object with a Str of its own';
is hot({ S.new(a => 1.50, b => '1.5').same }), 'Bool::True', 'a Rat';
is hot({ S.new(a => True, b => 'True').same }), 'Bool::True', 'a Bool';
is hot({ S.new(a => 1|2, b => 2).same.so }), 'Bool::True', 'a Junction';
is hot({ S.new(a => -0e0, b => 0).same }), 'Bool::False', 'a negative zero';
is hot({ S.new(a => NaN, b => 'NaN').same }), 'Bool::True', 'NaN';
is hot({ S.new(a => 2 ** 70, b => 2 ** 70).same }), 'Bool::True', 'a big Int';
is hot({ S.new(a => 7, b => '07').same }), 'Bool::False', 'a number and a string that is equal as one';
