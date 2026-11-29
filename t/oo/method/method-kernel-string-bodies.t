use Test;

# A slot-frame method whose body builds a string from constants, generated
# accessors, attributes and `~` runs as a string kernel
# (`vm_method_kernel_str`); every warm answer must equal the frame's, and
# anything not plain must fall back to it.

plan 14;

class Animal {
    has $.name;
    has $.legs;
    has $!secret = 'hidden';
    method describe() { $.name ~ " has " ~ $.legs ~ " legs" }
    method bark() { return "Woof!" }
    method tag() { "<" ~ $!secret ~ ">" }
    method greet($who) { "hi " ~ $who ~ " from " ~ $.name }
}
class Dog is Animal { has $.breed; method full() { self.describe() ~ " (" ~ $.breed ~ ")" } }
class Loud is Animal { method name() { "LOUD" } }

my $d = Dog.new(name => "Rex", legs => 4, breed => "Lab");
my $s;
$s = $d.describe for ^30;
is $s, "Rex has 4 legs", 'accessors and constants joined';
$s = $d.bark for ^30;
is $s, "Woof!", 'a constant-returning method';
$s = $d.tag for ^30;
is $s, "<hidden>", 'a private attribute in the join';
$s = $d.greet("Tom") for ^30;
is $s, "hi Tom from Rex", 'a parameter in the join';
$s = $d.full for ^30;
is $s, "Rex has 4 legs (Lab)", 'nested in a method that calls it';

my @zoo = Animal.new(name => "Cat", legs => 4), $d, Loud.new(name => "x", legs => 2);
my @out;
@out = @zoo.map(*.describe) for ^20;
is-deeply @out, ["Cat has 4 legs", "Rex has 4 legs", "LOUD has 2 legs"],
    'an overriding accessor is still called';

my $n = Animal.new(name => 3.5e0, legs => 4);
$s = $n.describe for ^20;
is $s, "3.5 has 4 legs", 'a Num attribute stringifies';

my $undef = Animal.new(legs => 1);
my $w;
{
    CONTROL { when CX::Warn { $w = .message; .resume } }
    $s = $undef.describe;
}
is $s, " has 1 legs", 'an undefined attribute joins as empty';
ok $w.defined, 'and warns as the frame does';

my $j = Animal.new(name => 1|2, legs => 4);
my $r = $j.describe;
isa-ok $r, Junction, 'a Junction attribute autothreads';

class Stringy { method Str() { "S!" } }
my $o = Animal.new(name => Stringy.new, legs => 0);
$s = $o.describe for ^5;
is $s, "S! has 0 legs", 'an object attribute uses its own Str';

$d.greet($_) for ^5;
is $d.greet(42), "hi 42 from Rex", 'an Int argument';
is $d.greet(Stringy.new), "hi S! from Rex", 'an object argument falls back';

my $c = Dog.new(name => "C", legs => 1, breed => "x");
$c.describe for ^10;
is $c.describe, "C has 1 legs", 'a second instance of the same class';
