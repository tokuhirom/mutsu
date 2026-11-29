use Test;

# A slot-frame method whose body builds a string from constants, generated
# accessors, attributes and `~` runs as a string kernel
# (`vm_method_kernel_str`); every warm answer must equal the frame's, and
# anything not plain must fall back to it.

plan 22;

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

# A fused `~` chain (`a ~ b ~ c ~ d`) joins once; a piece that is not a plain
# Str/Int/Num falls back to the frame, which stringifies each piece in order.
my @log;
class Logged { has $.tag; method Str() { @log.push($.tag); $.tag } }
class Trio {
    has $.a; has $.b; has $.c;
    method join3() { $.a ~ "-" ~ $.b ~ "-" ~ $.c }
    method cat3() { $.a ~ $.b ~ $.c }
    method long() { $.a ~ 1 ~ $.b ~ 2 ~ $.c ~ 3 ~ $.a ~ 4 ~ $.b ~ 5 ~ $.c }
}
my $plain = Trio.new(a => "x", b => 7, c => "z");
$s = $plain.join3 for ^30;
is $s, "x-7-z", 'a fused chain of Str and Int pieces';
$s = $plain.long for ^30;
is $s, "x172z3x475z", 'a chain longer than one fused join';
my $num = Trio.new(a => "n", b => 0.5e0, c => "m");
$s = $num.join3 for ^30;
is $s, "n-0.5-m", 'a Num piece in the middle of a fused chain';
my $comb = Trio.new(a => "e", b => "\x[301]", c => "x");
$s = $comb.cat3 for ^30;
is $s, "\x[e9]x", 'a combining mark composes across a fused seam';

my $obj = Trio.new(a => Logged.new(tag => "A"), b => 1, c => Logged.new(tag => "C"));
@log = ();
$s = $obj.join3 for ^10;
is $s, "A-1-C", 'user Str pieces in a chain';
@log = ();
$obj.join3;
is-deeply @log, ["A", "C"], 'and their Str methods run once each, in order';

my $nil = Trio.new(a => "p", c => "q");
my @w;
{
    CONTROL { when CX::Warn { @w.push(.message); .resume } }
    $s = $nil.join3 for ^3;
}
is $s, "p--q", 'an undefined piece in a chain joins as empty';
is +@w, 3, 'and warns once per call, as the frame does';
