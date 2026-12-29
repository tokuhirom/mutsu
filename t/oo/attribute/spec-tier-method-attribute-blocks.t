use Test;

# Blocks of `.map` and `.grep` that read private attributes of the method's
# object, in methods hot enough for a compiled body.

plan 25;

sub hot(&code) {
    my $last;
    $last = code() for ^300;
    $last
}

class A {
    has $.k is rw = 2;
    has @.l = 1, 2, 3, 4;
    has %.h = a => 1, b => 2;
    has $.seen = 0;
    method topic()        { @!l.map({ $_ + $!k }).sum }
    method pointy()       { @!l.map(-> $x { $x * $!k }).sum }
    method kv()           { my @r = @!l.kv.map(-> $i, $x { $i * $!k + $x }); @r }
    method entry(@n)      { my @r = @n.map({ %!h{$_} }); @r }
    method pointy-entry(@n) { my @r = @n.map(-> $n { %!h{$n} }); @r }
    method element(@i)    { @i.map({ @!l[$_] }).sum }
    method filter()       { @!l.grep({ $_ > $!k }).elems }
    method chain()        { @!l.grep({ $_ > $!k }).map({ $_ * $!k }).join('-') }
    method both($y)       { my $z = 10; @!l.map({ $_ * $!k + $y + $z }).sum }
    method stored($v)     { $!k = $v; my $r = @!l.map({ $_ + $!k }).sum; $r }
    method pairs()        { my %r = @!l.map({ "k$_" => $_ * $!k }); %r }
    method largest()      { @!l.max({ $_ % $!k }) }
    method counting()     { @!l.map({ $!seen++; $_ }).sum }
    method adding()       { my $before = $!seen; @!l.map({ $!seen += $_ }).elems; $!seen - $before }
    method joined()       { @!l.map({ $_ * $!k }).join }
}

my $a = A.new;
is hot({ $a.topic }), 18, 'topic and attribute';
is hot({ $a.pointy }), 20, 'parameter and attribute';
is hot({ $a.kv }), '1 4 7 10', 'index, value and attribute';
is hot({ $a.entry(<a b a>) }), '1 2 1', 'element of a hash attribute';
is hot({ $a.pointy-entry(<b a>) }), '2 1', 'the same with a parameter';
is hot({ $a.element([0, 2]) }), 4, 'element of an array attribute';
is hot({ $a.filter }), 2, 'grep against an attribute';
is hot({ $a.chain }), '6-8', 'grep, then map';
is hot({ $a.both(100) }), 460, 'an attribute, an argument and a variable';
is hot({ $a.stored(5) }), 30, 'a value the method just stored';
is $a.k, 5, 'the store is there afterwards';
is hot({ $a.stored(2) }), 18, 'and another one';
is hot({ $a.pairs })<k3>, 6, 'pairs for a hash';
is hot({ $a.largest }), 1, 'max by a key';
is hot({ $a.counting }), 10, 'a block that counts in an attribute';
is $a.seen, 1200, 'every element was counted once';
is hot({ $a.adding }), 10, 'a block that adds to an attribute';
is hot({ $a.joined }), '2468', 'join without a separator';

# The next object, and the next value, of the same method.
$a.k = 10;
is $a.topic, 50, 'the attribute changed';
is A.new(k => 1, l => [5, 6]).topic, 13, 'another object';
is A.new(k => 0.5, l => [5, 6]).topic, 12, 'an attribute of another type';

class Counted { method Numeric() { 7 }; method Bridge() { 7e0 } }
is A.new(k => Counted.new, l => [1, 2]).pointy, 21, 'an attribute that is an object';

# A child class with a private attribute of the same name.
class B is A { has $!k = 100; method mine() { self.l.map({ $_ + $!k }).sum } }
my $b = B.new;
is hot({ $b.topic }), 18, "the parent's method reads the parent's attribute";
is hot({ $b.mine }), 410, "the child's method reads its own";

role Scaled { has $!factor = 3; method scaled(@n) { @n.map({ $_ * $!factor }).sum } }
class C does Scaled { }
my $c = C.new;
is hot({ $c.scaled([1, 2, 3]) }), 18, "a role's attribute";
