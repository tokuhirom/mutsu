use Test;

# A planned method call hands its invocant down by reference and copies it only
# into the records that are built (`push_method_dispatch_frame_sym_ref`, the
# slot frame's seeds). Identity, deferral and samewith must be unchanged.

plan 8;

class Animal {
    has $.name;
    method me() { self }
    method describe() { "{$.name} the animal" }
    method greet($x) { "hi $x from $.name" }
}
class Dog is Animal {
    method describe() { "dog: " ~ callsame() }
    method count($n) { $n <= 0 ?? 'done' !! samewith(self, $n - 1) }
}

my $d = Dog.new(name => 'Rex');
my $r;
$r = $d.me for ^20;
ok $r === $d, 'the invocant comes back as the same object';
is $r.name, 'Rex', 'and reads its attributes';

my $s;
$s = $d.describe for ^20;
is $s, 'dog: Rex the animal', 'callsame reaches the parent method';
is Dog.new(name => 'Fido').count(5), 'done', 'samewith recurses on the same invocant';

my $g;
$g = $d.greet('Tom') for ^20;
is $g, 'hi Tom from Rex', 'a positional argument and the invocant';

my @zoo = Animal.new(name => 'Cat'), $d;
my @out;
for ^10 { @out = @zoo.map(*.describe) }
is-deeply @out, ['Cat the animal', 'dog: Rex the animal'], 'one site, two classes';

my $a = Animal.new(name => 'A');
$a.me for ^50;
is $a.name, 'A', 'the receiver survives repeated calls';
my $held = $a.me;
$a = Nil;
is $held.name, 'A', 'a returned invocant outlives the variable it came from';
