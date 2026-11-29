use Test;

# ADR-19537 D3: a slot-frame method whose body is a leaf -- string
# concatenation over its receiver's accessors and attributes, a constant, or
# a zero-argument call of another leaf method of `self` -- runs as a method
# kernel. Whatever a kernel cannot answer exactly must come out as the
# ordinary call computes it, and every change that could make the kernel's
# answer stale must be seen.

plan 22;

class Animal {
    has $.name;
    has $.legs;
    method describe() { $.name ~ " has " ~ $.legs ~ " legs" }
    method sound() { "..." }
    method intro() { self.describe() ~ " and says " ~ self.sound() }
    method attr-cat() { $!name ~ "/" ~ $!legs }
}

class Dog is Animal {
    has $.breed;
    method sound() { return "Woof!" }
    method full-info() { self.describe() ~ " (" ~ $.breed ~ ")" }
}

my $dog = Dog.new(name => "Rex", legs => 4, breed => "Lab");
my $cat = Animal.new(name => "Tom", legs => 4);

# Warm every site well past the plan and kernel thresholds.
my @seen;
for ^300 {
    @seen.push: $dog.full-info;
    @seen.push: $cat.describe;
}
is @seen[*-2], 'Rex has 4 legs (Lab)', 'a hot nested leaf call';
is @seen[*-1], 'Tom has 4 legs', 'a hot accessor concatenation';
is $dog.sound, 'Woof!', 'a constant body';
is $dog.attr-cat, 'Rex/4', 'attribute reads concatenate';

# A polymorphic site: `sound` resolves per receiver class, and so does the
# nested call inside `intro`.
my @intro = (^200).map: { ($_ %% 2 ?? $dog !! $cat).intro };
is @intro[0], 'Rex has 4 legs and says Woof!', 'the nested call takes the subclass method';
is @intro[1], 'Tom has 4 legs and says ...', 'and the base class method on a base receiver';

# Values a kernel must leave to the generic path.
is Animal.new(name => "Pi", legs => 3.5e0).describe, 'Pi has 3.5 legs', 'a Num attribute';
is Animal.new(name => "Half", legs => 1/2).describe, 'Half has 0.5 legs', 'a Rat attribute';
is Animal.new(name => <42>, legs => 4).describe, '42 has 4 legs', 'an allomorph attribute';
is Animal.new(name => Nil, legs => 4).describe, ' has 4 legs', 'an unset attribute';
{
    class Shout is Str { method Str() { "LOUD" } }
    is Animal.new(name => Shout.new(value => "x"), legs => 2).describe.substr(0, 1).chars, 1,
        'a Str subclass instance (the generic path)';
}
is Animal.new(name => [1, 2], legs => 4).describe, '1 2 has 4 legs', 'an Array attribute';
is Animal.new(name => 2**70, legs => 4).describe, '1180591620717411303424 has 4 legs',
    'a big Int attribute';

# A subclass overriding the inner method after the outer one went hot.
class Puppy is Dog {
    method describe() { "a puppy" }
}
is Puppy.new(name => "Bit", legs => 4, breed => "Pug").full-info, 'a puppy (Pug)',
    'the nested call resolves for the receiver class';
is $dog.full-info, 'Rex has 4 legs (Lab)', 'the original class still answers its own';

# A mixin on one instance changes what its nested call resolves to.
{
    role Quiet { method describe() { "hush" } }
    my $d = Dog.new(name => "Mo", legs => 4, breed => "Mutt");
    $d.full-info for ^50;
    $d does Quiet;
    is $d.full-info, 'hush (Mutt)', 'a runtime mixin is seen';
    is $dog.full-info, 'Rex has 4 legs (Lab)', 'and leaves other instances alone';
}

# Changing the class's methods after the kernels are hot.
{
    use MONKEY-TYPING;
    class BirdBase {
        has $.n;
        method tag() { "<" ~ $.n ~ ">" }
    }
    class Bird is BirdBase {
        method show() { self.tag() ~ "!" }
    }
    my $b = Bird.new(n => "tweet");
    $b.show for ^100;
    augment class Bird { method tag() { "[" ~ $.n ~ "]" } }
    is $b.show, '[tweet]!', 'augment overrides a nested leaf';
    Bird.^add_method('loud', method () { self.tag() ~ "!!" });
    is $b.loud, '[tweet]!!', 'a MOP-added method calls the new leaf';
}

# A wrap of the inner method after the outer one went hot is honoured
# (docs/rakudo-divergences.md C2: rakudo keeps the unwrapped callee).
{
    class Fox {
        has $.n;
        method name-of() { "fox " ~ $.n }
        method say-it() { self.name-of() ~ "?" }
    }
    my $f = Fox.new(n => "Red");
    $f.say-it for ^100;
    Fox.^find_method('name-of').wrap(sub ($self) { "wrapped " ~ callsame() });
    is $f.say-it, 'wrapped fox Red?', 'a wrapped inner method runs its wrapper';
}

# A user infix:<~> in the method body's scope wins over the kernel's
# concatenation.
{
    class Owl {
        has $.n;
        sub infix:<~>(Str $a, Str $b) { "$a+$b" }
        method hoot() { $.n ~ "-hoo" }
    }
    my $o = Owl.new(n => "barn");
    my @h = (^100).map: { $o.hoot };
    is @h[*-1], 'barn+-hoo', 'a user infix:<~> in the body is called';
}

# Concurrent calls of a hot nested leaf.
{
    my @t = await (^4).map: -> $t {
        start { my $s = 0; $s += $dog.full-info.chars for ^200; $s }
    };
    is-deeply @t, [20 * 200 xx 4], 'concurrent leaf kernel calls';
}
