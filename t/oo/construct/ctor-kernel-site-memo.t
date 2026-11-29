use Test;

# A `Class.new(k => v, ...)` call site keeps the class-level answers of the
# construction kernel's Pair-free lane (the lane's plan and the kernel for
# the site's keys) and replays them while they hold. Each case calls a site
# often enough to build its memo and then replay it, and checks that the
# per-call answers (the receiver class, the keys' order, each value) are
# still asked on every replay.

plan 13;

class Animal { has $.name; has $.legs }
class Dog is Animal { has $.breed }

# One site, two receiver classes in turn.
my @made;
for ^4 {
    for Animal, Dog -> $class {
        @made.push: $class.new(name => "n", legs => 4);
    }
}
is @made.map(*.^name).join(','), (('Animal', 'Dog') xx 4).flat.join(','),
    'a site that sees two classes builds each one';

# Values computed per call reach their attributes on every replay.
my @legs;
for 1..6 -> $i {
    @legs.push: Dog.new(name => "d", legs => $i * 2, breed => "b$i").legs;
}
is @legs.join(','), '2,4,6,8,10,12', 'each replay stores its own values';

# Two sites with the same keys in different orders keep separate memos.
my @pairs;
for ^4 {
    my $a = Dog.new(name => "A", legs => 1, breed => "x");
    my $b = Dog.new(breed => "y", legs => 2, name => "B");
    @pairs.push: "{$a.name}{$a.legs}{$a.breed}/{$b.name}{$b.legs}{$b.breed}";
}
is @pairs.unique.join(','), 'A1x/B2y', 'sites with differently ordered keys stay apart';

# A value the kernel refuses still reaches the general path after replays.
class Typed { has Int $.n }
my @n;
for ^5 -> $i {
    @n.push: Typed.new(n => $i + 10).n;
}
is @n.join(','), '10,11,12,13,14', 'a typed attribute takes matching values';
throws-like { for ^5 -> $i { Typed.new(n => $i == 4 ?? "str" !! $i) } },
    X::TypeCheck::Assignment, 'a mismatching value after replays is still refused';

class S { has $.v; method raw { $!v } }
my @v;
for ^5 -> $i {
    @v.push: S.new(v => $i == 4 ?? Nil !! $i).v;
}
is @v.map({ .defined ?? $_ !! 'Any' }).join(','), '0,1,2,3,Any',
    'Nil after replays still resets to the default';

# Code compiled at run time may reuse a freed chunk's address; a site there
# never replays another site's keys.
class K { has $.a; has $.b }
my @k;
for ^6 -> $i {
    my $src = $i %% 2 ?? 'K.new(a => 1, b => 2)' !! 'K.new(b => 1, a => 2)';
    my $k = EVAL $src;
    @k.push: "{$k.a}{$k.b}";
}
is @k.join(','), '12,21,12,21,12,21', 'run-time compiled sites match their own keys';

# A class declared after the memo was built does not disturb it.
my @late;
for ^3 { @late.push: Dog.new(name => "e", legs => 3, breed => "c").legs }
class Late { has $.q }
for ^3 { @late.push: Dog.new(name => "e", legs => 5, breed => "c").legs }
is @late.join(','), '3,3,3,5,5,5', 'a later class declaration keeps constructions right';
is Late.new(q => 7).q, 7, 'the later class constructs too';

# A site whose values are usually plain scalars stores them directly; any
# other value still takes the general store on the same site.
my @raw;
for ^6 -> $i {
    @raw.push: S.new(v => $i %% 3 ?? [$i, 1] !! $i).raw.raku;
}
is @raw.join(' '), '$[0, 1] 1 2 $[3, 1] 4 5',
    'an Array value between plain ones is still itemized';

# Attributes no argument provides keep their defaults and fresh containers.
class F { has $.a; has $.d = 5; has @.list; has %.map }
my @f;
for ^4 -> $i { @f.push: F.new(a => $i) }
@f[0].list.push: 1;
@f[1].map<k> = 2;
is @f.map(*.d).join(','), '5,5,5,5', 'an unprovided attribute keeps its default';
is @f.map(*.list.elems).join(','), '1,0,0,0', 'each instance gets its own Array';
is @f.map(*.map.elems).join(','), '0,1,0,0', 'each instance gets its own Hash';
