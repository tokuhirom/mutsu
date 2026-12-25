use v6;
use Test;

# ADR-23783 D2: a `.wrap` of a method concerns the calls that reach that very
# method. A method of the same name in an unrelated class keeps its answer (and
# its fast paths), and a subclass, a composing class and an accessor still go
# through the wrapper. Each wrapped call is made at a site of its own: rakudo
# keeps the unwrapped method at a site that already ran.

plan 23;

class Plain {
    has $.x = 1;
    has $.y is rw = 2;
    method act($n) { $n + $!x }
    method twice($n) { self.act($n) * 2 }
    method size { 10 }
}
class Wrapped { has $.x = 1; has $.y = 2; method act($n) { $n + $!x }; method size { 20 } }
class Child is Wrapped { }
class Overrides is Wrapped { method act($n) { 0 } }

my $p = Plain.new;
sub warm { my $s = 0; for ^500 { $s += $p.act(1) + $p.x + $p.twice(1) + $p.size; $p.y = $_ }; $s }
my $before = warm;

my $act = Wrapped.^find_method('act').wrap(-> |c { callsame() + 100 });
Wrapped.^find_method('size').wrap(-> |c { callsame() + 1 });
Wrapped.^find_method('x').wrap(-> |c { callsame() + 1000 });
is warm(), $before, 'a class with methods of the same names is untouched';
is $p.y, 499, '... and so is its rw accessor';
is Wrapped.new.act(1), 102, 'the wrapped method runs its wrapper';
is Child.new.act(1), 102, 'a subclass reaches it';
is Overrides.new.act(1), 0, 'a subclass with its own method does not';
is Overrides.new.size, 21, '... but reaches the one it inherits';
is Wrapped.new.x, 1001, 'a wrapped accessor runs its wrapper';
is Child.new.x, 1001, '... for a subclass too';
Wrapped.^find_method('act').unwrap($act);
is Wrapped.new.act(1), 2, 'the unwrapped method answers alone again';
is Child.new.act(1), 2, '... for a subclass too';

# Roles.
role Speaks { method say-it { 'role' } }
class Before does Speaks { }
class Bystander { method say-it { 'bystander' } }
is Bystander.new.say-it, 'bystander', 'a class outside the role is untouched';
class Composer does Speaks { }
Composer.^find_method('say-it').wrap(-> |c { 'class ' ~ callsame() });
ok Composer.new.say-it.starts-with('class '), 'a wrap of the composed method';
nok Before.new.say-it.starts-with('class '), '... is not one of another composing class';

# Constructors.
class Made { has $.v; method new($v) { self.bless(:$v) } }
class Other { has $.v; method new($v) { self.bless(:$v) } }
class Default { has $.v }
class Tweaked { has $.v; submethod TWEAK { $!v = 5 } }
class Tweaked2 { has $.v; submethod TWEAK { $!v = 6 } }
sub build { my $s = 0; for ^300 { $s += Made.new($_).v + Default.new(v => $_).v + Tweaked.new.v }; $s }
my $built = build;
my $seen = 0;
Other.^find_method('new').wrap(-> |c { $seen++; callsame });
Tweaked2.^find_method('TWEAK').wrap(-> |c { $seen += 10; callsame });
is build(), $built, 'constructors of other classes are untouched';
is $seen, 0, '... and reach no wrapper';
is Other.new(3).v, 3, 'a wrapped constructor';
is $seen, 1, '... runs its wrapper';
is Tweaked2.new.v, 6, 'a wrapped TWEAK';
is $seen, 11, '... runs its wrapper';

# Multi methods.
class Multi { multi method m(Int $a) { 'int' }; multi method m(Str $a) { 'str' } }
class Multi2 { multi method m(Int $a) { 'int2' }; multi method m(Str $a) { 'str2' } }
sub multis { my $s = ''; for ^200 { $s = Multi2.new.m(1) ~ Multi2.new.m('a') }; $s }
multis;
Multi.^lookup('m').wrap(-> |c { '<' ~ callsame() ~ '>' });
is multis(), 'int2str2', 'a multi of the same name is untouched';
is Multi.new.m(1), '<int>', 'a wrapped multi dispatcher';

# A built-in class's method.
class Stringy { method flip { 'mine' } }
sub flips { my $s = ''; for ^200 { $s = Stringy.new.flip ~ 'ab'.uc }; $s }
flips;
Str.^find_method('flip').wrap(-> |c { callsame() ~ '!' });
is flips(), 'mineAB', 'a user method named like a wrapped built-in one';
is 'ab'.flip, 'ba!', 'the wrapped built-in method';
