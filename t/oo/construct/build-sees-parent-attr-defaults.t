use Test;

plan 8;

# BUILDALL works class by class, base first: a parent's attribute defaults
# are applied right after the parent's own BUILD, so a subclass BUILD sees them.
class P { has $.a = 5; submethod BUILD() { } }
class C is P { has $.seen; submethod BUILD() { $!seen = self.a } }
is C.new.seen, 5, 'child BUILD sees the parent default (parent has BUILD)';

class P2 { has $.a = 6 }
class C2 is P2 { has $.seen; submethod BUILD() { $!seen = self.a } }
is C2.new.seen, 6, 'child BUILD sees the parent default (parent has no BUILD)';

role Al { has Positional $.aliases = () }
class NC does Al { }
class R is NC { has $.seen; submethod BUILD() { $!seen = self.aliases } }
is-deeply R.new.seen, (), 'child BUILD sees a role attribute default composed by the parent';

my $n = 0;
class P3 { has $.a = ++$n }
class C3 is P3 { has $.c = 10; has $.seen; submethod BUILD() { $!seen = "{self.a}/{self.c // 'undef'}" } }
my $o = C3.new;
is $o.seen, '1/undef', 'own default still waits until after its own BUILD';
is $n, 1, 'a parent default runs once';
is $o.c, 10, 'own default applied after BUILD';

class P4 { has $.x = 1; submethod BUILD() { $!x = 9 } }
class C4 is P4 { has $.seen; submethod BUILD() { $!seen = self.x } }
is C4.new.seen, 9, 'a value the parent BUILD set is kept';

role R5 { has $.r = 'rr'; submethod BUILD() { } }
class Q5 does R5 { has $.seen; submethod BUILD() { $!seen = self.r } }
is Q5.new.seen, Any, 'a role default composed into the same class waits for that class';
