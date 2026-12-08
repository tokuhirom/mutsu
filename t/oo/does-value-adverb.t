use Test;

# The `:value` adverb of the `does` / `but` infixes initializes the role's
# one attribute, as `R(value)` does (#20550).

plan 6;

role R { has $.value }
class C { }

my $t = C.new does R :value(4);
is $t.value, 4, 'does R :value(...)';
is $t.^name, 'C+{R}', 'the object is mixed in';

my $role = R;
is (C.new does $role :value(9)).value, 9, 'a role held in a variable';

my $u = 5 but R :value(7);
is $u.value, 7, 'but R :value(...)';
is $u, 5, 'the value itself is unchanged';

class D {
    method make($h) { my ::?CLASS:D $d := self.new does R :value($h); $d.value }
}
is D.make(3), 3, 'in a binding of a typed my (Trait::Traced)';
