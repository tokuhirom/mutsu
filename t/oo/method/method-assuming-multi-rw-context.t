use Test;

# A multi method's dispatcher primed with `.assuming` and called through its
# `&`-variable (`my &h = C.^lookup('m').assuming(C.new); h(...)`) runs its
# candidate like any other call: the candidate's own `is rw` decides whether a
# container comes back, and nothing in the call -- `self`, a bare type name, a
# nested `.new` -- sees a container in its place.

plan 10;

class P {
    method foo() { self.defined ~ '/' ~ self.^name }
    method new() { self.CREATE }
}

class R {
    has $.v is rw = 0;
    multi method m($x) { P.foo ~ ' ' ~ self.^name ~ ' ' ~ $x }
    multi method mk($x) { P.new.^name ~ ':' ~ $x }
    multi method slot() is rw { $!v }
}

my &h = R.^lookup('m').assuming(R.new);
is h(1), 'False/P R 1', 'self and a bare type name are plain inside the call';
is h(2), 'False/P R 2', 'a second call through the same primed dispatcher';

my &k = R.^lookup('mk').assuming(R.new);
is k(3), 'P:3', 'a nested self.CREATE in a user .new runs';

my $hv = R.^lookup('m').assuming(R.new);
is $hv(4), 'False/P R 4', 'the $-variable call agrees with the &-variable call';

sub via-sub() {
    my &s = R.^lookup('m').assuming(R.new);
    s(5)
}
is via-sub(), 'False/P R 5', 'a primed dispatcher declared inside a sub';

my $r = R.new;
my &slot = R.^lookup('slot').assuming($r);
is slot(), 0, 'an is rw multi candidate still answers through the primer';

# The NativeHelpers::Array shape: a role method resolved by name and primed with
# its object, whose body builds an object through a user `.new`.
role Dist {
    multi method dist(@a, @b) { P.new.^name ~ ':' ~ (@a Z- @b).map(*²).sum.sqrt }
    method get(Str $name) { self.^lookup($name).assuming(self) }
}
class Euclid does Dist { }
my &d = Euclid.new.get('dist');
is d([0, 0], [3, 4]), 'P:5', 'a role multi method primed with its invocant';
is d([1, 1], [4, 5]), 'P:5', 'and again';

my @r = (^3).map({ h($_) });
is @r.elems, 3, 'calls from inside a .map block';
is @r[2], 'False/P R 2', 'with the right result';
