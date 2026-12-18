use Test;

# A planned method call whose signature has plain named parameters
# (`:$x`, `Bool :$x = True`) runs in the lean frame. Each shape is called
# many times so the call plan is installed and replayed.

plan 16;

class P {
    has $.base = 10;
    method plain($a, :$x) { $x.defined ?? $a + $x !! $a }
    method flag($a, Bool :$flag = True) { $flag ?? "on:$a" !! "off:$a" }
    method typed(Int :$n = 3) { $n * 2 }
    method untyped-typeobj(Str :$s) { $s.^name ~ ($s.defined ?? "=$s" !! "") }
    method with-attr($a, :$k = 1) { $!base + $a * $k }
    method two(:$a = 1, :$b = 2) { "$a/$b" }
}

my $p = P.new;

my @r;
@r.push: $p.plain(1) for ^50;
is @r.tail, 1, 'omitted untyped named binds Any';
@r = ();
@r.push: $p.plain(1, :x(5)) for ^50;
is @r.tail, 6, 'supplied untyped named binds the value';

my @f;
@f.push: $p.flag(7) for ^50;
is @f.tail, 'on:7', 'omitted named takes its constant default';
@f = ();
@f.push: $p.flag(7, :!flag) for ^50;
is @f.tail, 'off:7', 'supplied named overrides the default';

my @t;
@t.push: $p.typed for ^50;
is @t.tail, 6, 'typed named default';
@t = ();
@t.push: $p.typed(:n(5)) for ^50;
is @t.tail, 10, 'typed named supplied';

throws-like { $p.typed(:n<abc>) for ^3 }, X::TypeCheck::Binding::Parameter,
    'a supplied value of the wrong type still fails the bind';

my @u;
@u.push: $p.untyped-typeobj for ^50;
is @u.tail, 'Str', 'omitted typed named without default binds the type object';
@u = ();
@u.push: $p.untyped-typeobj(:s<hi>) for ^50;
is @u.tail, 'Str=hi', 'typed named supplied';

my @w;
@w.push: $p.with-attr(2) for ^50;
is @w.tail, 12, 'attribute read beside an omitted named';
@w = ();
@w.push: $p.with-attr(2, :k(3)) for ^50;
is @w.tail, 16, 'attribute read beside a supplied named';

my @two;
@two.push: $p.two(:b(9)) for ^50;
is @two.tail, '1/9', 'one of two named supplied';
@two = ();
@two.push: $p.two(:b(9), :a(8)) for ^50;
is @two.tail, '8/9', 'both named supplied in another order';

# The named parameter is read-only inside the body, as in the general binder.
class Q { method m(:$x = 1) { $x = 2 } }
dies-ok { Q.new.m for ^3 }, 'named parameter is read-only';

# An unknown named argument goes to the implicit `*%_`.
class R { method m($a, :$x) { %_.keys.join(",") } }
my $last;
$last = R.new.m(1, :y(2)) for ^50;
is $last, 'y', 'an unexpected named argument lands in %_';

# A recursive method with named parameters (the Trie merge shape).
class T {
    multi method m(Int $a, Int $b, Bool :$acc = True --> Int) {
        $a == 0 ?? $b !! self.m($a - 1, $b + ($acc ?? 1 !! 0), :$acc)
    }
}
is T.new.m(100, 0), 100, 'recursive multi method with a named default';
