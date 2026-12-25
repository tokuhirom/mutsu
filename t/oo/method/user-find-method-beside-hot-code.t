use Test;
use nqp;

# A class with its own `^find_method` answers every method call on its
# objects, also at a call site that ran hot for another class before, and
# changes nothing for the other classes (ADR-23783 D1).

plan 24;

constant N = 2000;

class Point {
    has $.x is rw = 1;
    method twice { $!x * 2 }
    method via-self { self.twice + self.x }
    method add($n) { $!x + $n }
    method Str { "P$!x" }
}
class Kid is Point { }

sub accessor(Mu \o) { my $r; for ^N { $r = o.x }; $r }
sub method-of(Mu \o) { my $r; for ^N { $r = o.twice }; $r }
sub self-call(Mu \o) { my $r; for ^N { $r = o.via-self }; $r }
sub with-arg(Mu \o) { my $r; for ^N -> $i { $r = o.add($i) }; $r }
sub text(Mu \o) { my $r; for ^N { $r = "<{o}>" }; $r }
sub made($c)      { my $r; for ^N { $r = $c.new }; $r }

my $p = Point.new(x => 5);
sub plain-answers($when) {
    is accessor($p), 5, "an accessor in a hot loop $when";
    is method-of($p), 10, "a method $when";
    is self-call($p), 15, "a method that calls its own $when";
    is with-arg($p), 5 + N - 1, "a method with an argument $when";
    is text($p), '<P5>', "an interpolated object $when";
    is made(Point).x, 1, "a constructor $when";
}
plain-answers('before');

my class Odd is Point {
    method ^find_method(Mu \type, Str:D $name, |) {
        method (|c) { "got $name" }
    }
}
my class OddKid is Odd { }

for Odd, OddKid -> $class {
    my $name = $class.^name;
    my $odd := nqp::create(nqp::decont($class));
    is accessor($class), 'got x', "$name answers the accessor's site itself";
    is method-of($odd), 'got twice', "$name answers a method's site itself";
    is accessor($odd), 'got x', "$name answers it for an object";
    is text($odd), '<got Stringy>', "$name answers the interpolation's site";
    is with-arg($odd), 'got add', "$name answers a site with an argument";
    is made($class), 'got new', "$name answers `new`";
}

plain-answers('after');
