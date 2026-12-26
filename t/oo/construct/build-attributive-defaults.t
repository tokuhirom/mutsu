# BUILD and TWEAK submethods whose attributive parameters have defaults
# (`submethod BUILD(:$!a = 3, :@!b = Empty)`): constants, empty containers and
# type names are bound without the general binder.
use Test;

plan 28;

class Scalars {
    has $.n; has $.s; has Int $.i; has $.b = 'initializer';
    submethod BUILD(:$!n = 3, :$!s = 'str', :$!i = 7, :$!b = True) { }
}
for ^3 {
    my $o = Scalars.new;
    is-deeply ($o.n, $o.s, $o.i, $o.b), (3, 'str', 7, True), "scalar defaults, round $_";
}
is Scalars.new(:n(5)).n, 5, 'a supplied value wins';
is Scalars.new(:n(5)).s, 'str', 'the others keep their defaults';
throws-like { Scalars.new(:i<no>) }, X::TypeCheck, 'a supplied value is checked against the attribute';
is Scalars.new.i, 7, 'after the failed construction';

class Aggregates {
    has @.a; has %.h; has @.b; has %.g; has Int @.t;
    submethod BUILD(:@!a = Empty, :%!h = {}, :@!b = [], :%!g, :@!t = Empty) { }
}
for ^2 {
    my $o = Aggregates.new;
    is-deeply $o.a, [], "Empty for an array, round $_";
    is-deeply $o.h, {}, "\{\} for a hash, round $_";
    is-deeply $o.b, [], "[] for an array, round $_";
    is-deeply $o.g, {}, "no default for a hash, round $_";
}
is Aggregates.new.t.of, Int, 'a typed array keeps its type';
{
    my $x = Aggregates.new; my $y = Aggregates.new;
    $x.a.push: 1; $x.h<k> = 1;
    is-deeply ($y.a.elems, $y.h.elems), (0, 0), 'two objects share no container';
    is-deeply Aggregates.new.a, [], 'nor does a later one';
}
is-deeply Aggregates.new(:a(1, 2), :h{ :k }).a, [1, 2], 'supplied array';
is-deeply Aggregates.new(:a(1, 2), :h{ :k }).h, { :k }, 'supplied hash';

class Marker { }
class Types {
    has $.x; has $.y; has $.seen;
    submethod BUILD(:$!x = Marker, :$!y = Whatever) { $!seen = $!x.^name ~ '/' ~ $!y.^name }
}
is Types.new.seen, 'Marker/Whatever', "a type name, round $_" for ^3;
is Types.new(:x(1)).seen, 'Int/Whatever', 'one of them supplied';

class Later {
    has $.n; has @.a; has $.sum;
    submethod TWEAK(:$!n = 4, :@!a = Empty) { @!a.push: $!n; $!sum = @!a.sum }
}
is Later.new.sum, 4, "TWEAK reads and stores its defaulted attributes, round $_" for ^2;

class Computed {
    has $.a; has $.b;
    submethod BUILD(:$!a = 2, :$!b = $!a + 1) { }
}
is-deeply (Computed.new.b, Computed.new(:a(5)).b), (3, 6), 'a computed default beside a constant one';

class Base { has $.p; submethod BUILD(:$!p = 1) { } }
class Derived is Base { has $.q; submethod BUILD(:$!q = 2) { } }
is-deeply (Derived.new.p, Derived.new.q), (1, 2), 'one step per class';
