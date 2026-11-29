use Test;

# An attributive `@`/`%` parameter of BUILD/TWEAK is the attribute's
# assignment (`@!r = <argument>`): the contents are stored into the
# container the attribute already holds, so the attribute keeps its own
# container (`.VAR.name` is the attribute's), never aliases the argument,
# and an unpassed one stores the empty list over any default.

plan 16;

class A {
    has @.r = 1, 2;
    has %.h;
    has $.n;
    submethod TWEAK(:@!r, :%!h) {
        $!n = @!r.VAR.name ~ "/" ~ %!h.VAR.name ~ "/" ~ @!r.elems ~ "/" ~ %!h.elems;
    }
}
class B is A { has $.x }

is A.new.n, '@!r/%!h/0/0', 'unpassed: the attributes keep their own containers';
is A.new(r => [3], h => {a => 1}).n, '@!r/%!h/1/1', 'passed Array and Hash';
is B.new(r => (4, 5)).n, '@!r/%!h/2/0', 'a subclass instance, a List argument';
is A.new(r => (6,)).r.raku, '[6]', 'a List argument becomes the Array\'s elements';
is B.new.r.raku, '[]', 'unpassed overwrites the attribute default';
# Constructions of the two layouts interleaved: the step's slots are
# recorded per class.
is (A.new(r => [1]).r.elems, B.new(r => [1, 2]).r.elems, A.new.r.elems).join(','),
    '1,2,0', 'parent and subclass constructions interleaved';

my @src = 1, 2;
my %src = k => 1;
my $a = A.new(r => @src, h => %src);
@src.push(3);
%src<z> = 2;
is $a.r.raku, '[1, 2]', 'the attribute does not alias the argument Array';
is $a.h.raku, '{:k(1)}', 'the attribute does not alias the argument Hash';
$a.r.push(9);
is @src.raku, '[1, 2, 3]', 'a push to the attribute leaves the argument alone';

# Bind-only steps (empty body) take the same store.
class E {
    has @.r = 7;
    has %.h = a => 1;
    submethod TWEAK(:@!r, :%!h) { }
    method vn { @!r.VAR.name ~ "/" ~ %!h.VAR.name }
}
is E.new.r.raku, '[]', 'bind-only: unpassed @ overwrites the default';
is E.new.h.raku, '{}', 'bind-only: unpassed % overwrites the default';
is E.new.vn, '@!r/%!h', 'bind-only: the attributes keep their containers';
is E.new(r => [1, 2]).r.raku, '[1, 2]', 'bind-only: passed Array';

# A sigil-colliding pair of attributes: `:%!c` writes the `%` one.
class S { has %!c; has $!c; submethod TWEAK(:%!c) { }; method both { %!c.raku ~ " " ~ $!c.raku } }
is S.new(c => {q => 1}).both, '{:q(1)} Any', 'the % attribute of a sigil collision';

# A typed attribute keeps its element type.
class T { has Int @.r; submethod TWEAK(:@!r) { } }
is T.new(r => [1, 2]).r.raku, 'Array[Int].new(1, 2)', 'typed: passed';
is T.new.r.raku, 'Array[Int].new()', 'typed: unpassed';
