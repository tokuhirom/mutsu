use Test;

# A public attribute declares an accessor method on its class, and that
# accessor wins over the method `Mu` declares under the same name (ADR-11276
# §9.236). The rendering rows (`gist`/`raku`) and `Mu.clone` answered first
# and hid `has $.gist`, `has $.raku` and `has $.clone`.

plan 12;

class A {
    has $.clone = 1;
    has $.gist  = 2;
    has $.raku  = 3;
    has $.x;
}

my $a = A.new(x => 9);
is $a.clone, 1, 'has $.clone: the accessor wins over Mu.clone';
is $a.gist,  2, 'has $.gist: the accessor wins over Mu.gist';
is $a.raku,  3, 'has $.raku: the accessor wins over Mu.raku';
my $m = 'clone';
is $a."$m"(), 1, 'a dynamic name reaches the accessor too';

class B { has $.x }
my $b = B.new(x => 1);
is $b.clone(x => 2).x, 2, 'without such an attribute, Mu.clone still answers';
is $b.clone.x, 1, 'a bare clone copies the attributes';
is $b.gist, 'B.new(x => 1)', 'and Mu.gist renders the instance';

class C is A { }
is C.new.clone, 1, 'an inherited accessor wins too';

class D { has $!clone = 5; has $.x }
is D.new(x => 4).clone.x, 4, 'a private attribute declares no accessor';

class P is IO::Path { has $.y }
is P.new("foo").clone(y => 3).y, 3, 'Mu.clone on an IO::Path subclass';

class Q { has $.x; method clone(|c) { 'mine' } }
is Q.new.clone, 'mine', 'a declared clone method still wins';

class R { has $.x; method copy { self.clone(x => 7) } }
is R.new(x => 1).copy.x, 7, 'self.clone inside a method';
