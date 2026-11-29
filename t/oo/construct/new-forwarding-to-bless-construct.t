use Test;

# A `method new(*%_)` whose body only forwards to `self.bless(|%_, ...)` may
# run as that bless call; every call, first or replayed, must construct what
# the method itself would.

plan 26;

class A {
    has $.x;
    has %!meta;
    has $.tag;
    method new(*%_) { self.bless(|%_, :meta(%_), :tag<t>) }
    submethod TWEAK(:%!meta) { }
    method meta { %!meta }
}

for ^3 -> $i {
    my $a = A.new(x => $i, y => 'extra');
    is $a.x, $i, "forwarded named arg ($i)";
    is $a.meta<x>, $i, "the slurpy hash as an extra argument ($i)";
    is $a.meta<y>, 'extra', "the slurpy hash keeps a non-attribute key ($i)";
    is $a.tag, 't', "a constant extra argument ($i)";
}

class B {
    has $.v;
    method new(*%_) { self.bless(|%_) }
    submethod TWEAK { die "bad v" if $!v ~~ Int && $!v < 0 }
}

for ^3 {
    is B.new(v => 5).v, 5, "plain forward ($_)";
    throws-like { B.new(v => -1) }, X::AdHoc, message => 'bad v', "a TWEAK death propagates ($_)";
}

class C {
    has $.v;
    method new(*%_) { self.bless(|%_) }
    submethod TWEAK { fail "no" if $!v eq 'f' }
}

for ^2 {
    my $r = C.new(v => 'f');
    ok $r ~~ Failure, "a TWEAK fail is the result ($_)";
    $r.so;
}

class D is A { has $.z }
for ^2 {
    my $d = D.new(x => 1, z => 2);
    is $d.z, 2, "an inherited forwarding new builds the subclass ($_)";
    ok $d ~~ D, "and its type ($_)";
}

class E {
    has $.v;
    has $.seen;
    method new(*%_) { self.bless(|%_) }
    method bless(*%a) { callwith(|%a, :seen(1)) }
}

for ^2 {
    is E.new(v => 3).seen, 1, "a user bless still runs ($_)";
}
