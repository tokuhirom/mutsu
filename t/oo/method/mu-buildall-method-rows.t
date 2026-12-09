use Test;

# ADR-11276 §9.229: `$obj.BUILDALL(@autovivs, %attrinit)` on a `.CREATE`d
# instance -- the step of a hand-written `bless` -- is a late row of `Mu`.

plan 7;

my @tweaked;
class C {
    has $.x;
    has $.y = 7;
    submethod TWEAK { @tweaked.push: $!x }
}

my $o = C.CREATE;
ok $o.BUILDALL(Empty, %(x => 3)) === $o, 'BUILDALL answers the instance itself';
is $o.x, 3, 'an attribute from %attrinit';
is $o.y, 7, 'a default';
is-deeply @tweaked, [3], 'TWEAK ran once';

# A hand-written `bless` built from CREATE and BUILDALL.
class P {
    has $.name;
    method bless(*%attrinit) { self.CREATE.BUILDALL(Empty, %attrinit) }
}
is P.new(name => 'p').name, 'p', 'a hand-written bless through BUILDALL';

# `BUILDALL` is `Mu`'s method.
is C.^lookup('BUILDALL').name, 'BUILDALL', 'found on a user class';
ok Mu.can('BUILDALL'), 'Mu can BUILDALL';
