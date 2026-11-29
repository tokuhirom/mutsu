use Test;

# A forwarding `new(*%_) { self.bless(|%_, ...) }` runs as its `bless` call
# and moves the call's argument list into it. When that replay declines (a
# Junction argument the bless lane refuses), the list is handed back
# untouched and the method's own frame runs on every argument.

plan 9;

class C {
    has $.a;
    has $.b;
    has %.meta;
    method new(*%_) { self.bless(|%_, :meta(%_)) }
}

# Warm the user-new lane so the forward replay is installed.
C.new(a => 1, b => 2) for ^3;

my $j = C.new(a => 1|2, b => 3);
isa-ok $j.a, Junction, 'a declined replay: the Junction argument arrives';
is $j.b, 3, 'a declined replay: the other argument arrives';
is $j.meta.keys.sort.join(','), 'a,b', 'a declined replay: %_ holds every argument';

my $k = C.new(a => 5, b => 6);
is ($k.a, $k.b).join(','), '5,6', 'the replay after a declined call';
is $k.meta.keys.sort.join(','), 'a,b', 'the replay passes %_ as the extra argument';

my %h = a => 7, b => 8;
my $m = C.new(|%h);
is ($m.a, $m.b).join(','), '7,8', 'a | spread at the call site';

# The bless lane itself: a type object's own `self.bless(...)`.
class B {
    has $.x;
    has @.y;
    method make(*%_) { self.bless(|%_) }
}
B.make(x => 1) for ^3;
my $b = B.make(x => 2, y => [1, 2]);
is $b.x, 2, 'the bless lane: scalar argument';
is $b.y.raku, '[1, 2]', 'the bless lane: aggregate argument';
my %bh = x => 9;
is B.make(|%bh).x, 9, 'the bless lane: a | spread';
