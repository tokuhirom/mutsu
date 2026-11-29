use Test;

# A small arithmetic or string method can run as a method kernel, which
# reads `$!x` and generated accessors straight from the object's slots. Each
# call must see the attribute's current value, whatever wrote it, and a read
# must not disturb a later store.

plan 6;

class P {
    has $.x is rw;
    has $.y is rw;
    method sum() { $!x + $!y }
    method via-accessors() { self.x * 10 + self.y }
    method label() { $!x ~ '-' ~ $!y }
}

my $p = P.new(x => 1, y => 2);
my $total = 0;
for ^50 { $total += $p.sum }
is $total, 150, 'a hot $!x/$!y kernel reads the slots';

$p.x = 5;
is $p.sum, 7, 'a store through the rw accessor is seen by the next call';

my $q = P.new(x => 3, y => 4);
my @pair = $p.via-accessors, $q.via-accessors;
is-deeply @pair, [52, 34], 'accessor reads in a method follow the receiver';

$q.y = 9;
is $q.via-accessors, 39, 'and see a later store';

my $s = P.new(x => 'a', y => 'b');
is $s.label, 'a-b', 'a string kernel reads the slots';
$s.x = 'z';
is $s.label, 'z-b', 'and sees the store';
