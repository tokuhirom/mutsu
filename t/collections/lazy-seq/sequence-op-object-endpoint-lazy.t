use Test;

# https://github.com/tokuhirom/mutsu/issues/24033
# A sequence of objects that does not come any closer to its endpoint is
# built on demand.

plan 9;

class A {
    has Int $.val;
    method Str { 'A' ~ $.val }
    method succ { A.new(val => -($.val + 1)) }
}
my $s = (A.new(val => 0) ... A.new(val => 4));
is $s.head(3).join(' '), 'A0 A-1 A0', 'the head of an endless sequence of objects';
is (A.new(val => 0) ...^ A.new(val => 4))[250], 'A0', 'an element far into it';

my $steps = 0;
class Step {
    has Int $.n;
    method Str { $.n.fmt('%05d') }
    method succ { $steps++; die 'too far' if $.n == 1000; Step.new(n => $.n + 1) }
    method ACCEPTS($other) { $other.n == $.n }
}
is (Step.new(n => 1) ... Step.new(n => 900)).elems, 900, 'a long sequence reaches its endpoint';
is (Step.new(n => 1) ...^ Step.new(n => 900)).elems, 899, 'and stops before an excluded one';
is (Step.new(n => 1) ... Step.new(n => 900)).tail, '00900', 'its last element';

$steps = 0;
my $long = (Step.new(n => 1) ... Step.new(n => 5000));
lives-ok { $long.head(2).eager }, 'a .succ that fails later does not fail the head';
ok $steps < 1000, 'nor is it called';
dies-ok { (Step.new(n => 995) ... Step.new(n => 5000)).elems }, 'it fails for a reader of the whole';

is (Date.new('2026-01-01') ... Date.new('2026-12-31')).elems, 365, 'a year of dates';
