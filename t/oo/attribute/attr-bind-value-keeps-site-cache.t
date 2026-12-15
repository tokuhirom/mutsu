use Test;
use nqp;

# `$!x := VALUE` records that the attribute is no longer a writable container
# (`nqp::isrwcont`). That record must not stop the instance's other attribute
# reads and writes from taking their cached slots, and the cached paths must
# still see every later bind and store.

plan 12;

my class Buf {
    has $!current;
    has $!count = 0;
    method set(\v) { $!current := v; self }
    method rebind-var() { my $x = 'var'; $!current := $x; self }
    method current() { $!current }
    method bump() { $!count = $!count + 1; $!count }
    method count() { $!count }
    method rw() { nqp::isrwcont($!current) }
    method store($v) { $!current = $v }
}

my $b = Buf.new.set(42);
is $b.current, 42, 'a bound value reads back';
is $b.current, 42, 'and again through the cached site';
nok $b.rw, 'a bound value is not a writable container';
is $b.bump, 1, 'another attribute stores';
is $b.bump, 2, 'and stores again through the cached site';
is $b.count, 2, 'reads see the cached stores';

$b.set(7);
is $b.current, 7, 'a later bind is seen by the cached read';
throws-like { $b.store(8) }, Exception, 'a bound value refuses a store';

$b.rebind-var;
ok $b.rw, 'binding a variable makes it a container again';
$b.store('stored');
is $b.current, 'stored', 'a store through the bound container reads back';

my @objs = (1, 2, 3).map({ Buf.new.set($_) });
is @objs.map(*.current).join(','), '1,2,3', 'each instance reads its own bound value';

my $ib := nqp::create(IterationBuffer);
nqp::push($ib, $_) for 1..5;
my class It does Iterator {
    has $!buf;
    method new(\b) { self.bless!init(b) }
    method !init(\b) { $!buf := b; self }
    method pull-one() { nqp::elems($!buf) ?? nqp::shift($!buf) !! IterationEnd }
}
is Seq.new(It.new($ib)).list.join(','), '1,2,3,4,5', 'an iterator over a bound buffer';
