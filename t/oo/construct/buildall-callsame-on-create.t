use Test;

# A user `BUILDALL` that defers with `callsame` on an instance made by a
# hand-written `.CREATE` ends at `Mu.BUILDALL(@autovivs, %attrinit)`, which
# builds the instance from `%attrinit` (#20621). Inside `bless` the instance
# is already built and the deferral hands it back without building it twice.

plan 7;

my @log;
class D {
    has $.z;
    has $.d = 'default';
    submethod TWEAK { @log.push: 'tweak' }
    method BUILDALL(|c) { @log.push: 'user'; callsame }
}

my $d = D.CREATE;
my $r = $d.BUILDALL(Empty, %(z => 1));
is $d.z, 1, 'callsame builds a .CREATEd instance from %attrinit';
is $d.d, 'default', '... and applies attribute defaults';
ok $r === $d, '... and answers the receiver';
is-deeply @log, ['user', 'tweak'], 'the user BUILDALL runs once and TWEAK once';

class N {
    has $.z;
    method BUILDALL(|c) { nextsame }
}
my $n = N.CREATE;
$n.BUILDALL(Empty, %(z => 2));
is $n.z, 2, 'nextsame defers the same way';

@log = ();
my $built = D.new(z => 3);
is $built.z, 3, 'construction through new still initialises the attributes';
is @log.grep('tweak').elems, 1, '... running TWEAK exactly once';
