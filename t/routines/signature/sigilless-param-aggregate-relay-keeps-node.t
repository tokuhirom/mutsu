use Test;

# A sigilless parameter bound to the caller's Array / Hash is that node
# (ADR-19693 D1): element stores, pushes and `STORE` through it, relayed
# through several sigilless hops, land in the caller's variable in place, and
# every other holder of the node sees them. No frame-exit copy is involved.

plan 10;

sub leaf-store(\v) { v = 7, 8 }
sub mid(\v) { leaf-store(v) }
sub top(\v) { mid(v) }

my @a = 1, 2, 3;
my $alias = @a;
my $which = @a.WHICH;
top(@a);
is-deeply @a, [7, 8], 'a STORE three sigilless hops down reaches the caller';
ok @a.WHICH eq $which, '...in place';
is-deeply $alias, [7, 8], '...so an alias of the node sees it';

sub leaf-push(\v) { v.push(9); v[0] = 0 }
sub relay-push(\h) { leaf-push(h); leaf-push(h) }
my @b = 1;
relay-push(@b);
is-deeply @b, [0, 9, 9], 'pushes and element stores through a relay';

# The Array::Sorted::Util shape: a multi relays the same sigilless name.
multi sub ins(\haystack, $needle) {
    my $i := find-pos(haystack, $needle);
    haystack.splice($i, 0, $needle);
    $i
}
sub find-pos(\haystack, $needle) {
    my $i = 0;
    $i++ while $i < haystack.elems && haystack[$i] < $needle;
    $i
}
my @k;
ins(@k, $_) for 5, 1, 3, 9;
is-deeply @k, [1, 3, 5, 9], 'a relayed haystack is sorted in place';

sub hash-store(\h) { h = (z => 26) }
sub hash-relay(\h) { hash-store(h); h<y> = 25 }
my %h = a => 1;
my $h-alias = %h;
hash-relay(%h);
is-deeply %h, {y => 25, z => 26}, 'a Hash STORE and an element store through a relay';
is-deeply $h-alias, {y => 25, z => 26}, '...on the same node';

# A closure over the caller's array sees the write during the call.
my @c = 1;
my &peek = { @c.elems };
sub grow(\v) { v.push(2); peek() }
is grow(@c), 2, 'the caller sees the push before the call returns';

# A List argument is not an aggregate a sigilless name assigns into.
sub try-store(\v) { v = 1; 'stored' }
throws-like { try-store((1, 2)) }, Exception, 'a List is still immutable';

# A Scalar holding an Array: the assignment replaces the Scalar's value.
my $s = [1, 2];
sub scalar-store(\v) { v = 5 }
scalar-store($s);
is $s, 5, 'an itemized array argument is replaced, not stored into';
