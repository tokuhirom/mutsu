use Test;

# A `$` parameter bound raw to an Array or Hash is bound to the aggregate
# itself, not to a Scalar: assigning to it dies, an `is rw` parameter refuses
# it, and element stores and method calls still reach the aggregate (#20838).

plan 12;

sub r($x is raw) { $x = 7 }
my @n = 1;
throws-like { r(@n) }, Exception, message => 'Cannot assign to an immutable value',
    'assigning to an is raw parameter bound to an Array dies';
is-deeply @n, [1], 'the array is unchanged';

sub o(\h) { r(h) }
throws-like { o(@n) }, Exception, 'relayed through a sigilless parameter';
is-deeply @n, [1], 'the array is still unchanged';

my %h = a => 1;
throws-like { r(%h) }, Exception, 'a Hash too';
is %h<a>, 1, 'the hash is unchanged';

sub w($x is raw) { $x.push(2) }
w(@n);
is-deeply @n, [1, 2], 'a method call reaches the array';

sub q($x is raw) { $x[0] = 9 }
q(@n);
is-deeply @n, [9, 2], 'an element store reaches the array';

my $s = 1;
r($s);
is $s, 7, 'a scalar variable is still assignable through is raw';

sub rw($x is rw) { $x = 7 }
throws-like { rw(@n) }, X::Parameter::RW, 'an is rw parameter refuses an Array';
throws-like { rw(%h) }, X::Parameter::RW, 'and a Hash';

my $item = [1];
rw($item);
is $item, 7, 'an itemized Array in a Scalar is a container';
