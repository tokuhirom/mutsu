use Test;

# A built-in method of an inert scalar called as an argument bound to a
# sigilless or `is rw` parameter (`str-escape(.key.Str)` in JSON::Fast): the
# argument asks the call for a container, which only an accessor can give.
# The scalar's row answers its value, so the call takes the method-site
# lanes, and a writable parameter still refuses the value (#8673).

plan 12;

sub sl(\s) { s }
sub rw($x is rw) { $x = 'W' }
sub raw(\v) { v = 'R' }

my %h = a => 1, b => 2;
my @k;
for %h.sort { @k.push: sl(.key.Str) }
is-deeply @k, ['a', 'b'], '.key.Str into a sigilless parameter, in a loop';

my $s = "ab";
is sl($s.Str), 'ab', 'Str.Str into a sigilless parameter';
is sl($s.chars), 2, 'Str.chars into a sigilless parameter';
is sl(42.Str), '42', 'Int.Str into a sigilless parameter';
is (^3).map({ sl("x$_".uc) }).join(' '), 'X0 X1 X2', 'repeated calls at one site';

throws-like { rw($s.Str) }, X::Parameter::RW, 'an is rw parameter refuses Str.Str';
is $s, 'ab', 'the receiver variable is untouched';
throws-like { raw($s.uc) }, X::Assignment::RO, 'a sigilless parameter bound to Str.uc is read-only';
is $s, 'ab', 'the receiver variable is still untouched';

class C { has $.a is rw }
my $c = C.new(a => 1);
rw($c.a);
is $c.a, 'W', 'an is rw accessor still hands over its container';

my $p = a => 3;
my @v;
for $p { @v.push: sl(.value.Str) }
is-deeply @v, ['3'], '.value.Str on a Pair into a sigilless parameter';

# The next call at the same site after a request was consumed sees no stale
# request: a plain call after an argument call.
my @plain;
for <p q> -> $w { @plain.push: sl($w.uc); @plain.push: $w.uc }
is-deeply @plain, ['P', 'P', 'Q', 'Q'], 'argument and plain calls interleaved';
