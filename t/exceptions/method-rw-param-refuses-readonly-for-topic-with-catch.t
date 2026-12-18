use Test;

# A `for` body with a CATCH phaser still hands a method's `is rw` parameter
# a read-only topic over plain values, which the binder refuses, as it does
# without the CATCH and for a sub (#22641).

plan 6;

class C22641 { method rw($x is rw) { $x = 0 } }
my $c = C22641.new;

my @died;
for 1..3 { $c.rw($_); @died.push('lived'); CATCH { default { @died.push('died') } } }
is @died.join(','), 'died,died,died', 'each call dies on the read-only topic';

my @tried;
for 1..2 { try { $c.rw($_); CATCH { default { @tried.push('died') } } } }
is @tried.join(','), 'died,died', 'so does a call inside a try with CATCH';

my @a = 1, 2;
for @a { $c.rw($_); CATCH { default { flunk 'an array element is writable' } } }
is-deeply @a, [0, 0], 'a writable topic is still written through';

my @b = 3, 4;
for @b { $c.rw($_) }
is-deeply @b, [0, 0], 'and without a CATCH';

my $v = 5;
given $v { $c.rw($_); CATCH { default { flunk 'given aliases the variable' } } }
is $v, 0, 'a given topic aliasing a variable is writable';

throws-like { for 1..1 { $c.rw($_) } }, X::Parameter::RW,
    'without a CATCH it dies the same way';
