use Test;

# An attribute of a role mixed into a plain value holds the array, hash or
# object it was given, not a copy (#23067).

plan 14;

role Held { has $.a }

my $x = [];
my $o = 1 but Held($x);
ok $o.a === $x, 'the attribute is the array given';
$o.a.push(3);
is-deeply $x, [3], 'a push through the accessor reaches it';
$o.a[1] = 4;
is-deeply $x, [3, 4], 'so does an element assignment';

my $h = {};
my $s = "s" but Held($h);
ok $s.a === $h, 'the attribute is the hash given';
$s.a<k> = 1;
$s.a{'n'}++;
is-deeply $h, {k => 1, n => 1}, 'element assignments reach it';
dies-ok { $s.a = 5 }, 'the attribute itself is still read-only';

my %outer;
role Default { has $.h = %outer }
(1 but Default).h<z> = 1;
is-deeply %outer, {z => 1}, 'an initializer naming a hash holds that hash';

role Shared { has $.a is default([]) }
ok (1 but Shared).a === Shared.new.a, 'an `is default` object is shared with an instance';

role Own { has @.d; has $.s is rw }
my $p = 1 but Own;
my $q = 1 but Own;
$p.d.push(1);
is-deeply $q.d, [], 'two mixins have arrays of their own';

my $c = $p.clone;
$c.d.push(2);
is-deeply $p.d, [1, 2], '.clone shares the array';
$c.s = 5;
nok $p.s.defined, 'but not a scalar attribute';

my $again = $p but role { };
$again.d.push(3);
is-deeply $p.d, [1, 2, 3], 'a further mixin shares the array';

my $l = [1] but Held($x);
ok $l.a === $x, 'a mixin on an array';
my &f = sub { } but Held($x);
ok &f.a === $x, 'a mixin on a routine';
