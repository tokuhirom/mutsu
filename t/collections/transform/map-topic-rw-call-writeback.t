use Test;

# A `.map` block's `$_` is the source element: passing it to an `is rw`,
# `is raw` or sigilless parameter writes the element (#20826).

plan 11;

sub r($x is rw) { $x = 9 }
sub w($x is raw) { $x = 8 }
sub e(\s) { s = 7 }
sub ro($x) { $x + 1 }

my @a = 1, 2;
@a.map({ r($_) }).eager;
is-deeply @a, [9, 9], 'is rw parameter writes the element';

my @b = 1, 2;
@b.map({ e($_) }).eager;
is-deeply @b, [7, 7], 'sigilless parameter writes the element';

my @c = 1, 2;
@c.map({ w($_) }).eager;
is-deeply @c, [8, 8], 'is raw parameter writes the element';

my @d = 1, 2;
my @r = @d.map({ r($_) });
is-deeply @d, [9, 9], 'assigned map result writes the element';
is-deeply @r, [9, 9], 'and returns the callee results';

my @f = 1, 2;
is-deeply @f.map({ ro($_) }).List, (2, 3), 'read-only call returns its results';
is-deeply @f, [1, 2], 'read-only call leaves the source alone';

my @g = 1, 2, 3;
my @seen;
for @g.map({ r($_) if $_ == 2; $_ }) { @seen.push($_) }
is-deeply @g, [1, 9, 3], 'only the element passed to the rw call changes';

my @dynamic = 1, 2;
my $method = 'map';
my $pending = @dynamic."$method"({ r($_) });
is-deeply @dynamic, [1, 2], 'a runtime method name still defers the callback';
is-deeply $pending.List, (9, 9), 'the deferred map returns the callee results';
is-deeply @dynamic, [9, 9], 'consumption writes back to the named receiver';
