use Test;

# The construction kernel checks and stores each named argument in one pass
# over the instance's private copy of its template. An argument the kernel
# refuses after earlier ones were stored (a type mismatch, `Nil`, a Seq for
# an `@` attribute) must leave no trace: the general path then constructs
# from the untouched arguments.

plan 10;

class K { has $.a; has Int $.b; has @.c; has %.d; }

my $k = K.new(a => 1, b => 2, c => [1, 2], d => {x => 1});
is $k.a, 1, 'all arguments: $';
is $k.b, 2, 'all arguments: typed $';
is $k.c.raku, '[1, 2]', 'all arguments: @';
is $k.d.raku, '{:x(1)}', 'all arguments: %';

throws-like { K.new(a => 1, b => "x") }, X::TypeCheck::Assignment,
    'a type mismatch after a stored argument still dies as an assignment';

my $p = K.new(b => 3, a => Nil);
is-deeply ($p.a, $p.b), (Any, 3), 'a later Nil resets its attribute to the default';

my $q = K.new(a => 5, c => (1, 2).Seq, b => 4);
is-deeply ($q.c.List, $q.a, $q.b), ((1, 2), 5, 4), 'a Seq for an @ attribute between scalars';

my $r = K.new(a => 7, b => 8);
is $r.c.raku, '[]', 'an unprovided @ attribute gets a fresh empty Array';
is $r.d.raku, '{}', 'an unprovided % attribute gets a fresh empty Hash';
my $s = K.new(a => 7, b => 8);
$s.c.push(1);
is $r.c.raku, '[]', 'the fresh containers are per instance';
