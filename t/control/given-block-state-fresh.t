use Test;

# A `given`/`with`/`without` block is cloned each time the enclosing block
# runs, so its own `state` starts fresh then, like an `if` branch or a bare
# block. A statement modifier has no block of its own and keeps its state.
# From ArrayHash's `with $k { take $k => $=$v }`; expected values are
# rakudo 2026.11's (#21046).

plan 8;

sub run(&body) { my $out = ''; for 1..3 { $out ~= body($_) }; $out }

is run(-> $v { with $v { state $x = 0; ++$x } }), '111', 'with block';
is run(-> $v { without Nil { state $x = 0; ++$x } }), '111', 'without block';
is run(-> $v { given $v { state $x = 0; ++$x } }), '111', 'given block';

my @rs;
for 1..3 -> $v { with $v { @rs.push: (k => ($ = $v)) } }
is @rs.map(*.value).join(','), '1,2,3', 'an anonymous cell in a with block is fresh per iteration';

my @shared;
for 1..3 -> $v { @shared.push: (k => ($ = $v)) }
is @shared.map(*.value).join(','), '3,3,3', 'in the loop body itself the cell is shared';

my $s = '';
for 1..3 { (state $x = 0)++ given $_; $s ~= $x }
is $s, '123', 'a given statement modifier keeps its state';

sub f { (state $n = 0)++ with 1; $n }
is (f() for 1..3).join, '123', 'a with statement modifier keeps its state';

sub g { given 1 { state $m = 0; ++$m } }
is (g() for 1..3).join, '111', 'a given block in a routine restarts per call';
