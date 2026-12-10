use Test;

plan 4;

# A BEGIN nested in a routine that calls `MY::name()` of a literal sigilless
# name runs at parse time when no scope binds the term `name`: the lookup
# finds nothing, at parse time as in the prologue. A routine `&name` of the
# scope is not that entry, so `MY::name()` finds no routine, as on rakudo
# (#20166). None of the routines is ever called.

my ($call, $args, $outer, $after);

sub calls-my { sub mh { 1 }; BEGIN $call = (try MY::mh()) // 'failed' }
is $call, 'failed', 'MY::name() does not find a routine of the scope';

sub calls-my-args { sub mj($x) { $x }; BEGIN $args = (try MY::mj(5)) // 'failed' }
is $args, 'failed', 'nor with arguments';

sub outer-sub { sub mo { 1 }; sub inner { BEGIN $outer = (try MY::mo()) // 'failed' } }
is $outer, 'failed', 'nor a routine of an outer scope';

sub after-my { BEGIN $after = 'lifted' }
is $after, 'lifted', 'a later BEGIN still runs';
