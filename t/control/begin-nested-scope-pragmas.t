use Test;

plan 6;

# A BEGIN nested in a routine runs at parse time with the lexical pragmas of
# its scopes in effect: the loader repeats them at the head of its body, whose
# block switches them off again on exit (#20166). A pragma of an inner scope
# is no effect a later BEGIN waits for. None of the routines is ever called.

my ($fatal, $soft, $vars, $strict, $routine, $later);

sub under-fatal { use fatal; BEGIN { $fatal = (try { my $r = (sub { fail 'x' })(); 'returned' }) // 'thrown' } }
is $fatal, 'thrown', 'use fatal is in effect in the BEGIN';

sub after-fatal { BEGIN { my $f = (sub { fail 'x' })(); $soft = $f ~~ Failure; $f.so } }
ok $soft, '... and not in a BEGIN of another scope';

sub under-variables { use variables :D; BEGIN { my Int $x = 1; $vars = (try { $x = Int; 'assigned' }) // 'refused' } }
is $vars, 'refused', 'use variables :D applies to a declaration of the BEGIN';

sub under-no-strict { no strict; BEGIN { $strict = 'ran' } }
is $strict, 'ran', 'no strict';

# A routine of the scope declared under `use fatal` is fatal too; the loader
# does not copy it under the pragma, so the BEGIN stays in the prologue.
sub fatal-routine { use fatal; sub fh { fail 'x' }; BEGIN $routine = (try { fh(); 'returned' }) // 'thrown' }
is $routine, 'thrown', 'a routine of the scope declared under use fatal';

sub after-all { BEGIN $later = 'ran' }
is $later, 'ran', 'a later BEGIN still runs';
