use Test;

# Only KEEP and UNDO ask the value of their block whether it is defined, which
# handles a Failure. LEAVE runs either way and leaves it alone.

plan 13;

my @log;

sub leave-fail() { LEAVE @log.push('l'); fail 'x' }
is-deeply leave-fail().handled, False, 'fail in a routine with a LEAVE';
dies-ok { leave-fail(); 1 }, 'and it throws when it is sunk';
is @log, 'l l', 'the LEAVE ran';

sub leave-value() { LEAVE @log.push('l'); Failure.new('x') }
is-deeply leave-value().handled, False, 'a Failure as the value of the routine';

sub leave-inner() { if True { LEAVE @log.push('l'); fail 'x' } }
is-deeply leave-inner().handled, False, 'fail out of an inner block with a LEAVE';

class A { method m() { LEAVE @log.push('l'); fail 'x' } }
is-deeply A.m.handled, False, 'fail in a method with a LEAVE';

sub keep-fail() { KEEP @log.push('k'); fail 'x' }
is-deeply keep-fail().handled, True, 'KEEP asks the value';
sub undo-fail() { UNDO @log.push('u'); fail 'x' }
is-deeply undo-fail().handled, True, 'UNDO asks it';
sub undo-return() { UNDO @log.push('u'); return Failure.new('x') }
is-deeply undo-return().handled, True, 'also after a return';
sub undo-value() { UNDO @log.push('u'); Failure.new('x') }
is-deeply undo-value().handled, True, 'and at the end of the body';
sub undo-inner() { if True { UNDO @log.push('u'); fail 'x' } }
is-deeply undo-inner().handled, False, 'a fail only passes through an inner block';
sub undo-inner-value() { if True { UNDO @log.push('u'); Failure.new('x') } }
is-deeply undo-inner-value().handled, True, 'whose own value it asks';
is @log.grep('k').elems, 0, 'KEEP did not run';
