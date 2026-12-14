use Test;
use nqp;

plan 8;

# Editing a routine's wrap chain moves no routine name: calls made before
# and after a wrap, an unwrap and a later declaration all see the current
# routines.
sub greet($who) { "hello $who" }
multi pick(Int $x) { "int $x" }
multi pick(Str $x) { "str $x" }

is greet('a'), 'hello a', 'plain call before any wrap';
is pick(1), 'int 1', 'multi call before any wrap';

my $h = &greet.wrap(-> $who { callsame() ~ '!' });
is greet('b'), 'hello b!', 'a wrap applies to the next call';
&pick.wrap(-> $x { 'wrapped ' ~ callsame() });
is pick('s'), 'wrapped str s', 'a multi wrap applies to the next call';

&greet.unwrap($h);
is greet('c'), 'hello c', 'an unwrap applies to the next call';

{
    sub greet($who) { "hi $who" }
    is greet('d'), 'hi d', 'a later lexical declaration is still found';
}

# Rebinding a routine's `$!do` (what NativeCall does for each `is native`
# routine) is a chain edit too.
sub body-of { 1 }
is body-of(), 1, 'call before the rebind';
nqp::bindattr(&body-of, Code, '$!do', nqp::getattr(sub { 2 }, Code, '$!do'));
is body-of(), 2, 'a rebound body runs on the next call';
