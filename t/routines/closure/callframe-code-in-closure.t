use Test;

# `callframe(1).code` is the routine that made the call also when a closure
# called that routine, and on every call of the closure (#24249).

plan 6;

sub who { callframe(1).code.name }
sub asks { who }
sub asks-of($n) { who }

my &closure = -> $ { asks };
is-deeply (closure(1), closure(2), closure(3)), ('asks', 'asks', 'asks'), 'a pointy block';

my &routine = sub ($x) { asks };
is-deeply (routine(1), routine(2), routine(3)), ('asks', 'asks', 'asks'), 'an anonymous sub';

my &with-argument = -> $n { asks-of($n) };
is-deeply (with-argument(1), with-argument(2)), ('asks-of', 'asks-of'), 'a sub with a parameter';

multi pick(Int) { who }
multi pick(Str) { pick(1) }
my &multi-caller = -> $ { pick("a") };
is-deeply (multi-caller(1), multi-caller(2)), ('pick', 'pick'), 'a multi';

sub from-closure { my &b = -> $ { who }; (b(1), b(2)) }
my &outer = -> $ { from-closure };
is-deeply outer(1), ('', ''), 'a closure inside the sub is the caller itself';
is-deeply outer(2), ('', ''), 'the second time too';
