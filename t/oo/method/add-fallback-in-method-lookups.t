use Test;
use nqp;

plan 12;

# A `.^add_fallback` handler is part of every method lookup.
class Falls { }
Falls.^add_fallback(-> $, $name { $name eq 'zork' }, -> $, $name { method () { $name } });
class Below is Falls { }
is nqp::can(Falls.new, 'zork'), 1, 'nqp::can asks a fallback';
is nqp::can(Falls, 'zork'), 1, 'also for the type object';
is nqp::can(Below.new, 'zork'), 1, 'and of a parent class';
is nqp::can(Falls.new, 'other'), 0, 'whose condition decides';
is Falls.new.zork, 'zork', 'the call finds the same method';
is Falls.^find_method('zork')(Falls.new), 'zork', '.^find_method answers it too';
is nqp::findmethod(Below, 'zork')(Below.new), 'zork', 'and nqp::findmethod';
nok Falls.^find_method('other').defined, 'not for another name';
class Fallback { method FALLBACK($name) { $name } }
is nqp::can(Fallback.new, 'zork'), 1, 'a FALLBACK method answers nqp::can for every name';
is nqp::findmethod(Fallback, 'zork')(Fallback.new), 'zork', 'and nqp::findmethod';

{
    my class None { }
    None.^add_fallback(-> $, $name { $name eq 'zork' }, -> $, $ { Nil });
    is nqp::can(None.new, 'zork'), 0, 'a handler that calculates Nil has no method';
    nok None.^find_method('zork').defined, 'nor has .^find_method one';
}
