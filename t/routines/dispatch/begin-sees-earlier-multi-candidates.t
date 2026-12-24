use v6;
use Test;
use lib $?FILE.IO.parent(3).add('lib');
use BeginMultiOrder;

# A BEGIN in a module sees the multi candidates written above it: an exact
# literal candidate below it must not take the call.

plan 1;

is-deeply begin-kinds(), ('int', 'five', 'str', 'five'),
    'each BEGIN dispatches among the candidates declared so far';
