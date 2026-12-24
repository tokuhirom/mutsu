use Test;
use lib 't/lib';
use ReadonlyMapModule;

# A module's `my @l is List` and `my %m is Map` refuse a store made by the
# module's own routines, whatever the caller has marked read-only.

plan 7;

throws-like { assign-map() }, X::Assignment::RO, 'a Map refuses another value',
    message => /'immutable Map'/;
dies-ok { assign-map-key() }, 'a Map refuses a key';
throws-like { assign-list() }, X::Assignment::RO, 'a List refuses another value';
throws-like { assign-list-element() }, X::Assignment::RO, 'a List refuses an element';

my %map;
my @list;
%map = z => 1;
@list = 9, 8;
is-deeply %map, { z => 1 }, 'a %map of the program is another variable';
is-deeply @list, [9, 8], 'a @list of the program is another variable';
is-deeply own-variables(), { b => 2, c => [3, 4] }, "so are a routine's own variables";
