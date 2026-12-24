use Test;

# A Proxy given for an attribute is FETCHed as it lands there, whichever way
# the constructor is reached.

plan 8;

my $fetched = 0;
class Source {
    method port is rw { Proxy.new(FETCH => { $fetched++; 3 }, STORE => -> $, $ { }) }
}
role Strict { method new(*%args) { nextsame } }
class Direct        { has Int:D $.p is required; has $.q; has @.r }
class Passed does Strict { has Int:D $.p is required; has $.q; has @.r }

for Direct, Passed -> $class {
    my $made = $class.new(p => Source.new.port, q => Source.new.port, r => Source.new.port);
    is $made.p, 3, "{$class.^name}: a typed attribute";
    is-deeply $made.q, 3, "{$class.^name}: an untyped one";
    is-deeply $made.r, [3], "{$class.^name}: an array";
}

$fetched = 0;
Passed.new(p => Source.new.port);
is $fetched, 1, 'FETCH runs once';

$fetched = 0;
Direct.bless(p => Source.new.port);
is $fetched, 1, '... for .bless too';
