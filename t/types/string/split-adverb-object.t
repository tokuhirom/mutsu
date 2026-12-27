use v6;
use Test;

# An adverb of `split` that holds an object is on or off as its `Bool` says.

plan 6;

my class Off { method Bool { False } }
my class On  { method Bool { True } }

is-deeply 'a,b'.split(',', :v(Off.new)).List, ('a', 'b'), 'an object that is false';
is-deeply 'a,b'.split(',', :v(On.new)).List, ('a', ',', 'b'), 'an object that is true';
is-deeply 'a,,b'.split(',', :skip-empty(Off.new)).List, ('a', '', 'b'), ':skip-empty';
is-deeply split(',', 'a,b', :v(Off.new)).List, ('a', 'b'), 'the routine, false';
is-deeply split(',', 'a,b', :v(On.new)).List, ('a', ',', 'b'), 'the routine, true';
dies-ok { 'a,b'.split(',', :v(On.new), :k(On.new)) }, 'two of them';
