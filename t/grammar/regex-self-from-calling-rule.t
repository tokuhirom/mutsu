use v6;
use Test;

# `self` in the code of a subrule is the cursor the rule was called on: it
# stands where the rule was entered and began where the calling rule did.

plan 5;

my @seen;
sub note-self($c) { @seen.push(($c.from, $c.pos)) }

grammar Nested {
    token TOP { a+ <x> }
    token x   { b { note-self(self) } <y> }
    token y   { c { note-self(self) } }
}
Nested.parse('aaabc');
is-deeply @seen, [(0, 3), (3, 4)], 'the rule began where its caller did';

@seen = ();
grammar Repeated { token TOP { <x>+ }; token x { \w { note-self(self) } } }
Repeated.parse('abc');
is-deeply @seen, [(0, 0), (0, 1), (0, 2)], 'in a repeated call';

@seen = ();
grammar Called {
    token TOP { a+ <x> }
    token x   { b <.h> c <.h> }
    method h  { note-self(self); self }
}
ok Called.parse('aaabc'), 'a method called as a rule matches';
is-deeply @seen, [(3, 4), (3, 5)], 'its invocant began with the calling rule';

@seen = ();
grammar Start { token TOP { a { note-self(self) } } }
Start.parse('a');
is-deeply @seen, [(0, 0),], 'the start rule';
