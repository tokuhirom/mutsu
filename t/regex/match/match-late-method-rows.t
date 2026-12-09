use Test;

# ADR-11276 §9.227: `Match`'s late rows -- `make` and the NQP cursor
# protocol (`!cursor_init`, `CURSOR_MORE`, `MATCH`) -- are rows of the
# method table, answered for every receiver of the `Match` family and found
# by `.^lookup` on `Match` and on every grammar.

plan 12;

# The cursor protocol, through the method values `.^lookup` hands back.
my $init = Match.^lookup('!cursor_init');
my $cursor = $init(Match, 'xaxa', :c(0));
isa-ok $cursor, Match, '!cursor_init builds a Match cursor';
my $found = /a/($cursor);
is $found.from, 1, 'a regex called on a :c cursor scans forward';
my $more = $found.CURSOR_MORE;
is $more.from, 3, 'CURSOR_MORE finds the next match';
ok $found.MATCH === $found, 'MATCH of a cursor is the cursor itself';

my $anchored = $init(Match, 'xa', :p(0));
nok /a/($anchored), 'a regex called on a :p cursor matches only there';

# A grammar's type object reaches the rows too, and its cursors report the
# grammar's class.
grammar G { token TOP { a } }
is G.^lookup('MATCH').name, 'MATCH', 'a grammar finds MATCH';
is G.^lookup('make').name, 'make', 'a grammar finds make';
isa-ok G.^lookup('!cursor_init')(G, 'a', :c(0)), G, 'a grammar cursor has the grammar type';

# `make` through its method value.
'abc' ~~ /b/;
Match.^lookup('make')($/, 42);
is $/.made, 42, 'Match.^lookup("make") called on a match sets .made';

# A grammar's own method of the same name wins.
grammar H {
    token TOP { <x> }
    token x { x }
    method MATCH { 'own MATCH' }
}
is H.parse('x').MATCH, 'own MATCH', "a grammar's own MATCH wins over the row";

# A receiver outside the family has no such method.
throws-like { 42.CURSOR_MORE }, X::Method::NotFound, 'Int has no CURSOR_MORE';
throws-like { 'x'.MATCH }, X::Method::NotFound, 'Str has no MATCH';
