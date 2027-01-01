use Test;

# The groups of a branch that was not taken are in no list of captures, unless
# a group behind them matched. That holds for sub-matches as for the match.

plan 14;

my grammar G { token TOP { (x) | b } }
is G.parse("b").list.elems, 0, 'a grammar: .list';
is G.parse("b").elems, 0, '... .elems';
is G.parse("b").raku, 'Match.new(:orig("b"), :from(0), :pos(1))', '... .raku';
is G.subparse("b").list.elems, 0, '... of a subparse';
is G.parse("x").list.elems, 1, '... with the group taken';

my token either { (x) || b }
is ("b" ~~ / <either> /)<either>.list.elems, 0, 'a named sub-match';
is ("bb" ~~ / ((x) | b) b /)[0].list.elems, 0, 'a group in a group';
is ("bb" ~~ / $<q>=((x) | b) /)<q>.list.elems, 0, 'an aliased group';
is "bb".match(/ ((x) | b) /, :g).map(*.[0].list.elems).join(","), "0,0", '.match(:g)';
is "bb".comb(/ ((x) | b) /, :match).map(*.[0].list.elems).join(","), "0,0", '.comb(:match)';

my $gap = ("bc" ~~ / ([(x) | b] (c)) /)[0];
is $gap.list.elems, 2, 'a group that matched behind the hole keeps the hole';
is ~$gap[1], "c", '... and its own number';

my $seen;
class Actions { method TOP($/) { $seen = $0.defined ~ "," ~ $/.list.elems } }
G.parse("b", actions => Actions);
is $seen, "False,0", 'an action method sees no group';
G.parse("x", actions => Actions);
is $seen, "True,1", 'an action method of the other branch';
