use Test;

# A match that starts at a position, or is picked by its number, has the same
# captures as a plain one; unused capture groups at the end are not listed.
plan 24;

"x1a2b" ~~ m:c(1)/ [(\d)(\w)]+ /;
is $0.elems, 2, ':c keeps every repeat of a group';
is $0[1].from, 3, 'each with its place';
is ~$1[0], 'a', 'in every group';

"xab" ~~ m:p(1)/ ((a)(b)) /;
is ~$0[1], 'b', ':p keeps the groups inside a group';

"ab cd" ~~ m:nth(2)/ ((\w)(\w)) /;
is ~$0[1], 'd', 'and so does :nth';
"ab cd" ~~ m:nth(2)/ (\w)+ /;
is $0.elems, 2, 'with repeats';

"xab" ~~ m:c(1)/ $<w>=[(\w)(\w)] /;
is ~$0, 'a', '$0 is set beside a named capture';

my token pair { (\w)(\w) }
"x ab" ~~ m:c(1)/ <pair> /;
is ~$<pair>[1], 'b', 'the captures of a called token are kept';

"xab" ~~ m:c(1)/ a { make 5 } b /;
is $/.made, 5, 'and what `make` left';
"xab" ~~ m:c(1)/ <( a )> b /;
is $/.pos, 3, '.pos is where the match ended';

"xa" ~~ m:c(1)/ (b)? a /;
is $/.list.elems, 0, 'an unused group is not listed under :c';
nok $0.defined, 'and is undefined';
is "xa".match(/ (b)? a /, :c(1)).gist, '｢a｣', 'nor shown by the gist';
"aa" ~~ m:nth(2)/ (b)? a /;
is $/.list.elems, 0, 'the same under :nth';

is ("a" ~~ m:ex/ \w | (b) /)[0].list.elems, 0, 'the group of the other alternative, under :ex';
is ("a1b2" ~~ m:g/ (\w) [(z) | \d] /).map(*.list.elems).join(','), '1,1', 'under :g';
is ("a1b2" ~~ m:x(2)/ (\w) [(z) | \d] /).map(*.list.elems).join(','), '1,1', 'under :x';
is "a1b2".match(/ (\w) [(z) | \d] /, :g).map(*.list.elems).join(','), '1,1', 'from .match(:g)';
is "a1b2".comb(/ (\w) [(z) | \d] /, :match).map(*.list.elems).join(','), '1,1', 'from .comb(:match)';
is "a1b2".subst(/ (\w) [(z) | \d] /, { $/.list.elems }, :g), '11', 'in the replacement of .subst';

# A repeated capture is a list even where the match went another way.
"b" ~~ / a <alpha>+ | b /;
is-deeply $<alpha>, [], 'a repeated subrule of the other alternative is an empty list';
"b" ~~ / a $<n>=(c)+ || b /;
is-deeply $<n>, [], 'so is a repeated group with a name';
"b" ~~ / a <alpha>? | b /;
nok $<alpha>.defined, 'an optional one is not a list';
"b" ~~ / a $<q>=[c]+ | b /;
nok $<q>.defined, 'nor is a name around the whole repeat';
