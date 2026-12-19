use Test;

plan 10;

# Sibling mixins of one grammar share an alternation's longest-token
# matcher only when the rules it reaches resolve the same way in each.

grammar G {
    token TOP { [ <word> | <num> | 'x' ] + }
    token word { <[a..z]>+ }
    token num { \d+ }
    token digits { \d ** 2 }
}

role Plain { method lang { 'plain' } }
role Other { method lang { 'other' } }
role Short { token word { <[a..c]> } }
role Long  { token word { <[a..z]>+ '!' } }

my $p = G but Plain;
my $o = G but Other;
my $s = G but Short;
my $l = G but Long;

is ~$p.parse('abc12x'), 'abc12x', 'first sibling parses';
is ~$o.parse('abc12x'), 'abc12x', 'second sibling reuses the same shape';
is $p.lang ~ $o.lang, 'plainother', 'each sibling keeps its own methods';

nok $s.parse('abd'), 'a sibling that overrides a reached rule gets its own matcher';
is ~$s.parse('abc'), 'abc', 'and matches with the override';
is ~$l.parse('ab!12'), 'ab!12', 'a second override sees its own rule';
nok $l.parse('ab12'), 'and does not fall back to the base rule';

is ~$p.parse('zz9'), 'zz9', 'the first sibling still uses the base rule';
is ~G.parse('abc12x'), 'abc12x', 'the base grammar is unaffected';

grammar H {
    token TOP { [ <word> | 'y' ]+ }
    token word { <[a..z]>+ }
}
is ~(H but Plain).parse('aby'), 'aby', 'a grammar with the same rule names but its own package';
