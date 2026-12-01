use Test;

# A regex `.split` that reports no separator `Match` walks all its separators
# in one engine entry (#19685). Its pieces must be exactly those of the
# separator-by-separator search, including for the patterns the walk declines
# (code blocks, capture markers, anchors, :ignoremark).

plan 22;

is-deeply 'a b  c'.split(/ \s+ /).List, <a b c>, 'plain';
is-deeply ' a b '.split(/ \s+ /).List, ('', 'a', 'b', ''), 'leading and trailing separators';
is-deeply 'abc'.split(/ <?> /).List, ('', 'a', 'b', 'c', ''), 'zero-width separator';
is-deeply 'abc'.split(/ x* /).List, ('', 'a', 'b', 'c', ''), 'possibly-empty separator';
is-deeply 'a1b22c333'.split(/ \d+ /, 3).List, ('a', 'b', 'c333'), 'limit';
is-deeply 'a1b2'.split(/ \d /, 1).List, ('a1b2',), 'limit 1';
is-deeply 'a1b2'.split(/ \d /, 0).List, (), 'limit 0';
is-deeply 'a1b2c'.split(/ \d /, *).List, <a b c>, 'limit Whatever';
is-deeply 'aXbxc'.split(/ :i x /).List, <a b c>, ':i';
is-deeply 'a-b+c'.split(/ '-' | '+' /).List, <a b c>, 'alternation';
is-deeply 'a1b2c'.split(/ <?after <[a..z]>> \d /).List, <a b c>, 'lookbehind';
my regex sep { \d+ }
is-deeply 'a1b22c'.split(/ <sep> /).List, <a b c>, 'subrule';
is-deeply 'héllo wörld'.split(/ \s /).List, <héllo wörld>, 'multi-byte subject';
is-deeply 'a1b22c'.split(/ \d+ /, :skip-empty).List, <a b c>, ':skip-empty';
is-deeply 'a1b22c'.split(/ \d+ /, :k).List, ('a', 0, 'b', 0, 'c'), ':k';

# Declined by the walk: these keep the per-separator search.
is-deeply 'a1b2c'.split(/ ^ \w /).List, ('', '1b2c'), 'anchored';
is-deeply 'a=1;b=2'.split(/ '=' <( \d )> /).List, ('a=', ';b=', ''), 'capture markers narrow the separator';
is-deeply 'ab;cd'.split(/ ';' )> \w /).List, ('ab', 'cd'), ')> marker';
my @seen;
is-deeply 'a1b2c'.split(/ \d { @seen.push(~$/) } /).List, <a b c>, 'code block';
is-deeply @seen, ['1', '2'], 'code block runs once per separator';
is-deeply 'äb'.split(/ :m a /).List, ('', 'b'), ':ignoremark';

my $big = 'alpha beta 12345 ' x 3000;
is $big.split(/ \s+ /).elems, 9001, 'large subject';
