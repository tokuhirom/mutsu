use v6;
use Test;

# A `*` width or precision in sprintf numifies its argument, and a negative
# width left-justifies (#21852).

plan 6;

is sprintf('%-*.*s|', '6', '6', 'info'), 'info  |', 'Str width and precision';
is sprintf('%-*.*s|', '2', '2', 'trace'), 'tr|', 'a Str precision truncates';
is sprintf('%*d|', '4', 7), '   7|', 'a Str width on %d';
is sprintf('%*s|', -5, 'ab'), 'ab   |', 'a negative width left-justifies';
is sprintf('%-*s|', -4, 'x'), 'x   |', 'with the - flag too';
is sprintf('%*s|', 3.0, 'a'), '  a|', 'a Num width';
