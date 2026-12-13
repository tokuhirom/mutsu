use Test;

plan 10;

# A `*` width or precision takes its count from the argument's numeric value:
# a Str is numified, a fractional count truncates, and a negative width
# left-justifies (#21639).

is sprintf('%-*.*s|', "2", "2", "trAce"), 'tr|', 'Str width and precision are numified';
is sprintf('%.*f|', "2", 3.14159), '3.14|', 'Str precision for %f';
is sprintf('%*d|', "4", 7), '   7|', 'Str width for %d';
is sprintf('%*d|', 4.7, 7), '   7|', 'a fractional width truncates';
is sprintf('%*s|', 3/1, "a"), '  a|', 'a Rat width';
is sprintf('%*d|', -4, 7), '7   |', 'a negative width left-justifies';
is sprintf('%*d|', "-4", 7), '7   |', 'a negative Str width left-justifies';
is sprintf('%-*d|', -4, 7), '7   |', 'a negative width with the - flag';
is '%*s|'.sprintf(-3, "a"), 'a  |', 'Str.sprintf with a negative width';
throws-like { sprintf('%.*f|', -2, 3.14159) }, X::Str::Sprintf::Directives::BadType,
    'a negative precision is refused';
