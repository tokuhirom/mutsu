use Test;

# A format with an explicit index (`%1$s`) is checked only for too few arguments
# for its plain directives (#23819).

plan 11;

is sprintf('%s %1$s', 1, 2), '1 1', 'an index next to a plain directive';
is sprintf('%s %s %1$s', 1, 2), '1 2 1', 'the plain ones count alone';
is sprintf('%2$s %s %s', 1, 2, 3), '2 1 2', 'an argument may be left out';
is sprintf('%s %2$s %s', 1, 2, 3), '1 2 2', 'an index moves nothing';
is sprintf('%1$s', 1, 2), '1', 'only the first';
is sprintf('%3$s', 1, 2), '', 'an index past the arguments';
is sprintf('%2$d|%2$f|%2$x', 1), '0|0.000000|0', 'the same for numbers';
is sprintf('%1$*d', 4, 5), '   4', 'a width of * takes the next argument';
is sprintf('%-*d|%1$d', 4, 5), '5   |4', 'and moves the plain ones';
throws-like { sprintf('%1$s %s %s', 1) }, X::Str::Sprintf::Directives::Count,
    'too few for the plain directives', message => /'specify 2 arguments, but 1'/;
throws-like { sprintf('%s', 1, 2) }, X::Str::Sprintf::Directives::Count, 'no index: too many';
