use Test;

# A label may stand before any statement, and is a term from there on (#24992).

plan 6;

FOO: my $l = 1;
is FOO.name, 'FOO', 'the label of a declaration';
is FOO.line, 7, 'its line';
isa-ok FOO, Label;
is $l, 1, 'the declaration still ran';

BAR: is BAR.line, 13, 'the label within its own statement';

sub trim-it($x) { "s$x" }
BAZ: my $r = trim-it 3;
is $r, 's3', 'a call in a labelled statement';
