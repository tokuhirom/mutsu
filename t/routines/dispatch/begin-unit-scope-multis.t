use Test;

plan 10;

# A BEGIN calls a `multi` family of the unit's top level, or one that joins
# candidates of the top level with those of the scopes around it, at parse
# time (#20166, ADR-20414). The family is installed for the BEGIN's run only:
# it sees the candidates declared ahead of it, and the unit registers its
# candidates itself when it runs.

my ($early, $both, $proto, $derived, $op, $nested-op);

multi sub a(Int) { 1 }
BEGIN $early = (try a('s'.Str)) // 'no';
multi sub a(Str) { 2 }
BEGIN $both = a(1) ~ a('s'.Str);
is $early, 'no', 'a candidate declared after the BEGIN is not there yet';
is $both, '12', 'every candidate declared ahead of it';
is a('x'), 2, 'the unit registers its candidates itself';

proto sub pp($) { 'p' ~ {*} }
multi sub pp(Int) { 'i' }
BEGIN $proto = pp(1);
is $proto, 'pi', 'a proto of the top level with a body';
is pp(2), 'pi', 'and the unit still declares that proto once';

sub nest { multi sub pp(Str) { 's' }; BEGIN $derived = pp('x') ~ pp(1) }
is $derived, 'pspi', "a scope's candidates join the top level's family";

# A word operator the unit declares is reached through its syntax: its
# routine is installed for the run, as a routine called by name is.
sub infix:<plus>($x, $y) { $x + $y }
BEGIN $op = 1 plus 2;
is $op, 3, 'a word operator of the top level';

sub with-op {
    my $k = 1;
    sub infix:<also>($x, $y) { ($x + $y) ~ $k.raku }
    BEGIN $nested-op = 1 also 2;
}
is $nested-op, '3Any', 'a word operator of a scope sees its static state';

my $after-proto;
sub o { proto sub q($) {*}; multi sub q(Int) { 1 }; BEGIN $after-proto = q(1) }
sub q { 2 }
is $after-proto ~ q(), '12', "a scope's proto installed for a run leaves no trace on a later sub";
is 4 plus 5, 9, 'the operator works at run time too';
