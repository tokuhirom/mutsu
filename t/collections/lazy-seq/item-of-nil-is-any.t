use Test;

# `item` puts its argument into a new Scalar, which Nil leaves at Any. An
# existing container keeps the Nil it holds.

plan 13;

is-deeply $(Nil), Any, '$(Nil)';
is-deeply Nil.item, Any, 'Nil.item';
is-deeply item(Nil), Any, 'item(Nil)';
sub nothing { Nil }
is-deeply nothing().item, Any, '.item of a call that gives Nil';
is-deeply (Nil, 1).map(*.item).List, (Any, 1), '.item in a map';
is-deeply (Nil, 1)».item, (Any, 1), 'a hyper .item';

my @a = $(Nil), 1;
is-deeply @a, [Any, 1], 'an array has no Nil from it';
@a.push(Nil.item);
is-deeply @a, [Any, 1, Any], 'nor from a push';
my %h = a => $(Nil);
is-deeply %h, %(a => Any), 'nor a hash';
my @b = (1, Nil).map(*.item);
@b .= unique;
is-deeply @b, [1, Any], 'nor an array changed in place';

my $x is default(Nil);
is-deeply $x.item, Nil, 'a variable with the default Nil';
is-deeply $($!), Nil, '$!';
is-deeply $($/), Nil, '$/';
