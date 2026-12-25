use Test;

# The core routines with a `+values` parameter take their arguments by one
# rule (ADR-23782): a lone list is the values, a lone list in a `$` container is
# one value, and several arguments are one value each.

plan 28;

my $l = (3, 1, 2);
my $h = { a => 1 };

is-deeply unique($l).List, ($l,), 'unique: a List in a variable is one value';
is head(2, $l).elems, 1, 'head: the same after the count';
is tail(2, $l).elems, 1, 'tail';
is produce({ $^a ~ $^b }, $l).elems, 1, 'produce';
is cache($l).elems, 1, 'cache';
is unique($h).elems, 1, 'unique: a Hash in a variable is one value';
is classify({ .elems }, $l).keys, '3', 'classify';

# Several arguments: each is a value, and only a Slip gives its own.
is head(1, (3, 1, 2), 9).head.elems, 3, 'head of several arguments';
is head(4, slip(3, 1, 2), 9).List, (3, 1, 2, 9), 'a Slip among them gives its elements';
is reverse((3, 1, 2), 9).elems, 2, 'reverse of several arguments';
is slip((3, 1, 2), 9).elems, 2, 'slip of several arguments';
is cache((3, 1, 2), 9).elems, 2, 'cache of several arguments';

# A Seq is the values in a `$` container too, and it is read once.
{
    my $s = (3, 1, 2).map({ $_ });
    is unique($s).List, (3, 1, 2), 'unique of a Seq in a variable';
    throws-like { unique($s).elems }, X::Seq::Consumed, 'which it consumes';
}
{
    my $s = (3, 1, 2).map({ $_ });
    is max($s), 3, 'max of a Seq in a variable';
}
{
    my $s = (3, 1, 2).map({ $_ });
}
is unique((3, 1, 2).map({ $_ }), 9).elems, 2, 'a Seq among several arguments is one value';
is slip((3, 1, 2).map({ $_ }), 9)[0].List, (3, 1, 2), 'and keeps its elements';

# Binding reads nothing.
{
    my $pulled = 0;
    my \endless = (1..*).map({ $pulled++; $_ });
    is head(2, endless).List, (1, 2), 'head of an endless list';
    ok $pulled < 100, 'which reads no more than it needs';
}
{
    my $endless = (1..*).map({ $_ });
    is head(2, $endless).List, (1, 2), 'head of an endless Seq in a variable';
}
{
    my $endless = (1..*).map({ $_ });
}

# A named parameter is no value, any other pair is one.
is unique(<a A b>, :as(&lc)).List, <a b>, 'unique with :as after the list';
is unique(:as(&lc), <a A b>).List, <a b>, 'unique with :as before the list';
is max($l, :by({ .elems })), $l, 'max with :by of one value';
my %into;
classify({ $_ %% 2 ?? 'even' !! 'odd' }, 1, 2, 3, :%into);
is %into<odd>.List, (1, 3), 'classify of several arguments fills :into';
my %more;
classify({ $_ %% 2 ?? 'even' !! 'odd' }, :into(%more), (1, 2, 3));
is %more<even>.List, (2,), ':into before the list';

# The candidates that see through the container.
is reverse($l).List, (2, 1, 3), 'reverse of a List in a variable';
is any($l).raku, 'any(3, 1, 2)', 'any of a List in a variable';
is max(1..3), 3, 'max of a Range';
