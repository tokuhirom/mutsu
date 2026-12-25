use Test;

# A block without a signature takes at most one positional argument, whether
# its body reads `$_` or not (#24111).

plan 13;

my $two = /'expected 0 or 1 arguments but got 2'/;

my &constant = { 42 };
is constant(), 42, 'no argument';
is constant(1), 42, 'one argument';
throws-like { constant(1, 2) }, Exception, message => $two, 'two arguments';
throws-like { constant(1, 2, 3) }, Exception,
    message => /'expected 0 or 1 arguments but got 3'/, 'three arguments';
throws-like { constant(|(1, 2)) }, Exception, message => $two, 'a flattened list';

my &topic = { $_ };
is topic(7), 7, 'a block that reads $_';
throws-like { topic(1, 2) }, Exception, message => $two, 'and gets two';

my %table = a => { 42 };
throws-like { %table<a>(1, 2) }, Exception, message => $two, 'a block in a hash';
throws-like { (1, 2, 3).reduce({ 7 }) }, Exception, message => $two, 'reduce';

my &all = { @_.elems };
is all(1, 2, 3), 3, 'a block that reads @_ takes them all';
my &none = -> { 42 };
throws-like { none(1, 2) }, Exception,
    message => /'expected 0 arguments but got 2'/, 'an empty written signature takes none';

is (1 .. 4).map({ 42 }).elems, 4, 'map passes one';
is-deeply (3, 1, 2).sort({ 0 }).List, (3, 1, 2), 'sort passes one';
