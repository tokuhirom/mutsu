use Test;

# The initializer of a variable declared as a Blob or a parameterized Buf.

plan 19;

my @a is blob8 = 1, 2;
is-deeply @a.List, (1, 2), 'is blob8 takes its initializer';
isa-ok @a, Blob, 'and is a Blob';
throws-like { @a = 3, 4 }, X::Assignment::RO, 'a second assignment is refused';
is-deeply @a.List, (1, 2), 'and changes nothing';

my @r is blob8 = ^3;
is-deeply @r.List, (0, 1, 2), 'from a Range';
my @w is blob16 = 1, 300;
is-deeply @w.List, (1, 300), 'is blob16';
my @e is blob8;
is @e.elems, 0, 'without an initializer';

sub f($n) { my @l is blob8 = $n, 5; @l }
is-deeply (f(1).List, f(2).List), ((1, 5), (2, 5)), 'in a routine';
my @seen;
for 1, 2 { my @l is blob8 = $_, 5; @seen.push: @l.List }
is-deeply @seen.List, ((1, 5), (2, 5)), 'in a loop';

my @b is Buf[int16] = 1, 2;
is @b.WHAT.^name, 'Buf[int16]', 'is Buf[int16]';
is-deeply @b.List, (1, 2), 'with its elements';
@b[0] = 7;
is-deeply @b.List, (7, 2), 'which can be written';
my @c is Blob[int16] = 1, 2;
is @c.WHAT.^name, 'Blob[int16]', 'is Blob[int16]';
is-deeply @c.List, (1, 2), 'with its elements';

my @d is buf8 = 1, 2;
@d = 3, 4, 5;
is-deeply @d.List, (3, 4, 5), 'a buf8 is assigned again';
my @l is List = 1, 2;
is-deeply @l, (1, 2), 'is List as before';
{
    my @captured is buf8 = 1, 2;
    my &store = { @captured = 3, 4 };
    isa-ok @captured, Buf, 'a captured buffer variable is a Buf';
    store;
    is-deeply @captured.List, (3, 4), 'which a closure assigns to';
    isa-ok @captured, Buf, 'and it stays one';
}
