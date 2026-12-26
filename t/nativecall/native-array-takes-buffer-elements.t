use v6;
use Test;

# A native array assigned a Buf or a Blob takes its elements; an Array holds
# the buffer as one element.

plan 12;

my $buf = Buf.new(1, 2, 3);

my uint8 @a = $buf;
is-deeply @a.List, (1, 2, 3), 'declaration';
@a = Blob.new(4, 5);
is-deeply @a.List, (4, 5), 'assignment';
{
    my uint8 @captured;
    my &store = { @captured = $buf };
    store();
    is-deeply @captured.List, (1, 2, 3), 'assignment in a closure';
}
my @boxed = $buf;
is @boxed.elems, 1, 'an Array holds the buffer';

my class A {
    has uint8 @.u;
    has uint8 @!p;
    method fill($b) { @!p = $b; @!p.List }
}
is-deeply A.new(u => $buf).u.List, (1, 2, 3), 'attribute from .new';
is-deeply A.new.fill($buf), (1, 2, 3), 'private attribute';

my uint8 @s = 9, 9, 9;
@s[0, 1] = $buf;
is-deeply @s.List, (1, 2, 9), 'slice assignment';

my uint8 @front = 7;
@front.unshift: $buf;
is-deeply @front.List, (1, 2, 3, 7), 'unshift';

sub typed(uint8 @x) { @x.elems }
is typed("abc".encode), 3, 'a Blob passes as uint8 @x';
ok Buf.new(1) ~~ Positional[uint8], 'a Buf does Positional[uint8]';
nok Buf.new(1) ~~ Positional[Str], 'and not Positional[Str]';
my uint8 @d = do if True { Buf.new(5, 6) };
is-deeply @d.List, (5, 6), 'the value of a block';
