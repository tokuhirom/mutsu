use Test;

# A bare block as a positional subscript is called with the element count,
# which is its topic; a bracket written against its operand is a subscript.

plan 15;

my @a = <a b c>;
is @a[{ $_ - 1 }], 'c', 'the topic of the block is the element count';
is "@a[{ $_ - 1 }]", 'c', '... in a string too';
is-deeply @a[{ $_ - 1, $_ - 2 }], ('c', 'b'), '... for a list of positions';
is @a[{ my $n = $_; $n - 3 }], 'a', '... in a block with statements';
my &last = { $_ - 1 };
is @a[&last], 'c', '... for a block in a variable';
$_ = 1;
is @a[-> { $_ }], 'b', 'a pointy block without parameters keeps the outer topic';
is @a[{ 1 }], 'b', 'a constant block';
my $i = 2;
is @a[{ $i }], "c", "a block that answers a variable";
is @a[{ $^n - 1 }], 'c', 'a placeholder';

@a[{ $_ - 1 }]="z";
is-deeply @a, ['a', 'b', 'z'], 'a store through a block';
@a[{ $_ }]='new';
is @a.elems, 4, '... past the end';
@a[(1)]=5;
is @a[1], 5, 'a parenthesized index';
@a[do { 0 }]=6;
is @a[0], 6, 'a do block';
my $x = 1;
$x [+]= 2;
is $x, 3, 'a bracketed infix after a space';
my \i = 2;
@a[i]=7;
is @a[2], 7, 'a sigilless index';
