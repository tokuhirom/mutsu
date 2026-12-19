use Test;

plan 4;

# A closure over a loop-local `:=` bind to an element keeps the element's
# container, so it reads a later store into the element (#22828).
my @src = 10, 20, 30;
my @c;
for ^3 -> $i { my $x := @src[$i]; @c.push({ $x }) }
@src[0] = 11;
is @c.map({ $_() }).join(','), '11,20,30', 'closure reads the later element store';

my %h = a => 1, b => 2;
my @d;
for <a b> -> $k { my $v := %h{$k}; @d.push({ $v }) }
%h<b> = 22;
is @d.map({ $_() }).join(','), '1,22', 'same for a hash element';

# A bind to the loop parameter still captures each iteration's value.
my @e;
for ^3 -> $i { my $y := $i; @e.push({ $y }) }
is @e.map({ $_() }).join(','), '0,1,2', 'bind to the loop parameter freezes per iteration';

my @f;
for ^3 -> $i { my $z = $i * 2; my $w := $z; @f.push({ $w }) }
is @f.map({ $_() }).join(','), '0,2,4', 'bind to a loop-local variable stays per iteration';
