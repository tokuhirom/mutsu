use Test;

# A subscript in a string is read as one outside it: brackets nest, and slices,
# blocks and dimensions mean the same (#23101).

plan 15;

my @i = 1, 0;
my @a = <a b c>;
is "@a[@i[0]]", 'b', 'a subscript in a subscript';
is "@a.reverse()[@i[0]]", 'b', '... after a method call';
is "@a[@i[0], @i[1]]", 'b a', '... in a slice';
is "@a[ @i[0] ]x", 'bx', '... with spaces';
my $n = [1, 2, 0];
is "$n[$n[$n[0] - 1]]", '2', 'three deep, on a scalar';
my @m = [1, 2], [3, 4];
is "@m[1;0]", '3', 'two dimensions';
is "@m[1][0]", '3', 'two subscripts';
is "@a[{ $_ - 1 }]", 'c', 'a block';
is "@a[*-1] @a[0,]", 'c a', 'from the end, and a trailing comma';
my %h = a => { b => 3 }, '}' => 'y', ']' => 1;
is "%h{'a';'b'}", '3', 'two dimensions of a hash';
is "%h{'}'}", 'y', 'a closing brace in a key';
is "@a[%h{']'}]", 'b', 'a closing bracket in a key';
my %k = x => '}';
is "%h{%k<x>} %h{%k{'x'}}", 'y y', 'a hash in a hash';
is "@a[] %k{}", "a b c x\t}", 'zen slices';
is "@a[0]x[1]", 'ax[1]', 'text after a subscript';
