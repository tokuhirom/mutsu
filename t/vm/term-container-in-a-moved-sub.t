use Test;

# A `constant` gives the unit a BEGIN prologue, which registers the subs ahead
# of every statement. A sub still reads and writes the term of its own scope,
# whatever the term is bound to.

plan 25;

constant c = 1;

my \arr = [1, 2];
sub arr-read { arr }
sub arr-step { arr[0]++; --arr[1]; arr[0] max= 7 }
sub arr-store { arr[2] = 9; arr.push(10) }
sub arr-loop { my @seen; @seen.push($_) for arr; @seen.join('|') }
sub arr-loop-step { $_++ for arr }
sub arr-alias { my \inner = arr; inner[0] = 0 }
sub arr-assign { arr = 5, 6 }
sub arr-var { arr.VAR.^name }

{
    my \arr = 'inner';
    is arr-read(), [1, 2], 'the array of the scope around the sub';
}
arr-step;
is arr, [7, 1], 'elements are stepped in place';
arr-store;
is arr, [7, 1, 9, 10], 'elements are stored';
is arr-loop(), '7|1|9|10', '`for` iterates the array';
arr-loop-step;
is arr, [8, 2, 10, 11], '`for` binds its elements';
arr-alias;
is arr, [0, 2, 10, 11], 'a term bound to the term is the same array';
arr-assign;
is arr, [5, 6], 'assignment goes into the array';
is arr-var(), 'Array', 'no Scalar is around it';

my \table = { a => 1 };
sub table-step { table<a>++; table<b> = 2; table<z>:delete }
sub table-loop { my $n = 0; $n++ for table; $n }
table-step;
is-deeply table, { a => 2, b => 2 }, 'a hash is changed in place';
is table-loop(), 2, '`for` iterates the hash';

my \items = (1, 2, 3);
sub items-loop { my $n = 0; $n++ for items; $n }
is items-loop(), 3, '`for` iterates a List';

my \cell = $ = 4;
sub cell-step { cell++ }
sub cell-store { cell = 9 }
sub cell-add { cell += 2 }
sub cell-loop { $_++ for cell }
sub cell-bind { my $r := cell; $r = 20 }
sub cell-alias { my \r = cell; r = 30 }
sub cell-raw($x is rw) { $x = 40 }
sub cell-pass { cell-raw(cell) }
cell-step;  is cell, 5,  '`++` on an anonymous container';
cell-store; is cell, 9,  '`=` on it';
cell-add;   is cell, 11, '`+=` on it';
cell-loop;  is cell, 12, '`for` binds it';
cell-bind;  is cell, 20, 'a variable bound to it writes it';
cell-alias; is cell, 30, 'a term bound to it writes it';
cell-pass;  is cell, 40, 'an `is rw` parameter writes it';

my $source = 4;
my \alias = $source;
sub alias-step { alias++ }
alias-step;
is $source, 5, 'the variable behind the term is stepped';

# The same through a variable that is bound after the sub is declared.
my $late;
sub late-step { $late[0]++; $late[1]-- }
$late := [1, 2];
late-step;
is $late, [2, 1], 'elements of an array bound later';

my $hash;
sub hash-step { $hash<a>++; ++$hash<b> }
$hash := { a => 1 };
hash-step;
is-deeply $hash, { a => 2, b => 1 }, 'elements of a hash bound later';

my $anon;
sub anon-step { $anon++ }
sub anon-store { $anon = 9 }
$anon := $ = 4;
anon-step;
is $anon, 5, 'an anonymous container bound later is stepped';
anon-store;
is $anon, 9, 'and assigned';

my $n = 4;
my \term = $n;
sub term-bind { my $r := term; $r = 3 }
my &term-block = { my $r := term; $r = 2 };
term-bind;
is $n, 3, '`:=` to a term of the scope around a sub';
term-block();
is $n, 2, 'and in a block';
