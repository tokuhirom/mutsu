use Test;

# The word logicals are looser than the comma, so the lists around them are
# their operands.

plan 28;

is-deeply (1, 2 and 3), 3, 'and takes the list before it';
is-deeply (1, 2 and 3, 4), (3, 4), 'and takes the list after it';
is-deeply (1, 2 or 3, 4), (1, 2), 'or gives the list before it';
is-deeply (0, 0 or 3), (0, 0), 'a list of false values is true';
is-deeply (0 or 3, 4), (3, 4), 'or gives the list after it';
is-deeply (1, 2 xor 0), (1, 2), 'xor';
is-deeply (1, 0 ^^ 3), (1, 3), 'the tight ^^ stays inside its element';
is-deeply (1, 2 && 3), (1, 3), 'the tight && stays inside its element';
is-deeply (Any, 1 orelse 5, 6), (Any, 1), 'orelse';
is-deeply (0, Any andthen 5, 6), (5, 6), 'andthen';
is-deeply (0, 0 or 5, 6 and 7, 8), (0, 0), 'and is tighter than or';
is-deeply (0 or 5, 6 and 7, 8), (7, 8), 'and is tighter than or, on its right';
is-deeply (0 and 1, 2 or 3, 4), (3, 4), 'and is tighter than or, on its left';
is-deeply (1, (2 and 3)), (1, 3), 'parentheses keep it in its element';

is-deeply (1, 2 and 3,), (3,), 'a comma at the end makes the last operand a list';
is-deeply (0 and 2,), 0, '... and not the whole expression';

is-deeply (1, 2 and 3 ... 5), (3, 4, 5).Seq, 'a sequence is an operand';
is-deeply (1, 2 and 3, 5 ... 9), (3, 5, 7, 9).Seq, 'a sequence takes only the seeds of its operand';
is-deeply (1, 2 ... 4 and 7, 8), (7, 8), 'a word logical ends a sequence';

is-deeply [1, 2 and 3, 4], [3, 4], 'an array composer';
my @a = 0 .. 9;
is-deeply @a[0, 1 and 1], 1, 'a subscript';
is-deeply @a[0, 1 and 1, 2], (1, 2), 'a subscript with a list on the right';
is-deeply @a[0 and 0, 1 or 2, 4 ... 8], (2, 4, 6, 8), 'a subscript with a sequence';
my %h = a => 1, b => 2;
is-deeply %h{'a' and 'b', 'a'}, (2, 1), 'a hash subscript';

is-deeply (1, 2 and 3 X 4, 5), ((3, 4), (3, 5)).Seq, 'a list infix is an operand';
is-deeply EVAL('(1, 2 xor 0)'.AST), (1, 2), 'xor keeps its place through .AST';

my @y = do for 1, 2 and 3, 4 { $_ };
is-deeply @y, [3, 4], 'the list of a for loop';
my @z = (1, 2 and 3 if 1);
is-deeply @z, [3], 'under a statement modifier';
