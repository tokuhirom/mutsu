use v6.e.PREVIEW;
use Test;

# In 6.e each block has a `$/` of its own (#24984). It starts as the `$_` in
# force when that is a Match, else as the `$/` around the block, and a match
# inside leaves the outer one alone.

"abc" ~~ /(b)/;

if 1 { "xyz" ~~ /(x)/; is ~$0, 'x', 'an `if` block sees its own match' }
is ~$0, 'b', 'and leaves the one around it alone';
for 1 { "xyz" ~~ /(x)/ }
is ~$0, 'b', 'a `for` block does';
{ "xyz" ~~ /(x)/ }
is ~$0, 'b', 'a bare block does';
my $n = 0;
while $n++ < 1 { "xyz" ~~ /(x)/ }
is ~$0, 'b', 'a `while` block does';
repeat { "xyz" ~~ /(x)/ } while 0;
is ~$0, 'b', 'a `repeat` block does';
try { "xyz" ~~ /(x)/; die }
is ~$0, 'b', 'a `try` block left by an exception does';
given "xyz" { when /(x)/ { is ~$0, 'x', 'a `when` block sees the match of its condition' } }
is ~$0, 'b', 'and a `given` keeps it';
my &code = { "xyz" ~~ /(x)/; ~$0 };
is code(), 'x', 'a closure has its own';
is ~$0, 'b', 'and leaves the one around it alone';
is (1, 2).map({ "xyz" ~~ /(x)/; ~$0 }).join, 'xx', 'so does the block of a `map`';
is ~$0, 'b', 'which leaves the one around it alone';
is (gather { "xyz" ~~ /(x)/; take ~$0 }).join, 'x', 'a `gather` block has its own';
is ~$0, 'b', 'and leaves the one around it alone';
for 1, 2 { next if "xyz" ~~ /(x)/ }
is ~$0, 'b', '`next` ends it too';

if 1 { is ~$0, 'b', 'a block starts with the `$/` around it' }
"xyz" ~~ /(x)/ if 1;
is ~$0, 'x', 'a statement modifier opens no block';
"abc" ~~ /(b)/ for 1;
is ~$0, 'b', 'nor does a `for` modifier';

"abc".match(/(c)/);
is ~$0, 'b', '`.match` leaves the caller\'s `$/` alone';
"abc".subst(/(c)/, '');
is ~$0, 'b', '`.subst` does';
my $s = "abc";
$s.subst-mutate(/(c)/, '');
$s .= subst(/(a)/, '');
is "$s $0", 'b b', '`.subst-mutate` and `.= subst` do';
my $method = 'match';
"abc"."$method"(/(c)/);
is ~$0, 'b', 'also under a name computed at run time';
($s = "abc") ~~ s/(c)//;
is ~$0, 'c', '`s///` sets it';

"abc" ~~ /(b)/;
given "xyz".match(/(x)/) { is ~$0, 'x', 'a block whose topic is a Match starts with that' }
is "ab".match(/(\w)/, :g).map({ ~$0 }).join, 'ab', 'in a `map` too';
is (for "a=1,b=2".match(/$<k>=(\w) '=' $<v>=(\d)/, :g) { "$<k>$<v>" }).join, 'a1b2',
    'with named captures';
$_ = "xyz".match(/(x)/);
"abc" ~~ /(b)/;
if 1 { is ~$0, 'x', 'so does one that binds no `$_` itself' }
is ~$0, 'b', 'the outer `$/` stays';

done-testing;
