use Test;

# The elements of string ranges and string sequences, and what is computed from
# them (#23906).

plan 42;

is ("01" .. "20").join(','), '01,00,11,10,21,20', 'strings of one length step position by position';
is ("ab" .. "ba").join(','), 'ab,aa,bb,ba', 'each position in its own direction';
is ("aa" ..^ "ac").join(','), 'aa,ab,ac', 'the end of longer strings is reached whatever ^ says';
is ("a" ..^ "d").join(','), 'a,b,c', 'a one-character end is left out';
is ("a" ^.. "d").join(','), 'b,c,d', 'and so is a one-character start';
is ("9" .. "12").elems, 0, 'a start that sorts after the end is empty';
is ("a9" .. "b1").join(','), 'a9,a8,a7,a6,a5,a4,a3,a2,a1,b9,b8,b7,b6,b5,b4,b3,b2,b1', 'digits step down';
is ("x" .. "ab").elems, 0, 'x sorts after ab';
is ("a" .. 3).elems, 0, 'a text that sorts after a number';

is ("a" .. "e").reverse.join(','), 'e,d,c,b,a', 'reverse';
is ("aa" .. "ad").reverse.join(','), 'ad,ac,ab,aa', 'reverse of longer strings';
is ("a" .. "ba")[*-1], ("a" .. "ba").tail, 'the last element from the end';
throws-like { ("a" .. "c").rand }, Exception, message => /'did you mean .pick'/, 'rand of strings';

is ("aa" ...^ "ad").join(','), 'aa,ab,ac,ad', '...^ of longer strings reaches the end';
is ("a" ...^ "d").join(','), 'a,b,c', '...^ of single characters does not';
is ("aa", "ab" ...^ "ad").join(','), 'aa,ab,ac', 'nor with two seeds';
is ("ad" ...^ "aa").join(','), 'ad,ac,ab,aa', 'downwards';

is-deeply (<1> ... 5).map(+*).List, (1, 2, 3, 4, 5), 'an allomorph steps by its number';
is-deeply (<1> ... <3>).List, (<1>, 2, 3), 'only the first element keeps its text';
is-deeply (<1>, <3> ... <9>).List, (<1>, 3, 5, 7, 9), 'two allomorphs';
is-deeply (<1>, <2>, <4> ... <16>).List, (<1>, 2, 4, 8, 16), 'geometric';
is-deeply (<5> ... <1>).List, (<5>, 4, 3, 2, 1), 'downwards';
is-deeply (<1> ...^ <4>).List, (<1>, 2, 3), 'without the end';

my @a = ^10;
is-deeply @a["1" .. "3"], (1, 2, 3), 'an array slice by a string range';
is-deeply @a["1" .. "3", "5"], ((1, 2, 3), 5), 'nested in a list';
is-deeply (^10)["1" .. "3"], (1, 2, 3), 'a range slice';
is-deeply (^10)["1", "2"], (1, 2), 'a range slice by strings';
is-deeply (0, 1, 2, 3, 4)["1" .. "3"], (1, 2, 3), 'a list slice';
is-deeply Buf.new(1, 2, 3, 4)["1" .. "2"], (2, 3), 'a Buf slice';
is-deeply Buf.new(1, 2, 3)["1", "2"], (2, 3), 'a Buf slice by strings';
@a["1" .. "2"] = 7, 8;
is-deeply @a[^4], (0, 7, 8, 3), 'assigned through';
is-deeply @a["1" .. "2"]:delete, (7, 8), ':delete';
throws-like { @a["a", "b"].eager }, X::Str::Numeric, 'a string that is no number';
my %h = a => 1, b => 2, c => 3;
is-deeply %h{"a" .. "b"}:delete, (1, 2), 'a hash slice :delete';
is-deeply %h, {c => 3}, 'which deletes the keys';

is-deeply (1.5 .. 3) * 2, 3.0 .. 6, 'a scaled range keeps the type of its ends';
is (1.5 .. 3).sum, 4, 'the sum of a Rat range';
is-deeply (1.5 .. 3).sum, 4.0, 'is a Rat';
is-deeply (1.0 .. 3).sum, 6, 'but an Int from a whole number';
is-deeply (1 .. 3).sum, 6, 'of an Int range an Int';
is ("a" .. "zz").reverse.head(3).join(','), 'zz,zy,zx', 'reverse is lazy';
is ("1" .. "9").elems, 9, 'elems';
