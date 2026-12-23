use Test;

# `minmax`, `[minmax]`, `&minmax` and `.minmax` fold the same way (#23219).
plan 41;

sub message(&code) { try { code().sink }; $!.?message // 'lived' }

{ my $y; $y minmax= 4; is $y.raku, '4..-Inf', 'minmax= on an undefined variable moves one end' }
{ my $y; $y minmax= 4; $y minmax= 7; is $y.raku, '4..7', 'the next one moves the other' }
{ my $y; $y minmax= 4; $y minmax= 2; is $y.raku, '2..-Inf', 'or the same' }
{ my $y = 3; $y minmax= 4; is $y.raku, '3..4', 'minmax= on a number' }
{ my $y; $y minmax= (3, 5); is $y.raku, '3..5', 'minmax= with a list' }
{ my %h; %h<a> minmax= 3; is %h<a>.raku, '3..-Inf', 'minmax= on a missing element' }

is (Any minmax 4).raku, '4..4', 'an undefined left operand takes no part';
is (4 minmax Any).raku, '4..4', 'nor does a right one';
is ((Inf..-Inf) minmax 4).raku, '4..-Inf', 'the empty range on the left';
is (4 minmax (Inf..-Inf)).raku, '4..4', 'the empty range on the right';
is ([minmax] 4).raku, '4..4', '[minmax] of one';
is ([minmax]()).raku, 'Inf..-Inf', '[minmax] of none';
is (Any,).minmax.raku, 'Inf..-Inf', '.minmax of undefined values';
is ((), 4).minmax.raku, '4..-Inf', 'an empty list first';
is (4, ()).minmax.raku, '4..4', 'an empty list last';
is ((1, 2), 0, (5,)).minmax.raku, '0..5', 'nested lists';

is ((1..^5) minmax 2).raku, '1..^5', 'an excluded end is kept';
is ((1..^5) minmax 7).raku, '1..^7', 'and stays excluded when a number moves it';
is ((1^..^5) minmax 0).raku, '0^..^5', 'the same for the start';
is ((1..^5),).minmax.raku, '1..^5', '.minmax of a range element';
is (9, (1..^5)).minmax.raku, '1..9', 'a range that moves one end';

is ((1, 2) minmax "3").raku, '1..3', 'a numeric string after a number';
is (1, "3").minmax.raku, '1..3', 'the same through the method';
is minmax(1, "3").raku, '1..3', 'the same through the routine';
is ("1" minmax 2).raku, '"1"..2', 'a string first stays one';
is ("a" minmax "b").raku, '"a".."b"', 'two strings';
is (("a", "b") minmax "c").raku, '"a".."c"', 'a list of strings';
like message({ (1, "b") minmax 2 }), /^ 'Cannot convert string to number'/, 'a number and a word';
like message({ (1, "b").minmax }), /^ 'Cannot convert string to number'/, 'through the method';
like message({ minmax(1, "b") }), /^ 'Cannot convert string to number'/, 'through the routine';
is message({ 1i minmax 2 }), 'Complex objects are not valid endpoints for Ranges', 'a Complex';

is (3, 1, "2").minmax(-*).raku, '3..1', '.minmax with a mapper';
is (1..^5).minmax.raku, '(1, 4)', 'a Range answers its Int bounds';
is ([\minmax] 3, 1, 4).raku, '(3..3, 1..3, 1..4).Seq', 'the triangle form';

# --- an endpoint is the value itself
is <1>.minmax.raku, 'IntStr.new(1, "1")..IntStr.new(1, "1")', 'an allomorph';
is (<1>, 2).minmax.raku, 'IntStr.new(1, "1")..2', 'an allomorph and an Int';

# --- min and max of nothing
is min(), Inf, 'min()';
is max(), -Inf, 'max()';
is min(:by(*.abs)), Inf, 'min() with a mapper';
is min(%()), Inf, 'min of an empty Hash';
is max(%()), -Inf, 'max of an empty Hash';
