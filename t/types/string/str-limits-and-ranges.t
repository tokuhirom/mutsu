use Test;

# How the string methods read a limit, a range and a list among their
# arguments, and where a needle is found beside a "\r\n".
plan 64;

# `.subst("", ..., :g)`: between two graphemes only.
is "123".subst("", "-", :g), '1-2-3', 'an empty needle with :g stands between the characters';
is "a\r\nb".subst("", "-", :g), "a-\r\n-b", '... and does not cut a CRLF';
is "".subst("", "-", :g), '', '... nor finds anything in an empty text';
is "123".subst("", "-", :x(2)), '-1-23', 'with :x it starts before the first';
is "123".subst("", { '-' }, :g), '-1-2-3-', '... and with a block';
{
    my $s = "123";
    $s.subst-mutate("", "-", :g);
    is $s, '-1-2-3-', '... and in .subst-mutate';
}

# The splitters of a range or a Seq.
is-deeply 12345.split(2..3).List, ("1", "", "45"), '.split by the elements of a Range';
is-deeply "a1b2".split(1..2, :v).List, ("a", "1", "b", "2", ""), '... with :v';
is-deeply "xaybzc".split("a".."c").List, ("x", "y", "z", ""), '... of strings';
is-deeply 12345.split(2^..^5).List, ("12", "", "5"), '... without its ends';
is-deeply 12345.split((2, 3).Seq).List, ("1", "", "45"), '... by those of a Seq';
is-deeply 12345.split((1, 2).map(* + 1)).List, ("1", "", "45"), '... of a mapped list';
is-deeply 12345.split(2..3, 2).List, ("1", "345"), '... with a limit';
is-deeply split(2..3, 12345).List, ("1", "", "45"), 'the function does the same';
is-deeply 12345.split([]).List, (), 'no splitter gives no piece';
is-deeply "a\r\nb".split("").List, ("", "a", "\r\n", "b", ""), '.split("") keeps a CRLF';
is-deeply "a\r\nb".split("", 3).List, ("", "a", "\r\nb"), '... with a limit too';

# A needle is found at whole graphemes.
is "a\nb\r\nc\n".comb("\n").elems, 2, '.comb("\n") finds none in a CRLF';
is "b\x[301]\x[302]b".comb("b").elems, 1, '... and no letter below a mark';
is "a\r\nb".comb("\r\n").elems, 1, '... but a CRLF itself';
is "日本日".comb("日").elems, 2, '... and characters of several bytes';

# The limit of .comb.
is-deeply "abab".comb("a", -1).List, ("a", "a"), 'a negative limit does not end a needle';
is-deeply "abab".comb("a", 0).List, (), '... 0 does';
is-deeply "abab".comb(/a/, -1).List, (), '... and a negative one ends a regex';
is-deeply "abab".comb(2, -1).List, (), '... or a size';
is-deeply "abab".comb("a", "1").List, ("a",), 'a limit in a string';
is-deeply "abab".comb("a", *).List, ("a", "a"), '... and * is no limit';
is-deeply "abab".comb(/a/, *).List, ("a", "a"), '... with a regex';
is-deeply "abab".comb(3, *).List, ("aba", "b"), '... with a size';
is-deeply "a b".words("").List, (), 'an empty limit of .words is 0';

# A range beside a length is a count.
is "abcdef".substr(1..3), 'bcd', '.substr of a range';
is "abcdef".substr(1..3, 2), 'de', '... beside a length starts at its count';
is "abcdef".substr(^2, 1), 'c', '... another';
is "abcdef".substr("b".."d", 1), 'd', '... of strings';
is "abcdef".substr(1..3, *-1), 'de', '... beside a computed length';
is "abcdef".substr(1..3, *), 'bcd', '... but not beside a Whatever';
is "abcdef".substr(1..3, Inf), 'bcd', '... or Inf';
is substr("abcdef", 1..3, 2), 'de', '... in the function';
dies-ok { "abcdef".substr(2..*, 1).Str }, '... an endless one has no count';
{
    my $s = "abcdef";
    $s.substr-rw(1..3, 2) = 'X';
    is $s, 'abcXf', '... in .substr-rw';
}
is "abcdef".substr({ "2" }), 'cdef', 'the answer of a block is read as a number';
is "abcdef".substr(1, { "2" }), 'bc', '... as a length too';
fails-like { "abcdef".substr(1, { -1 }) }, X::OutOfRange, '... a negative length is refused';

# .lines and .words leave code to .head, which calls it with 0.
is-deeply "a\nb\nc\n".lines(*-2).List, ("a",), '.lines(*-2) leaves out the last two';
is-deeply "a\nb\nc\n".lines({ 2 }).List, ("a", "b", "c"), '... a positive answer leaves out none';
is-deeply "a\nb".lines(*-1, :!chomp).List, ("a\n",), '... with :!chomp';
is-deeply "a b c".words(*-2).List, ("a",), '.words(*-2)';
is-deeply "a b c".words(*-5).List, (), '... more than there are';
is-deeply 123.words(*-1).List, (), '... on an Int';
is-deeply lines("a\nb\nc\n", *-2).List, ("a",), 'the function lines';
is-deeply words("a b c", { -1 }).List, ("a", "b"), 'the function words';

# A limit that is no number.
dies-ok { "a b".words("x").elems }, '.words refuses a limit that is no number';
dies-ok { "a\nb".lines("x").elems }, '.lines';
dies-ok { "abc".split("b", "x").elems }, '.split';
dies-ok { "abc".comb("b", "x").elems }, '.comb';
dies-ok { "abc".comb(/b/, "x").elems }, '.comb with a regex';
throws-like { "abc".split("b", { 2 }).elems }, X::Multi::NoMatch, '.split does not call code';
throws-like { "abc".comb("b", { 1 }).elems }, X::Multi::NoMatch, '... nor does .comb';

# A regex is no text.
throws-like { "abc".indices(/b/) }, X::Multi::NoMatch, '.indices refuses a regex';
throws-like { "abc".starts-with(/a/) }, X::Multi::NoMatch, '.starts-with';
throws-like { "abc".ends-with(/c/) }, X::Multi::NoMatch, '.ends-with';
throws-like { "abc".starts-with(/a/, :i) }, X::Multi::NoMatch, '... with an adverb';
is "abc".contains(/b/), True, '.contains takes one';
is "abc".starts-with("a"), True, 'a text is what they take';
