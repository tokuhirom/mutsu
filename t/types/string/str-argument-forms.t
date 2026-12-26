use Test;

# Arguments of string methods: positions in graphemes, limits that are code,
# lists of splitters, a name passed twice, a regex where none is taken.

plan 69;

my $crlf = "a\r\nbab";

# `\r\n` is one character, so `b` is at 2 and the second `a` at 3.
is $crlf.match(/\w/, :p(2)).Str, 'b', '.match with :p counts graphemes';
is $crlf.match(/\w/, :c(2)).from, 2, '.match with :c counts graphemes';
is $crlf.match(/a/, :g, :c(2)).elems, 1, '.match with :g and :c';
nok $crlf.match(/\w/, :p(1)), '.match with :p inside the line break finds no letter';
nok $crlf.match(/<?>/, :p(9)), '.match with :p past the end';
is "e\x[301]\x[302]xy".match(/\w/, :p(1)).Str, 'x', 'a letter with two marks is one position';
is $crlf.subst(/\w/, 'X', :p(2)), "a\r\nXab", '.subst with :p';
is $crlf.subst(/\w/, 'X', :c(3)), "a\r\nbXb", '.subst with :c';
is $crlf.subst('b', 'X', :p(2)), "a\r\nXab", '.subst of a string with :p';
is $crlf.subst('b', 'X', :c(3)), "a\r\nbaX", '.subst of a string with :c';
{
    my $s = $crlf;
    ok $s ~~ s:p(2)/b/X/, 's/// with :p matches';
    is $s, "a\r\nXab", 's/// with :p';
    $s = $crlf;
    $s ~~ s:g:c(3)/\w/X/;
    is $s, "a\r\nbXX", 's/// with :g and :c';
    is (S:p(2)/\w/X/ given $crlf), "a\r\nXab", 'S/// with :p';
}
{
    my $s = 'abab';
    nok $s ~~ s:p(9)/a/X/, 's/// with :p past the end does not match';
    is $s, 'abab', 'and leaves the text alone';
}

is 'abcabc'.subst('bc', 'X', :g, :p(1)), 'aXaX', ':p anchors the first of several string matches';
is 'abcabc'.subst('bc', 'X', :g, :p(2)), 'abcabc', 'nothing at the position is no match at all';
is 'abcabc'.subst('bc', 'X', :p(1)), 'aXabc', ':p alone replaces one';
is 'abcabc'.subst(/a/, 'X', :nth(1), :nth(2)), 'abcXbc', 'of a name passed twice the last counts';
is 'ababab'.subst(/a/, 'X', :x(1), :x(2)), 'XbXbab', 'the same with :x';

# A limit that is code gets the parts at hand.
is-deeply 'a b c'.words(* - 1), <a b>.Seq, '.words(* - 1)';
is-deeply 'a b c'.words({ $_ - 2 }), ('a',).Seq, '.words with a block';
is-deeply "a\nb\nc".lines(* - 1), <a b>.Seq, '.lines(* - 1)';
is-deeply "a\nb".lines(* - 1, :!chomp), ("a\n",).Seq, '.lines(* - 1, :!chomp)';
is-deeply words('a b c', * - 1), <a b>.Seq, 'words($text, * - 1)';
is-deeply 'a b c'.words(2), <a b>.Seq, '.words(2)';
is-deeply 'a b c'.words(*), <a b c>.Seq, '.words(*)';
is-deeply "a\nb\nc".lines(2), <a b>.Seq, '.lines(2)';

# A list of splitters reports the text of each separator.
is-deeply 'abc'.split((/b/, /c/), :v), ('a', 'b', '', 'c', '').Seq, 'two regexes with :v';
is-deeply 'abc'.split(('b', /c/), :p), ('a', 0 => 'b', '', 1 => 'c', '').Seq, 'a string and a regex with :p';
is-deeply 'abc'.split((/b/,), :kv), ('a', 0, 'b', 'c').Seq, 'one regex in a list with :kv';
isa-ok 'abc'.split(/b/, :v)[1], Match, 'a regex on its own reports its Match';

# With nothing to cut, a split by a string with a limit is a List.
is-deeply 'abc'.split('b', 1), ('abc',), '.split($string, 1)';
is-deeply split('b', 'abc', 1), ('abc',), 'split($string, $text, 1)';
is-deeply ''.split('b', 1, :skip-empty), ('',), 'the adverbs are not read';
is-deeply ''.split('b', *), ('',), 'an empty text with a limit';
is-deeply ''.split('', 2), (), 'an empty text and an empty separator';
is-deeply 'abc'.split(/b/, 1), ('abc',).Seq, 'a regex answers a Seq';
is-deeply 'abc'.split('b', 0), ().Seq, 'a limit of 0 answers a Seq';

throws-like { 'abc'.starts-with(/a/) }, X::Multi::NoMatch, '.starts-with takes no regex';
throws-like { 'abc'.ends-with(/c/) }, X::Multi::NoMatch, '.ends-with takes no regex';
throws-like { 'abc'.indices(/a/) }, X::Multi::NoMatch, '.indices takes no regex';
throws-like { 'abc'.match(/a/, 9) }, X::Multi::NoMatch, '.match takes one positional';
ok (quietly 'abc'.substr-eq(/b/)), 'a regex is the empty string to .substr-eq';

# An empty match stands between characters, never inside one.
is-deeply "\r\nx".split(''), ('', "\r\n", 'x', '').Seq, 'a split by the empty string keeps a line break whole';
is-deeply "\r\nx".split('', 2), ('', "\r\nx").Seq, 'with a limit';
is-deeply "\r\nx".split(/<?>/), ('', "\r\n", 'x', '').Seq, 'a split by an empty match';
is "e\x[301]\x[302]x".split('').elems, 4, 'a letter with two marks is kept whole';
is-deeply "\r\nx".match(/<?>/, :g).map(*.from).List, (0, 1, 2), 'empty matches with :g';
is-deeply "\r\nx".match(/a*/, :ov).map(*.from).List, (0, 1, 2), 'empty matches with :ov';
is "\r\nx".comb(/<?>/).elems, 3, 'empty matches of .comb';
is "\r\nx".subst(/<?>/, '-', :g), "-\r\n-x-", 'empty matches of .subst';
{
    my $s = "\r\nx";
    $s ~~ s:g/<?>/-/;
    is $s, "-\r\n-x-", 'empty matches of s:g///';
}

# .trans with a regex among the keys
is 'a-b_c'.trans([/a/, /b/] => ['1', { $_ x 2 }]), '1-bb_c', 'two regexes, a string and code';
is 'a-bb'.trans(['a', /b+/] => [{ "<$_>" }, '2']), '<a>-2', 'a string and a regex, code and a string';
is 'abcd'.trans([/a/, 'bc'] => ['1', { "[$_]" }]), '1[bc]d', 'code for a longer string';
is 'abcd'.trans([/a/, /b/, /d/] => ['1', '2']), '12c2', 'the last replacement serves the rest';
is 'abcd'.trans([/a/, 'b', 'd'] => [{ 1 }, '2']), '12c2', 'the same with code in the list';
is 'abcd'.trans([/a/, 'b', 'd'] => ['1', '2'], :delete), '12c', 'with :delete the rest goes away';
is 'abcd'.trans([/a/, 'b', 'd'] => ['1', { 2 }], :delete), '12c', 'the same with code in the list';
is 'abcd'.trans([/a/, 'b'] => 'xy'), 'xyxycd', 'one string replaces every key';
is 'abcd'.trans([/a/, /b/, /d/] => 'xy', :delete), 'xyc', 'with :delete it is paired off by character';
is 'abcd'.trans([/a/, 'b'] => ['1', 'xy']), '1xycd', 'a one-character key takes a longer replacement';
is 'abcd'.trans([/a/, /d/] => { "[$_]" }), '[a]bc[d]', 'code alone serves every regex';
is 'abcd'.trans(['a', 'b'] => { "[$_]" }), '[a][b]cd', 'and every string';
is 'abcd'.trans([/a/, /b/] => []), 'cd', 'an empty list removes them';

# A mixed list of splitters goes on past an empty match.
is-deeply 'abc'.split((/x*/, 'b'), 2), ('', 'abc').Seq, 'an empty match in a list, with a limit';
is-deeply "\r\nab".split(('', 'b')), ("\r\na", '').Seq, 'an empty string in a list does not split';
