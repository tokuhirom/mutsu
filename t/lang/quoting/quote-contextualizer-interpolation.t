use Test;

# A list or hash contextualizer over a variable interpolates as `@name` and
# `%name` do: when a subscript or a call follows it.

plan 34;

my $list = [1, 2];
my $hash = { a => { b => 2 } };

is "@$list[]", '1 2', '@$list[]';
is "@$list[0]", '1', '@$list[0]';
is "@$list.join('-')", '1-2', '@$list.join(…)';
is "@$list.elems() of them", '2 of them', '@$list.elems()';
is "%$hash<a><b>", '2', '%$hash<a><b>';
is "%$hash<a>.keys()", 'b', '%$hash<a>.keys()';
is "%$hash.keys()", 'a', '%$hash.keys()';
is "%$hash{'a'}{'b'}", '2', "%\$hash\{'a'}\{'b'}";
is "@$list", '@1 2', 'without a subscript the sigil is text';
is "me@$list.elems", 'me@1 2.elems', 'as it is before a method without parentheses';

class Box {
    has $.pub = [1, 2];
    has $!priv = { k => 3 };
    has %.map = x => 4;
    method lists { "@$.pub[] @$!pub[1] @$.pub.join('+')" }
    method hash { "%$!priv<k>" }
    method quoted { q:h/%.map<x> %!map<x>/ }
}
is Box.new.lists, '1 2 2 1+2', 'over an attribute that holds a list';
is Box.new.hash, '3', 'over an attribute that holds a hash';

{
    my $*DYN = [5, 6];
    is "@$*DYN[] @$*DYN.elems()", '5 6 2', 'over a dynamic variable';
}
is ("@$_[0] @$_.elems()" given [7, 8]), '7 2', 'over the topic';
"ab" ~~ /(.)(.)/;
is "@$/[1]", 'b', 'over the match';

# Placeholders
sub positional { "$^a[0] @^b[] %^c<x>" }
is positional([1], [2, 3], { x => 4 }), '1 2 3 4', 'placeholder arrays and hashes';
sub named { "%:h<a> @:l[0]" }
is named(h => { a => 1 }, l => [2]), '1 2', 'named placeholders';
sub over { "@$^a[] %$^b<x>" }
is over([1, 2], { x => 3 }), '1 2 3', 'contextualizers over placeholders';

# The adverbs that interpolate one sigil
my %*ENVIRON = home => '/h';
is q:h/%*ENVIRON<home> $list/, '/h $list', 'q:h reads a dynamic hash';
is Q:h/%*ENVIRON<home>/, '/h', 'Q:h reads a dynamic hash';
is Box.new.quoted, '4 4', 'q:h reads an attribute';
is q:h/%hash $list/, '%hash $list', 'q:h keeps a bare name';

# An interpolating quote inside one that does not
my $v = 3;
is q/a\qq[$v]/, 'a3', '\qq[ ] in q/ /';
is q!a\qq[$v]b!, 'a3b', '\qq[ ] in q! !';
is q/a\q[$v]/, 'a$v', '\q[ ] in q/ /';
is Q:q/a\qq[$v]/, 'a3', '\qq[ ] in Q:q/ /';
is ‘a\qq[$v]’, 'a3', '\qq[ ] in curly quotes';
is q/a\/b\\c\d/, 'a/b\c\d', 'the escapes of q/ / stay';
is ‘a\’b\\c\d’, 'a’b\c\d', 'the same escapes in curly quotes';
is ‘a‘b’c’, 'a‘b’c', 'curly quotes nest';

is 'a\qq(x)', 'a\\qq(x)', 'a parenthesis right after backslash qq starts no quote';
is 'a\qq [x{1}]', 'ax1', 'whitespace before the delimiter';
is 'a\qw(x y)', 'a\\qw(x y)', 'a parenthesis right after backslash qw starts no quote';
is "a\q [$v] b", 'a$v b', 'whitespace before the delimiter of a backslash q';
