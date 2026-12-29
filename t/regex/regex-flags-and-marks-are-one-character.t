use Test;

# A flag is two regional indicators and one character; a letter keeps being a
# word character whatever marks follow it.

plan 21;

my $flags = "\x[1F1EF]\x[1F1F5]\x[1F1EB]\x[1F1F7]";
is $flags.chars, 2, 'two flags';
is $flags.comb(/./).elems, 2, '. matches a whole flag';
is ($flags ~~ /./).Str, "\x[1F1EF]\x[1F1F5]", 'the first flag';
is ($flags ~~ /.$/).Str, "\x[1F1EB]\x[1F1F7]", 'the last flag';
nok $flags ~~ /\x[1F1EF]/, 'half a flag does not match';
nok $flags ~~ /\x[1F1F5]\x[1F1EB]/, 'nor do halves of two flags';
is ("a$flags" ~~ /<?after a> ./).Str, "\x[1F1EF]\x[1F1F5]", 'a flag behind a lookbehind';
is $flags.subst(/./, 'x'), "x\x[1F1EB]\x[1F1F7]", 'a flag is replaced as a whole';

my $marked = "a\x[300]\x[301]\x[302]";
ok $marked ~~ /\w<|w>/, 'a word boundary behind marks';
is ($marked ~~ /«\w+»/).Str, $marked, 'word anchors around marks';
is ("$marked b" ~~ /\w+»/).Str, $marked, 'a right word anchor';
nok "{$marked}b" ~~ /^\w»/, 'no boundary between two letters';
is-deeply "$marked b".comb(/<.ident>/).elems, 2, 'identifiers with marks';

ok "\x[661]\x[662]" ~~ /^<:nv(1..9)>+$/, 'a range as the argument of :nv';
nok "\x[660]" ~~ /<:nv(1..9)>/, 'a number out of the range';

is $flags.fmt('%5s|'), "   $flags|", 'a width counts characters';
is $flags.fmt('%-5s|'), "$flags   |", 'also to the left';
is $flags.fmt('%.1s'), "\x[1F1EF]\x[1F1F5]", 'a precision counts characters';
is sprintf('%4s|', $marked), "   $marked|", 'a letter with marks is one';
is $marked.fmt('%.1s'), $marked, 'and is not cut';
is "x$marked".fmt('%.1s'), 'x', 'a precision of one';
