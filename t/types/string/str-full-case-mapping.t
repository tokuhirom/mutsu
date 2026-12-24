use Test;

# #23511: case mappings of more than one character, wordcase, .raku of a Uni.

plan 35;

is-deeply "\x[587]".tc.ords.List, (0x535, 0x582), 'ech yiwn: only the first letter is capital in .tc';
is-deeply "\x[587]".uc.ords.List, (0x535, 0x552), '... both are in .uc';
is-deeply "\x[FB13]".tc.ords.List, (0x544, 0x576), 'men now likewise';
is-deeply "\x[1F80]".uc.ords.List, (0x1F08, 0x399), 'an iota subscript is a letter in .uc';
is-deeply "\x[1F88]".uc.ords.List, (0x1F08, 0x399), '... also of a titlecase letter';
is-deeply "\x[1F80]".tc.ords.List, (0x1F88,), '... but not in .tc';
is-deeply "\x[1FB3]".uc.ords.List, (0x391, 0x399), 'alpha with iota';
is-deeply "\x[1FB7]".uc.ords.List, (0x391, 0x342, 0x399), 'alpha with perispomeni and iota';
is-deeply "\x[1FFC]a".uc.ords.List, (0x3A9, 0x399, 0x41), 'in a longer string';
is-deeply "a\x[345]b".uc.ords.List, (0x41, 0x345, 0x42), 'a subscript that composes with nothing stays a mark';
is-deeply "\x[345]".uc.ords.List, (0x399,), '... unless it stands alone';
is "ﬁß".uc, "FISS", 'ligature and sharp s';

is "_U4O".wordcase, "_U4o", 'a word starts at a letter';
is "the _foo bar-baz don't 4ab".wordcase, "The _Foo Bar-baz Don't 4Ab", 'wordcase';
is "ab-_cd-ef".wordcase, "Ab-_Cd-ef", 'an underscore after a hyphen starts none';
my @words;
"a-_b a-1b _ __x é_é1".wordcase(:filter({ @words.push($_); $_ }));
is-deeply @words, ["a", "b", "a", "b", "x", "é_é1"], 'the words the filter gets';
is "ab _cde".wordcase(:where({ .chars > 2 })), "ab _Cde", 'wordcase(:where)';

is Uni.new(0x1F468, 0xABC).raku, 'Uni.new(0x1f468, 0x0abc)', 'Uni.raku is in lower case';
is Uni.new(0x1F468, 0xABC).gist, 'Uni:0x<1f468 0abc>', 'Uni.gist too';
is (Uni.new(0xAB),).gist, '(Uni:0x<00ab>)', '... in a list';

is-deeply "".split(/x*/).List, ("", ""), 'an empty match splits the empty string';
is-deeply "".split(/<?>/, :v).map(*.Str).List, ("", "", ""), '... and is reported';
is-deeply "".split(/x*/, 1).List, ("",), '... within the limit';
is-deeply "".split(/x*/, :skip-empty).List, (), '... with :skip-empty';
is-deeply "".split(/x/).List, ("",), 'no match splits nothing';
is-deeply "ab".split(/x*/).List, ("", "a", "b", ""), 'the empty match in a longer string';

{
    my $s = "gorch ding";
    my $r := $s.substr-rw(1, 4);
    $r = "q";
    is "$r|$s", "q|gq ding", 'a bound substr-rw reads what was stored (rakudo: q di)';
    $r = "ABCDEF";
    is "$r|$s", "ABCDEF|gABCDEF ding", '... and replaces what it stored last (rakudo: ABCD)';
}

is "\x[1F80]B".tclc.ords.List, (0x1F88, 98), 'tclc of a letter with an iota subscript is its titlecase letter';
is "\x[1F88]b".wordcase.ords.List, (0x1F88, 98), '... and stays one in wordcase';
is "\x[FB01]\x[301]".tclc.ords.List, (70, 769, 105), 'tclc keeps a mark on the first letter of a ligature';
is "\x[391]\x[3A3]".tclc.ords.List, (0x391, 0x3C3), 'tclc knows no final sigma';
is <0b1_ 0x1_ 0b1__0 0x_1 0b1_0>.map(*.^name).List, <Str Str Str IntStr IntStr>, 'a stray underscore in a radix word';
throws-like '0b1_', X::Syntax::Confused, 'a radix literal does not end in an underscore';
throws-like '0x1__2', X::Comp::Group, '... and has no two in a row';
