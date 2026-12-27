use v6;
use Test;

# Differences to Rakudo that comparing generated regexes showed (#24924).

# What `|` measures ends at a call of `alpha`, `ident`, a boundary or `same`
# that is a method call, and goes on over the plain `<alpha>` and `<ident>`.
is ~("aab" ~~ /a | <.ident>/), 'a', '| does not measure <.ident>';
is ~("aab" ~~ /a | <ident>/), 'aab', '| measures <ident>';
is ~("aab" ~~ /a | <x=ident>/), 'a', '| does not measure <x=ident>';
is ~("aab" ~~ /a | <.alpha> a/), 'a', '| does not measure <.alpha>';
is ~("aab" ~~ /a | <alpha> a/), 'aa', '| measures <alpha>';
is ~("aab" ~~ /a | <x=alpha> a/), 'a', '| does not measure <x=alpha>';
is ~("aab" ~~ /a | [<.alpha> | 1]*/), 'a', '| does not measure <.alpha> in a group';
is ~("aab" ~~ /a | <.lower> a/), 'aa', '| measures <.lower>';
is ~("aab" ~~ /a | <?wb> aa/), 'a', '| does not measure past <?wb>';
is ~("aab" ~~ /a | << aa/), 'aa', '| measures past <<';
is ~("aab" ~~ /a | <?same> aa/), 'a', '| does not measure past <?same>';
{
    my grammar G {
        token TOP { ['if' | <.ident>] .* }
        proto token t {*}
        token t:sym<a> { a }
        token t:sym<b> { <ident> }
    }
    is ~G.subparse('aab', :rule<t>), 'aab', 'a proto measures <ident>';
    my grammar Own { token ident { \w+ }; token TOP { a | <.ident> } }
    is ~Own.subparse('aab'), 'aab', 'a token of the grammar is measured';
}

# A capture is a list when it is one in any branch.
{
    "n" ~~ /(n) | (\d)+/;
    isa-ok $0, Array, '$0 is a list because of the branch not taken';
    is $0.elems, 1, '... of one capture';
    "ab" ~~ /[(a) | (x)+ (y)] (b)/;
    isa-ok $0, Array, 'so in a group';
    is ~$2, 'b', '... and the numbers after it stay';
    "b" ~~ /[(a)? b | (x)+]/;
    is-deeply $0.elems, 0, 'a capture that did not match is an empty list';
    "n" ~~ /@<x>=(\d) | n/;
    is $<x>.elems, 0, '@<x>= in a branch not taken is an empty list';
    ok $/.hash<x>:exists, '... which exists';
    "n" ~~ /[@<x>=(\d)]? n/;
    ok $/.hash<x>:exists, '@<x>= in a group matched zero times too';
    "n" ~~ /@<x>=(\d)? n/;
    nok $/.hash<x>:exists, 'but not @<x>=(...)? itself';
    "5" ~~ /@<x>=<digit>/;
    isa-ok $<digit>, Array, '@<x>=<digit> makes a list of digit too';
}

# An alias on a class is a call.
"n" ~~ /<x=[0..9]>? n/;
nok $/.hash<x>:exists, '<x=[0..9]>? that matched nothing has no capture';
"n" ~~ /<x=[0..9]>+ | n/;
ok $/.hash<x>:exists, '<x=[0..9]>+ in a branch not taken is an empty list';
"n" ~~ /$<x>=<[0..9]>? n/;
is ~$<x>, '', '$<x>=<[0..9]>? is an empty match';

# Metacharacters with an angle bracket in a lookaround.
is ~("ab cd" ~~ /<?before ab >> >./), 'a', '>> in <?before>';
is ~("ab cd" ~~ /<!before << ab>./), 'b', '<< in <!before>';
is ~("ab" ~~ /<?before a <( b>./), 'a', '<( in <?before>';
is ~("ab" ~~ /<?before a { 1 > 0 } b>./), 'a', 'a block with > in <?before>';
is ~("ab" ~~ /<?before a $(1 > 0 ?? 'b' !! 'c')>./), 'a', 'code with > in <?before>';
is ~("ab" ~~ /<?before a >> | ab>./), 'a', '>> and | in <?before>';
{
    my grammar G { rule TOP { ab <!before ab >> > cd } }
    is ~G.parse("ab cd"), 'ab cd', '>> in <!before> in a rule';
}

# A written <.ws> is an atom for `~`.
is ~("(  )" ~~ /'(' ~ ')' <.ws>/), '(  )', '~ with <.ws> as the content';
is ~("( )" ~~ m:s/'(' ~ ')' <.ws>/), '( )', '... under :s';
is ~("(a) b" ~~ m:s/'(' ~ ')' a b/), '(a) b', 'layout is still no content';

# :ov goes on after the start of the last match.
is ("abcd" ~~ m:ov/. <( ./).map(~*).join('|'), 'b|d', ':ov with <(';
is ("abcd" ~~ m:ov/../).map(~*).join('|'), 'ab|bc|cd', ':ov without';

done-testing;
