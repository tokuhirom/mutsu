use v6;
use Test;

# A rule with a colon pair in its name is called by that name, however the value
# of the pair is quoted, and takes arguments (#24708).

plan 28;

grammar G {
    proto token x {*}
    token x:sym<b>   { b }
    token x:sym<c d> { c }
    token x:sym«>»   { '>' }
    token x:sym<(>   { '(' }
    token x:sym<[>   { '[' }
    token t:foo<b>($n) { $n }

    token guillemets { <x:sym«b»> }
    token angles     { <x:sym<<b>>> }
    token parens     { <x:sym('b')> }
    token brackets   { <x:sym["b"]> }
    token words      { <x:sym["c", "d"]> }
    token closer     { <x:sym«>»> }
    token opener     { <x:sym<(>> }
    token bracket    { <x:sym<[>> }
    token silent     { <.x:sym('b')> }
    token alias      { <y=.x:sym('b')> }
    token both       { <y=x:sym<b>> }
    token args       { <t:foo<b>("b")> }
    token colon      { <t:foo<b>: "b"> }
    token silent-args { <.t:foo<b>("b")> }
}

for <guillemets angles parens brackets> -> $rule {
    is G.parse('b', :$rule).hash.keys, 'x:sym<b>', "$rule: the capture has the declared name";
}
is G.parse('c', :rule<words>).hash.keys, 'x:sym<c d>', 'two words in brackets';
is ~G.parse('>', :rule<closer>), '>', 'a value with an angle bracket';
is ~G.parse('(', :rule<opener>), '(', 'a value with a parenthesis';
is ~G.parse('[', :rule<bracket>), '[', 'a value with a square bracket';
is G.parse('b', :rule<silent>).hash.elems, 0, 'a silent call captures nothing';
is G.parse('b', :rule<alias>).hash.keys, 'y', 'an alias for a silent call';
is G.parse('b', :rule<both>).hash.keys.sort, ('x:sym<b>', 'y'), 'an alias next to the name';
is G.parse('b', :rule<args>).hash.keys, 't:foo<b>', 'arguments in parentheses';
is G.parse('b', :rule<colon>).hash.keys, 't:foo<b>', 'arguments behind a colon';
is ~G.parse('b', :rule<silent-args>), 'b', 'a silent call with arguments';
nok G.parse('c', :rule<args>), '... which are the ones given';

# The version, author and API of a package are quoted the same ways.
class A:ver«1.3»:auth«me»:api«2» { }
is A.^ver, v1.3, ':ver«»';
is A.^auth, 'me', ':auth«»';
is A.^api, '2', ':api«»';
class B:ver<<1.4>> { }
is B.^ver, v1.4, ':ver<<>>';
class C:ver["1.5"]:auth["a", "b"] { }
is C.^ver, v1.5, ':ver[]';
is C.^auth, 'a b', ':auth[] with two words';
role R:ver«1.6» { }
is R.^ver, v1.6, 'a role';
grammar H:ver«1.7» { }
is H.^ver, v1.7, 'a grammar';
module M:ver«1.8» { }
is M.^ver, v1.8, 'a module';
class D:ver« 1.9 » { }
is D.^ver, v1.9, 'spaces in the quotes';

# The tree of the regex keeps the pairs on the name of the rule.
my $source = Q[grammar T { token x:foo<b>($n) { $n }; token y { <x:foo<b>("b")> }; token z { <x:a<1>:b<2 3>> } }];
my $raku = $source.AST.raku;
ok $raku.contains('RakuAST::Regex::Assertion::Named::Args'), 'a call with arguments in the tree';
ok $raku ~~ / 'colonpairs' .*? '"foo"' .*? '"b"' /, '... with its colon pair on the name';
ok $raku ~~ / '"a"' .*? '"1"' .*? '"b"' .*? '"2 3"' /, 'two colon pairs';
