use Test;

# `grammar G is _Parent` keeps a parent whose name is not capitalized, as a
# class does (#21410, US-ASCII's `grammar US-ASCII is _US-ASCII`); a built-in
# trait and a user `trait_mod:<is>` name stay traits.

plan 7;

grammar _A-B { token t { a } }
grammar W is _A-B { token TOP { <t> } }
is W.^mro.map(*.^name).join(' '), 'W _A-B Grammar Match Capture Cool Any Mu',
    'an underscore-led parent enters the MRO';
ok W.parse("a"), 'and its tokens are inherited';

grammar _lower { token u { b } }
grammar X is _lower { token TOP { <u> } }
ok X.parse("b"), 'a lowercase parent name too';

my @marked;
multi trait_mod:<is>(Mu:U $g, :$marked!) { @marked.push: $g.^name }
grammar M is marked { token TOP { c } }
is-deeply @marked, ['M'], 'a user trait_mod:<is> name is still a trait';
ok M.parse("c"), 'and the grammar still works';
is M.^mro.map(*.^name).join(' '), 'M Grammar Match Capture Cool Any Mu',
    'without the trait entering the MRO';

grammar E is export { token TOP { d } }
ok E.parse("d"), 'is export is still a trait';
