use Test;

plan 28;

# A `token a` is a method: the nearest one decides which other declarations of
# the name take part.
grammar G {
    token TOP { <a> }
    proto token a {*}
    token a:sym<y> { yz }
    token a:sym<z> { zz }
}

grammar H is G { token a { yz } }
nok H.parse('zz'), 'a token hides the proto of the parent';
is H.parse('yz')<a>, 'yz', '... and is called';
nok H.parse('zz', :rule<a>), '... as a start rule too';
nok 'zz' ~~ /<H::a>/, '... and by its qualified name';
is G.parse('zz')<a>, 'zz', 'the parent is as it was';

grammar I is H { token a:sym<q> { q } }
nok I.parse('q'), 'a candidate has no proto behind a plain token';
is I.parse('yz')<a>, 'yz', '... which is called';

role R { token a { r } }
grammar J is G does R { }
nok J.parse('yz'), 'a token of a role hides the proto';
is J.parse('r')<a>, 'r', '... and is called';

grammar K is G { token a:sym<n> { n } }
is K.parse('n')<a>, 'n', 'a candidate joins the proto of the parent';
is K.parse('zz')<a>, 'zz', '... beside those of the parent';

grammar L { token TOP { <a> }; token a { x } }
grammar M is L { proto token a {*}; token a:sym<y> { y } }
nok M.parse('x'), 'a proto hides the plain token of the parent';
is M.parse('y')<a>, 'y', '... and calls its candidates';
grammar N is L { token a:sym<y> { y } }
nok N.parse('y'), 'a candidate alone does not hide it';
is N.parse('x')<a>, 'x', '... and is not called';

grammar P {
    token TOP { <a(1)> }
    multi token a(Int) { x }
    multi token a(Str) { y }
}
grammar Q is P { multi token a(Str) { z } }
is Q.parse('x')<a>, 'x', 'a multi token joins those of the parent';
grammar S is P { multi token a(Rat) { z } }
is S.parse('x')<a>, 'x', '... of other types too';
nok S.parse('z'), '... and the arguments choose';
grammar T is P { token a($n) { z } }
nok T.parse('x'), 'a plain token hides the multi tokens';
is T.parse('z')<a>, 'z', '... and is called';

role U { multi token a(Int) { r } }
grammar V { token TOP { <a(1)> }; multi token a(Str) { y } }
grammar W is V does U { }
is W.parse('r')<a>, 'r', 'a multi token of a role joins them';

grammar X is G { multi token a { q } }
is X.parse('zz')<a>, 'zz', 'a multi token leaves the proto of the parent in place';
nok X.parse('q'), '... and is no candidate of it';
grammar Y { token TOP { <a> }; proto token a {*}; token a:sym<y> { y }; multi token a { q } }
is Y.parse('y')<a>, 'y', 'a multi token beside the proto of its own class';
nok Y.parse('q'), '... is no candidate either';

grammar Z is G { my token a { w }; token b { <a> } }
is Z.parse('zz')<a>, 'zz', 'a lexical token hides nothing from the rules of the parent';
is Z.parse('w', :rule<b>)<a>, 'w', '... and is called by those of its own body';
nok Z.parse('zz', :rule<b>), '... which do not see the proto';
