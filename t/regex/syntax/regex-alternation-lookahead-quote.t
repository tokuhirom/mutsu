use Test;

# A quoted `>` inside a lookaround (`<!before '>' | '~'>`) does not close the
# assertion when an alternation is split into branches, so the next `|` still
# separates branches (DOM::Tiny's CSS `join-op`, found by the REA-only
# ecosystem sweep).

plan 6;

ok 'a b' ~~ /^ a [ \s+ <!before '>'> | <.ws> '>' <.ws> ] b $/, 'space branch';
ok 'a>b' ~~ /^ a [ \s+ <!before '>'> | <.ws> '>' <.ws> ] b $/, 'angle branch';
ok 'a ~b' ~~ /^ a [ \s+ <!before '>' | '~'> | <.ws> '~' <.ws> ] b $/, 'alternation inside the lookahead';

grammar Sel {
    rule TOP { <joiner> +% ',' }
    token joiner { <.ws> <node> [ <join-op> <node> ]* <.ws> }
    token join-op {
        | \s+ <!before '>' | '~' | '+'>
        | <.ws> '>' <.ws>
        | <.ws> '~' <.ws>
        | <.ws> '+' <.ws>
    }
    token node { <[a..z]>+ }
}
is Sel.parse('ul li')<joiner>[0]<join-op>[0].Str, ' ', 'descendant combinator';
is Sel.parse('ul > li')<joiner>[0]<join-op>[0].Str.trim, '>', 'child combinator';
ok Sel.parse('ul~li, a + b'), 'sibling combinators in a list';
