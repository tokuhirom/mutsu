use Test;

# From the Stache distribution (`t/grammar.t`: `.text ~~
# Stache::Base::Grammar::{'&text'}`): an `our token` is a `&name` member of
# its grammar's stash, as an `our sub` is. It was missing, so the stash
# lookup gave `Any`.
plan 9;

grammar G {
    our token word { \w+ }
    our rule pair { <word> '=' <word> }
    token private { \d+ }
    our sub helper { 1 }
}

is G::<&word>.^name, 'Regex', 'an our token is in the stash';
is G::{'&word'}.^name, 'Regex', 'by a quoted key too';
is G::<&pair>.^name, 'Regex', 'an our rule is in the stash';
ok G::.keys.grep('&word'), 'and is listed among the keys';
nok G::.keys.grep('&private'), 'a token without our is not a stash member';
is G::<&helper>.^name, 'Sub', 'an our sub still is';

'ab' ~~ G::<&word>;
is ~$/, 'ab', 'smartmatching against the stash entry runs the token';

module Outer {
    grammar Inner { our token t { <[a..c]>+ } }
}
is Outer::Inner::<&t>.^name, 'Regex', 'a nested grammar\'s our token';
'cab!' ~~ Outer::Inner::<&t>;
is ~$/, 'cab', 'and it matches';
