use v6;
use Test;

# A `:` after a group of one term commits that term, and a sigil alias takes a
# `:` of its own (#23986).

plan 27;

nok "aab" ~~ / ^ [a*]: ab /,        '[a*]: is a*:';
nok "aab" ~~ / ^ [a*] : ab /,       'with whitespace before it';
nok "aab" ~~ / ^ [[a*]]: ab /,      'through nested groups';
nok "aab" ~~ / ^ [(a*)]: ab /,      'around a capture';
nok "aab" ~~ / ^ [a ** 0..5]: ab /, 'around a counted quantifier';
ok  "aab" ~~ / ^ [a a*]: ab /,      'a group of two terms still gives back';
ok  "aab" ~~ / ^ [a*!]: ab /,       'a term with its own `!` still gives back';
ok  "aab" ~~ / ^ [a*:!]: ab /,      'or with `:!`';
ok  "aab" ~~ / ^ [a*?]: b /,        'or a frugal one';
ok  "aab" ~~ / ^ [[a*]:!]: ab /,    'or a nested group with `:!`';
ok  "aab" ~~ / ^ [:i a*]: ab /,     'a group with an adverb gives back';

ok  "ab"  ~~ / $<x>=(a)? : b /,     'an alias of a quantified atom takes a `:`';
is ~$<x>, 'a', '... and captures';
ok  "ab"  ~~ / $0=(a)? : b /,       'a positional alias';
ok  "ab"  ~~ / @<x>=(a)* : b /,     'an array alias';
ok  "ab"  ~~ / $<x>=(a) : : b /,    'an unquantified one takes two';
ok  "ab"  ~~ / $<x>=(a)?: : b /,    'one beside the quantifier, one for the alias';
nok "aab" ~~ / $<x>=(a)* : ab /,    'it commits a quantified capture';
ok  "aab" ~~ / $<x>=a* : ab /,      'but not the span of a plain atom';
nok "aab" ~~ / $<x>=a*: : ab /,     'which the inner `:` commits';
nok "aab" ~~ / $<x>=[a*] : ab /,    'the first `:` is of the aliased atom';
ok "a,ab" ~~ / $<x>=(a)+ % ',' : : b /, 'after a separator';

for '(a)? : b', '$<x>=(a)? : : b', '$<x>=(a) : : : b', '<x=.alpha>* : b' -> $regex {
    throws-like "/ $regex /", X::Syntax::Regex::SolitaryBacktrackControl, "/ $regex / has one too many";
}

like Q[/ $<x>=(a) : b /].AST.gist, / NamedCapture .* BacktrackModifiedAtom /,
    'the first `:` is inside the alias in the tree';
