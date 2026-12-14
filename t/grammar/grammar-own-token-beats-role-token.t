use Test;

# #22156: a grammar's own token/rule/regex wins over the same-named one of a
# role it does, as its own method does (EBNF::Grammar's Relaxed grammar).

plan 6;

role R {
    token a { 'x' }
    regex b { 'x' }
    token only-role { 'r' }
}

grammar G does R {
    token a { 'y' }
    regex b { 'y' || 'z' }
}

ok G.subparse('y', :rule<a>), 'the grammar token wins';
nok G.subparse('x', :rule<a>), 'the role token is not used';
ok G.subparse('z', :rule<b>), 'the grammar regex wins';
ok G.subparse('r', :rule<only-role>), 'a token only the role declares is still composed';

grammar H does R {
    token TOP { <a> <only-role> }
    token a { 'q' }
}
ok H.parse('qr'), 'the grammar token is used by TOP';

role R2 { token w { 'role' } }
grammar P does R2 { }
ok P.subparse('role', :rule<w>), 'a grammar without its own token uses the role one';
