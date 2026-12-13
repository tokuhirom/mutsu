use Test;

# A silent subrule call (`<.name>`) that nothing answers dies with
# X::Method::NotFound, as a capturing `<name>` does, instead of quietly
# failing to match. So does a composite class item (`<+alpha +dash>`) that
# names a grammar token from a regex literal matched against a plain Match
# (#21750).

plan 7;

throws-like { "a" ~~ /<.nope>/ }, X::Method::NotFound,
    message => /"No such method 'nope'"/, 'a silent call of an unknown name dies';
throws-like { "a" ~~ /<nope>/ }, X::Method::NotFound,
    'a capturing call still dies';

grammar G {
    token dash { '-' }
    method m($s) { so $s ~~ /^ <+alpha +dash>+ $/ }
}
throws-like { G.m('a-') }, X::Method::NotFound,
    message => /"No such method 'dash'"/,
    'a class item naming a grammar token, in a literal matched against a Match';

grammar H {
    token dash { '-' }
    token TOP { <+alpha +dash>+ }
    token u { <.before 'a'> <.alpha> <.ws> <.dash> }
}
ok H.parse('a-b'), 'the same class item inside the grammar still matches';
ok H.parse('a -', :rule<u>), 'silent calls of builtins and tokens still match';

my token lexical { 'x' }
ok "x" ~~ / <.&lexical> /, 'a silent call of a lexical token value';

my regex typed(Regex $p) { $p }
throws-like { 'a' ~~ / <.&typed: 'a'> / }, X::TypeCheck::Binding::Parameter,
    'a silent code-value call reports its own binding error';
