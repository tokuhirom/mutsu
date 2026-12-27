use Test;

# `OperatorProperties.sym-for-name` and `category-for-name` of rakudo 2026.12
# (#24872), and a precedence that `.raku` shows without a backslash.

plan 25;

for 'infix:<+>'            => ('+', 'infix'),
    'infix:<<+>>'          => ('+', 'infix'),
    'infix:«+»'            => ('+', 'infix'),
    'prefix:<->'           => ('-', 'prefix'),
    'postfix:<++>'         => ('++', 'postfix'),
    'circumfix:<( )>'      => ('( )', 'circumfix'),
    'postcircumfix:<[ ]>'  => ('[ ]', 'postcircumfix'),
    'term:<x>'             => ('x', ''),
    'say'                  => ('', ''),
    ''                     => ('', ''),
    'infix:<a:b>'          => ('', '')
    -> (:key($name), :value(($sym, $category))) {
    is OperatorProperties.sym-for-name($name), $sym, "sym-for-name of '$name'";
    is OperatorProperties.category-for-name($name), $category, "category-for-name of '$name'";
}

sub infix:<foo>($a, $b) is tighter(&infix:<+>) { }
like &infix:<foo>.properties.raku, / ':precedence("t@=")' /, 'tighter';
sub infix:<bar>($a, $b) is looser(&infix:<+>) { }
like &infix:<bar>.properties.raku, / ':precedence("t:=")' /, 'looser';
is &infix:<foo>.properties.precedence, 't@=', 'the value itself';
