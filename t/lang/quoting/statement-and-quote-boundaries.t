use Test;
use MONKEY-SEE-NO-EVAL;

# Spellings Rakudo compiles where a statement, a quote or a declaration ends
# in an unusual place (#23648). Each is only parsed, never run.
my @parses =
    'my subset Foo of Int; .say;',
    'our subset Foo of Int; .say;',
    'my subset Foo of Int; ++$_;',
    'my subset Foo of Int; -1;',
    'my subset Foo of Int; [1].say;',
    'my subset Foo of Int; <a>.say;',
    'my subset Foo of Int; %*ENV;',
    'my subset Foo of Int; &say;',
    'my subset Foo of Int; |1;',
    'my subset Foo of Int; ^3;',
    'my subset Foo of Int; min 1, 2;',
    'my subset RT of Int; RT.new;',
    'subset Bar of Int; if 1 { }',
    'my subset Foo of Int; if 1 { }',
    '{ 1 } ... *;',
    'react { done } ... *;',
    'react { 1 }.a;',
    'react { 1 }();',
    'BEGIN { 1 }();',
    'DOC BEGIN { 1 } + 1;',
    'anon class D { } + 1;',
    '{ 1 }²;',
    '{ 1 }i;',
    '{ 1 }«a»;',
    '{ 1 }{1};',
    '{ 1 }\ ++;',
    '"{{1}{2}}";',
    'm _{1}_;',
    'S.é.b.;',
    's:g.名.b.;',
    '-> True where 1 { };',
    'role R[True where { 1 } | { 2 }] { }',
    ;
for @parses -> $source {
    lives-ok { $source.AST }, "parses: $source";
}

# A subset declaration ends at its `;`.
{
    my @seen;
    for 5 { my subset Foo of Int; @seen.push: .Str; }
    is @seen, '5', 'a method call on the topic after a subset declaration';
}

# Named parameters glued to their type.
{
    sub f(Str:$m, Int:$n) { "$m-$n" }
    is f(m => 'a', n => 1), 'a-1', 'Type:$name is a named parameter';
    dies-ok { f(m => 1, n => 1) }, '... which checks its type';
}

# A heredoc whose declaration is parenthesised.
{
    (my $x = q:to/E/) ~~ s/a/b/;
    a
    E
    is $x, "b\n", 'a heredoc in a parenthesised declaration';
}

is-deeply (<a b>».\ uc).List, ('A', 'B'), 'unspace after a hyper method dot';

{
    my $n = 0;
    { for 1 { $n++ }\
    }
    is $n, 1, 'unspace after a block before the closing brace';
}

is (-> True where 1 { 7 })(True), 7, 'a Bool literal parameter with a constraint';
is (q:v//), '', 'an empty :v quote';
is EVAL('q:v//'.AST), '', '... through its tree';
is EVAL('q:v/3/'.AST) + 1, 4, 'a :v quote through its tree';

{
    my @a = -1, -2;
    is «@a».abs()», '1 2', 'a hyper method call in a quote-word list';
}

{
    $_ = 'xaby';
    ok m _a_, 'an underscore delimits a match after a space';
    is ~$/, 'a', '... and matches';
}

# `RX=` and `RZ=` assign to the right-hand side.
{
    my @a = 1, 2;
    my @b = 3, 4;
    @a RZ= @b;
    is-deeply (@a, @b), ([1, 2], [1, 2]), 'RZ=';
}
{
    my @a = 1, 2;
    my @b = 3, 4;
    @a RX= @b;
    is-deeply (@a, @b), ([1, 2], [2, 2]), 'RX=';
}
is EVAL('my @a = 1, 2; my @b = 3, 4; @a RX= @b; "@a[] @b[]"'.AST), '1 2 2 2', 'RX= through its tree';
{
    my @a = 1, 2;
    my @b = 3, 4;
    is-deeply (@a ZR=~= @b).List, (False, False), 'ZR=~= compares';
    is-deeply @a, [1, 2], '... and assigns nothing';
}

done-testing;
