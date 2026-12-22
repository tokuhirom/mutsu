use Test;

# #22962, part 10: more constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 21;

is ("ab" ~~ / :dba('x') a /).Str, 'a', ':dba names the group and matches nothing';
is ("ab" ~~ / :dba("y") b /).Str, 'b', 'with a double-quoted name too';
is 1 ⁇ 2 ‼ 3, 2, '⁇ ‼ is the ternary';
is 1½, 1.5, 'a vulgar fraction after a number adds to it';
is 2¼, 2.25, 'any vulgar fraction';
is -1 . abs, 1, 'a method call may have spaces around its dot';
{
    my ($a is default(1)) = 5;
    $a = Nil;
    is $a, 1, 'is default on a declared signature variable';
}
{
    my ($a is default(3));
    is $a, 3, 'and without an initializer';
}
throws-like 'my ($a, $b) .= new', Exception,
    message => 'Not yet supported signature initializer: RakuAST::Initializer::CallAssign',
    '.= on a signature declaration dies as in rakudo';
{
    sub qx($x) { "called $x" }
    is qx(1), 'called 1', 'qx(...) calls a routine named qx';
}
is qx{echo hi}.chomp, 'hi', 'qx{...} is still a quote';
{
    sub g { 3 }.name.chars;
    is g(), 3, 'a sub declaration may take a method call';
}
throws-like 'sub f { 3 } + 1', Exception, 'a sub declaration may take an infix';
lives-ok { EVAL 'sub { [+]<1 2> }' }, '[+]<1 2> is a subscript on [+]';
lives-ok { EVAL 'sub { require(1) }' }, 'require(EXPR) needs no space';
=begin pod
=begin code
=end pod
=end code
=end pod
ok $=pod[0].contents[0].contents[0].starts-with('=end pod'), '=end pod in a nested code block is text';
is $=pod.elems, 1, 'the pod block ends at its own =end';
lives-ok { EVAL 'class N:: { }' }, 'a package name may end with ::';
is Q|1½|.AST.statements[0].expression.postfix.vulgar, 0.5, 'Postfix::Vulgar answers .vulgar';
throws-like 'sub f { } sub g { }', X::Syntax::Confused, 'a sub declaration is not continued by another';
throws-like 'sub f { } say 3', X::Syntax::Confused, 'nor by a call';
