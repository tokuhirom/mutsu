use MONKEY-SEE-NO-EVAL;
use Test;

# A heredoc body is written below its line but binds where the heredoc
# starts. A name in it must mean the same declaration in both places: a class,
# a constant, a routine, an operator or a package as much as a variable.

plan 40;

sub hidden(Str $code, Str $symbol, Str $what) {
    throws-like $code, X::Syntax::Heredoc::HiddenName, :$symbol, "hidden: $what";
}
sub ambiguous(Str $code, Str $symbol, Str $what) {
    throws-like $code, X::Syntax::Heredoc::AmbiguousName, :$symbol, "ambiguous: $what";
}

hidden "sub f \{ my class K \{ \}; qq:to/END/ \}\n[\{ K.new \}]\nEND\n", 'K', 'a class';
hidden "sub f \{ my class K \{ \}; qq:to/END/ \}\n[\{ 1 ~~ K \}]\nEND\n", 'K', 'a type to match';
hidden "sub f \{ my class K \{ \}; qq:to/END/ \}\n[\{ my K \$x; 1 \}]\nEND\n", 'K', 'a type constraint';
hidden "sub f \{ my enum E <aa bb>; qq:to/END/ \}\n[\{ aa \}]\nEND\n", 'aa', 'an enum value';
hidden "sub f \{ my constant C = 1; qq:to/END/ \}\n[\{ C \}]\nEND\n", 'C', 'a constant';
hidden "sub f \{ my \\t = 1; qq:to/END/ \}\n[\{ t \}]\nEND\n", 't', 'a sigilless variable';
hidden "sub f(\\t) \{ qq:to/END/ \}\n[\{ t \}]\nEND\n", 't', 'a sigilless parameter';
hidden "sub f(::T \$x) \{ qq:to/END/ \}\n[\{ T.^name \}]\nEND\n", 'T', 'a type capture';
hidden "sub f(&cb) \{ qq:to/END/ \}\n[\{ cb() \}]\nEND\n", 'cb', 'a code parameter';
hidden "sub f \{ sub gg \{ 3 \}; qq:to/END/ \}\n[\{ gg \}]\nEND\n", 'gg', 'a routine called by its bare name';
hidden "sub f \{ my \$s = qq:to/END/; my sub ls() \{ 1 \}; \$s \}\n[\{ ls() \}]\nEND\n", 'ls', 'a routine declared behind the heredoc';
hidden "if 1 \{ my &in = \{ 1 \}; my \$s = qq:to/END/ \}\n\{ (1,2).map: \&in \}\nEND\n", '&in', 'a code variable';
hidden "if 5 -> \$i \{ my \$s = qq:to/END/ \}\n[\$i]\nEND\n", '$i', 'the parameter of an if';
hidden "role R[\$rp] \{ method m \{ qq:to/END/ \} \}\n[\$rp]\nEND\n", '$rp', 'the parameter of a role';
hidden "if 1 \{ my package P \{ our sub a \{ 1 \} \}; my \$s = qq:to/END/ \}\n\{ P::a() \}\nEND\n", 'P', 'a package';
hidden "if 1 \{ sub infix:<±>(\$a, \$b) \{ 1 \}; my \$s = qq:to/END/ \}\n[\{ 1 ± 2 \}]\nEND\n", '&infix:<±>', 'an infix';
hidden "if 1 \{ sub postfix:<!!!>(\$a) \{ 1 \}; my \$s = qq:to/END/ \}\n[\{ 1!!! \}]\nEND\n", '&postfix:<!!!>', 'a postfix';
hidden "if 1 \{ sub term:<magic> \{ 1 \}; my \$s = qq:to/END/ \}\n[\{ magic \}]\nEND\n", '&term:<magic>', 'a term';
hidden "sub f \{ my \$o = 1; qq:to/A/ \}\n[\{ qq:to/B/\n\$o\nB\n\}]\nA\n", '$o', 'a variable in a heredoc of the body';
hidden "sub f \{ my \$q = 1; qq:to/END/ \}\n[\{ 'a' ~~ /\$q/ \}]\nEND\n", '$q', 'a variable in a regex';

ambiguous "my class K \{ \}; sub f \{ my class K \{ \}; qq:to/END/ \}\n[\{ K.new \}]\nEND\n", 'K', 'a class';
ambiguous "sub w \{ 1 \}; sub f \{ my sub w \{ 2 \}; qq:to/END/ \}\n[\{ w() \}]\nEND\n", 'w', 'a routine';
ambiguous "sub w \{ 1 \}; sub f \{ my sub w \{ 2 \}; qq:to/END/ \}\n[\{ \&w() \}]\nEND\n", '&w', 'the variable of a routine';
ambiguous "my \$s = qq:to/END/; if 1 \{\n[\{ uc 'x' \}]\nEND\n sub uc(|) \{ 'mine' \}\n\}\n", '&uc', 'a setting routine declared behind the body';
ambiguous "my \$s = qq:to/END/; if 1 \{\n[\{ Int.^name \}]\nEND\n class Int \{ \}\n\}\n", 'Int', 'a setting type declared behind the body';
ambiguous "class HV \{ our \$pv = 1 \}; sub f \{ my class HV \{ our \$pv = 2 \}; qq:to/END/ \}\n[\{ \$HV::pv \}]\nEND\n", 'HV', 'the package of a variable';

throws-like "sub f \{ qq:to/END/ \}\n[\@_[]]\nEND\n", X::Placeholder::Mainline, 'a slurpy placeholder behind the block of the heredoc';
throws-like "sub f \{ if 1 \{ qq:to/END/ \}\n[\$^a]\nEND\n\}\n", X::Placeholder::Mainline, 'a placeholder behind an inner block';
throws-like "sub f \{ qq:to/END/ \}\n[\{ \$^a \}]\nEND\n", X::Placeholder::Block, 'a placeholder in a block of the text';

# What the body declares itself is its own.
is EVAL("sub f(\$x) \{ qq:to/END/ \}\n[\{ my \$x = 3; \$x \}]\nEND\nf(1)"), "[3]\n", 'a variable of the body';
is EVAL("sub f(\$x) \{ qq:to/END/ \}\n[\{ -> \$x \{ \$x \}(4) \}]\nEND\nf(1)"), "[4]\n", 'a parameter in the body';
is EVAL("sub f \{ our class HO \{ method n \{ 'n' \} \}; qq:to/END/ \}\n[\{ HO.n \}]\nEND\nf"), "[n]\n", 'a class its package still has';
is EVAL("sub f \{ constant CC = 3; qq:to/END/ \}\n[\{ CC \}]\nEND\nf"), "[3]\n", 'a constant its package still has';
is EVAL("class N \{ method m \{ qq:to/END/ \} \}\n[\{ \%_<x> \}]\nEND\nN.m(:x<X>)"), "[X]\n", 'the named arguments of a method';
is EVAL("sub f \{ qq:to/END/ \}\n[\{ later() \}]\nEND\nsub later \{ 4 \}\nf"), "[4]\n", 'a routine declared later in the unit';
is EVAL("sub f \{ my \$s = qq:to/END/; my sub g \{ 'g' \};\n[\{ g() \}]\nEND\n\$s \}\nf"), "[g]\n", 'a routine behind the heredoc in an open block';

# The body is read with what is in effect where the heredoc starts.
is EVAL("my \$r = do \{ no strict; qq:to/END/ \}\n[\{ \$auto = 5; \$auto \}]\nEND\n\$r"), "[5]\n", 'a pragma of the closed block';
is EVAL("class Home \{ method m \{ qq:to/END/ \} \}; my \$pad;\n[\{ class Inner \{ \}; Inner.^name \}]\nEND\nHome.m"), "[Home::Inner]\n", 'the package of the closed class';
is EVAL("my \$x; sub f \{ qq:to/END/ \}\n[\{ \$x = 5; \$x \}]\nEND\nf"), "[5]\n", 'an assignment in the body';
is EVAL("sub infix:<±>(\$a, \$b) \{ \"\$a±\$b\" \}; sub f \{ qq:to/END/ \}\n[\{ 1 ± 2 \}]\nEND\nf"), "[1±2]\n", 'an operator of the unit';
