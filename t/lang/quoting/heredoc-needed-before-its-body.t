use Test;

# A heredoc's body starts on the line after its marker. Code that needs the text
# while it is compiled can have it only when nothing follows on the marker's line.

plan 47;

sub premature($code, $what, :$type = X::Comp::AdHoc, :$line = 1) {
    throws-like $code, $type, $what,
        message => /'Premature heredoc consumption'/, |(:$line if $line);
}

# --- BEGIN and constants (rakudo 2026.12 wraps the error of a constant too) ---
premature "BEGIN my \$a = q:to/E/; my \$b;\n text\n E\n", 'a BEGIN statement', :type(X::Comp::BeginTime);
premature "BEGIN \{ my \$a = q:to/E/ }; my \$b;\n text\n E\n", 'a BEGIN block', :type(X::Comp::BeginTime);
premature "my \$x = BEGIN q:to/E/; my \$b;\n text\n E\n", 'a BEGIN as a term', :type(X::Comp::BeginTime);
premature "my \$x = (BEGIN q:to/E/);\n text\n E\n", 'a BEGIN in parentheses', :type(X::Comp::BeginTime);
premature "constant X = q:to/E/; my \$b;\n text\n E\n", 'a constant', :type(X::Comp);
premature "constant X = 'a' ~ qq:to/E/.uc; my \$b;\n text\n E\n", 'a constant with an expression', :type(X::Comp);
premature "if 1 \{ constant X = q:to/E/; }\n text\n E\n", 'a constant in a block that closes', :type(X::Comp);

is (EVAL "constant X = q:to/E/;\n text\n E\nX"), "text\n", 'a constant that ends the line';
is (EVAL "constant X = q:to/E/; # comment\n text\n E\nX"), "text\n", 'a constant with a comment behind it';
is (EVAL "constant X = 'a' ~ q:to/E/ ~ q:to/F/;\n text\n E\n more\n F\nX"), "atext\nmore\n", 'a constant with two heredocs';
is (EVAL "my \$x = BEGIN q:to/E/;\n text\n E\n\$x"), "text\n", 'a BEGIN term that ends the line';
is (EVAL "my \$x = BEGIN \{ my \$c = \{ q:to/E/ }; 5 }; my \$y;\n text\n E\n\$x"), 5, 'a heredoc in a closure of a BEGIN';
is (EVAL "my \$x = q:to/E/; BEGIN my \$y = 5;\n text\n E\n\$x"), "text\n", 'a BEGIN behind a heredoc';
is (EVAL "my \$x = INIT q:to/E/; my \$y;\n text\n E\n\$x"), "text\n", 'an INIT runs later';

# --- declarations ---
premature "enum Early (a => q:to/E/);\n text\n E\n", 'an enum value', :!line;
premature "my \$x is default(q:to/E/);\n text\n E\n", 'the default of a variable';
premature "class A1 \{ has \$.a is default(q:to/E/); };\n text\n E\n", 'the default of an attribute', :!line;
premature "use lib q:to/E/; my \$a;\n text\n E\n", 'a use argument';
premature "sub f1 is DEPRECATED(q:to/E/) \{ }; my \$a;\n text\n E\n", 'the trait of a sub';
premature "my \$p;\nmy \$r = sub (--> q:to/E/) \{ }; my \$a;\n text\n E\n", 'the return value of a sub', :2line;
premature "multi f2(q:to/E/) \{ }\n text\n E\n", 'a literal parameter';

is (EVAL "sub f3(--> q:to/E/) \{ }\n text \"\$x\"\n E\nf3"), "text \"\$x\"\n", 'a return value whose sub ends the line';
is (EVAL "sub f4(--> q:to/E/) \{\n text\n E\n}\nf4"), "text\n", 'a return value with the block behind the body';
lives-ok { EVAL "sub f5 is DEPRECATED(q:to/E/) \{ }\n text\n E\n" }, 'a trait whose sub ends the line';
lives-ok { EVAL "class C5 \{ method m is DEPRECATED(q:to/E/) \{ }\n text\n E\n}" }, 'a trait whose method ends the line';
is (EVAL "sub f6(\$x = q:to/E/) \{ \$x }; my \$a;\n text\n E\nf6"), "text\n", 'the default of a parameter';
throws-like "my \$x;\nsub f7(--> qq:to/E/) \{\n v\$x\n E\n}", X::Comp, 'a return value that interpolates',
    message => /'Return value after --> may only be a type or a constant'/, line => 2;

# --- type arguments ---
my $role = 'my role R[$s] { method s { $s } };' ~ "\n";
premature $role ~ "my R[q:to/E/] \$x;\n text\n E\n", 'the type of a variable', :2line;
premature $role ~ "my R[do \{ q:to/E/ }] \$x;\n text\n E\n", 'a do block in a type', :2line;
premature $role ~ "sub f(R[q:to/E/] \$x) \{ }\n text\n E\n", 'the type of a parameter', :2line;
premature $role ~ "class C does R[q:to/E/] \{ }\n text\n E\n", 'the role of a class', :2line;
premature $role ~ "class C \{ also does R[q:to/E/];\n text\n E\n}", 'the role of an also', :2line;

is (EVAL $role ~ "R[q:to/E/].new.s\n text\n E\n"), "text\n", 'a type in an expression';
is (EVAL $role ~ "(5 but R[q:to/E/]).s\n text\n E\n"), "text\n", 'a mixin';
is (EVAL q:to/CODE/), "text\n", 'a block as a type argument';
    role RB[&c] { method run { c() } }
    class CB does RB[{ q:to/E/ }] { }
        text
        E
    CB.run
    CODE
is (EVAL q:to/CODE/), "a text\n", 'a WhateverCode as a type argument';
    role RW[&c] { method run { c("a ") } }
    class CW does RW[* ~ q:to/E/] { }
        text
        E
    CW.run
    CODE

# --- names ---
sub complex($code, $what, :$line = 1) {
    throws-like $code, X::Syntax::Extension::TooComplex, $what, :$line;
}
complex "sub infix:[q:to/E/] (\$a, \$b) \{ 42 }\n op\n E\n", 'an operator named by a heredoc';
complex "class A3 \{ method m:sym(q:to/E/) \{ 42 } }\n name\n E\n", 'a method named by a heredoc';
complex "grammar G3 \{ token t:sym(q:to/E/) \{ x } }\n name\n E\n", 'a token named by a heredoc';
complex 'my $x = 1; sub infix:["a$x"] ($a, $b) { 42 }', 'an operator named by an interpolating string';
complex 'constant X = 1; sub infix:["a{X}"] ($a, $b) { 42 }', 'an operator named by a string with a block';
complex 'my $x = 1; &infix:["a$x"]', 'the lookup of such an operator';
complex 'my $x = 1; my &infix:["a$x"] = sub { 1 }', 'a variable named like that';
is (EVAL 'sub infix:["@"] ($a, $b) { "$a-$b" }; 1 @ 2'), '1-2', 'a string without interpolation names an operator';

# --- other quotes with adverbs ---
is (EVAL 'multi f8(q:c/b/) { 3 }; f8("b")'), 3, 'a quote with an adverb is a literal parameter';

# --- nodes ---
is EVAL(RakuAST::Heredoc.new(
    :segments[RakuAST::StrLiteral.new("built\n")], :processors['heredoc',], :stop("E\n")
)), "built\n", 'a node with the heredoc processor';
is RakuAST::Heredoc.new(
    :segments[RakuAST::StrLiteral.new("b\n")], :processors['heredoc',], :stop("E\n")
).processors.join(','), 'heredoc', 'such a node keeps its processor';
