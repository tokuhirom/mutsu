use Test;

plan 30;

# A single-line expression statement with no `;` that is followed, on the next
# line, by a plain term is not two statements: rakudo reports
# X::Syntax::Confused "Two terms in a row across lines" (#16975).
sub confusion($code) {
    try { EVAL $code; CATCH { when X::Syntax::Confused { return .message } } }
    'no error';
}

my $msg = 'Two terms in a row across lines (missing semicolon or comma?)';
is confusion("my \$a = 1;\n\$a ** 3\n\$a ** 2 ** 3\n"), $msg, 'variable after expression';
is confusion("my \$a = 1;\n\$a + 1\n42\n"), $msg, 'number on the next line';
is confusion("my \$a = 1;\n\$a + 1\n'str'\n"), $msg, 'string on the next line';
is confusion("my \@a = 1, 2;\n\@a.elems\n\@a[0]\n"), $msg, 'array variable on the next line';

# Legal spellings stay legal.
is confusion("my \$a = 1;\n\$a ** 3;\n\$a ** 2 ** 3\n"), 'no error', 'a semicolon separates them';
is confusion('my $a = 1;' ~ "\n" ~ 'if $a { 1 }' ~ "\n" ~ '$a + 2' ~ "\n"), 'no error', 'a closing brace ends a block statement';
is confusion("my \$a = 1\n+ 2\n"), 'no error', 'an infix on the next line continues the expression';
is confusion("my \@a = 1, 2;\n\@a\n.elems\n"), 'no error', 'a method call on the next line continues it';
is confusion("my \$x = 5;\n\$x\n"), 'no error', 'a single statement';

# The next line may open with a word as well (#23712).
is confusion("my \$a = 5\nmy \$b = 6;\n"), $msg, 'two declarations';
is confusion("sin 5\nsin 6;\n"), $msg, 'two calls';
is confusion("my \$a = 1;\n\$a = 5\nsin 6;\n"), $msg, 'a call after an assignment';
isnt confusion("sin 5 # a comment\nsin 6;\n"), 'no error', 'a comment is no separator';
is confusion("sin 5\n\n# a comment\n\nsin 6;\n"), $msg, 'nor are blank lines';
is confusion("\{ sin 5\nsin 6 }\n"), $msg, 'in a block';
is confusion("use Test\nsin 6;\n"), 'no error', 'a use may end with its line';
is confusion("my \$a = [1,\n2]\nsin 6;\n"), $msg, 'after a statement of two lines';

is confusion("use v6\nsin 6;\n"), 'no error', 'also a use of a version';
is confusion("if 0 \{ for 1 \{ next\nsin 6 } }\n"), 'no error', 'next takes the next line as its arguments';

is confusion("sin 5\n  if 1;\n"), 'no error', 'a modifier on the next line';
is confusion("sin 5; # a comment\nsin 6;\n"), 'no error', 'a comment after the semicolon';
is confusion("sin 5\n;\nsin 6;\n"), 'no error', 'a semicolon on a line of its own';
is confusion("my \$a = \{ 1 }\nsin 6;\n"), 'no error', 'a closing brace at the end of a line';
is confusion("sub f(\$x)\n\{ \$x }\nsin 6;\n"), 'no error', 'a sub';
is confusion("my \$s = q:to/E/;\n  text\n  E\nsin 6;\n"), 'no error', 'a heredoc';
is confusion("sin 5;\n\n=begin pod\n\ntext\n\n=end pod\n\nsin 6;\n"), 'no error', 'pod';
is confusion("my \$a = 5\n\n=begin pod\n\ntext\n\n=end pod\n\n;\nsin 6;\n"), 'no error', 'pod before the semicolon';
is confusion("my \$a = True\n  and 5;\n"), 'no error', 'an infix word on the next line';
is confusion("sub infix:<foo>(\$a, \$b) \{ }\nmy \$a = 5\n  foo 6;\n"), 'no error', 'an infix of the program';
is confusion("FOO:\nfor 1 \{ last FOO }\n"), 'no error', 'a label on a line of its own';
