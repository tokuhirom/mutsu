use lib 't/lib';
use Test;
use PodLinesInStrings;

# A `=finish` or a Pod directive at the start of a line is the text of the
# string, comment or verbatim Pod block that it stands in.

plan 24;

is EVAL("my \$s = 'a\n=finish\nb'; \$s"), "a\n=finish\nb", '=finish in a single-quoted string';
is EVAL("my \$s = q\{a\n=finish\nb}; \$s"), "a\n=finish\nb", '... in q{}';
is EVAL("my \$s = \"a\n=finish\nb\"; \$s"), "a\n=finish\nb", '... in a double-quoted string';
is EVAL("<a\n=finish\nb>.elems"), 3, '... in a word list';
is EVAL("\$_ = 'a'; s/a/\n=finish\n/; \$_"), "\n=finish\n", '... in a replacement';
is EVAL("#`(\n=finish\n)\n42"), 42, '... in a comment';
is EVAL("=begin code\n=finish\n=end code\n42"), 42, '... in a =begin code';
is EVAL("=begin comment\n=finish\n=end comment\n42"), 42, '... in a =begin comment';
is EVAL("=begin data\n=finish\n=end data\n42"), 42, '... in a =begin data';
is EVAL("=begin code\n=finish\n=end code\n\$=pod[0].contents.join"), "=finish\n",
    'the code block holds the line';
is EVAL("my \$s = 'a\n=finish\nb'; \$=finish;\n=finish\nthe data\n"), "the data\n",
    'the =finish line behind such a string';

is EVAL("my \$s = 'a\n=begin pod\nx\n=end pod\n'; \$=pod.elems"), 0,
    'a =begin pod in a string is no Pod';
is EVAL("my \$s = \"a\n=for foo\nx\"; \$=pod.elems"), 0, 'nor is a =for';
is EVAL("my \$s = 'a\n=begin pod\n';\n=begin foo\n=end foo\n\$=pod.map(*.name).join(',')"), 'foo',
    'the Pod behind an open =begin in a string';

is EVAL("42\n  =finish\nnope nope\n"), 42, 'an indented =finish line';
is EVAL("\$=finish;\n  =finish\nthe data\n"), "the data\n", '... and its data';
is EVAL("42;\n=finish \t\nnope nope\n"), 42, 'blanks behind =finish';
is EVAL("my \$x = 1;\n=finishx\n\n\$x + 1"), 2, '=finishx is a block';
is EVAL("=begin pod\n=finishx\n=end pod\n42"), 42, '... in another one too';

is PodLinesInStrings::text().lines.elems, 6, 'the string of a module';
is PodLinesInStrings::blocks(), 1, '... its Pod';
is PodLinesInStrings::data(), "the data\n=begin pod\n=end pod\n", '... and its data';

is EVAL("=é\n\n=_a\n\n=foo'bar\n\n\$=pod.map(*.name).join(',')"), "é,_a,foo'bar",
    'any identifier names a block';
is EVAL("my \$n = 0; for ^2 \{\n  \$n++;\n  =begin x\n  =end x\n}\n\$n"), 2,
    'indented Pod in a block';
