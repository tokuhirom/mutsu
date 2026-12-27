use Test;

# What rakudo refuses about the lines of a Pod block.

plan 27;

sub refused(Str $code, $type, Str $desc, *%match) {
    throws-like { EVAL $code }, $type, $desc, |%match;
}

my constant Infix = X::Syntax::InfixInTermPosition;
my constant Nameless = X::Syntax::Pod::BeginWithoutIdentifier;

refused "=for\nx\n\n42", Nameless, '=for without a name';
refused "=for \nx\n\n42", Nameless, '... with a blank';
refused "=begin pod\n=for\nx\n\n=end pod\n42", Nameless, '... inside a block';
refused "=begin pod\n=begin\nx\n=end pod\n42", Nameless, '=begin without a name inside a block';
refused "1;\n=end\n42", Infix, '=end alone', message => /"the name on a '=for'\nmarker was forgotten?"/;
refused "if 1 \{\n=end\n}", Infix, '... in a block';

refused "1;\n=finish x\n42", Infix, '=finish with text',
    message => 'Preceding context expects a term, but found infix = instead.';
refused "1;\n=finish:a\n42", Infix, '=finish with a colon';
refused "1;\n=finish;\n42", Infix, '=finish with a semicolon';
refused "=begin pod\n=finish\n=end pod\n42", Infix, '=finish in a block',
    message => /"'=end pod' marker\nwas forgotten or was improperly nested?"/;
refused "=begin pod\n=finish x\n=end pod\n42", Infix, '... with text';

for '=3', '=foo:x', '=foo<b>', '=a=b', '=foo.' -> $line {
    refused "=begin pod\na\n$line\n=end pod\n42", Infix, "$line in a block";
}
refused "=for pod\na\n=foo:x\n\n42", Infix, '=foo:x in a paragraph';
refused "=head1 a\n=3\n\n42", Infix, '=3 behind a heading';
is EVAL("=begin pod\n===\n = a\n=-x\n=end pod\n42"), 42, 'other lines with a = are text';
is EVAL("=begin code\n=foo:x\n=3\n=end code\n42"), 42, 'a code block holds anything';

refused "1; =for x\nfoo\n\n42", Infix, '=for behind a statement';
refused "\{ =for x\nfoo\n\n42 }", Infix, '... behind a brace';
refused "1; =begin x\n=end x\n42", Infix, '=begin behind a statement';
refused "1; =foo bar\n42", Infix, 'any directive there';

refused "say 1\n=for x\nfoo\n\nsay 2", X::Syntax::Confused, 'no semicolon in front of Pod',
    reason => 'Two terms in a row across lines (missing semicolon or comma?)';
refused "my \$x\n=begin x\n=end x\nsay 2", X::Syntax::Confused, '... of a declaration';
is EVAL("my \$x = 1 +\n=begin x\n=end x\n2; \$x"), 3, 'Pod inside an expression';
