use Test;

# The header of a Pod directive holds its own parts only, and the directives
# without text (`=config`, `=alias`, ...) end with their header: the code on the
# next line runs.

plan 22;

sub refused($code, $like, $name) {
    throws-like { EVAL $code }, Exception, $name, message => $like;
}

refused "=begin foo x\na\n=end foo\n", /'=end foo x'/, 'text after the name of =begin';
refused "=begin foo :a x\na\n=end foo\n", /'=end foo :a x'/, 'text after a configuration';
refused "=begin foo :a, :b\na\n=end foo\n", /'=end foo :a, :b'/, 'a comma in a configuration';
refused "=begin table x\na | b\n=end table\n", /'=end table x'/, 'a table';
refused "=begin code x\na\n=end code\n", /'=end code x'/, 'a verbatim block';
refused "=begin item #\na\n=end item\n", /'=end item #'/, 'a # numbers no delimited block';
refused "=for foo x\na\n\n", /"name on a '=for'"/, 'text after the name of =for';
refused "=for item # x\n\n", /"name on a '=for'"/, 'a # numbers no =for block';
refused "=begin pod\n=begin foo x\na\n=end foo\n=end pod\n", /'=end pod'/, 'a nested =begin';
refused "=begin pod\n=for foo x\na\n\n=end pod\n", /'=end pod'/, 'a nested =for';
refused "=begin pod\n=alias FOO\n=end pod\n", /'=end pod'/, 'a nested =alias without a text';

is EVAL("=begin foo :a<b c> :!d :3e\na\n=end foo\n5"), 5, 'a configuration is a header';
is EVAL("=begin foo :a\n=      :b\na\n=end foo\n6"), 6, '... on two lines too';
is EVAL("=begin code\n=begin foo x\n=for foo x\n=end code\n7"), 7, 'a verbatim block holds any line';

=config head1 :numbered
pass 'the code after =config runs';
=config head2 :a
=       :b
pass '... and after its second line';
=alias FOO some text
pass 'the code after =alias runs';
=counter head1 :a
pass 'the code after =counter runs';
=place foo:bar
pass 'the code after =place runs';

my @alias = $=pod.grep(Pod::Block::Named).grep(*.name eq 'alias');
is @alias.elems, 1, '=alias is a block';
is @alias[0].contents.map(*.contents[0]).join('|'), 'FOO|some text', '... of its name and its text';
is $=pod.grep(Pod::Config).elems, 2, '=config is one too';
