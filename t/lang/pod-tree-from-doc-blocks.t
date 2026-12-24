use Test;

# `$=pod` is made from the unit's RakuDoc blocks: each block type, its
# configuration, its paragraphs, formatting codes and tables (#23532).

plan 53;

# A compact spelling of a Pod tree.
sub shape($pod) {
    given $pod {
        when Str { .Str }
        when Pod::FormattingCode {
            my @meta = .meta.map({ $_ ~~ Str ?? $_ !! .List });
            (.type, @meta.List, |.contents.map(&shape)).List
        }
        when Pod::Block::Para    { ('para', |.contents.map(&shape)).List }
        when Pod::Block::Input   { ('input', |.contents.map(&shape)).List }
        when Pod::Block::Output  { ('output', |.contents.map(&shape)).List }
        when Pod::Block::Code    { ('code', |.contents.map(&shape)).List }
        when Pod::Block::Comment { ('comment', |.contents).List }
        when Pod::Block::Named   { (.name, |.contents.map(&shape)).List }
        when Pod::Heading        { ("head" ~ .level, |.contents.map(&shape)).List }
        when Pod::Item           { ("item" ~ .level, |.contents.map(&shape)).List }
        when Pod::Defn           { ('defn', .term, |.contents.map(&shape)).List }
        when Pod::Config         { ('config', .type, .config.List) }
        when Positional          { .map(&shape).List }
        default { .raku }
    }
}
sub pod(Str $source) { (EVAL $source ~ "\n\$=pod").List }
sub one(Str $source) { shape pod($source)[0] }
sub config(Str $pairs) { pod("=begin foo $pairs\n=end foo\n")[0].config }
sub text(Str $text) { one("=para $text\n")[1][1..*].List }

# --- code, input and output
is-deeply one("=begin code\n    a\n  b\n\nc\n\n=end code\n"),
    ('code', '    a', "\n", '  b', "\n", "\n", 'c', "\n"), 'code keeps its indentation';
is-deeply one("  =begin code\n    a\n  b\n  =end code\n"),
    ('code', '  a', "\n", 'b', "\n"), 'less that of its =begin';
is-deeply one("=begin output\na B<b>\n  c\n=end output\n"),
    ('output', 'a ', ('B', (), 'b'), "\n", '  c', "\n"), 'output reads formatting codes';
is-deeply one("=begin input\na\n=end input\n"), ('input', 'a', "\n"), 'input is a block of its own';
is-deeply one("=for output\na\nb\n"), ('output', 'a', "\n", 'b', "\n"), '=for output';
is-deeply one("=output a\nb\n"), ('output', 'a', "\n", 'b', "\n"), 'abbreviated output';
is-deeply one("=for code\n   a\n b\n"), ('code', '   a', "\n", ' b', "\n"), '=for code keeps its indentation';
is-deeply one("=begin code\n  =begin foo\n  =end code\n=head1 x\n=end code\n"),
    ('code', '  =begin foo', "\n", '  =end code', "\n", '=head1 x', "\n"),
    'a directive in code is its text';
{
    my @contents = one("=begin code :allow<B>\nI<x> B<y>\n=end code\n")[1..*];
    is @contents.grep(Str).join, "I<x> \n", 'code with :allow keeps the other codes as text';
    is-deeply @contents.grep(List).List, (('B', (), 'y'),), '... and reads those it names';
}
is-deeply one("=for foo :allow<B>\nI<x> B<y>\n"), ('foo', ('para', 'I<x> ', ('B', (), 'y'))),
    'a paragraph with :allow';

# --- formatting codes
is-deeply text('E<65;66>'), (('E', ('65', '66'), 'A', 'B'),), 'several entities';
is-deeply text('E<alpha>'), (('E', ('alpha',), 'α'),), 'an HTML entity';
is-deeply text('E<LATIN CAPITAL LETTER D>'), (('E', ('LATIN CAPITAL LETTER D',), 'D'),), 'a character name';
is-deeply text('E<0x41;0o101;0b1000001>'), (('E', ('0x41', '0o101', '0b1000001'), 'A', 'A', 'A'),),
    'a number in any radix';
is-deeply text('E<nosuch>'), (('E', ('nosuch',), 'E<nosuch>'),), 'an unknown entity is spelled out';
is-deeply text('D<a|b;c d>'), (('D', ('b', 'c d'), 'a'),), 'the synonyms of a D';
is-deeply text('X<a|b>'), (('X', ('b',), 'a'),), 'an index entry';
is-deeply text('X<a|b,c;d>'), (('X', (('b', 'c'), ('d',)), 'a'),), 'several entries, with levels';
is-deeply text('L<a|V<b|c>>'), (('L', ('b|c',), 'a'),), 'a code in the metadata';
is-deeply text('C<a B<b>  c>'), (('C', (), 'a B<b>  c'),), 'C is verbatim';
is-deeply text('a V<B<b>  c> d'), ('a B<b>  c d',), 'V is text';
is-deeply text('B« x < y »'), (('B', (), 'x < y '),), 'an angle in « » is text';
is-deeply text('B<< x > y >>'), (('B', (), 'x > y '),), 'an angle in << >> is text';
is-deeply text('B<a <b> c>'), (('B', (), 'a <b> c'),), 'angles balance';
is-deeply text('T«a N«b»»'), (('T', (), 'a ', ('N', (), 'b')),), 'codes nest in « »';

# --- block types
is-deeply one("=head x\n"), ('head1', ('para', 'x')), '=head is a heading of level 1';
is-deeply one("=begin foo-bar2\nx\n=end foo-bar2\n"), ('foo-bar2', ('para', 'x')), 'any other name';
is-deeply one("=begin defn\nterm\nbody B<x>\n  more\n\nlast\n=end defn\n"),
    ('defn', 'term', ('para', 'body B<x> more'), ('para', 'last')), 'a defn has no formatting codes';
is-deeply one("=begin pod\nx\n\n    a\n      b\n\n=end pod\n"),
    ('pod', ('para', 'x'), ('code', "a\n  b")), 'an indented paragraph of a pod is code';
is-deeply shape(pod("=foo 1\n\nmy \$x;\n=begin bar\n=baz 2\n=end bar\n")),
    (('foo', ('para', '1')), ('bar', ('baz', ('para', '2')))), 'blocks in source order';

# --- configuration
is-deeply config(':a :!b :7c').List.sort, (:a, :!b, :7c).sort, 'flags and numbers';
is-deeply config(':a<x> :b<x y> :c«x y»').map({ .key => .value.List }).sort.List,
    (a => ('x',), b => ('x', 'y'), c => ('x', 'y')), 'quoted words';
is-deeply config(":a(1, 'b') :c[2.5]").map({ .key => .value.List }).sort.List,
    (a => (1, 'b'), c => (2.5,)), 'lists';
is-deeply config(":a\n= :b(2)\n=   :c<d>").List.sort, (:a, :2b, :c<d>).sort, 'on lines that start with =';
is-deeply config(":a(1 + 2) :b(q[x]) :c[1,[2,3]] :d(-3)").sort(*.key).map(*.raku).join(' '),
    ':a(3) :b("x") :c($(1, (2, 3))) :d(-3)', 'values that are constant expressions';
is-deeply config(':a :b(x)').List, (), 'one value that is not constant leaves none';
is-deeply pod("=for comment :b(2)\nx\n")[0].config.List, (:2b,), 'a comment has one too';
is-deeply one("=config head1 :a<b>\n"), ('config', 'head1', (:a<b>,)), '=config';

# --- tables
sub table($rows) { given pod("=begin table\n$rows\n=end table\n")[0] { (.headers.List, .contents.map(*.List).List) } }
is-deeply table("a | b |\nc | d | e"), ((), (('a', 'b', ''), ('c', 'd', 'e'))),
    'a separator at the end makes an empty cell';
is-deeply table("a + b c\nd + e"), ((), (('a', 'b c'), ('d', 'e'))), 'columns divided by +';
is-deeply table("a b  c\nd    e"), ((), (('a b', 'c'), ('d', 'e'))), 'columns divided by spaces';
is-deeply table("a | b\nx | y\n======\nc | d\ne |\n-----\nf | g"),
    (('a x', 'b y'), (('c e', 'd'), ('f', 'g'))), 'rows of several lines';

# --- errors
sub dies-like($source, $message, $name) {
    try EVAL $source;
    ok ($! // '').Str.contains($message), $name or diag ($! // 'lived').Str;
}
dies-like "=begin table\n=end table\n", 'Table has no data.', 'an empty table';
dies-like "=begin table\na | b\n----\n----\nc | d\n=end table\n",
    'Table has multiple interior row separator lines.', 'two separators in a row';
dies-like "=begin table\na  b\nc | d\n=end table\n",
    'Table has a mixture of visible and invisible column-separator types', 'both kinds of columns';
dies-like "=begin foo\nx\n=end bar\n",
    'Expected "=end foo" to terminate "=begin foo"; found "=end bar" instead.', 'the wrong =end';
dies-like "=begin foo\nx\n", 'RakuDoc syntax', 'a block that is not closed';
dies-like "=para a B<b\n", "RakuDoc markup code B missing endtag '>'.", 'a code that is not closed';
is EVAL(q["\n=begin table\n=end table\nB<" ~ 'x']).lines.elems, 4, 'none of that in a string';

# --- $=finish and --doc
is EVAL("\$=finish\n=finish\na\n\n"), "a\n\n", '$=finish keeps its last line ends';
{
    my $file = $*TMPDIR.add("pod-tree-$*PID.raku");
    LEAVE $file.unlink;
    $file.spurt: "say 'mainline';\n=for para\nE<65;66> B<plain>\n\n=table\na | b\n\nDOC INIT \{ say 'doc init' }\nEND say 'end';\n";
    my $run = run $*EXECUTABLE, '--doc', $file, :out, :err;
    is $run.out.slurp(:close).lines.map(*.trim-trailing), ('doc init', 'AB plain', '', '  a  b', ''),
        '--doc renders $=pod in place of the mainline';
    is $run.err.slurp(:close), '', '... and has no errors';
}
