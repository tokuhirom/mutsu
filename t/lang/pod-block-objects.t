use Test;

# Pod block objects made by hand and by `$=pod` (#23732).

plan 17;

is Pod::Block::Output.new(contents => ['a']).raku,
    'Pod::Block::Output.new(config => {}, contents => ["a"])', 'an output block';
is Pod::Block::Input.new.raku, 'Pod::Block::Input.new(config => {}, contents => [])',
    'an input block';
for Pod::Block::Input, Pod::Block::Output, Pod::Defn, Pod::FormattingCode {
    ok $_ ~~ Pod::Block, "{.^name} is a Pod::Block";
}
is-deeply Pod::Block::Output.^mro.map(*.^name).List,
    ('Pod::Block::Output', 'Pod::Block::Code', 'Pod::Block', 'Any', 'Mu'),
    'an output block is a code block';

=begin output
a B<x>
=end output

is $=pod[0].raku.subst('Pod::Block::Output.new(config => {}, contents => [', ''),
    'a '.raku ~ ', Pod::FormattingCode.new(type => "B", meta => [], config => {}, contents => ["x"]), "\n"])',
    '.raku of a written output block has its parts';

#| before
class Documented { } #= after

#| only
class Lead { }

my $why = Documented.WHY;
is-deeply $why.contents, ["before\nafter"], '.contents of a declarator block is a list';
is $why.leading, 'before', '.leading is text';
is $why.trailing, 'after', 'and so is .trailing';
is $why.Str, "before\nafter", 'the block as text';
is $why.raku,
    'Pod::Block::Declarator.new(WHEREFORE => Documented, leading => ["before"], '
        ~ 'trailing => [["after"],], config => {}, contents => [])',
    '.raku of a declarator block';
is Lead.WHY.raku,
    'Pod::Block::Declarator.new(WHEREFORE => Lead, leading => ["only"], '
        ~ 'trailing => [], config => {}, contents => [])',
    '.raku without a trailing comment';

is Pod::Block::Comment.new(contents => ['a']).gist, "Pod::Block::Comment\n  a\n",
    '.gist ends its last line';

=for table :caption<X>
a | b
=====
c | d

is $=pod[*-1].gist,
    'Pod::Block::Table{:caption("X"), :config("\$\{:caption(\"X\"), :header-row(0)}")}'
        ~ "\n  [\"c\", \"d\"]\n",
    '.gist of a table';
is Pod::Block::Named.new(name => 'q', config => { a => 1 }).gist,
    'Pod::Block::Named{:config("\$\{:a(1)}"), :name("q")}' ~ "\n",
    '.gist with options';
