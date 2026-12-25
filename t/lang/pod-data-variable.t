use Test;

# `$=data` holds the text of the unit's `=data` blocks (#24238).

plan 23;

=begin data
  foo bar
    B<baz>

  last
=end data

=data one   two

=for data
three
four

is $=data.^name, 'Hashray', 'a Hashray';
is $=data[0], "  foo bar\n    B<baz>\n\n  last", 'a delimited block, as it is written';
is $=data[1], 'one   two', 'an abbreviated block';
is $=data[2], "three\nfour", 'a paragraph block';
nok $=data[3].defined, 'no more';
is-deeply $=data.values.List, ($=data[0], $=data[1], $=data[2]), '.values';
is (.chars for $=data).join(' '), '28 9 10', 'iterated';
is $=data.map(*.lines.elems).join(' '), '4 1 2', '.map';
ok $=data ~~ Iterable, 'it is Iterable';
nok $=data ~~ Positional, '... but not Positional';
is-deeply $=data.Hash, {}, 'no block has a key';
is $=data.List.elems, 3, '.List';
is "<$=data[1]>", '<one   two>', 'in a string';

sub inside { $=data[1] }
is inside(), 'one   two', 'in a routine';

$=data.push('more');
is $=data[3], 'more', '.push';
$=data[3] = 'other';
is $=data.Array[3], 'other', 'an element is assigned';

is EVAL("\$=data[0]\n=data z"), 'z', 'an EVAL reads its own block';
is EVAL('$=data.raku'), 'Hashray.new(Hash => {}, Array => [])', '... and is empty without one';
is $=data[1], 'one   two', '... and leaves the one around it';

my sub refused($code) { my $said = ''; { EVAL $code; CATCH { default { $said = .message } } }; $said }
is refused('$=foo'), 'RakuDoc variable $=foo NYI', '$=foo';
is refused('@=data'), 'RakuDoc variable @=data NYI', '@=data';
is refused('%=data'), 'RakuDoc variable %=data NYI', '%=data';
lives-ok { EVAL '$=pod; $=finish; my %h = a => 1; my $x = 7; $x %=4; 1' }, 'others are as they were';
