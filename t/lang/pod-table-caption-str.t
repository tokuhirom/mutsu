use Test;

# `Pod::Block::Table.caption` is the Str of the configured caption: the
# angle-bracket form configures a list, which captions with its words
# joined by a space (Pod::To::HTML's `<caption>`, #21439).

plan 6;

=begin table :caption<Table 1>
a b
=end table

=begin table :caption("x y")
a b
=end table

=begin table
a b
=end table

is $=pod[0].caption, 'Table 1', 'an angle-bracket caption is its words joined';
isa-ok $=pod[0].caption, Str, 'which is a Str';
is $=pod[0].config<caption>.elems, 2, 'the config keeps the configured list';
is $=pod[1].caption, 'x y', 'a quoted caption is that Str';
is $=pod[2].caption, '', 'no caption is the empty Str';
is "<caption>{$=pod[0].caption}</caption>", '<caption>Table 1</caption>',
  'interpolates as Pod::To::HTML renders it';
